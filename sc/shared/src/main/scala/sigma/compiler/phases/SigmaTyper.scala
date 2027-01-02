package sigma.compiler.phases

import sigma.VersionContext
import sigma.ast.SCollection.{SBooleanArray, SByteArray}
import sigma.ast.SigmaPredef._
import sigma.ast._
import sigma.ast.syntax.{SValue, _}
import sigma.data.{Nullable, SigmaBoolean}
import sigma.exceptions.TyperException
import sigma.serialization.OpCodes
import sigma.util.Extensions.Ensuring
import sigmastate.exceptions._

import scala.collection.mutable.ArrayBuffer

/** Type inference and analysis for Sigma expressions.
  * @param builder SigmaBuilder instance to create new nodes
  * @param predefFuncRegistry predefined functions registry used to resolve names
  * @param typeEnv environment with types of variables/names
  * @param lowerMethodCalls if true, then MethodCall nodes are lowered to the corresponding ErgoTree nodes
  */
class SigmaTyper(val builder: SigmaBuilder,
                 predefFuncRegistry: PredefinedFuncRegistry,
                 typeEnv: Map[String, SType],
                 lowerMethodCalls: Boolean) {
  import SigmaTyper._
  import builder._
  import predefFuncRegistry._

  private implicit val implicitPredefFuncRegistry: PredefinedFuncRegistry = predefFuncRegistry

  import SType.tT

  private val predefinedEnv: Map[String, SType] = {
      val predefFuncs = predefFuncRegistry.funcs.map { case (k, f) => k -> f.declaration.tpe }.toMap
      predefFuncs ++ typeEnv
  }

  private def isDisabledCollectionMethod(name: String): Boolean =
    name == SCollectionMethods.StartsWithMethod.name || name == SCollectionMethods.EndsWithMethod.name

  /** Extractor for a bare `None` literal whose element type the typer cannot
    * resolve on its own. Active only on ErgoTree v6+; pre-V6 the extractor
    * never matches, so callers fall through to the standard identifier path.
    * Single chokepoint for both the AST shape and the version gate — change
    * either and every call site (case match and `isBareNone`) follows.
    */
  private object BareNone {
    def unapply(v: SValue): Option[Ident] =
      if (VersionContext.current.isV3OrLaterErgoTreeVersion) v match {
        case i @ Ident("None", _) => Some(i)
        case _ => None
      } else None
  }

  /** Boolean adapter for [[BareNone]] — used by the `If` case to pick which
    * branch to type first, where a pattern match is awkward.
    */
  private def isBareNone(v: SValue): Boolean = BareNone.unapply(v).isDefined

  private def processGlobalMethod(srcCtx: Nullable[SourceContext],
                                  method: SMethod,
                                  args: IndexedSeq[SValue],
                                  subst: Map[STypeVar, SType] = EmptySubst): SValue = {
    val global = Global.withPropagatedSrcCtx(srcCtx)
    val node = for {
      pf <- method.irInfo.irBuilder if lowerMethodCalls
      res <- pf.lift((builder, global, method, args, subst))
    } yield res
    node.getOrElse(mkMethodCall(global, method, args, subst).withPropagatedSrcCtx(srcCtx))
  }
  /**
    * Rewrite tree to typed tree.  Checks constituent names and types.  Uses
    * the env map to resolve bound variables and their types.
    *
    * The optional `expected` type is propagated down at the few points where
    * the user has supplied contextual type information (e.g. `val x: Option[Int] = ...`
    * or one branch of an `if` when the other is a bare `None`). Cases that do
    * not consult `expected` are unchanged.
    */
  def assignType(
    env: Map[String, SType],
    bound: SValue,
    expected: Option[SType] = None
  ): SValue = ( bound match {
    case Block(bs, res) =>
      var curEnv = env
      val bs1 = ArrayBuffer[Val]()
      for (v @ Val(n, explicitType, b) <- bs) {
        if (curEnv.contains(n))
          error(s"Variable $n already defined ($n = ${curEnv(n)}", v.sourceContext)
        val expectedForB = if (explicitType != NoType) Some(explicitType) else None
        // `def f(args): R = body` is parsed as `Val(f, R, Lambda(.., givenResType = R, ..))`
        // — the user's ascription is the *return type*, not the full function type.
        // Detect this on the *pre-typing* body (the typer fills `givenResType` unconditionally)
        // and compare against the lambda's range.
        val isFunDef = b match {
          case lam: Lambda => lam.givenResType != NoType
          case _ => false
        }
        val b1 = assignType(curEnv, b, expectedForB)
        val actualType = if (isFunDef) b1.tpe.asInstanceOf[SFunc].tRange else b1.tpe
        explicitType match {
          case NoType => ()
          case tv: STypeVar => error(s"Unknown type ${tv.name}", v.sourceContext)
          case t if t != actualType =>
            error(s"Expected type $t, but got $actualType", v.sourceContext)
          case _ => ()
        }
        curEnv = curEnv + (n -> b1.tpe)
        builder.currentSrcCtx.withValue(v.sourceContext) {
          bs1 += mkVal(n, b1.tpe, b1)
        }
      }
      val res1 = assignType(curEnv, res, expected)
      mkBlock(bs1.toSeq, res1)

    case Tuple(items) =>
      mkTuple(items.map(assignType(env, _)))

    case c @ ConcreteCollection(items, _) =>
      val newItems = items.map(assignType(env, _))
      assignConcreteCollection(c, newItems)

    case BareNone(i) =>
      // Bare `None` is a v6.0 feature, gated alongside SGlobalMethods.noneMethod
      // in SGlobal.getMethods. Infer the element type from the surrounding
      // context (either a `val` ascription or the sibling branch of an `if`)
      // and emit a MethodCall on noneMethod.
      expected match {
        case Some(SOption(elemTpe)) =>
          processGlobalMethod(
            i.sourceContext,
            SGlobalMethods.noneMethod,
            IndexedSeq.empty,
            Map(STypeVar("T") -> elemTpe))
        case _ =>
          error(
            "Cannot infer the type of `None`. Add a type ascription " +
            "(e.g. `val x: Option[Int] = None`) or use `Global.none[T]()`.",
            i.sourceContext)
      }

    case i @ Ident(n, _) =>
      env.get(n) match {
        case Some(t) => mkIdent(n, t)
        case None =>
          SGlobalMethods.method(n) match {
            case Some(method) if method.stype.tDom.length == 1 => // this is like  `groupGenerator` without parentheses
              processGlobalMethod(i.sourceContext, method, IndexedSeq())
            case _ =>
              error(s"Cannot assign type for variable '$n' because it is not found in env $env", bound.sourceContext)
          }
      }

    case sel @ Select(obj, n, None) =>
      val newObj = assignType(env, obj)
      newObj.tpe match {
        case tNewObj: SProduct =>
          if (VersionContext.current.isV3OrLaterErgoTreeVersion &&
              tNewObj.isInstanceOf[SCollectionType[_]] && isDisabledCollectionMethod(n)) {
            throw new MethodNotFound(
              s"Cannot find method '$n' on receiver of type $tNewObj",
              sel.sourceContext.toOption)
          }
          val method = MethodsContainer.getMethod(tNewObj, n).getOrElse(
            throw new MethodNotFound(
              s"Cannot find method '$n' on receiver of type $tNewObj",
              sel.sourceContext.toOption))
          val tMeth = method.stype
          val tRes = tMeth match {
            case SFunc(args, _, _) =>
              val tThis = args(0)  // first arg corresponds to method's receiver
              val tMethSpec = unifyTypes(tThis, tNewObj) match {
                case Some(subst) if subst.nonEmpty => applySubst(tMeth, subst).asFunc // specialize for concrete receiver type
                case _ => tMeth.asFunc
              }
              if (tMethSpec.tDom.length == 1 && tMethSpec.tpeParams.isEmpty) tMethSpec.tRange
              else tMethSpec.copy(tDom = tMethSpec.tDom.tail, tRange = tMethSpec.tRange)
            case _ => tMeth
          }
          if (method.irInfo.irBuilder.isDefined && !tRes.isFunc) {
            // this is MethodCall of parameter-less property, so invoke builder and/or fallback to just MethodCall
            val methodConcrType = method.withSType(SFunc(newObj.tpe, tRes))
            val nodeOpt = methodConcrType.irInfo.irBuilder match {
              case Some(b) if lowerMethodCalls =>
                b.lift(builder, newObj, methodConcrType, IndexedSeq(), Map())
              case _ => None
            }
            nodeOpt.getOrElse(mkMethodCall(newObj, methodConcrType, IndexedSeq(), Map()))
          } else {
            mkSelect(newObj, n, Some(tRes))
          }
        case t =>
          error(s"Cannot select field '$n': receiver has non-product type $t", sel.sourceContext)
      }

    case lam @ Lambda(tparams, args, t, body) =>
      for ((name, t) <- args)
        if (t == NoType)
          error(s"Invalid function $lam: undefined type of argument $name", lam.sourceContext)
      val lambdaEnv = env ++ args
      val newBody = body.map(assignType(lambdaEnv, _))
      if (t != NoType) {
        if (newBody.isDefined && t != newBody.get.tpe)
          error(s"Invalid function $lam: resulting expression type ${newBody.get.tpe} doesn't equal declared type $t", lam.sourceContext)
      }
      val res = mkGenLambda(tparams, args, newBody.fold(t)(_.tpe), newBody)
      res

    case Apply(ApplyTypes(sel @ Select(obj, n, _), Seq(rangeTpe)), args) =>
      // downcast getVarFromInput arguments to short and byte
      val nArgs = if (n == SContextMethods.getVarFromInputMethod.name &&
          args.length == 2 &&
          args(0).isInstanceOf[Constant[_]] &&
          args(1).isInstanceOf[Constant[_]] &&
          args(0).tpe.isNumType &&
          args(1).tpe.isNumType) {
        IndexedSeq(ShortConstant(SShort.downcast(args(0).asInstanceOf[Constant[SNumericType]].value.asInstanceOf[AnyVal])).withSrcCtx(args(0).sourceContext),
          ByteConstant(SByte.downcast(args(1).asInstanceOf[Constant[SNumericType]].value.asInstanceOf[AnyVal])).withSrcCtx(args(1).sourceContext))
      } else args

      val newObj = assignType(env, obj)
      val newArgs = nArgs.map(assignType(env, _))
      newObj.tpe match {
        case p: SProduct =>
          MethodsContainer.getMethod(p, n) match {
            case Some(method: SMethod) =>
              val genFunTpe = method.stype
              val subst = Map(genFunTpe.tpeParams.head.ident -> rangeTpe)
              val concrFunTpe = applySubst(genFunTpe, subst)
              val expectedArgs = concrFunTpe.asFunc.tDom.tail
              val newArgTypes = newArgs.map(_.tpe)
              if (expectedArgs.length != newArgTypes.length
                || !expectedArgs.zip(newArgTypes).forall { case (ea, na) => ea == SAny || ea == na })
                error(s"For method $n expected args: $expectedArgs; actual: $newArgTypes", sel.sourceContext)
              if (method.irInfo.irBuilder.isDefined) {
                method.irInfo.irBuilder
                  .filter(_ => lowerMethodCalls)
                  .flatMap(_.lift(builder, newObj, method, newArgs, subst))
                  .getOrElse(mkMethodCall(newObj, method, newArgs, subst))
              } else {
                val newSelect = mkSelect(newObj, n, Some(concrFunTpe)).withSrcCtx(sel.sourceContext)
                mkApply(newSelect, newArgs)
              }
            case Some(method) =>
              error(s"Don't know how to handle method $method in obj $p", sel.sourceContext)
            case None =>
              throw new MethodNotFound(s"Cannot find method '$n' on receiver of type $p", sel.sourceContext.toOption)
          }
        case _ =>
          error(s"Cannot select field '$n': receiver has non-product type ${newObj.tpe}", sel.sourceContext)
      }

    case app @ Apply(selOriginal @ Select(obj, nOriginal, resType), args) =>
      val newArgs = args.map(assignType(env, _))

      // hack to make possible to write g.exp(ubi) for both unsigned and signed big integers
      // could be useful for other use cases where the same front-end code could be
      // translated to different methods under the hood, based on argument types
      // todo: consider better place for it
      val (n, sel) = if (nOriginal == "exp" && newArgs(0).tpe.isInstanceOf[SUnsignedBigInt.type]) {
        val newName = "expUnsigned"
        (newName, Select(obj, newName, resType))
      } else {
        (nOriginal, selOriginal)
      }
      val newSel = assignType(env, sel)
      newSel.tpe match {
        case genFunTpe @ SFunc(argTypes, _, _) =>
          // If it's a function then the application has type of that function's return type.
          // `obj` is already typed as part of `newSel`, typing it again here would
          // double the work for each call in a chain like `xs.filter(f).slice(0, n)`
          val newObj = newSel match {
            case Select(typedObj, _, _) => typedObj
            case _ => assignType(env, obj)
          }
          val newArgTypes = newArgs.map(_.tpe)
          unifyTypeLists(argTypes, newArgTypes) match {
            case Some(subst) =>
              val concrFunTpe = applySubst(genFunTpe, subst)
              MethodsContainer.getMethod(newObj.tpe.asInstanceOf[SProduct], n) match {
                case Some(method) if method.irInfo.irBuilder.isDefined =>
                  val expectedArgs = concrFunTpe.asFunc.tDom
                  if (expectedArgs.length != newArgTypes.length
                    || !expectedArgs.zip(newArgTypes).forall { case (ea, na) => ea == SAny || ea == na })
                    error(s"For method $n expected args: $expectedArgs; actual: $newArgTypes", sel.sourceContext)
                  val methodConcrType = method.withSType(concrFunTpe.asFunc.withReceiverType(newObj.tpe))
                  // type parameters which are stored in MethodCall, but can be inferred from the arguments
                  val explicitSubst = subst.filter { case (tv, _) => method.explicitTypeArgs.contains(tv) }
                  methodConcrType.irInfo.irBuilder
                    .filter(_ => lowerMethodCalls)
                    .flatMap(_.lift(builder, newObj, methodConcrType, newArgs, explicitSubst))
                    .getOrElse(mkMethodCall(newObj, methodConcrType, newArgs, explicitSubst))
                case _ =>
                  val newSelect = mkSelect(newObj, n, Some(concrFunTpe)).withSrcCtx(sel.sourceContext)
                  mkApply(newSelect, newArgs.toArray[SValue])
              }
            case None =>
              error(s"Invalid argument type of application $app: expected $argTypes; actual: $newArgTypes", sel.sourceContext)
          }
        case _ =>
          mkApply(newSel, newArgs.toArray[SValue])
      }

    case a @ Apply(ident: Ident, args) if SGlobalMethods.hasMethod(ident.name) => // example: groupGenerator()
      val method = SGlobalMethods.method(ident.name).get
      val srcCtx = a.sourceContext
      val newArgs = args.map(assignType(env, _))
      val argTypes = method.stype.tDom.tail // without the `Global` receiver
      val newArgTypes = newArgs.map(_.tpe)
      if (newArgTypes.length != argTypes.length || unifyTypeLists(argTypes, newArgTypes).isEmpty)
        error(s"Invalid argument type of application $a: expected $argTypes; actual: $newArgTypes", srcCtx)
      processGlobalMethod(srcCtx, method, newArgs)

    case app @ Apply(f, args) =>
      val new_f = assignType(env, f)
      (new_f.tpe match {
        case SFunc(argTypes, _, _) =>
          // If it's a pre-defined function application
          if (args.length != argTypes.length)
            error(s"Invalid argument type of application $app: invalid number of arguments", app.sourceContext)
          val typedArgs = args.zip(argTypes).map {
            case (arg, expectedType) => assignType(env, arg)
          }
          val adaptedTypedArgs = (new_f, typedArgs) match {
            case (AllOfFunc.sym | AnyOfFunc.sym, _) =>
              adaptSigmaPropToBoolean(typedArgs, argTypes)
            case (Ident(GetVarFunc.name | ExecuteFromVarFunc.name, _), Seq(id: Constant[SNumericType]@unchecked))
              if id.tpe.isNumType =>
                Seq(ByteConstant(SByte.downcast(id.value.asInstanceOf[AnyVal])).withSrcCtx(id.sourceContext))
            case (Ident(ExecuteFromSelfRegFunc.name, _), Seq(id: Constant[SNumericType]@unchecked))
              if id.tpe.isNumType =>
                Seq(IntConstant(SInt.downcast(id.value.asInstanceOf[AnyVal])).withSrcCtx(id.sourceContext))
            case (Ident(ExecuteFromSelfRegWithDefaultFunc.name, _), Seq(id: Constant[SNumericType]@unchecked, default))
              if id.tpe.isNumType =>
                Seq(IntConstant(SInt.downcast(id.value.asInstanceOf[AnyVal])).withSrcCtx(id.sourceContext), default)
            case (Ident(SContextMethods.getVarFromInputMethod.name, _),
                  Seq(inputId: Constant[SNumericType]@unchecked, varId: Constant[SNumericType]@unchecked))
                  if inputId.tpe.isNumType && varId.tpe.isNumType =>
              Seq(ShortConstant(SShort.downcast(inputId.value.asInstanceOf[AnyVal])).withSrcCtx(inputId.sourceContext),
                ByteConstant(SByte.downcast(varId.value.asInstanceOf[AnyVal])).withSrcCtx(varId.sourceContext))
            case _ => typedArgs
          }
          val actualTypes = adaptedTypedArgs.map(_.tpe)
          unifyTypeLists(argTypes, actualTypes) match {
            case Some(_) =>
              mkApply(new_f, adaptedTypedArgs.toArray[SValue])
            case None =>
              error(s"Invalid argument type of application $app: expected $argTypes; actual after typing: $actualTypes", app.sourceContext)
          }
        case _: SCollectionType[_] =>
          // If it's a collection then the application has type of that collection's element.
          args match {
            case Seq(c @ Constant(index, _: SNumericType)) =>
              val indexConst = IntConstant(SInt.upcast(index.asInstanceOf[AnyVal])).withSrcCtx(c.sourceContext)
              mkByIndex[SType](new_f.asCollection, indexConst, None)
            case Seq(index) =>
              val typedIndex = assignType(env, index)
              typedIndex.tpe match {
                case _: SNumericType =>
                  mkByIndex[SType](new_f.asCollection, typedIndex.upcastTo(SInt), None)
                case _ =>
                  error(s"Invalid argument type of array application $app: expected numeric type; actual: ${typedIndex.tpe}", index.sourceContext)
              }
            case _ =>
              error(s"Invalid argument of array application $app: expected integer value; actual: $args", app.sourceContext)
          }
        case STuple(_) =>
          // If it's a tuple then the type of the application depend on the index.
          args match {
            case Seq(Constant(index, _: SNumericType)) =>
              val fieldIndex = SByte.downcast(index.asInstanceOf[AnyVal]) + 1
              mkSelectField(new_f.asTuple, fieldIndex.toByte)
            case Seq(index) =>
              val typedIndex = assignType(env, index)
              typedIndex.tpe match {
                case _: SNumericType =>
                  mkByIndex(new_f.asCollection[SAny.type], typedIndex.upcastTo(SInt), None)
                case _ =>
                  error(s"Invalid argument type of tuple application $app: expected numeric type; actual: ${typedIndex.tpe}", typedIndex.sourceContext)
              }
            case _ =>
              error(s"Invalid argument of tuple application $app: expected integer value; actual: $args", app.sourceContext)
          }
        case t =>
          error(s"Invalid array application $app: array type is expected but was $t", app.sourceContext)
      }) match {
        case PredefinedFuncApply(irNode) => irNode
        case v => v
      }

    case mc @ MethodCallLike(obj, m, args, _) =>
      val newObj = assignType(env, obj)
      val newArgs = args.map(assignType(env, _))
      newObj.tpe match {
        case _: SCollectionType[a]
            if VersionContext.current.isV3OrLaterErgoTreeVersion && isDisabledCollectionMethod(m) =>
          throw new NonApplicableMethod(
            s"Unknown symbol $m, which is used as operation with arguments $newObj and $newArgs",
            mc.sourceContext.toOption)
        case tColl: SCollectionType[a] => (m, newArgs) match {
          case ("++", Seq(r)) =>
            if (r.tpe == tColl)
              mkAppend(newObj.asCollection[a], r.asCollection[a])
            else
              error(s"Invalid argument type for $m, expected $tColl but was ${r.tpe}", r.sourceContext)
          case (SCollectionMethods(method), _) =>
            val typeSubst = method.stype match {
              case sfunc @ SFunc(_, _, _) =>
                val newArgsTypes = newArgs.map(_.tpe)
                val actualTypes = newObj.tpe +: newArgsTypes
                unifyTypeLists(sfunc.tDom, actualTypes) match {
                  case Some(subst) =>
                    val concrFunTpe = applySubst(sfunc, subst).asFunc
                    val newMethod = method.withSType(concrFunTpe)
                    val concrFunArgsTypes = concrFunTpe.tDom.tail
                    if (newArgsTypes != concrFunArgsTypes)
                      error(s"Invalid method $newMethod argument type: expected $concrFunArgsTypes; actual: $newArgsTypes", mc.sourceContext)
                    subst
                  case None =>
                    error(s"Invalid argument type of method call $mc : expected ${sfunc.tDom}; actual: $actualTypes", mc.sourceContext)
                }
              case _ => EmptySubst
            }
            method.irInfo.irBuilder
              .filter(_ => lowerMethodCalls)
              .flatMap(_.lift(builder, newObj, method, newArgs, typeSubst))
              .getOrElse(mkMethodCall(newObj, method, newArgs, typeSubst))

          case _ =>
            throw new NonApplicableMethod(s"Unknown symbol $m, which is used as operation with arguments $newObj and $newArgs", mc.sourceContext.toOption)
        }
        case SGroupElement => (m, newArgs) match {
          case ("*", Seq(r)) =>
            if (r.tpe == SGroupElement)
              mkMultiplyGroup(newObj.asGroupElement, r.asGroupElement)
            else
              error(s"Invalid argument type for $m, expected $SGroupElement but was ${r.tpe}", r.sourceContext)
          case _ =>
            throw new NonApplicableMethod(s"Unknown symbol $m, which is used as ($newObj) $m ($newArgs)", mc.sourceContext.toOption)
        }
        case _: SNumericType => (m, newArgs) match {
          case("+" | "*" | "^" | ">>" | "<<" | ">>>", Seq(r)) => r.tpe match {
            case _: SNumericType => m match {
              case "*" => bimap(env, "*", newObj.asNumValue, r.asNumValue)(mkMultiply)(tT, tT)
              case "+" => bimap(env, "+", newObj.asNumValue, r.asNumValue)(mkPlus)(tT, tT)
              case "^" => bimap(env, "^", newObj.asNumValue, r.asNumValue)(mkBitXor)(tT, tT)
              case ">>" => bimap(env, ">>", newObj.asNumValue, r.asNumValue)(mkBitShiftRight)(tT, tT)
              case "<<" => bimap(env, "<<", newObj.asNumValue, r.asNumValue)(mkBitShiftLeft)(tT, tT)
              case ">>>" => bimap(env, ">>>", newObj.asNumValue, r.asNumValue)(mkBitShiftRightZeroed)(tT, tT)
            }
            case _ =>
              throw new InvalidBinaryOperationParameters(s"Invalid argument type for $m, expected ${newObj.tpe} but was ${r.tpe}", r.sourceContext.toOption)
          }
          case _ =>
            throw new NonApplicableMethod(s"Unknown symbol $m, which is used as ($newObj) $m ($newArgs)", mc.sourceContext.toOption)
        }

        case SSigmaProp => (m, newArgs) match {
          case ("||" | "&&" | "^", Seq(r)) => r.tpe match {
            case SBoolean =>
              val (a, b) = (Select(newObj, SSigmaPropMethods.IsProven, Some(SBoolean)).asBoolValue, r.asBoolValue)
              val res = m match {
                case "||" => mkBinOr(a, b)
                case "&&" => mkBinAnd(a, b)
                case "^" => mkBinXor(a, b)
              }
              res
            case SSigmaProp =>
              val (a, b) = (newObj.asSigmaProp, r.asSigmaProp)
              val res = m match {
                case "||" => mkSigmaOr(Seq(a, b))
                case "&&" => mkSigmaAnd(Seq(a, b))
                case "^" => throw new NotImplementedError(s"Xor operation is not defined between SigmaProps")
              }
              res
            case _ =>
              error(s"Invalid argument type for $m, expected $SSigmaProp but was ${r.tpe}", r.sourceContext)
          }
          case _ =>
            throw new NonApplicableMethod(s"Unknown symbol $m, which is used as ($newObj) $m ($newArgs)", mc.sourceContext.toOption)
        }
        case SBoolean => (m, newArgs) match {
          case ("||" | "&&" | "^", Seq(r)) => r.tpe match {
            case SBoolean => m match {
              case "||" => mkBinOr(newObj.asBoolValue, r.asBoolValue)
              case "&&" => mkBinAnd(newObj.asBoolValue, r.asBoolValue)
              case "^" => mkBinXor(newObj.asBoolValue, r.asBoolValue)
            }
            case SSigmaProp =>
              val (a, b) = (newObj.asBoolValue, Select(r, SSigmaPropMethods.IsProven, Some(SBoolean)).asBoolValue)
              val res = m match {
                case "||" => mkBinOr(a, b)
                case "&&" => mkBinAnd(a, b)
                case "^" => mkBinXor(a, b)
              }
              res
            case _ =>
              error(s"Invalid argument type for $m, expected ${newObj.tpe} but was ${r.tpe}", r.sourceContext)
          }
          case _ =>
            throw new NonApplicableMethod(s"Unknown symbol $m, which is used as ($newObj) $m ($newArgs)", mc.sourceContext.toOption)
        }
        case _: SString.type => (m, newArgs) match {
          case ("+", Seq(r)) => (newObj, r) match {
            case (cl : Constant[SString.type]@unchecked, cr : Constant[SString.type]@unchecked) =>
              mkStringConcat(cl, cr)
            case _ =>
              throw new InvalidBinaryOperationParameters(s"Invalid argument type for $m, expected ${newObj.tpe} but was ${r.tpe}", r.sourceContext.toOption)
          }
          case _ =>
            throw new NonApplicableMethod(s"Unknown symbol $m, which is used as ($newObj) $m ($newArgs)", mc.sourceContext.toOption)
        }
        case t =>
          error(s"Invalid operation $mc on type $t", mc.sourceContext)
      }

    case app @ ApplyTypes(input, targs) =>
      val newInput = assignType(env, input)
      newInput.tpe match {
        case genFunTpe @ SFunc(_, _, tpeParams) =>
          if (tpeParams.lengthCompare(targs.length) != 0)
            error(s"Wrong number of type arguments $app: expected $tpeParams but provided $targs. " +
                  s"Note that partial application of type parameters is not supported.", app.sourceContext)
          val subst = tpeParams.map(_.ident).zip(targs).toMap
          val concrFunTpe = applySubst(genFunTpe, subst).asFunc
          newInput match {
            case Select(obj, n, _) => mkSelect(obj, n, Some(concrFunTpe.tRange))
            case Ident(name, _) => mkIdent(name, concrFunTpe)
          }
        case _ =>
          error(s"Invalid application of type arguments $app: function $input doesn't have type parameters", input.sourceContext)
      }

    case If(c, t, e) =>
      val c1 = assignType(env, c).asValue[SBoolean.type]
      val tIsNone = isBareNone(t)
      val eIsNone = isBareNone(e)
      // If exactly one branch is a bare `None`, type the other branch
      // first and use its type to drive inference for the `None` side.
      val (t1, e1) =
        if (tIsNone && !eIsNone) {
          val eFirst = assignType(env, e, expected)
          (assignType(env, t, Some(eFirst.tpe)), eFirst)
        } else if (eIsNone && !tIsNone) {
          val tFirst = assignType(env, t, expected)
          (tFirst, assignType(env, e, Some(tFirst.tpe)))
        } else {
          (assignType(env, t, expected), assignType(env, e, expected))
        }
      val ite = mkIf(c1, t1, e1)
      if (c1.tpe != SBoolean)
        error(s"Invalid type of condition in $ite: expected Boolean; actual: ${c1.tpe}", c.sourceContext)
      if (t1.tpe != e1.tpe)
        error(s"Invalid type of condition $ite: both branches should have the same type but was ${t1.tpe} and ${e1.tpe}", t1.sourceContext)
      ite

    case op @ AND(input) =>
      val input1 = assignType(env, input).asValue[SCollection[SBoolean.type]]
      if (!(input1.tpe.isCollection && input1.tpe.elemType == SBoolean))
        error(s"Invalid operation AND: $op", op.sourceContext)
      mkAND(input1)

    case op @ OR(input) =>
      val input1 = assignType(env, input).asValue[SCollection[SBoolean.type]]
      if (!(input1.tpe.isCollection && input1.tpe.elemType == SBoolean))
        error(s"Invalid operation OR: $op", op.sourceContext)
      mkOR(input1)

    case GE(l, r) => bimap(env, ">=", l, r)(mkGE[SType])(tT, SBoolean)
    case LE(l, r) => bimap(env, "<=", l, r)(mkLE[SType])(tT, SBoolean)
    case GT(l, r) => bimap(env, ">", l, r) (mkGT[SType])(tT, SBoolean)
    case LT(l, r) => bimap(env, "<", l, r) (mkLT[SType])(tT, SBoolean)
    case EQ(l, r) => bimap2(env, "==", l, r)(mkEQ[SType])
    case NEQ(l, r) => bimap2(env, "!=", l, r)(mkNEQ[SType])

    case ArithOp(l, r, OpCodes.MinusCode) => bimap(env, "-", l.asNumValue, r.asNumValue)(mkMinus)(tT, tT)
    case ArithOp(l, r, OpCodes.PlusCode) => bimap(env, "+", l.asNumValue, r.asNumValue)(mkPlus)(tT, tT)
    case ArithOp(l, r, OpCodes.MultiplyCode) => bimap(env, "*", l.asNumValue, r.asNumValue)(mkMultiply)(tT, tT)
    case ArithOp(l, r, OpCodes.ModuloCode) => bimap(env, "%", l.asNumValue, r.asNumValue)(mkModulo)(tT, tT)
    case ArithOp(l, r, OpCodes.DivisionCode) => bimap(env, "/", l.asNumValue, r.asNumValue)(mkDivide)(tT, tT)
    case ArithOp(l, r, OpCodes.MinCode) => bimap(env, "min", l.asNumValue, r.asNumValue)(mkMin)(tT, tT)
    case ArithOp(l, r, OpCodes.MaxCode) => bimap(env, "max", l.asNumValue, r.asNumValue)(mkMax)(tT, tT)

    case BitOp(l, r, OpCodes.BitOrCode) => bimap(env, BitOp.BitOr.name, l.asNumValue, r.asNumValue)(mkBitOr)(tT, tT)
    case BitOp(l, r, OpCodes.BitAndCode) => bimap(env, BitOp.BitAnd.name, l.asNumValue, r.asNumValue)(mkBitAnd)(tT, tT)
    case BitOp(l, r, OpCodes.BitXorCode) => bimap(env, BitOp.BitXor.name, l.asNumValue, r.asNumValue)(mkBitXor)(tT, tT)

    case Xor(l, r) => bimap(env, "|", l, r)(mkXor)(SByteArray, SByteArray)
    case MultiplyGroup(l, r) => bimap(env, "*", l, r)(mkMultiplyGroup)(SGroupElement, SGroupElement)

    case Exponentiate(l, r) =>
      val l1 = assignType(env, l).asGroupElement
      val r1 = assignType(env, r).asBigInt
      if (l1.tpe != SGroupElement || r1.tpe != SBigInt)
        error(s"Invalid binary operation Exponentiate: expected argument types ($SGroupElement, $SBigInt); actual: (${l.tpe}, ${r.tpe})", l.sourceContext)
      mkExponentiate(l1, r1)

    case ByIndex(col, i, defaultValue) =>
      val c1 = assignType(env, col).asCollection[SType]
      if (!c1.tpe.isCollectionLike)
        error(s"Invalid operation ByIndex: expected Collection argument type; actual: (${col.tpe})", col.sourceContext)
      defaultValue match {
        case Some(v) if v.tpe.typeCode != c1.tpe.elemType.typeCode =>
            error(s"Invalid operation ByIndex: expected default value type (${c1.tpe.elemType}); actual: (${v.tpe})", v.sourceContext)
        case ref @ _ => mkByIndex(c1, i, ref)
      }

    case SizeOf(col) =>
      val c1 = assignType(env, col).asCollection[SType]
      if (!c1.tpe.isCollectionLike)
        error(s"Invalid operation SizeOf: expected argument types ($SCollection); actual: (${col.tpe})", col.sourceContext)
      mkSizeOf(c1)

    case SigmaPropIsProven(p) =>
      val p1 = assignType(env, p)
      if (!p1.tpe.isSigmaProp)
        error(s"Invalid operation IsValid: expected argument types ($SSigmaProp); actual: (${p.tpe})", p.sourceContext)
      SigmaPropIsProven(p1.asSigmaProp)

    case SigmaPropBytes(p) =>
      val p1 = assignType(env, p)
      if (!p1.tpe.isSigmaProp)
        error(s"Invalid operation ProofBytes: expected argument types ($SSigmaProp); actual: (${p.tpe})", p.sourceContext)
      SigmaPropBytes(p1.asSigmaProp)

    case LogicalNot(i) => unmap(env, "!", i.asBoolValue)(mkLogicalNot)(SBoolean)
    case Negation(i) => unmap[SNumericType](env, "-", i.asNumValue)(mkNegation)(tT)
    case BitInversion(i) => unmap[SNumericType](env, "~", i.asNumValue)(mkBitInversion)(tT)

    case Global => Global
    case Context => Context
    case Height => Height
    case MinerPubkey => MinerPubkey
    case Self => Self
    case Inputs => Inputs
    case Outputs => Outputs
    case LastBlockUtxoRootHash => LastBlockUtxoRootHash
    case v: GetVar[_] => v
    case v: OptionGet[_] => v
    case v: EvaluatedValue[_] => v
    case v: SigmaBoolean => v
    case v: Upcast[_, _] => v
    case v @ Select(_, _, Some(_)) => v
    case v @ MethodCall(_, _, _, _) => v
    case v =>
      error(s"Don't know how to assignType($v)", v.sourceContext)
  }).ensuring(v => v.tpe != NoType,
    v => s"Errors found while assigning types to expression $bound: $v assigned NoType")
    .withEnsuredSrcCtx(bound.sourceContext)

  def assignConcreteCollection(cc: ConcreteCollection[SType], newItems: Seq[Value[SType]]) = {
    val types = newItems.map(_.tpe).distinct
    val tItem = if (cc.items.isEmpty) {
      if (cc.elementType == NoType)
        error(s"Undefined type of empty collection $cc", cc.sourceContext)
      cc.elementType
    } else {
      msgTypeOf(types).getOrElse(
        error(s"All element of array $cc should have the same type but found $types", cc.sourceContext))
    }
    builder.currentSrcCtx.withValue(cc.sourceContext) { mkConcreteCollection(newItems, tItem) }
  }

  def adaptSigmaPropToBoolean(items: Seq[Value[SType]], expectedTypes: Seq[SType]): Seq[Value[SType]] = {
    val res = items.zip(expectedTypes).map {
      case (cc: ConcreteCollection[SType]@unchecked, SBooleanArray) =>
        val items = adaptSigmaPropToBoolean(cc.items, Array.fill(cc.items.length)(SBoolean))
        assignConcreteCollection(cc, items)
      case (it, SBoolean) if it.tpe == SSigmaProp => SigmaPropIsProven(it.asSigmaProp)
      case (it,_) => it
    }
    res.toArray[SValue]
  }

  def bimap[T <: SType]
      (env: Map[String, SType], op: String, l: Value[T], r: Value[T])
      (mkNode: (Value[T], Value[T]) => SValue)
      (tArg: SType, tRes: SType): SValue = {
    val l1 = assignType(env, l).asValue[T]
    val r1 = assignType(env, r).asValue[T]
    val safeMkNode = { (left: Value[T], right: Value[T]) =>
      try {
        val node = mkNode(left, right)
        if (node.tpe == NoType)
          error("No type can be assigned to expression", l.sourceContext)
        node
      } catch {
        case e: Throwable =>
          throw new InvalidBinaryOperationParameters(s"operation: $op: $e", l.sourceContext.toOption)
      }
    }
    (l1.tpe, r1.tpe) match {
      case (t1: SNumericType, t2: SNumericType) if t1 != t2 =>
        safeMkNode(l1, r1)
      case (t1, t2) =>
        val substOpt = unifyTypes(SFunc(Vector(tArg, tArg), tRes), SFunc(Vector(t1, t2), tRes))
        if (substOpt.isDefined)
          safeMkNode(l1, r1)
        else
          throw new InvalidBinaryOperationParameters(s"Invalid binary operation $op: expected argument types ($tArg, $tArg); actual: (${l1.tpe }, ${r1.tpe })", l.sourceContext.toOption)
    }

  }

  def bimap2[T <: SType]
      (env: Map[String, SType], op: String, l: Value[T], r: Value[T])
          (newNode: (Value[T], Value[T]) => SValue): SValue = {
    val l1 = assignType(env, l).asValue[T]
    val r1 = assignType(env, r).asValue[T]
    try {
      newNode(l1, r1)
    } catch {
      case e: Throwable =>
        throw new InvalidBinaryOperationParameters(s"operation $op: $e", l.sourceContext.toOption)
    }
  }

  def unmap[T <: SType](env: Map[String, SType], op: String, i: Value[T])
                       (newNode: Value[T] => SValue)
                       (tArg: SType): SValue = {
    val i1 = assignType(env, i).asValue[T]
    if (!i1.tpe.isNumType && i1.tpe != tArg)
      throw new InvalidUnaryOperationParameters(s"Invalid unary op $op: expected argument type $tArg, actual: ${i1.tpe}", i.sourceContext.toOption)
    try {
      newNode(i1)
    } catch {
      case e: Throwable =>
        throw new InvalidUnaryOperationParameters(s"operation $op error: $e", i.sourceContext.toOption)
    }
  }

  def typecheck(bound: SValue): SValue = {
    val assigned = assignType(predefinedEnv, bound)
    if (assigned.tpe == NoType)
      error(s"No type can be assigned to expression $assigned", bound.sourceContext)

    assigned
  }
}

object SigmaTyper {
  def error(msg: String, srcCtx: Nullable[SourceContext]) = throw new TyperException(msg, srcCtx.toOption)
}
