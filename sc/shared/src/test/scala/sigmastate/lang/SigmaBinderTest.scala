package sigmastate.lang

import org.ergoplatform.ErgoAddressEncoder._
import org.scalatest.matchers.should.Matchers
import org.scalatest.propspec.AnyPropSpec
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks
import sigma.ast.{NoType, SBoolean, SBox, SCollection, SFunc, SInt, SLong, STuple}
import sigma.ast._
import sigma.ast.syntax.SValue
import sigmastate._
import sigmastate.interpreter.Interpreter.ScriptEnv
import SigmaPredef.PredefinedFuncRegistry
import sigma.VersionContext
import sigma.ast.syntax._
import sigma.compiler.phases.SigmaBinder
import sigma.eval.SigmaDsl
import sigma.exceptions.BinderException
import sigmastate.helpers.SigmaPPrint

class SigmaBinderTest extends AnyPropSpec with ScalaCheckPropertyChecks with Matchers with LangTests {
  import StdSigmaBuilder._

  def bind(env: ScriptEnv, x: String): SValue = {
    val builder = TransformingSigmaBuilder
    val ast = SigmaParser(x).get.value
    val binder = new SigmaBinder(env, builder, TestnetNetworkPrefix,
      new PredefinedFuncRegistry(builder))
    val res = binder.bind(ast)
    res.sourceContext.isDefined shouldBe true
    assertSrcCtxForAllNodes(res)
    res
  }

  /** Checks that parsing and binding results in the expected value.
    * @return the inferred type of the expression
    */
  def checkBound(env: ScriptEnv, x: String, expected: SValue) = {
    val bound = bind(env, x)
    if (expected != bound) {
      SigmaPPrint.pprintln(bound, width = 100)
    }
    bound shouldBe expected
  }

  private def fail(env: ScriptEnv, x: String, expectedLine: Int, expectedCol: Int): Unit = {
    val builder = TransformingSigmaBuilder
    val ast = SigmaParser(x).get.value
    val binder = new SigmaBinder(env, builder, TestnetNetworkPrefix,
      new PredefinedFuncRegistry(builder))
    val exception = the[BinderException] thrownBy binder.bind(ast)
    withClue(s"Exception: $exception, is missing source context:") { exception.source shouldBe defined }
    val sourceContext = exception.source.get
    sourceContext.line shouldBe expectedLine
    sourceContext.column shouldBe expectedCol
  }

  property("simple expressions") {
    bind(env, "x") shouldBe IntConstant(10)
    bind(env, "b1") shouldBe ByteConstant(1)
    bind(env, "x-y") shouldBe Minus(10, 11)
    bind(env, "x+y") shouldBe plus(10, 11)
    bind(env, "c1 && c2") shouldBe MethodCallLike(TrueLeaf, "&&", IndexedSeq(FalseLeaf))
    bind(env, "arr1") shouldBe ByteArrayConstant(Array[Byte](1, 2))
    bind(env, "HEIGHT - 1") shouldBe mkMinus(Height, 1)
    bind(env, "HEIGHT + 1") shouldBe plus(Height, 1)
    bind(env, "INPUTS.size > 1") shouldBe GT(Select(Inputs, "size").asIntValue, 1)
    bind(env, "xor(arr1, arr2)") shouldBe
      Apply(Ident("xor"), IndexedSeq(ByteArrayConstant(Array[Byte](1, 2)), ByteArrayConstant(Array[Byte](10, 20))))
    bind(env, "arr1 ++ arr2") shouldBe MethodCallLike(Array[Byte](1, 2), "++", IndexedSeq(Array[Byte](10, 20))) // AppendBytes(Array[Byte](1, 2), Array[Byte](10,20))
    bind(env, "col1 ++ col2") shouldBe
      MethodCallLike(
        ConcreteCollection.fromItems(LongConstant(1), LongConstant(2)),
        "++", IndexedSeq(ConcreteCollection.fromItems(LongConstant(10), LongConstant(20))))
    bind(env, "g1.exp(n1)") shouldBe
      Apply(Select(GroupElementConstant(g1), "exp"), IndexedSeq(BigIntConstant(n1)))
    bind(env, "g1 * g2") shouldBe MethodCallLike(SigmaDsl.GroupElement(ecp1), "*", IndexedSeq(ecp2))
    bind(env, "p1 && p2") shouldBe MethodCallLike(SigmaDsl.SigmaProp(p1), "&&", IndexedSeq(SigmaDsl.SigmaProp(p2)))
  }

  property("predefined functions") {
    bind(env, "min(1, 2)") shouldBe Min(IntConstant(1), IntConstant(2))
    bind(env, "max(1, 2)") shouldBe Max(IntConstant(1), IntConstant(2))
    bind(env, "min(1, 2L)") shouldBe Min(Upcast(IntConstant(1), SLong), LongConstant(2))
    bind(env, "max(1, 2L)") shouldBe Max(Upcast(IntConstant(1), SLong), LongConstant(2))
  }

  property("min/max fail (invalid arguments)") {
    fail(env, "min(1, 2, 3)", 1, 1)
    fail(env, "max(1)", 1, 1)
  }

  property("val constructs") {
    bind(env, "{val X = 10; X > 2}") shouldBe
      Block(Val("X", NoType, IntConstant(10)), GT(IntIdent("X"), 2))
    bind(env, "{val X = 10; X >= X}") shouldBe
      Block(Val("X", NoType, IntConstant(10)), GE(IntIdent("X"), IntIdent("X")))
    bind(env, "{val X = 10 - 1; X >= X}") shouldBe
      Block(Val("X", NoType, Minus(10, 1)), GE(IntIdent("X"), IntIdent("X")))
    bind(env, "{val X = 10 + 1; X >= X}") shouldBe
      Block(Val("X", NoType, plus(10, 1)), GE(IntIdent("X"), IntIdent("X")))
    bind(env,
      """{val X = 10
        |val Y = 11
        |X > Y}
      """.stripMargin) shouldBe Block(
      Seq(Val("X", NoType, IntConstant(10)), Val("Y", NoType, IntConstant(11))),
      GT(IntIdent("X"), IntIdent("Y")))
    bind(env, "{val X = (10, true); X._1 > 2 && X._2}") shouldBe
      Block(
        Val("X", NoType, Tuple(IntConstant(10), TrueLeaf)),
        MethodCallLike(GT(Select(IntIdent("X"), "_1").asValue[SInt.type], 2), "&&", IndexedSeq(Select(IntIdent("X"), "_2").asValue[SBoolean.type])))
  }

  property("predefined Exists with lambda argument") {
    val minToRaise = IntConstant(1000)
    val env = this.env ++ Map(
      "minToRaise" -> minToRaise
    )
    bind(env, "OUTPUTS.exists({ (out: Box) => out.amount >= minToRaise })") shouldBe
      Apply(Select(Outputs, "exists"),
        IndexedSeq(
          Lambda(IndexedSeq("out" -> SBox), NoType,
            GE(Select(Ident("out"), "amount").asValue[SInt.type], minToRaise))))
  }

  property("tuple constructor") {
    bind(env, "()") shouldBe UnitConstant()
    bind(env, "(1)") shouldBe IntConstant(1)
    bind(env, "(1, 2)") shouldBe Tuple(IntConstant(1), IntConstant(2))
    bind(env, "(1, x - 1)") shouldBe Tuple(IntConstant(1), Minus(10, 1))
    bind(env, "(1, x + 1)") shouldBe Tuple(IntConstant(1), plus(10, 1))
    bind(env, "(1, 2, 3)") shouldBe Tuple(IntConstant(1), IntConstant(2), IntConstant(3))
    bind(env, "(1, 2 - 3, 4)") shouldBe Tuple(IntConstant(1), Minus(2, 3), IntConstant(4))
    bind(env, "(1, 2 + 3, 4)") shouldBe Tuple(IntConstant(1), plus(2, 3), IntConstant(4))
  }

  property("types") {
    bind(env, "{val X: Int = 10; 3 > 2}") shouldBe Block(Val("X", SInt, IntConstant(10)), GT(3, 2))
    bind(env, "{val X: (Int, Boolean) = (10, true); 3 > 2}") shouldBe
      Block(Val("X", STuple(SInt, SBoolean), Tuple(IntConstant(10), TrueLeaf)), GT(3, 2))
    bind(env, "{val X: Coll[Int] = Coll(1,2,3); X.size}") shouldBe
      Block(Val("X", SCollection(SInt), ConcreteCollection.fromSeq(Array(IntConstant(1), IntConstant(2), IntConstant(3)))),
        Select(Ident("X"), "size"))
    bind(env, "{val X: (Coll[Int], Box) = (Coll(1,2,3), INPUT); X._1}") shouldBe
      Block(Val("X", STuple(SCollection(SInt), SBox), Tuple(ConcreteCollection.fromSeq(Array(IntConstant(1), IntConstant(2), IntConstant(3))), Ident("INPUT"))),
        Select(Ident("X"), "_1"))
  }

  property("if") {
    bind(env, "if (true) x else y") shouldBe If(TrueLeaf, IntConstant(10), IntConstant(11))
    bind(env, "if(c1) 1 else if(x==y) 2 else 3") shouldBe
      If(TrueLeaf, IntConstant(1), If(EQ(IntConstant(10), IntConstant(11)), IntConstant(2), IntConstant(3)))
    bind(env,
      """if (true) { val A = x; 1 }
        |else if (x == y) 2 else 3""".stripMargin) shouldBe
      If(TrueLeaf,
        Block(Val("A", NoType, IntConstant(10)), IntConstant(1)),
        If(EQ(IntConstant(10), IntConstant(11)), IntConstant(2), IntConstant(3)))
  }

  property("lambdas") {
    bind(env, "{ (a: Int) => a - 1 }") shouldBe
      Lambda(IndexedSeq("a" -> SInt), NoType, mkMinus(IntIdent("a"), 1))
    bind(env, "{ (a: Int) => a + 1 }") shouldBe
      Lambda(IndexedSeq("a" -> SInt), NoType, plus(IntIdent("a"), 1))
    bind(env, "{ (a: Int, box: Box) => a - box.value }") shouldBe
      Lambda(IndexedSeq("a" -> SInt, "box" -> SBox), NoType,
        mkMinus(IntIdent("a"), Select(Ident("box"), "value").asValue[SLong.type]))
    bind(env, "{ (a) => a - 1 }") shouldBe
      Lambda(IndexedSeq("a" -> NoType), NoType, mkMinus(IntIdent("a"), IntConstant(1)))
    bind(env, "{ (a) => a - x }") shouldBe
      Lambda(IndexedSeq("a" -> NoType), NoType, mkMinus(IntIdent("a"), 10))
    bind(env, "{ (a: Int) => { val Y = a - 1; Y - x } }") shouldBe
      Lambda(IndexedSeq("a" -> SInt), NoType,
        Block(Val("Y", NoType, mkMinus(IntIdent("a"), 1)), mkMinus(IntIdent("Y"), 10)))
    // Lambda parameters must shadow outer ScriptEnv bindings and builtins
    bind(env, "{ (x: Int) => x + 1 }") shouldBe
      Lambda(IndexedSeq("x" -> SInt), NoType, plus(IntIdent("x"), 1))
    bind(env, "{ (x: Int) => x + y }") shouldBe
      Lambda(IndexedSeq("x" -> SInt), NoType, plus(IntIdent("x"), 11))
    bind(env, "{ (x: Int) => { val Y = x - 1; Y + x } }") shouldBe
      Lambda(IndexedSeq("x" -> SInt), NoType,
        Block(Val("Y", NoType, mkMinus(IntIdent("x"), 1)), plus(IntIdent("Y"), IntIdent("x"))))
    bind(env, "{ (x: Int) => { (y: Int) => x + y } }") shouldBe
      Lambda(IndexedSeq("x" -> SInt), NoType,
        Lambda(IndexedSeq("y" -> SInt), NoType, plus(IntIdent("x"), IntIdent("y"))))
    bind(env, "{ (HEIGHT: Int) => HEIGHT + 1 }") shouldBe
      Lambda(IndexedSeq("HEIGHT" -> SInt), NoType, plus(IntIdent("HEIGHT"), 1))
    bind(env, "{ (SELF: Box) => SELF.value }") shouldBe
      Lambda(IndexedSeq("SELF" -> SBox), NoType, Select(Ident("SELF"), "value"))
    bind(env, "{ (SELF: Option[Int]) => SELF.isEmpty }") shouldBe
      Lambda(IndexedSeq("SELF" -> SOption(SInt)), NoType,
        LogicalNot(Select(Ident("SELF"), "isDefined").asBoolValue))
    bind(env, "{ { x } }") shouldBe IntConstant(10)
    bind(env, "{ (x: Int) => { { x } } }") shouldBe
      Lambda(IndexedSeq("x" -> SInt), NoType, IntIdent("x"))
    bind(env, "{ (x: Int) => min(x, 1) }") shouldBe
      Lambda(IndexedSeq("x" -> SInt), NoType, mkMin(IntIdent("x"), IntConstant(1)))
    bind(env, "{ (min: Int) => min + 1 }") shouldBe
      Lambda(IndexedSeq("min" -> SInt), NoType, plus(IntIdent("min"), 1))
    // Predefined binder call forms and nested lambda accumulation respect boundNames
    bind(env, "{ (min: Coll[Int]) => min(0, 1) }") shouldBe
      Lambda(IndexedSeq("min" -> SCollection(SInt)), NoType,
        Apply(Ident("min"), IndexedSeq(IntConstant(0), IntConstant(1))))
    bind(env, "{ (max: Long, v: Long) => max(max, v) }") shouldBe
      Lambda(IndexedSeq("max" -> SLong, "v" -> SLong), NoType,
        Apply(Ident("max"), IndexedSeq(Ident("max"), Ident("v"))))
    bind(env, "{ (Coll: Coll[Int]) => Coll(0) }") shouldBe
      Lambda(IndexedSeq("Coll" -> SCollection(SInt)), NoType,
        Apply(Ident("Coll"), IndexedSeq(IntConstant(0))))
    bind(env, "{ (Coll: Int) => Coll[Int](1) }") shouldBe
      Lambda(IndexedSeq("Coll" -> SInt), NoType,
        Apply(ApplyTypes(Ident("Coll"), Seq(SInt)), IndexedSeq(IntConstant(1))))
    val p2pkAddr = "tJPvNjccEZZF2Cwb6WNsRFmUa79Dy3npbmnfUKnBRREq2cuaULCo2R"
    bind(env, s"""{ (PK: Int) => PK("$p2pkAddr") }""") shouldBe
      Lambda(IndexedSeq("PK" -> SInt), NoType,
        Apply(Ident("PK"), IndexedSeq(StringConstant(p2pkAddr))))
    bind(env, "{ (serialize: Int) => serialize(1) }") shouldBe
      Lambda(IndexedSeq("serialize" -> SInt), NoType,
        Apply(Ident("serialize"), IndexedSeq(IntConstant(1))))
    bind(env, "{ (HEIGHT: Int) => { (z: Int) => HEIGHT + z } }") shouldBe
      Lambda(IndexedSeq("HEIGHT" -> SInt), NoType,
        Lambda(IndexedSeq("z" -> SInt), NoType, plus(Ident("HEIGHT"), Ident("z"))))
    // Chained SValue entries in ScriptEnv continue to bind recursively in outer lexical scope
    val aliasEnv = env ++ Map("aliasX" -> Ident("x", NoType))
    bind(aliasEnv, "aliasX + 1") shouldBe plus(IntConstant(10), 1)
    bind(aliasEnv, "{ (x: Int) => x + aliasX }") shouldBe
      Lambda(IndexedSeq("x" -> SInt), NoType, plus(IntIdent("x"), 10))
    // Function definition parameters also shadow ScriptEnv while preserving explicit return type
    bind(env, "{def f(x: Int): Int = x + y; f(1)}") shouldBe
      Block(
        Val("f", SInt, Lambda(IndexedSeq("x" -> SInt), SInt, plus(IntIdent("x"), 11))),
        Apply(Ident("f"), IndexedSeq(IntConstant(1))))
    // Non-liftable ScriptEnv entries (such as SType template parameters) stay as Ident for the typer
    bind(Map("bad" -> new Object), "bad") shouldBe Ident("bad", NoType)
    bind(Map("p" -> SInt), "p + 1") shouldBe plus(Ident("p"), 1)
    bind(Map("bad" -> new Object), "{ (bad: Int) => bad + 1 }") shouldBe
      Lambda(IndexedSeq("bad" -> SInt), NoType, plus(IntIdent("bad"), 1))
  }

  property("function definitions") {
    bind(env, "{val f = {(a: Int) => a - 1}; f}") shouldBe
      Block(Val("f", NoType, Lambda(IndexedSeq("a" -> SInt), NoType, mkMinus(IntIdent("a"), 1))), Ident("f"))
    // FunDef without return type — givenType stays NoType
    bind(env, "{def f(a: Int) = a - 1; f}") shouldBe
      Block(Val("f", NoType, Lambda(IndexedSeq("a" -> SInt), NoType, mkMinus(IntIdent("a"), 1))), Ident("f"))
    // FunDef with explicit return type — givenType = R preserved (not lifted to SFunc)
    bind(env, "{def f(a: Int): Int = a - 1; f}") shouldBe
      Block(Val("f", SInt, Lambda(IndexedSeq("a" -> SInt), SInt, mkMinus(IntIdent("a"), 1))), Ident("f"))
  }

  property("predefined primitives") {
    bind(env, "{ (box: Box) => box.value }") shouldBe Lambda(IndexedSeq("box" -> SBox), NoType, Select(Ident("box"), "value"))
    bind(env, "{ (box: Box) => box.propositionBytes }") shouldBe Lambda(IndexedSeq("box" -> SBox), NoType, Select(Ident("box"), SBoxMethods.PropositionBytes))
    bind(env, "{ (box: Box) => box.bytes }") shouldBe Lambda(IndexedSeq("box" -> SBox), NoType, Select(Ident("box"), "bytes"))
    bind(env, "{ (box: Box) => box.id }") shouldBe Lambda(IndexedSeq("box" -> SBox), NoType, Select(Ident("box"), "id"))
  }

  property("type parameters") {
    bind(env, "X[Int]") shouldBe ApplyTypes(Ident("X"), Seq(SInt))
    bind(env, "X[Int].isDefined") shouldBe Select(ApplyTypes(Ident("X"), Seq(SInt)), "isDefined")
    bind(env, "X[(Int, Boolean)]") shouldBe ApplyTypes(Ident("X"), Seq(STuple(SInt, SBoolean)))
    bind(env, "X[Int, Boolean]") shouldBe ApplyTypes(Ident("X"), Seq(SInt, SBoolean))
    bind(env, "SELF.R1[Int]") shouldBe ApplyTypes(Select(Self, "R1"), Seq(SInt))
    bind(env, "SELF.R1[Int].isEmpty") shouldBe LogicalNot(Select(ApplyTypes(Select(Self, "R1"), Seq(SInt)), "isDefined").asBoolValue)
    bind(env, "f[Int](10)") shouldBe Apply(ApplyTypes(Ident("f"), Seq(SInt)), IndexedSeq(IntConstant(10)))
    bind(env, "INPUTS.map[Int]") shouldBe ApplyTypes(Select(Inputs, "map"), Seq(SInt))
    bind(env, "INPUTS.map[Int](10)") shouldBe Apply(ApplyTypes(Select(Inputs, "map"), Seq(SInt)), IndexedSeq(IntConstant(10)))
    bind(env, "Coll[Int]()") shouldBe ConcreteCollection.fromSeq(Array[SValue]())(SInt)
  }

  property("val fails (already defined in env)") {
    val script= "{ val x = 10; x > 2 }"
    (the[BinderException] thrownBy bind(env, script)).source shouldBe
      Some(SourceContext(1, 7, script))
  }

  property("val fails (already defined in env) multiline") {
    val script= """{
                  |val x = 10
                  |x > 2
                  |
                  |}""".stripMargin
    val e = the[BinderException] thrownBy bind(env, script)
    e.source shouldBe Some(SourceContext(2, 5, "val x = 10"))
  }

  property("predefined `serialize` should be transformed to MethodCall") {
    runWithVersion(VersionContext.V6SoftForkVersion) {
      checkBound(env, "serialize(1)",
        MethodCall.typed[Value[SCollection[SByte.type]]](
          Global,
          SGlobalMethods.getMethodByName("serialize").withConcreteTypes(Map(STypeVar("T") -> SInt)),
          Array(IntConstant(1)),
          Map()
        ))
    }
  }
}
