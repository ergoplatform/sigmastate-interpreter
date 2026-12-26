package sigmastate.eval

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import scorex.util.encode.Base16
import sigma.ast.syntax._
import sigma.ast.{BoolToSigmaProp, Constant, ConcreteCollection, ErgoTree, FuncValue, JitCost, MethodCall,
  SCollection, SCollectionHelpers, SCollectionMethods, SInt, SLong, STuple, SType, ValUse}
import sigma.data.RType._
import sigma.data.{CSigmaDslBuilder, CollOverArray, RType}
import sigma.eval.EvalSettings
import sigma.serialization.ErgoTreeSerializer
import sigma.{Coll, ContractsTestkit, Environment, SigmaException, VersionContext}
import sigmastate.interpreter.CErgoTreeEvaluator.DefaultProfiler
import sigmastate.interpreter.{CErgoTreeEvaluator, CostAccumulator}

class CollectionPrefixCostTests extends AnyFunSuite with ContractsTestkit with Matchers {

  private class NativeCallTrackingColl[A](values: Array[A], onStart: () => Unit, onEnd: () => Unit)
                                         (implicit tA: RType[A])
    extends CollOverArray[A](values, CSigmaDslBuilder.Colls) {
    override def startsWith(ys: Coll[A]): Boolean = {
      onStart()
      super.startsWith(ys)
    }

    override def endsWith(ys: Coll[A]): Boolean = {
      onEnd()
      super.endsWith(ys)
    }
  }

  private def newEvaluator(
      costLimitInBlock: Int = 1000000,
      height: Int = 0): (CostAccumulator, CErgoTreeEvaluator) = {
    val evalSettings = EvalSettings(
      isMeasureOperationTime = false,
      isMeasureScriptTime = false,
      costTracingEnabled = true)
    val accumulator = new CostAccumulator(
      initialCost = JitCost(0),
      costLimit = Some(JitCost.fromBlockCost(costLimitInBlock)))
    val context = newContext(
      height,
      newAliceBox(1000000L),
      VersionContext.V6SoftForkVersion,
      VersionContext.V6SoftForkVersion)
    val evaluator = new CErgoTreeEvaluator(
      context,
      ErgoTree.EmptyConstants,
      accumulator,
      DefaultProfiler,
      evalSettings)
    (accumulator, evaluator)
  }

  private def eval(
      exp: SValue,
      costLimitInBlock: Int = 1000000,
      height: Int = 0): (Any, Int) = {
    val (accumulator, evaluator) = newEvaluator(costLimitInBlock, height)
    VersionContext.withVersions(VersionContext.V6SoftForkVersion, VersionContext.V6SoftForkVersion) {
      val res = exp.evalTo[Any](Map.empty)(evaluator)
      (res, accumulator.totalCost.value)
    }
  }

  private def evalException(
      exp: SValue,
      costLimitInBlock: Int = 1000000,
      height: Int = 0): Throwable = {
    val (_, evaluator) = newEvaluator(costLimitInBlock, height)
    the[Throwable] thrownBy {
      VersionContext.withVersions(VersionContext.V6SoftForkVersion, VersionContext.V6SoftForkVersion) {
        exp.evalTo[Any](Map.empty)(evaluator)
      }
    }
  }

  private def startsWithSpec(tpe: SType) = VersionContext.withVersions(3, 3) {
    SCollectionMethods.StartsWithMethod.withConcreteTypes(Map(SCollection.tIV -> tpe))
  }

  private def endsWithSpec(tpe: SType) = VersionContext.withVersions(3, 3) {
    SCollectionMethods.EndsWithMethod.withConcreteTypes(Map(SCollection.tIV -> tpe))
  }

  private def startsWith(xs: SValue, ys: SValue, tpe: SType) =
    MethodCall(xs, startsWithSpec(tpe), IndexedSeq(ys), Map.empty)

  private def endsWith(xs: SValue, ys: SValue, tpe: SType) =
    MethodCall(xs, endsWithSpec(tpe), IndexedSeq(ys), Map.empty)

  private def intColl(values: Int*): Constant[SCollection[SInt.type]] =
    Constant[SCollection[SInt.type]](
      CSigmaDslBuilder.Colls.fromArray(values.toArray), SCollection(SInt))

  private def nestedIntColl(width: Int, start: Int = 0): Constant[SCollection[SCollection[SInt.type]]] = {
    val row = CSigmaDslBuilder.Colls.fromArray(Array.tabulate(width)(_ + start))
    val nested = CSigmaDslBuilder.Colls.fromArray(Array.fill(width)(row))
    Constant[SCollection[SCollection[SInt.type]]](nested, SCollection(SCollection(SInt)))
  }

  private val startCall = startsWith(intColl(1), intColl(1), SInt)
  private val endCall = endsWith(intColl(1), intColl(1), SInt)

  test("primitive collections preserve prefix and suffix semantics during migration") {
    eval(startsWith(intColl(1, 2, 3), intColl(1, 2), SInt))._1 shouldBe true
    eval(startsWith(intColl(1, 2, 3), intColl(1, 2, 4), SInt))._1 shouldBe false
    eval(startsWith(intColl(1, 2), intColl(1, 2, 3), SInt))._1 shouldBe false
    eval(startsWith(intColl(1, 2), intColl(), SInt))._1 shouldBe true

    eval(endsWith(intColl(1, 2, 3), intColl(2, 3), SInt))._1 shouldBe true
    eval(endsWith(intColl(1, 2, 3), intColl(1, 2), SInt))._1 shouldBe false
    eval(endsWith(intColl(1, 2), intColl(1, 2, 3), SInt))._1 shouldBe false
    eval(endsWith(intColl(1, 2), intColl(), SInt))._1 shouldBe true
  }

  test("all primitive element types remain available during migration") {
    def check[A](values: Array[A])(implicit tA: RType[A]): Unit = {
      val xs = new NativeCallTrackingColl[A](values, () => (), () => ())
      val (_, startEvaluator) = newEvaluator()
      val (_, endEvaluator) = newEvaluator()
      VersionContext.withVersions(3, 3) {
        SCollectionMethods.startsWith_eval(startCall, xs, xs)(startEvaluator) shouldBe true
        SCollectionMethods.endsWith_eval(endCall, xs, xs)(endEvaluator) shouldBe true
      }
    }

    check(Array(true, false))
    check(Array(1.toByte, 2.toByte))
    check(Array(1.toShort, 2.toShort))
    check(Array(1, 2))
    check(Array(1L, 2L))
  }

  test("complex collections preserve 6.0.7 native behavior during migration") {
    val nested = nestedIntColl(2)
    val nestedMismatch = nestedIntColl(2, 1)
    val wrapA = ConcreteCollection(Array(nested), nested.tpe)
    val wrapB = ConcreteCollection(Array(nested), nested.tpe)
    val wrapMismatch = ConcreteCollection(Array(nestedMismatch), nestedMismatch.tpe)

    eval(startsWith(wrapA, wrapB, nested.tpe))._1 shouldBe true
    eval(startsWith(wrapA, wrapMismatch, nested.tpe))._1 shouldBe false
    eval(endsWith(wrapA, wrapB, nested.tpe))._1 shouldBe true
    eval(endsWith(wrapA, wrapMismatch, nested.tpe))._1 shouldBe false

    val pairList = Colls.fromArray(Array((1, 2)))
    var startCalls = 0
    var endCalls = 0
    val tupleOfThree = new NativeCallTrackingColl[Any](
      Array[Any](pairList, 1, true),
      () => startCalls += 1,
      () => endCalls += 1)(sigma.AnyType)
    val (_, startEvaluator) = newEvaluator()
    val (_, endEvaluator) = newEvaluator()
    VersionContext.withVersions(3, 3) {
      SCollectionMethods.startsWith_eval(startCall, tupleOfThree, tupleOfThree)(startEvaluator) shouldBe true
      SCollectionMethods.endsWith_eval(endCall, tupleOfThree, tupleOfThree)(endEvaluator) shouldBe true
    }
    startCalls shouldBe 1
    endCalls shouldBe 1
  }

  test("function collections preserve 6.0.7 native behavior during migration") {
    val fnNode = FuncValue(Vector((1, SInt)), ValUse(1, SInt))
    val fnColl = ConcreteCollection(Array(fnNode), fnNode.tpe)

    eval(startsWith(fnColl, fnColl, fnNode.tpe))._1 shouldBe false
    eval(endsWith(fnColl, fnColl, fnNode.tpe))._1 shouldBe false
  }

  test("prefix comparisons preserve PairOfCols runtime behavior") {
    val intPairType = STuple(SInt, SInt)
    val longPairType = STuple(SLong, SLong)

    def intPairs(values: Coll[(Int, Int)]) =
      Constant[SCollection[STuple]](values.asInstanceOf[Coll[Coll[Any]]], SCollection(intPairType))

    def longPairs(values: Coll[(Long, Long)]) =
      Constant[SCollection[STuple]](values.asInstanceOf[Coll[Coll[Any]]], SCollection(longPairType))

    val emptyIntArrays = Colls.fromArray(Array.empty[(Int, Int)])
    val emptyLongArrays = Colls.fromArray(Array.empty[(Long, Long)])
    eval(startsWith(intPairs(emptyIntArrays), longPairs(emptyLongArrays), intPairType))._1 shouldBe true
    eval(endsWith(intPairs(emptyIntArrays), longPairs(emptyLongArrays), intPairType))._1 shouldBe true

    val intArrays = Colls.fromArray(Array((1, 1)))
    val longArrays = Colls.fromArray(Array((1L, 1L)))
    val expectedStart = intArrays.asInstanceOf[Coll[Any]].startsWith(longArrays.asInstanceOf[Coll[Any]])
    val expectedEnd = intArrays.asInstanceOf[Coll[Any]].endsWith(longArrays.asInstanceOf[Coll[Any]])
    eval(startsWith(intPairs(intArrays), longPairs(longArrays), intPairType))._1 shouldBe expectedStart
    eval(endsWith(intPairs(intArrays), longPairs(longArrays), intPairType))._1 shouldBe expectedEnd

    val emptyZippedInts = Colls.fromArray(Array.empty[Int]).zip(Colls.fromArray(Array.empty[Int]))
    val emptyZippedLongs = Colls.fromArray(Array.empty[Long]).zip(Colls.fromArray(Array.empty[Long]))
    evalException(startsWith(
      intPairs(emptyZippedInts), longPairs(emptyZippedLongs), intPairType)).getCause shouldBe a[ClassCastException]
    evalException(endsWith(
      intPairs(emptyZippedInts), longPairs(emptyZippedLongs), intPairType)).getCause shouldBe a[ClassCastException]

    val zippedInts = Colls.fromArray(Array(1)).zip(Colls.fromArray(Array(1)))
    val zippedLongs = Colls.fromArray(Array(1L)).zip(Colls.fromArray(Array(1L)))
    evalException(startsWith(
      intPairs(zippedInts), longPairs(zippedLongs), intPairType)).getCause shouldBe a[ClassCastException]
    evalException(endsWith(
      intPairs(zippedInts), longPairs(zippedLongs), intPairType)).getCause shouldBe a[ClassCastException]
  }

  test("D1 triple collections with different component types do not match") {
    val tree = VersionContext.withVersions(3, 3) {
      ErgoTreeSerializer.DefaultSerializer.deserializeErgoTree(Base16.decode(
        "0b19d1dc0c1f0c600304040401020202010c600305050501020202").get)
    }
    val expression = tree.root.toOption.get.asInstanceOf[BoolToSigmaProp].value

    eval(expression)._1 shouldBe false
  }

  test("D2-D8 collection element type mismatches preserve class cast failures") {
    if (Environment.current.isJVM) {
      val trees = Seq(
        "0b0bd1dc0c1f0e010101100102",
        "0b0ad1dc0c1f0e0101011000",
        "0b13d1efdc0c1f0e0101010c600302020201010101",
        "0b0ed1efdc0c1f0c5601010101100102",
        "0b0ad1dc0c200e0101011100",
        "0b0ed1efdc0c1f0e0101010c28010102")

      trees.foreach { hex =>
        val tree = VersionContext.withVersions(3, 3) {
          ErgoTreeSerializer.DefaultSerializer.deserializeErgoTree(Base16.decode(hex).get)
        }
        val expression = tree.root.toOption.get.asInstanceOf[BoolToSigmaProp].value
        val error = evalException(expression)

        withClue(s"$hex, cause ${error.getCause}: ") {
          error.getCause shouldBe a[ClassCastException]
        }
      }
    }
  }

  test("both methods are disabled at the shared cutoff before native traversal") {
    val cutoff = SCollectionHelpers.StartsWithEndsWithDisableHeight
    var startCalls = 0
    var endCalls = 0
    def tracked = new NativeCallTrackingColl[Int](
      Array(1), () => startCalls += 1, () => endCalls += 1)

    val (_, beforeStartEvaluator) = newEvaluator(height = cutoff - 1)
    val (_, beforeEndEvaluator) = newEvaluator(height = cutoff - 1)
    VersionContext.withVersions(3, 3) {
      SCollectionMethods.startsWith_eval(startCall, tracked, tracked)(beforeStartEvaluator) shouldBe true
      SCollectionMethods.endsWith_eval(endCall, tracked, tracked)(beforeEndEvaluator) shouldBe true
    }
    startCalls shouldBe 1
    endCalls shouldBe 1

    Seq(cutoff, cutoff + 1).foreach { height =>
      val (_, startEvaluator) = newEvaluator(height = height)
      val (_, endEvaluator) = newEvaluator(height = height)
      VersionContext.withVersions(3, 3) {
        val startError = the[SigmaException] thrownBy {
          SCollectionMethods.startsWith_eval(startCall, tracked, tracked)(startEvaluator)
        }
        val endError = the[SigmaException] thrownBy {
          SCollectionMethods.endsWith_eval(endCall, tracked, tracked)(endEvaluator)
        }
        startError.getMessage should include(cutoff.toString)
        endError.getMessage should include(cutoff.toString)
      }
    }
    val pairs = Colls.fromArray(Array((1, 2)))
    val (_, pairEvaluator) = newEvaluator(height = cutoff)
    VersionContext.withVersions(3, 3) {
      the[SigmaException] thrownBy {
        SCollectionMethods.startsWith_eval(startCall, pairs, pairs)(pairEvaluator)
      }
    }
    startCalls shouldBe 1
    endCalls shouldBe 1
  }
}
