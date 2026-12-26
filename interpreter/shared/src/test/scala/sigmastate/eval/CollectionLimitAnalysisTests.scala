package sigmastate.eval

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import sigma.ast.SCollection.SByteArray
import sigma.ast.{Append, BlockValue, BoolToSigmaProp, ByteArrayConstant, ByIndex,
  ConcreteCollection, EQ, ErgoTree, FuncValue, If, IntConstant, JitCost, MethodCall,
  SByte, SCollection, SCollectionMethods, SInt, SPair, SSigmaProp, STuple, SType,
  SelectField, SizeOf, Slice, ValDef, ValUse, Value}
import sigma.data.CSigmaProp
import sigma.eval.EvalSettings
import sigma.util.MaxArrayLength
import sigma.{ContractsTestkit, VersionContext}
import sigmastate.interpreter.{CErgoTreeEvaluator, CostAccumulator}

class CollectionLimitAnalysisTests extends AnyFunSuite with ContractsTestkit with Matchers {
  private val settings = EvalSettings(
    isMeasureOperationTime = false,
    isMeasureScriptTime = false,
    costTracingEnabled = true)

  private def appendDefs = (1 to 16).map { id =>
    val previous: Value[SByteArray] =
      if (id == 1) ByteArrayConstant(Array(1.toByte))
      else ValUse(id - 1, SByteArray)
    ValDef(id, Append(previous, previous))
  }

  private def flatMapMethod(inputType: SType) =
    SCollectionMethods.FlatMapMethod.withConcreteTypes(
      Map(SCollection.tIV -> inputType, SCollection.tOV -> SByte))

  private def makeErgoTree(proposition: Value[SSigmaProp.type]) = {
    val ergoTree = new ErgoTree(
      ErgoTree.DefaultHeader, ErgoTree.EmptyConstants,
      Right(BlockValue(appendDefs, proposition).asInstanceOf[Value[SSigmaProp.type]]))
    ergoTree.bytes.length should be < org.ergoplatform.ErgoBox.MaxBoxSize
    ergoTree
  }

  private def evaluate(ergoTree: ErgoTree) = {
    val context = newContext(
      height = 0,
      self = newAliceBox(1L),
      activatedScriptVersion = VersionContext.V6SoftForkVersion,
      currErgoTreeVersion = ergoTree.version)
    val accumulator = new CostAccumulator(initialCost = JitCost(0), costLimit = None)
    val (result, _) = VersionContext.withVersions(
      VersionContext.V6SoftForkVersion, ergoTree.version) {
      CErgoTreeEvaluator.eval(
        context, accumulator, ergoTree.constants,
        ergoTree.toProposition(replaceConstants = false), settings)
    }
    (result, accumulator)
  }

  private def rootCause(error: Throwable) =
    Iterator.iterate[Throwable](error)(_.getCause).takeWhile(_ != null).toSeq.last

  private def evaluationError(ergoTree: ErgoTree) =
    rootCause(the[Exception] thrownBy evaluate(ergoTree))

  test("ErgoTree flatMap rejects oversized output before evaluating the next mapper call") {
    val inner = ValUse(16, SByteArray)
    val invalidResult = ByIndex(
      ConcreteCollection(Array(ByteArrayConstant(Array(1.toByte))), SByteArray),
      IntConstant(1))
    val mapper = FuncValue(Vector((17, SInt)),
      If(EQ(ValUse(17, SInt), IntConstant(0)), invalidResult, inner))
    val input = ConcreteCollection(
      Array(IntConstant(1), IntConstant(1), IntConstant(0)), SInt)
    val flatMap = MethodCall.typed[Value[SCollection[SByte.type]]](
      input, flatMapMethod(SInt), IndexedSeq(mapper), Map.empty)
    val ergoTree = makeErgoTree(
      BoolToSigmaProp(EQ(SizeOf(flatMap), IntConstant(131072))))

    evaluationError(ergoTree).getMessage should include(MaxArrayLength.toString)
  }

  test("ErgoTree flatMap rejects before materializing a 64 MiB result") {
    val inner = ValUse(16, SByteArray)
    val indicesMethod = SCollectionMethods.IndicesMethod.withConcreteTypes(
      Map(SCollection.tIV -> SByte))
    val input = MethodCall.typed[Value[SCollection[SInt.type]]](
      Slice(inner, IntConstant(0), IntConstant(1024)),
      indicesMethod, Vector.empty, Map.empty)
    val mapper = FuncValue(Vector((17, SInt)), inner)
    val flatMap = MethodCall.typed[Value[SCollection[SByte.type]]](
      input, flatMapMethod(SInt), IndexedSeq(mapper), Map.empty)
    val ergoTree = makeErgoTree(BoolToSigmaProp(EQ(SizeOf(flatMap), IntConstant(0))))

    val start = System.nanoTime()
    val error = rootCause(the[Exception] thrownBy evaluate(ergoTree))
    val elapsedMillis = (System.nanoTime() - start) / 1000000

    val fullResultSize = 1024 * 65536
    println(s"flatMap 64 MiB reproduction: $elapsedMillis ms, error: ${error.getMessage}")
    error.getMessage should include(MaxArrayLength.toString)
    withClue(s"flatMap materialized the complete result: ${error.getMessage}") {
      error.getMessage.contains(fullResultSize.toString) shouldBe false
    }
  }

  test("ErgoTree flatMap accepts output exactly at MaxArrayLength") {
    val inner = Slice(ValUse(16, SByteArray), IntConstant(0), IntConstant(MaxArrayLength / 2))
    val input = ConcreteCollection(Array(IntConstant(1), IntConstant(1)), SInt)
    val mapper = FuncValue(Vector((17, SInt)), inner)
    val flatMap = MethodCall.typed[Value[SCollection[SByte.type]]](
      input, flatMapMethod(SInt), IndexedSeq(mapper), Map.empty)
    val ergoTree = makeErgoTree(
      BoolToSigmaProp(EQ(SizeOf(flatMap), IntConstant(MaxArrayLength))))

    val (result, _) = evaluate(ergoTree)
    result shouldBe CSigmaProp(true)
  }

  test("ErgoTree pair flatMap rejects oversized output before evaluating the next mapper call") {
    val inner = ValUse(16, SByteArray)
    val invalidResult = ByIndex(
      ConcreteCollection(Array(ByteArrayConstant(Array(1.toByte))), SByteArray),
      IntConstant(1))
    val pairType = SPair(SInt, SInt)
    val pairElement = SelectField.typed[Value[SInt.type]](ValUse(17, pairType), 1.toByte)
    val mapper = FuncValue(Vector((17, pairType)),
      If(EQ(pairElement, IntConstant(0)), invalidResult, inner))
    val input = ConcreteCollection(
      Array(IntConstant(1), IntConstant(1), IntConstant(0)), SInt)
    val zipMethod = SCollectionMethods.ZipMethod.withConcreteTypes(
      Map(SCollection.tIV -> SInt, SCollection.tOV -> SInt))
    val zipped = MethodCall.typed[Value[SCollection[STuple]]](
      input, zipMethod, Vector(input), Map.empty)
    val flatMap = MethodCall.typed[Value[SCollection[SByte.type]]](
      zipped, flatMapMethod(pairType), IndexedSeq(mapper), Map.empty)
    val ergoTree = makeErgoTree(
      BoolToSigmaProp(EQ(SizeOf(flatMap), IntConstant(131072))))

    evaluationError(ergoTree).getMessage should include(MaxArrayLength.toString)
  }

  test("slice rejects a range whose length does not fit into Int") {
    val endpoints = Seq(
      -1 -> Int.MaxValue,
      1 -> Int.MinValue,
      Int.MinValue -> 0,
      Int.MinValue -> Int.MaxValue)

    endpoints.foreach { case (from, until) =>
      val expression = Slice(
        ByteArrayConstant(Array[Byte](1, 2, 3)), IntConstant(from), IntConstant(until))
      val ergoTree = makeErgoTree(BoolToSigmaProp(EQ(SizeOf(expression), IntConstant(0))))
      val error = evaluationError(ergoTree)
      error shouldBe a[IllegalArgumentException]
      error.getMessage should include("does not fit into Int")
    }
  }

  test("slice accepts negative endpoints, as in v6.0.7") {
    // 0 -> -5, -7 and -18 are the ranges in mainnet blocks 1520814, 1598897 and 1689393.
    // Int.MinValue -> -1 has Int.MaxValue length: the unlimited test harness accepts it,
    // while normal block validation rejects its cost.
    val cases = Seq(
      (0, -5, 0), (0, -7, 0), (0, -18, 0),
      (-1, 0, 0), (-1, 2, 2), (Int.MinValue, -1, 0))

    cases.foreach { case (from, until, size) =>
      val expression = Slice(
        ByteArrayConstant(Array[Byte](1, 2, 3)), IntConstant(from), IntConstant(until))
      val ergoTree = makeErgoTree(BoolToSigmaProp(EQ(SizeOf(expression), IntConstant(size))))
      val (result, _) = evaluate(ergoTree)
      result shouldBe CSigmaProp(true)
    }
  }

  test("slice accepts an empty range with non-negative endpoints") {
    val expression = Slice(
      ByteArrayConstant(Array[Byte](1, 2, 3)), IntConstant(1), IntConstant(0))
    val ergoTree = makeErgoTree(BoolToSigmaProp(EQ(SizeOf(expression), IntConstant(0))))
    val (result, _) = evaluate(ergoTree)
    result shouldBe CSigmaProp(true)
  }
}
