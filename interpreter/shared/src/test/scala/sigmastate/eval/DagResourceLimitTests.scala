package sigmastate.eval

import org.scalatest.Assertion
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import sigma.ast.SType.tT
import sigma.ast._
import sigma.ast.syntax._
import sigma.data.{CSigmaDslBuilder, CSigmaProp, CollOverArray, DataValueComparer, PairOfCols, SigmaConstants}
import sigma.eval.EvalSettings
import sigma.serialization._
import sigma.{ByteType, Coll, ContractsTestkit, Evaluation, VersionContext}
import sigmastate.interpreter.CErgoTreeEvaluator.DefaultProfiler
import sigmastate.interpreter.{CErgoTreeEvaluator, CostAccumulator}

import scala.collection.mutable.ArrayBuffer
import scala.util.{Failure, Success, Try}

/** Regression coverage for GHSA-7h83-2m3v-2x32 using bounded operation counts rather
  * than wall-clock timing or payloads large enough to hang the test process.
  */
class DagResourceLimitTests extends AnyFunSuite with ContractsTestkit with Matchers {

  private val TestDepth = 12
  private val MaxTypeAccesses = 2 * SigmaConstants.MaxTypeSize.value
  private val MaxPairOperations = 4 * (1 << SigmaConstants.MaxPairDepth.value)

  private class AccessCounter {
    var count: Int = 0

    def reset(): Unit = count = 0
  }

  private class CountingIndexedSeq(
      underlying: IndexedSeq[SType],
      counter: AccessCounter) extends IndexedSeq[SType] {
    override def length: Int = underlying.length

    override def apply(index: Int): SType = {
      counter.count += 1
      underlying(index)
    }
  }

  private def countedTupleTypeDag(depth: Int, counter: AccessCounter): SType = {
    var result: SType = SInt
    (1 to depth).foreach { _ =>
      result = STuple(new CountingIndexedSeq(IndexedSeq(result, result), counter))
    }
    result
  }

  private def tupleTypeDag(depth: Int, leaf: SType = SUnit): SType = {
    var result: SType = leaf
    (1 to depth).foreach { _ =>
      result = STuple(result, result)
    }
    result
  }

  private def tupleValueDag(depth: Int, leaf: Any = ()): Any = {
    var result = leaf
    (1 to depth).foreach { _ =>
      result = (result, result)
    }
    result
  }

  private def newEvaluator(costLimit: Option[JitCost]): (CostAccumulator, CErgoTreeEvaluator) = {
    val settings = EvalSettings(
      isMeasureOperationTime = false,
      isMeasureScriptTime = false,
      costTracingEnabled = false)
    val accumulator = new CostAccumulator(initialCost = JitCost(0), costLimit = costLimit)
    val evaluator = new CErgoTreeEvaluator(
      context = null,
      constants = ErgoTree.EmptyConstants,
      coster = accumulator,
      DefaultProfiler,
      settings)
    (accumulator, evaluator)
  }

  private def inV6[A](body: => A): A =
    VersionContext.withVersions(VersionContext.V6SoftForkVersion, VersionContext.V6SoftForkVersion)(body)

  private def assertTypeLimitOr[A](outcome: Try[A])(assertion: A => Assertion): Assertion =
    outcome match {
      case Failure(_: DeserializeCallDepthExceeded) => succeed
      case Failure(error: SerializerException) => error.getMessage should include("expanded size")
      case Failure(other) => fail("unexpected type operation failure", other)
      case Success(value) => assertion(value)
    }

  private def assertPairLimitOr[A](outcome: Try[A])(assertion: A => Assertion): Assertion =
    outcome match {
      case Failure(error: IllegalArgumentException) =>
        error.getMessage should include("Pair collection depth")
        error.getMessage should include(SigmaConstants.MaxPairDepth.value.toString)
      case Failure(other) => fail("unexpected pair operation failure", other)
      case Success(value) => assertion(value)
    }

  test("STuple equality rejects over-limit types or stays within the expanded-size bound") {
    val leftCounter = new AccessCounter
    val rightCounter = new AccessCounter
    val outcome = Try {
      val left = countedTupleTypeDag(TestDepth, leftCounter)
      val right = countedTupleTypeDag(TestDepth, rightCounter)
      leftCounter.reset()
      rightCounter.reset()
      val equal = left == right
      (equal, leftCounter.count + rightCounter.count)
    }

    assertTypeLimitOr(outcome) { case (equal, accesses) =>
      equal shouldBe true
      withClue(s"tuple item accesses at depth $TestDepth: $accesses; ") {
        accesses should be <= MaxTypeAccesses
      }
    }
  }

  test("stypeToRType rejects over-limit types or stays within the expanded-size bound") {
    val counter = new AccessCounter
    val outcome = Try {
      val tpe = countedTupleTypeDag(TestDepth, counter)
      counter.reset()
      Evaluation.stypeToRType(tpe)
      counter.count
    }

    assertTypeLimitOr(outcome) { accesses =>
      withClue(s"tuple item accesses at depth $TestDepth: $accesses; ") {
        accesses should be <= MaxTypeAccesses
      }
    }
  }

  private def countedMapCollection(counter: AccessCounter): SValue = {
    val definitions = ArrayBuffer.empty[BlockItem]
    var nextId = 1
    var previousId = nextId
    var previousType: SType = SInt
    definitions += ValDef(previousId, IntConstant(0))
    nextId += 1

    (1 to TestDepth).foreach { _ =>
      val previous = ValUse(previousId, previousType)
      val tuple = Tuple(previous, previous)
      val tupleType = STuple(new CountingIndexedSeq(IndexedSeq(previousType, previousType), counter))
      definitions += ValDef(nextId, tuple)
      previousId = nextId
      previousType = tupleType
      nextId += 1
    }

    val mapperArgId = nextId + 1
    val mapper = FuncValue(
      IndexedSeq((mapperArgId, SInt)),
      ValUse(previousId, previousType))
    val input = ConcreteCollection(IndexedSeq(IntConstant(1)), SInt)
    val mapped = MapCollection[SInt.type, SType](input, mapper)
    BlockValue(definitions.toIndexedSeq, BoolToSigmaProp(EQ(SizeOf(mapped), IntConstant(1))))
  }

  test("MapCollection rejects over-limit result types or stays within the expanded-size bound") {
    val counter = new AccessCounter
    val outcome = Try {
      val expression = countedMapCollection(counter)
      val (_, evaluator) = newEvaluator(costLimit = None)
      counter.reset()
      val result = inV6(expression.evalTo[Any](Map.empty)(evaluator))
      (result, counter.count)
    }

    assertTypeLimitOr(outcome) { case (result, accesses) =>
      result shouldBe CSigmaProp(true)
      withClue(s"MapCollection tuple item accesses at depth $TestDepth: $accesses; ") {
        accesses should be <= MaxTypeAccesses
      }
    }
  }

  test("type limits accept size 128 and reject size 129") {
    val atLimit = STuple(IndexedSeq.fill(127)(SInt))
    atLimit.typeSize shouldBe SigmaConstants.MaxTypeSize.value

    val error = the[SerializerException] thrownBy STuple(IndexedSeq.fill(128)(SInt))
    error.getMessage should include("129")
  }

  test("constructed types accept depth 10 and reject depth 11 when size is small") {
    def nested(depth: Int): SType = {
      var result: SType = SInt
      (1 to depth).foreach { _ =>
        result = STuple(result, SInt)
      }
      result
    }

    val atLimit = nested(SigmaConstants.MaxConstructedTypeDepth.value)
    atLimit.typeDepth shouldBe SigmaConstants.MaxConstructedTypeDepth.value
    atLimit.typeSize shouldBe 21

    val error = the[SerializerException] thrownBy nested(SigmaConstants.MaxConstructedTypeDepth.value + 1)
    error.getMessage should include("depth 11")
  }

  test("deep type rejection reports expanded size") {
    val counter = new AccessCounter
    val error = the[SerializerException] thrownBy {
      countedTupleTypeDag(SigmaConstants.MaxConstructedTypeDepth.value + 1, counter)
    }

    error.getMessage should include("expanded size")
    withClue(s"tuple item accesses before depth rejection: ${counter.count}; ") {
      counter.count should be <= 4 * SigmaConstants.MaxConstructedTypeDepth.value + 2
    }
  }

  test("wide type size computation stops at the expanded-size limit") {
    val counter = new AccessCounter
    val itemCount = 10 * SigmaConstants.MaxTypeSize.value
    val items = new CountingIndexedSeq(IndexedSeq.fill(itemCount)(SInt), counter)
    val error = the[SerializerException] thrownBy STuple(items)

    error.getMessage should include("expanded size")
    counter.count shouldBe itemCount + SigmaConstants.MaxTypeSize.value
  }

  test("zip result types enforce the constructed-type depth boundary") {
    def nested(depth: Int): SType = {
      var result: SType = SInt
      (1 to depth).foreach(_ => result = STuple(result, SInt))
      result
    }

    val validInput = nested(8)
    val validResult = SCollection(STuple(validInput, SByte))
    validResult.typeDepth shouldBe SigmaConstants.MaxConstructedTypeDepth.value

    val invalidInput = nested(9)
    val error = the[SerializerException] thrownBy SCollection(STuple(invalidInput, SByte))
    error.getMessage should include("depth 11")
  }

  private def tupleEqualityBlock(depth: Int): SValue = {
    val definitions = ArrayBuffer.empty[BlockItem]
    var nextId = 1

    def addChain(): Int = {
      var previousId = nextId
      definitions += ValDef(previousId, IntConstant(0))
      nextId += 1
      (1 to depth).foreach { _ =>
        val previous = ValUse(previousId, SInt)
        definitions += ValDef(nextId, Tuple(previous, previous))
        previousId = nextId
        nextId += 1
      }
      previousId
    }

    val leftId = addChain()
    val rightId = addChain()
    BlockValue(
      definitions.toIndexedSeq,
      BoolToSigmaProp(EQ(ValUse(leftId, SInt), ValUse(rightId, SInt))))
  }

  private def deserializeTupleEqualityBlock(depth: Int): SValue = inV6 {
    ValueSerializer.deserialize(ValueSerializer.serialize(tupleEqualityBlock(depth)))
  }

  test("deserialization enforces depth for Tuple-synthesized types") {
    noException should be thrownBy deserializeTupleEqualityBlock(6)

    assertTypeLimitOr(Try(deserializeTupleEqualityBlock(SigmaConstants.MaxConstructedTypeDepth.value + 1))) { _ =>
      fail("a Tuple-synthesized type above the constructed-type depth limit was accepted")
    }
  }

  private class CountingCollOverArray extends CollOverArray[Byte](
    Array[Byte](1), CSigmaDslBuilder.Colls)(ByteType) {
    var operations: Int = 0

    override def length: Int = {
      operations += 1
      toArray.length
    }

    override def apply(index: Int): Byte = {
      operations += 1
      toArray(index)
    }

    override def isDefinedAt(index: Int): Boolean = {
      operations += 1
      index >= 0 && index < toArray.length
    }

    def reset(): Unit = operations = 0
  }

  private def pairDag(depth: Int, leaf: CountingCollOverArray): Coll[Any] = {
    var result = leaf.asInstanceOf[Coll[Any]]
    (1 to depth).foreach { _ =>
      result = new PairOfCols[Any, Any](result, result).asInstanceOf[Coll[Any]]
    }
    result
  }

  test("PairOfCols length rejects excessive depth or remains bounded and cached") {
    val leaf = new CountingCollOverArray
    val outcome = Try {
      val dag = pairDag(10, leaf)
      leaf.reset()
      val firstLength = dag.length
      val firstCallOperations = leaf.operations
      val secondLength = dag.length
      (firstLength, secondLength, firstCallOperations, leaf.operations)
    }

    assertPairLimitOr(outcome) { case (firstLength, secondLength, firstOperations, totalOperations) =>
      firstLength shouldBe 1
      secondLength shouldBe 1
      withClue(s"PairOfCols.length leaf operations: $firstOperations and $totalOperations; ") {
        firstOperations should be <= MaxPairOperations
        totalOperations should be <= MaxPairOperations
      }
    }
  }

  test("PairOfCols apply rejects excessive depth or stays within the expansion bound") {
    val leaf = new CountingCollOverArray
    val outcome = Try {
      val dag = pairDag(TestDepth, leaf)
      leaf.reset()
      dag(0)
      leaf.operations
    }

    assertPairLimitOr(outcome) { operations =>
      withClue(s"PairOfCols.apply leaf operations at depth $TestDepth: $operations; ") {
        operations should be <= MaxPairOperations
      }
    }
  }

  test("PairOfCols isDefinedAt rejects excessive depth or uses bounded index checks") {
    val leaf = new CountingCollOverArray
    val outcome = Try {
      val dag = pairDag(TestDepth, leaf)
      leaf.reset()
      val valid = dag.isDefinedAt(0)
      val validOperations = leaf.operations
      leaf.reset()
      val invalid = dag.isDefinedAt(-1)
      (valid, invalid, validOperations, leaf.operations)
    }

    assertPairLimitOr(outcome) { case (valid, invalid, validOperations, invalidOperations) =>
      valid shouldBe true
      invalid shouldBe false
      validOperations should be <= MaxPairOperations
      invalidOperations should be <= MaxPairOperations
    }
  }

  test("DataValueComparer rejects excessive pair depth or stays within the expansion bound") {
    val leftLeaf = new CountingCollOverArray
    val rightLeaf = new CountingCollOverArray
    val outcome = Try {
      val left = pairDag(10, leftLeaf)
      val right = pairDag(10, rightLeaf)
      val (_, evaluator) = newEvaluator(costLimit = None)
      leftLeaf.reset()
      rightLeaf.reset()
      val equal = DataValueComparer.equalDataValues(left, right)(evaluator)
      (equal, leftLeaf.operations + rightLeaf.operations)
    }

    assertPairLimitOr(outcome) { case (equal, operations) =>
      equal shouldBe true
      withClue(s"PairOfCols equality leaf operations at depth 10: $operations; ") {
        operations should be <= MaxPairOperations
      }
    }
  }

  test("PairOfCols builder enforces the same depth limit as direct construction") {
    val leaf = new CountingCollOverArray
    val outcome = Try {
      inV6 {
        var result = leaf.asInstanceOf[Coll[Any]]
        (1 to SigmaConstants.MaxPairDepth.value + 1).foreach { _ =>
          result = CSigmaDslBuilder.Colls.pairColl(result, result).asInstanceOf[Coll[Any]]
        }
        result
      }
    }

    assertPairLimitOr(outcome) { _ =>
      fail("the pair builder accepted a DAG above MaxPairDepth")
    }
  }

  test("a list with five nested pairs is accepted") {
    // a script in mainnet blocks 1940482 to 1944591 builds a list of
    // (Boolean, (Int, (Coll, (Coll, (BigInt, Long)))))
    val leaf = new CountingCollOverArray
    inV6 {
      val nested = (1 to 5).foldLeft(leaf.asInstanceOf[Coll[Any]]) { (acc, _) =>
        CSigmaDslBuilder.Colls.pairColl(leaf, acc).asInstanceOf[Coll[Any]]
      }
      nested.length shouldBe leaf.length
    }
  }

  test("PairOfCols accepts the depth limit and preserves collection results") {
    val leaf = new CountingCollOverArray
    val dag = pairDag(SigmaConstants.MaxPairDepth.value, leaf)

    def bounded[A](operation: => A): A = {
      leaf.reset()
      val result = operation
      leaf.operations should be <= MaxPairOperations
      result
    }

    bounded(dag.length) shouldBe 1
    bounded(dag.isDefinedAt(0)) shouldBe true
    bounded(dag.isDefinedAt(-1)) shouldBe false
    bounded(dag(0))
    bounded(dag.toArray).length shouldBe 1
    bounded(dag.slice(0, 1)).length shouldBe 1
    bounded(dag.reverse).length shouldBe 1
    bounded(dag.append(dag)).length shouldBe 2
    bounded(dag.patch(0, dag, 1)).length shouldBe 1
    bounded(dag.updated(0, dag(0))).length shouldBe 1
  }

  private class CountingCoreDataSerializer extends CoreDataSerializer {
    var calls: Int = 0

    override def serialize[T <: SType](v: T#WrappedType, tpe: T, w: CoreByteWriter): Unit = {
      calls += 1
      super.serialize(v, tpe, w)
    }
  }

  private class CostProbe {
    var chargedSteps: Int = 0

    val fixedCallback: SigmaByteWriter.FixedCostCallback = { _ =>
      chargedSteps += 1
    }

    val perItemCallback: SigmaByteWriter.PerItemCostCallback = { (_, nItems) =>
      chargedSteps += nItems
    }

    def writer: SigmaByteWriter = SigmaSerializer.startWriter(
      maxLength = 1024,
      addFixedCostCallback = Some(fixedCallback),
      addPerItemCostCallback = Some(perItemCallback))
  }

  test("zero-width tuple serialization rejects over-limit types or stays within the size bound") {
    val serializer = new CountingCoreDataSerializer
    val probe = new CostProbe
    val writer = probe.writer
    val outcome = Try {
      val depth = 10
      val tpe = tupleTypeDag(depth)
      val value = tupleValueDag(depth).asInstanceOf[SType#WrappedType]
      inV6(serializer.serialize[SType](value, tpe, writer))
      (writer.toBytes.length, serializer.calls)
    }

    assertTypeLimitOr(outcome) { case (outputLength, calls) =>
      outputLength shouldBe 0
      calls should be > 10
      withClue(s"zero-width serializer calls: $calls; ") {
        calls should be <= SigmaConstants.MaxTypeSize.value
      }
    }
  }

  test("Global.serialize rejects an over-limit zero-width tuple DAG") {
    val outcome = Try {
      val depth = 10
      val tpe = tupleTypeDag(depth)
      val value = tupleValueDag(depth).asInstanceOf[SType#WrappedType]
      val argument = Constant[SType](value, tpe)
      val call = MethodCall(
        Global,
        SGlobalMethods.serializeMethod.withConcreteTypes(Map(tT -> tpe)),
        IndexedSeq(argument),
        Map.empty)
      val (_, evaluator) = newEvaluator(costLimit = Some(SigmaByteWriter.StartWriterCost.costKind.cost))
      inV6(SGlobalMethods.serialize_eval(call, CSigmaDslBuilder, value)(evaluator))
    }

    assertTypeLimitOr(outcome) { bytes =>
      fail(s"over-limit zero-width serialization completed: $bytes")
    }
  }

  test("zero-width serialization at the expanded-size limit remains bounded") {
    val depth = 6
    val serializer = new CountingCoreDataSerializer
    val writer = SigmaSerializer.startWriter()
    val tpe = tupleTypeDag(depth)
    val value = tupleValueDag(depth).asInstanceOf[SType#WrappedType]

    inV6(serializer.serialize[SType](value, tpe, writer))

    writer.toBytes shouldBe empty
    serializer.calls shouldBe 127
    serializer.calls should be <= SigmaConstants.MaxTypeSize.value
  }

  test("ordinary non-zero-width tuple serialization remains successful and charged") {
    val serializer = new CountingCoreDataSerializer
    val probe = new CostProbe
    val writer = probe.writer
    val tpe = STuple(SLong, SLong)
    val value = (1L, 2L).asInstanceOf[SType#WrappedType]

    inV6(serializer.serialize[SType](value, tpe, writer))

    writer.toBytes should not be empty
    serializer.calls should be > 0
    probe.chargedSteps should be > 0
  }
}
