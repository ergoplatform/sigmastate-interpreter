package sigma.eval

import org.ergoplatform.{ErgoBox, ErgoBoxCandidate, UnsignedErgoLikeTransaction}
import org.ergoplatform.sdk.{
  AppkitProvingInterpreter,
  CBlockchainParameters,
  ExtendedInputBox,
  ProverBuilder,
  ReducingInterpreter,
  UnreducedTransaction
}
import org.ergoplatform.sdk.wallet.protocol.context.CBlockchainStateContext
import org.ergoplatform.validation.ValidationRules
import org.ergoplatform.validation.ValidationRules.CheckDeserializedScriptType
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import scorex.crypto.hash.Blake2b256
import sigma.{Colls, SigmaTreeDepthExceeded, VersionContext}
import sigma.ast.SCollection.SByteArray
import sigma.ast._
import sigma.ast.syntax.{BoolValue, SigmaPropValue, TrueSigmaProp}
import sigma.crypto.CryptoConstants
import sigma.data.{AvlTreeData, CAND, CollOverArray, ProveDlog, SigmaBoolean, TrivialProp}
import sigma.exceptions.{
  CostLimitException,
  OpcodeUnavailableException,
  StarkProfileQuarantinedException,
  StarkProfileRuntimeException,
  StarkUnsupportedFutureGenerationException
}
import sigma.interpreter.ContextExtension
import sigma.serialization.{ErgoTreeSerializer, ValueSerializer}
import sigma.stark.ErgoStarkStatement
import sigma.validation.{ChangedRule, ValidationException}
import sigmastate.crypto.DLogProtocol.DLogProverInput
import sigmastate.helpers.TestingHelpers.createBox
import sigmastate.helpers.{ErgoLikeContextTesting, ErgoLikeTestInterpreter, ErgoLikeTestProvingInterpreter}
import sigmastate.interpreter.Interpreter._
import sigmastate.interpreter.{CErgoTreeEvaluator, CostAccumulator}

import scala.util.Failure

class VerifyStarkCapabilitySpec extends AnyFunSuite with Matchers {
  import StarkVerificationCapability._

  private val ChainDomainId = Array.tabulate[Byte](DigestBytes)(_.toByte)
  private val TransitionId = Array.tabulate[Byte](DigestBytes)(i => (0xa0 + i).toByte)
  private val interpreter = new ErgoLikeTestInterpreter

  private final class RecordingRuntime(
      sourceProfileId: Array[Byte],
      minBytes: Int = 3,
      maxBytes: Int = 3,
      maxPayload: Int = 3,
      var result: Boolean = true,
      var thrown: Throwable = null) extends StarkProfileRuntime {
    var calls: Int = 0
    var observedStatement: Array[Byte] = null
    var observedProgram: Array[Byte] = null
    var observedChunks: Array[Array[Byte]] = null

    override private[sigma] def profileId: Array[Byte] = sourceProfileId
    override private[sigma] def minProofBytes: Int = minBytes
    override private[sigma] def maxProofBytes: Int = maxBytes
    override private[sigma] def maxApplicationPayloadBytes: Int = maxPayload
    override private[sigma] def verify(
        statement: Array[Byte],
        programId: Array[Byte],
        proofChunks: Array[Array[Byte]]): Boolean = {
      calls += 1
      observedStatement = statement.clone()
      observedProgram = programId.clone()
      observedChunks = proofChunks.map(_.clone())
      if (thrown != null) throw thrown
      result
    }
  }

  private def digest(first: Int): Array[Byte] = {
    val out = new Array[Byte](DigestBytes)
    out(0) = first.toByte
    out
  }

  private def right[A](value: Either[ConstructionFailure, A]): A = value match {
    case Right(v) => v
    case Left(f)  => fail("unexpected capability failure: " + f)
  }

  private def activeSnapshot(
      runtime: RecordingRuntime,
      dispatchJit: Int = 100,
      fixedJit: Int = 200,
      purpose: ValidationPurpose = HistoricalBlockValidation,
      starkGen: Int = 1,
      maxSupportedGen: Int = 1): Snapshot = {
    val entry = right(active(runtime, fixedJit))
    right(snapshot(
      ChainDomainId,
      starkGeneration = starkGen,
      maxSupportedStarkGeneration = maxSupportedGen,
      transitionId = TransitionId,
      purpose,
      dispatchJit,
      Vector(entry)))
  }

  private val inaccessibleChunks =
    OptionGet(GetVar(99.toByte, SCollection(SByteArray)))
  private val inaccessibleBytes =
    OptionGet(GetVar(98.toByte, SByteArray))

  private def chunks(values: Array[Byte]*): Value[SCollection[SCollection[SByte.type]]] =
    ConcreteCollection[SByteArray](
      values.map(ByteArrayConstant(_)).toIndexedSeq,
      SByteArray).asInstanceOf[Value[SCollection[SCollection[SByte.type]]]]

  private def callNode(
      profile: Value[SByteArray],
      program: Value[SByteArray] = inaccessibleBytes,
      payload: Value[SByteArray] = inaccessibleBytes,
      proof: Value[SCollection[SCollection[SByte.type]]] = inaccessibleChunks): VerifyStark =
    VerifyStark(proof, payload, program, profile)

  private def executableNode(id: Array[Byte]): VerifyStark =
    callNode(
      ByteArrayConstant(id),
      ByteArrayConstant(digest(9)),
      ByteArrayConstant(Array[Byte](7, 8)),
      chunks(Array[Byte](4, 5, 6)))

  private def v4Tree(proposition: SigmaPropValue): ErgoTree =
    ErgoTree.fromProposition(
      ErgoTree.defaultHeaderWithVersion(VersionContext.StarkVerificationVersion),
      proposition)

  private def runV4(
      proposition: SigmaPropValue,
      capability: StarkVerificationCapability,
      extension: ContextExtension = ContextExtension.empty,
      registers: Map[ErgoBox.NonMandatoryRegisterId, EvaluatedValue[_ <: SType]] = Map.empty,
      costLimit: Long = 1000000L): ReductionResult = {
    val tree = v4Tree(proposition)
    val box = createBox(1000000L, tree, additionalRegisters = registers)
    val ctx = ErgoLikeContextTesting.dummy(
      box,
      activatedVersion = VersionContext.StarkVerificationVersion)
      .withExtension(extension)
      .withCostLimit(costLimit)
      .withStarkVerificationCapability(capability)
    interpreter.fullReduction(tree, ctx)
  }

  private val purposes = Seq(HistoricalBlockValidation, AdmissionValidation, CandidateConstruction, ProverReduction)

  private def fragment(value: Value[SType]) =
    ByteArrayConstant(VersionContext.withVersions(4, 4) { ValueSerializer.serialize(value) })

  private def prepare(
      tree: ErgoTree,
      capability: StarkVerificationCapability = Unavailable,
      extension: ContextExtension = ContextExtension.empty,
      registers: ErgoBox.AdditionalRegisters = Map.empty) = {
    val box = createBox(1000000L, tree, additionalRegisters = registers)
    val ctx = ErgoLikeContextTesting.dummy(box, 4)
      .withExtension(extension)
      .withStarkVerificationCapability(capability)
    val Right(preflight) = interpreter.testPreflightFullReduction(tree, ctx)
    preflight
  }

  private def staticId(id: StarkProfileIdClassification): Vector[Byte] = id match {
    case s: StaticStarkProfileId => s.bytes.toVector
    case other                   => fail(s"expected a static profile ID, got $other")
  }

  test("1.3, 3.1: visit original nested defaults bottom-up, then scan root and shadows once") {
    val inner = DeserializeRegister(ErgoBox.R5, SBoolean, Some(DeserializeContext(7, SBoolean)))
    val tree = v4Tree(DeserializeRegister(ErgoBox.R4, SBoolean, Some(inner)).toSigmaProp)
    val ext = ContextExtension(Map(7.toByte -> fragment(executableNode(digest(3)))))
    val r4 = fragment(executableNode(digest(1)))
    val r5 = fragment(executableNode(digest(2)))
    val registers: ErgoBox.AdditionalRegisters = Map(ErgoBox.R4 -> r4, ErgoBox.R5 -> r5)
    val p = prepare(tree, Unavailable, ext, registers)
    val ids = p.plan.occurrences.map(o => staticId(o.profileId))
    ids shouldBe Vector(1, 3, 2).map(i => digest(i).toVector)
    an[OpcodeUnavailableException] should be thrownBy interpreter.testContinueFullReduction(p)

    val runtime = new RecordingRuntime(digest(3))
    val absent = prepare(tree, activeSnapshot(runtime), ext)
    absent.plan.occurrences.size shouldBe 1
    interpreter.testContinueFullReduction(absent).value shouldBe TrivialProp.TrueProp
    runtime.calls shouldBe 1

    val badInner: ErgoBox.AdditionalRegisters = Map(ErgoBox.R4 -> r4, ErgoBox.R5 -> fragment(IntConstant(42)))
    val ex = the[RuntimeException] thrownBy prepare(tree, Unavailable, ext, badInner)
    ex.getMessage should include("expected deserialized value to have type SBoolean")
  }

  test("1.3: an inserted register stays unresolved and missing sites fail only when evaluated") {
    val site = DeserializeContext(7, SBoolean)
    val reg = DeserializeRegister(ErgoBox.R4, SBoolean)
    val ext = ContextExtension(Map(7.toByte -> fragment(reg)))
    val registers: ErgoBox.AdditionalRegisters = Map(ErgoBox.R4 -> fragment(executableNode(digest(1))))
    val inserted = prepare(v4Tree(site.toSigmaProp), Unavailable, ext, registers)
    inserted.plan.occurrences shouldBe empty
    val error = the[RuntimeException] thrownBy interpreter.testContinueFullReduction(inserted)
    error.getMessage should include("DeserializeRegister")

    for (node <- Seq(site, reg)) {
      val dead = If(TrueLeaf, TrueLeaf, node).toSigmaProp
      runV4(dead, Unavailable).value shouldBe TrivialProp.TrueProp
      an[RuntimeException] should be thrownBy runV4(node.toSigmaProp, Unavailable)
    }
    val shadow = DeserializeRegister(ErgoBox.R4, SBoolean, Some(site))
    runV4(shadow.toSigmaProp, Unavailable, registers = Map(ErgoBox.R4 -> fragment(TrueLeaf)))
      .value shouldBe TrivialProp.TrueProp
  }

  test("1.3: wrong fragment results fail during substitution even in dead or shadowed defaults") {
    val site = DeserializeContext(7, SBoolean)
    val reg = DeserializeRegister(ErgoBox.R4, SBoolean, Some(site))
    val dead = If(TrueLeaf, TrueLeaf, reg).toSigmaProp
    val bad = fragment(IntConstant(42))
    for (version <- Seq[Byte](3, 4)) {
      val tree = ErgoTree.fromProposition(ErgoTree.defaultHeaderWithVersion(version), dead)
      def reduce(r4: EvaluatedValue[_ <: SType], ext: ContextExtension = ContextExtension.empty) = {
        val box = createBox(1000000L, tree, additionalRegisters = Map(ErgoBox.R4 -> r4))
        interpreter.fullReduction(tree, ErgoLikeContextTesting.dummy(box, version).withExtension(ext))
      }
      val wrongResult = the[RuntimeException] thrownBy reduce(bad)
      wrongResult.getMessage should include("expected deserialized value to have type SBoolean")
      val wrongDefault = the[ValidationException] thrownBy
        reduce(fragment(TrueLeaf), ContextExtension(Map(7.toByte -> bad)))
      wrongDefault.rule shouldBe CheckDeserializedScriptType
      // An Int container leaves the site unresolved, unlike bytes encoding an Int.
      reduce(IntConstant(42)).value shouldBe TrivialProp.TrueProp
    }
  }

  test("1.3: context and register fragments read one value but pay for all bytes") {
    val padded = ByteArrayConstant(Array[Byte](0x7f, 0xb9.toByte))
    val site = DeserializeContext(7, SBoolean)
    val reg = DeserializeRegister(ErgoBox.R4, SBoolean)
    for (node <- Seq(site, reg)) {
      val tree = v4Tree(node.toSigmaProp)
      val ext = ContextExtension(Map(7.toByte -> padded))
      val p = prepare(tree, Unavailable, ext, Map(ErgoBox.R4 -> padded))
      p.plan.occurrences shouldBe empty
      p.preflightBlockCost shouldBe 2L * (tree.bytes.length + 2)
      interpreter.testContinueFullReduction(p).value shouldBe TrivialProp.TrueProp
    }
  }

  test("1.3: a fragment cannot import a constant placeholder from the enclosing tree") {
    val site = DeserializeContext(7, SBoolean)
    val reg = DeserializeRegister(ErgoBox.R4, SBoolean)
    val outer = executableNode(digest(1))
    val placeholder = ConstantPlaceholder(0, SBoolean)
    val injected = outer.copy(profileId = ConstantPlaceholder(0, SByteArray))
    for (node <- Seq(site, reg); value <- Seq(placeholder, injected)) {
      val first = if (value == placeholder) TrueLeaf else EQ(ByteArrayConstant(digest(1)), inaccessibleBytes)
      val tree = v4Tree(If(first, node, FalseLeaf).toSigmaProp)
      tree.constants.head.tpe shouldBe (if (value == placeholder) SBoolean else SByteArray)
      val bytes = fragment(value)
      val ext = ContextExtension(Map(7.toByte -> bytes))
      an[IndexOutOfBoundsException] should be thrownBy
        prepare(tree, Unavailable, ext, Map(ErgoBox.R4 -> bytes))
    }
  }

  test("2.1, 3.3: hash the original SELF proposition even when the size encoding normalizes") {
    val runtime = new RecordingRuntime(digest(1))
    val codec = ErgoTreeSerializer.DefaultSerializer
    val canonical = v4Tree(executableNode(digest(1)).toSigmaProp).bytes
    canonical(1) should be >= 0.toByte
    val wire = Array(canonical(0), (canonical(1) | 0x80).toByte, 0.toByte) ++ canonical.drop(2)
    val tree = VersionContext.withVersions(4, 4) { codec.deserializeErgoTree(wire) }
    tree.bytes shouldBe wire
    codec.serializeErgoTree(tree) shouldBe canonical
    val p = prepare(tree, activeSnapshot(runtime))
    interpreter.testContinueFullReduction(p).value shouldBe TrivialProp.TrueProp
    runtime.calls shouldBe 1
    runtime.observedStatement.slice(123, 155) shouldBe Blake2b256.hash(wire)
    runtime.observedStatement.slice(123, 155) should not be Blake2b256.hash(canonical)
  }

  test("3.1: inline and segregated profiles follow left-to-right preorder without evaluation") {
    val id = ByteArrayConstant(digest(1))
    val dynamic = callNode(If(TrueLeaf, id, id))
    val malformed = Seq(31, 33).map(n => callNode(ByteArrayConstant(new Array[Byte](n))))
    val nested = executableNode(digest(2)).copy(programId = If(dynamic, id, id))
    val prop = If(executableNode(digest(1)), nested, BinOr(malformed.head, malformed.last)).toSigmaProp
    val inline = ErgoTree.withoutSegregation(ErgoTree.defaultHeaderWithVersion(4), prop)
    val segregated = v4Tree(prop)
    segregated.isConstantSegregation shouldBe true
    for (tree <- Seq(inline, segregated)) {
      val ids = prepare(tree).plan.occurrences.map(_.profileId)
      ids.take(2).map(staticId) shouldBe Vector(digest(1).toVector, digest(2).toVector)
      ids.drop(2) shouldBe Vector(DynamicStarkProfileId, MalformedStarkProfileId, MalformedStarkProfileId)
    }
  }

  test("3.1: an in-memory profile placeholder without a slot is malformed") {
    val call = executableNode(digest(1)).copy(profileId = ConstantPlaceholder(0, SByteArray))
    val tree = ErgoTree.withoutSegregation(ErgoTree.defaultHeaderWithVersion(4), call.toSigmaProp)
    prepare(tree).plan.occurrences.map(_.profileId) shouldBe Vector(MalformedStarkProfileId)
  }

  test("3.1: scan lambda bodies even for an empty collection and run only live bodies") {
    val predicate = FuncValue(Vector((1, SBoolean)), executableNode(digest(1)))
    for (items <- Seq(Vector.empty[BoolValue], Vector[BoolValue](TrueLeaf))) {
      val runtime = new RecordingRuntime(digest(1))
      val expr = Exists(ConcreteCollection(items, SBoolean), predicate).toSigmaProp
      an[OpcodeUnavailableException] should be thrownBy runV4(expr, Unavailable)
      val res = runV4(expr, activeSnapshot(runtime))
      res.value shouldBe (if (items.isEmpty) TrivialProp.FalseProp else TrivialProp.TrueProp)
      runtime.calls shouldBe items.size
    }
  }

  test("3.1: preflight uses an iterative scan even for a deep in-memory expression") {
    val call: BoolValue = executableNode(digest(1))
    val deep = (1 to 10000).foldLeft(call)((node, _) => LogicalNot(node))
    val header = ErgoTree.setRequiredBits(ErgoTree.defaultHeaderWithVersion(4))
    // Isolate the walk from the wire reader's independent depth limit.
    val tree = ErgoTree(header, ErgoTree.EmptyConstants, Right(deep.toSigmaProp),
      Array[Byte](header, 2, 8, 0xd3.toByte), Some(false), Some(false))
    val box = createBox(1000000L, v4Tree(TrueSigmaProp))
    val Right(p) = interpreter.testPreflightFullReduction(tree, ErgoLikeContextTesting.dummy(box, 4))
    p.plan.occurrences.size shouldBe 1
  }

  test("3.2: cover every purpose and generation relation for empty, known and unknown plans") {
    val runtime = new RecordingRuntime(digest(1))
    val entries = Vector(right(active(runtime, 20)), right(quarantined(digest(2))))
    val known = executableNode(digest(1))
    val q = executableNode(digest(2))
    val unknown = executableNode(digest(3))
    val malformed = callNode(ByteArrayConstant(Array.emptyByteArray))
    val id = ByteArrayConstant(digest(1))
    val dynamic = callNode(If(TrueLeaf, id, id))
    val plans = Seq(
      ("empty", FalseLeaf, true),
      ("active", known, true),
      ("quarantined", q, true),
      ("both known", BinOr(known, q), true),
      ("absent", unknown, false),
      ("malformed", malformed, false),
      ("dynamic", dynamic, false),
      ("mixed", BinOr(known, unknown), false))
    for ((name, body, allKnown) <- plans) {
      // If user code runs, every row returns false without dispatching.
      val prop = If(TrueLeaf, FalseLeaf, body).toSigmaProp
      val ordinary = runV4(prop, right(snapshot(ChainDomainId, 2, TransitionId,
        HistoricalBlockValidation, 15, entries)))
      ordinary.value shouldBe TrivialProp.FalseProp
      if (name == "empty") runV4(prop, Unavailable) shouldBe ordinary
      else an[OpcodeUnavailableException] should be thrownBy runV4(prop, Unavailable)

      for (purpose <- purposes; g <- 2 to 4) {
        val snap = right(snapshot(ChainDomainId, g, 3, TransitionId, purpose, 15, entries))
        withClue(s"plan=$name purpose=$purpose generation=$g: ") {
          if (name == "empty" || g <= 3) runV4(prop, snap) shouldBe ordinary
          else if (purpose != HistoricalBlockValidation) {
            val ex = the[StarkUnsupportedFutureGenerationException] thrownBy runV4(prop, snap)
            ex.starkGeneration shouldBe 4
            ex.maxSupportedGeneration shouldBe 3
          } else if (allKnown) runV4(prop, snap) shouldBe ordinary
          else runV4(prop, snap) shouldBe ReductionResult(TrivialProp.TrueProp, 0L)
        }
      }
    }
    runtime.calls shouldBe 0
  }

  test("3.2: supported generations execute every live occurrence for each purpose") {
    val call = executableNode(digest(1))
    for (purpose <- purposes; generation <- Seq(2, 3)) {
      val runtime = new RecordingRuntime(digest(1), result = false)
      val snap = activeSnapshot(runtime, purpose = purpose, starkGen = generation, maxSupportedGen = 3)
      runV4(BinOr(call, call).toSigmaProp, snap).value shouldBe TrivialProp.FalseProp
      runtime.calls shouldBe 2
    }
  }

  test("3.2: stale history skips earlier user logic at the exact substitution cost") {
    val runtime = new RecordingRuntime(digest(1), result = false)
    val stale = activeSnapshot(runtime, starkGen = 3, maxSupportedGen = 2)
    val unknown = fragment(executableNode(digest(2)))
    val ext = ContextExtension(Map(7.toByte -> unknown))
    val tree = v4Tree(BinOr(executableNode(digest(1)), DeserializeContext(7, SBoolean)).toSigmaProp)
    val p = prepare(tree, stale, ext)
    val expected = 2L * (tree.bytes.length + unknown.value.length)
    p.preflightBlockCost shouldBe expected
    interpreter.testContinueFullReduction(p) shouldBe ReductionResult(TrivialProp.TrueProp, expected)
    runtime.calls shouldBe 0
  }

  test("1.3, 3.2: check tree, default and register cost limits before stale fallback") {
    val site = DeserializeContext(7, SBoolean)
    val tree = v4Tree(DeserializeRegister(ErgoBox.R4, SBoolean, Some(site)).toSigmaProp)
    val unknown = fragment(executableNode(digest(2)))
    val r4 = fragment(FalseLeaf)
    val box = createBox(1000000L, tree, additionalRegisters = Map(ErgoBox.R4 -> r4))
    val stale = activeSnapshot(new RecordingRuntime(digest(1)), starkGen = 3, maxSupportedGen = 2)
    val ctx = ErgoLikeContextTesting.dummy(box, 4)
      .withExtension(ContextExtension(Map(7.toByte -> unknown)))
      .withStarkVerificationCapability(stale).withInitCost(3L)
    val totals = Seq(tree.bytes.length, unknown.value.length, r4.value.length).scanLeft(3L)(_ + 2L * _).tail
    for (boundary <- totals; limit <- (boundary - 1) to (boundary + 1)) {
      def reduce() = interpreter.fullReduction(tree, ctx.withCostLimit(limit))
      totals.find(_ > limit) match {
        case Some(refused) =>
          val ex = the[CostLimitException] thrownBy reduce()
          ex.estimatedCost shouldBe refused
        case None => reduce() shouldBe ReductionResult(TrivialProp.TrueProp, totals.last)
      }
    }
  }

  private def constantCall(sizes: Int*): VerifyStark = {
    val items = sizes.map(n => ByteArrayConstant(new Array[Byte](n))).toIndexedSeq
    val proof = CollectionConstant[SByteArray](ConcreteCollection(items, SByteArray).value, SByteArray)
    executableNode(digest(1)).copy(proofChunks = proof)
  }

  private def evaluate(expr: Value[SType], snap: Snapshot, meter: CostAccumulator): Any = {
    val box = createBox(1000000L, v4Tree(TrueSigmaProp))
    val ctx = ErgoLikeContextTesting.dummy(box, 4).withErgoTreeVersion(4)
    VersionContext.withVersions(4, 4) {
      CErgoTreeEvaluator.eval(ctx.toSigmaContext(), meter, ErgoTree.EmptyConstants, expr,
        CErgoTreeEvaluator.DefaultEvalSettings, snap)._1
    }
  }

  test("3.3: charge each phase once and check one JIT unit below, at and above each limit") {
    val runtime = new RecordingRuntime(digest(1))
    val snap = activeSnapshot(runtime, dispatchJit = 15, fixedJit = 20)
    val expr = constantCall(3).toSigmaProp
    // Profile, dispatch, fixed, program, payload, chunks, Boolean conversion.
    val steps = Vector(5, 15, 20, 5, 5, 5, 15)
    val totals = steps.scanLeft(0)(_ + _).tail
    for (boundary <- totals; limit <- (boundary - 1) to (boundary + 1)) {
      val charges = Vector.newBuilder[Int]
      val meter = new CostAccumulator(JitCost(0), Some(JitCost(limit))) {
        override def add(cost: JitCost): Unit = {
          charges += cost.value
          super.add(cost)
        }
      }
      runtime.calls = 0
      withClue(s"limit=$limit: ") {
        totals.find(_ > limit) match {
          case Some(refused) =>
            val ex = the[CostLimitException] thrownBy evaluate(expr, snap, meter)
            ex.estimatedCost shouldBe refused
            meter.totalCost.value shouldBe refused
            charges.result() shouldBe steps.take(totals.indexOf(refused) + 1)
          case None =>
            evaluate(expr, snap, meter) shouldBe TrueSigmaProp.value
            meter.totalCost.value shouldBe 70
            charges.result() shouldBe steps
        }
        runtime.calls shouldBe (if (limit >= 55) 1 else 0)
      }
    }
  }

  test("3.3: enforce the unrounded cumulative charge before reporting block units") {
    val runtime = new RecordingRuntime(digest(1))
    val tree = ErgoTree.withoutSegregation(ErgoTree.defaultHeaderWithVersion(4), constantCall(3).toSigmaProp)
    val box = createBox(1000000L, tree)
    for (fixed <- Seq(23, 24); initial <- Seq(0L, 3L); limit <- 6L to 8L) {
      val snap = activeSnapshot(runtime, dispatchJit = 11, fixedJit = fixed)
      val ctx = ErgoLikeContextTesting.dummy(box, 4).withStarkVerificationCapability(snap)
        .withInitCost(initial).withCostLimit(initial + limit)
      val total = 35 + 11 + fixed
      if (limit == 6) {
        val ex = the[CostLimitException] thrownBy interpreter.fullReduction(tree, ctx)
        ex.estimatedCost shouldBe initial * 10 + total
      } else {
        interpreter.fullReduction(tree, ctx) shouldBe ReductionResult(TrivialProp.TrueProp, initial + total / 10)
      }
    }
  }

  test("3.3: a representable dispatch plus fixed price still checks cumulative JIT overflow") {
    val runtime = new RecordingRuntime(digest(1))
    val snap = activeSnapshot(runtime, dispatchJit = 1, fixedJit = Int.MaxValue - 1)
    val meter = new CostAccumulator(JitCost(0), None)
    an[ArithmeticException] should be thrownBy evaluate(constantCall(3), snap, meter)
    meter.totalCost.value shouldBe 6
    runtime.calls shouldBe 0
  }

  test("3.3, 4.1: stop at the first invalid argument and charge only reached phases") {
    val runtime = new RecordingRuntime(digest(1))
    val active = activeSnapshot(runtime, dispatchJit = 15, fixedJit = 20)
    val baseline = right(snapshot(ChainDomainId, 1, TransitionId, HistoricalBlockValidation, 15, Vector.empty))
    val profile = ByteArrayConstant(digest(1))
    def reject(node: VerifyStark, cost: Int, snap: Snapshot = active): Unit = {
      val meter = new CostAccumulator(JitCost(0), Some(JitCost(cost)))
      evaluate(node, snap, meter) shouldBe false
      meter.totalCost.value shouldBe cost
      runtime.calls shouldBe 0
    }

    // Unreached children read missing variables and would throw.
    reject(callNode(profile), 20, baseline)
    reject(callNode(ByteArrayConstant(digest(2))), 20)
    for (n <- Seq(0, 31, 33)) {
      val bad = ByteArrayConstant(new Array[Byte](n))
      reject(callNode(bad), 20)
      reject(callNode(profile, bad), 45)
    }
    reject(callNode(profile, ByteArrayConstant(digest(9)), ByteArrayConstant(new Array[Byte](4))), 50)
    reject(constantCall(2), 55)
    reject(constantCall(4), 55)
    for (n <- Seq(0, 2, 3)) {
      val payload = Array.tabulate[Byte](n)(_.toByte)
      val node = constantCall(3).copy(applicationPayload = ByteArrayConstant(payload))
      val meter = new CostAccumulator(JitCost(0), Some(JitCost(55)))
      evaluate(node, active, meter) shouldBe true
      meter.totalCost.value shouldBe 55
      runtime.observedStatement.drop(159) shouldBe payload
    }
    runtime.calls shouldBe 3
  }

  test("2.2, 3.3: reject malformed chunks after precharge and deliver only canonical arrays") {
    val runtime = new RecordingRuntime(digest(1), minBytes = 1, maxBytes = 65536)
    val snap = activeSnapshot(runtime, dispatchJit = 15, fixedJit = 20)
    val valid = Seq(Seq(1), Seq(65534), Seq(65535), Seq(65535, 1))
    val invalid = Seq(Seq.empty[Int], Seq(0), Seq(65536), Seq(0, 1), Seq(65534, 1), Seq(65535, 0), Seq(65535, 2))
    for (sizes <- valid ++ invalid) {
      val meter = new CostAccumulator(JitCost(0), Some(JitCost(55)))
      val accepted = valid.contains(sizes)
      runtime.calls = 0
      withClue(s"chunks=$sizes: ") {
        evaluate(constantCall(sizes: _*), snap, meter) shouldBe accepted
        meter.totalCost.value shouldBe 55
        runtime.calls shouldBe (if (accepted) 1 else 0)
        if (accepted) runtime.observedChunks.map(_.length).toSeq shouldBe sizes
      }
    }
  }

  test("3.3, 5.3: verifier failures propagate unchanged through verify and negation") {
    val errors = Seq(
      new IllegalStateException("verifier"),
      new StarkProfileRuntimeException("profile"),
      new CostLimitException(17L, "verifier limit"),
      new InternalError("host"),
      new OutOfMemoryError("allocation"),
      new StackOverflowError("stack"))
    for (error <- errors; negate <- Seq(false, true)) {
      val runtime = new RecordingRuntime(digest(1), thrown = error)
      val call = executableNode(digest(1))
      val tree = v4Tree((if (negate) LogicalNot(call) else call).toSigmaProp)
      val box = createBox(1000000L, tree)
      val ctx = ErgoLikeContextTesting.dummy(box, 4).withStarkVerificationCapability(activeSnapshot(runtime))
      def verify() = interpreter.verify(emptyEnv, tree, ctx, Array.emptyByteArray, Array.emptyByteArray)
      withClue(s"failure=${error.getClass.getSimpleName} negate=$negate: ") {
        error match {
          case fatal: VirtualMachineError =>
            val observed = intercept[VirtualMachineError](verify())
            (observed eq fatal) shouldBe true
          case _ => verify() shouldBe Failure(error)
        }
        runtime.calls shouldBe 1
      }
    }
  }

  test("3.3, 5.3: negate deterministic verifier results and absent profiles") {
    for (result <- Seq(false, true); negate <- Seq(false, true)) {
      val runtime = new RecordingRuntime(digest(1), result = result)
      val snap = activeSnapshot(runtime)
      def check(call: VerifyStark, expected: Boolean): Unit = {
        val expr = if (negate) LogicalNot(call) else call
        runV4(expr.toSigmaProp, snap).value shouldBe
          (if (expected != negate) TrivialProp.TrueProp else TrivialProp.FalseProp)
      }
      check(executableNode(digest(1)), result)
      check(callNode(ByteArrayConstant(digest(2))), expected = false)
      runtime.calls shouldBe 1
    }
  }

  test("3.3: dispatch is charged before quarantine, with no fixed charge") {
    val id = digest(2)
    val snap = right(snapshot(ChainDomainId, 2, TransitionId, HistoricalBlockValidation,
      15, Vector(right(quarantined(id)))))
    for (limit <- 19 to 21) {
      val meter = new CostAccumulator(JitCost(0), Some(JitCost(limit)))
      def run() = evaluate(callNode(ByteArrayConstant(id)), snap, meter)
      if (limit < 20) an[CostLimitException] should be thrownBy run()
      else an[StarkProfileQuarantinedException] should be thrownBy run()
      meter.totalCost.value shouldBe 20
    }
  }

  test("3.3, 5.2: quarantine propagates through negation, SigmaOr, OR and AtLeast") {
    val id = digest(0x80)
    val q = callNode(ByteArrayConstant(id))
    val entries = Vector(right(quarantined(id)))
    val eager = Seq(q.toSigmaProp, LogicalNot(q).toSigmaProp,
      SigmaOr(Vector(TrueSigmaProp, q.toSigmaProp)),
      OR(ConcreteCollection(Vector(TrueLeaf, q), SBoolean)).toSigmaProp,
      AtLeast(IntConstant(1), ConcreteCollection(Vector(TrueSigmaProp, q.toSigmaProp), SSigmaProp)))
    for (g <- Seq(2, 3); prop <- eager) {
      val snap = right(snapshot(ChainDomainId, g, 2, TransitionId, HistoricalBlockValidation, 15, entries))
      val ex = the[StarkProfileQuarantinedException] thrownBy runV4(prop, snap)
      ex.profileIdHex shouldBe ("80" + "00" * 31)
    }
  }

  test("5.2: lazy recovery skips quarantine only after whole-input policy succeeds") {
    val id = digest(2)
    val q = callNode(ByteArrayConstant(id))
    val entries = Vector(right(quarantined(id)))
    val recovery = GT(Height, IntConstant(-1))
    val lazyPaths = Seq(If(recovery, TrueSigmaProp, q.toSigmaProp), BinOr(recovery, q).toSigmaProp)
    for (prop <- lazyPaths) {
      an[OpcodeUnavailableException] should be thrownBy runV4(prop, Unavailable)
      for (purpose <- purposes) {
        val supported = right(snapshot(ChainDomainId, 2, 2, TransitionId, purpose, 15, entries))
        runV4(prop, supported).value shouldBe TrivialProp.TrueProp
        val stale = right(snapshot(ChainDomainId, 3, 2, TransitionId, purpose, 15, entries))
        if (purpose == HistoricalBlockValidation)
          runV4(prop, stale) shouldBe runV4(prop, supported)
        else
          an[StarkUnsupportedFutureGenerationException] should be thrownBy runV4(prop, stale)
      }
    }
    val snap = right(snapshot(ChainDomainId, 2, TransitionId, HistoricalBlockValidation, 15, entries))
    val early = GT(Height, IntConstant(0))
    an[StarkProfileQuarantinedException] should be thrownBy runV4(If(early, TrueLeaf, q).toSigmaProp, snap)
    an[StarkProfileQuarantinedException] should be thrownBy runV4(BinOr(early, q).toSigmaProp, snap)
  }

  test("3.3: inspect malformed profile length immediately after dispatch") {
    val snap = activeSnapshot(new RecordingRuntime(digest(1)), dispatchJit = 15)
    for (n <- Seq(31, 33)) {
      val meter = new CostAccumulator(JitCost(0), Some(JitCost(20)))
      // The binary search also rejects short and long keys. A false result alone misses a skipped check.
      var checkedAt = -1
      val bytes = new CollOverArray[Byte](new Array[Byte](n), Colls) {
        override def length: Int = {
          checkedAt = meter.totalCost.value
          super.length
        }
      }
      val node = callNode(ByteArrayConstant(bytes))
      checkedAt = -1
      evaluate(node, snap, meter) shouldBe false
      checkedAt shouldBe 20
    }
  }

  test("ordinary v4 script without VerifyStark runs even with Unavailable capability (wallet compatibility)") {
    val res = runV4(GT(Height, IntConstant(-1)).toSigmaProp, Unavailable)
    res.value shouldBe TrivialProp.TrueProp
  }

  test("Unavailable capability rejects v4 script containing VerifyStark even in a dead branch") {
    val dead = If(TrueLeaf, TrueLeaf, executableNode(digest(1))).toSigmaProp
    val ex = the[OpcodeUnavailableException] thrownBy runV4(dead, Unavailable)
    ex.opCode shouldBe 0xb9
  }

  test("active profile constructs exact ErgoStatementV1 and invokes runtime after full precharge") {
    val pid = digest(1)
    val progId = digest(9)
    val payload = Array[Byte](7, 8)
    val runtime = new RecordingRuntime(pid, minBytes = 3, maxBytes = 3, maxPayload = 16, result = true)
    val snap = activeSnapshot(runtime, dispatchJit = 100, fixedJit = 200)
    val tree = v4Tree(executableNode(pid).toSigmaProp)
    val box = createBox(1000000L, tree)
    val ctx = ErgoLikeContextTesting.dummy(box, activatedVersion = 4)
      .withStarkVerificationCapability(snap)

    val res = interpreter.fullReduction(tree, ctx)
    res.value shouldBe TrivialProp.TrueProp
    runtime.calls shouldBe 1
    runtime.observedProgram shouldBe progId
    runtime.observedChunks.map(_.toVector) shouldBe Array(Vector[Byte](4, 5, 6))

    val expectedContractId = Blake2b256.hash(tree.bytes)
    val Right(expectedStmt) = ErgoStarkStatement.build(ChainDomainId, pid, progId, expectedContractId, payload)
    runtime.observedStatement shouldBe expectedStmt
  }

  test("Absent profile returns false after dispatchJit without evaluating heavy children") {
    val runtime = new RecordingRuntime(digest(1))
    val snap = activeSnapshot(runtime, dispatchJit = 100, fixedJit = 50000)
    // Heavy children read absent GetVar(98/99); evaluating them would throw.
    val absentCall = callNode(profile = ByteArrayConstant(digest(2)))
    val res = runV4(absentCall.toSigmaProp, snap)
    res.value shouldBe TrivialProp.FalseProp
    runtime.calls shouldBe 0
  }

  test("Quarantined profile fails deterministically even under negation without evaluating heavy children") {
    val qid = digest(2)
    val qEntry = right(quarantined(qid))
    val snap = right(snapshot(ChainDomainId, 1, TransitionId, HistoricalBlockValidation, 100, Vector(qEntry)))

    val negated = LogicalNot(callNode(profile = ByteArrayConstant(qid))).toSigmaProp
    val ex = the[StarkProfileQuarantinedException] thrownBy runV4(negated, snap)
    ex.profileIdHex should startWith("02")
  }

  test("Active profile charges full fixedJit BEFORE evaluating remaining children") {
    val pid = digest(1)
    val runtime = new RecordingRuntime(pid)
    val snap = activeSnapshot(runtime, dispatchJit = 100, fixedJit = 100000)
    // Cost limit allows dispatchJit (10 block units) but not fixedJit (10,000 block units).
    // Heavy children read absent GetVar(98/99): CostLimitException must trigger BEFORE them.
    val call = callNode(profile = ByteArrayConstant(pid))
    an[CostLimitException] should be thrownBy runV4(call.toSigmaProp, snap, costLimit = 500L)
    runtime.calls shouldBe 0
  }

  test("stale node HistoricalBlockValidation falls back on unknown or dynamic profileId without running user logic") {
    val knownId = digest(1)
    val unknownId = digest(2)
    val runtime = new RecordingRuntime(knownId)
    // G = 2 > Gmax = 1 (stale binary holding Tmax = {knownId})
    val staleHistorical = activeSnapshot(
      runtime,
      purpose = HistoricalBlockValidation,
      starkGen = 2,
      maxSupportedGen = 1)

    // Unknown static profileId => whole-input soft-fork fallback (TrueProp) before user logic.
    val unknownCall = LogicalNot(callNode(profile = ByteArrayConstant(unknownId))).toSigmaProp
    val fallbackRes = runV4(unknownCall, staleHistorical)
    fallbackRes.value shouldBe TrivialProp.TrueProp
    runtime.calls shouldBe 0

    // Dynamic profileId => whole-input soft-fork fallback (TrueProp).
    val dynCall = callNode(profile = OptionGet(GetVar(1.toByte, SByteArray))).toSigmaProp
    val dynRes = runV4(dynCall, staleHistorical)
    dynRes.value shouldBe TrivialProp.TrueProp
    runtime.calls shouldBe 0

    // Known static profileId in Tmax => executes normally under Tmax!
    runtime.result = false
    val knownRes = runV4(executableNode(knownId).toSigmaProp, staleHistorical)
    knownRes.value shouldBe TrivialProp.FalseProp
    runtime.calls shouldBe 1
  }

  test("stale node rejects future generation on AdmissionValidation, CandidateConstruction, and ProverReduction") {
    val knownId = digest(1)
    val runtime = new RecordingRuntime(knownId)
    Seq(AdmissionValidation, CandidateConstruction, ProverReduction).foreach { purpose =>
      val staleSnap = activeSnapshot(
        runtime,
        purpose = purpose,
        starkGen = 3,
        maxSupportedGen = 2)
      val ex = the[StarkUnsupportedFutureGenerationException] thrownBy
        runV4(executableNode(knownId).toSigmaProp, staleSnap)
      ex.starkGeneration shouldBe 3
      ex.maxSupportedGeneration shouldBe 2
      runtime.calls shouldBe 0
    }
  }

  test("ProverReduction purpose reduces v4 STARK scripts cleanly at supported generation") {
    val pid = digest(1)
    val runtime = new RecordingRuntime(pid, result = true)
    val proverSnap = activeSnapshot(runtime, purpose = ProverReduction, starkGen = 1, maxSupportedGen = 1)
    val res = runV4(executableNode(pid).toSigmaProp, proverSnap)
    res.value shouldBe TrivialProp.TrueProp
    runtime.calls shouldBe 1
  }

  test("v4 wrong-typed DeserializeRegister keeps consistent rejection semantics (never silently selects default)") {
    val prop = DeserializeRegister(ErgoBox.R4, SBoolean, Some(TrueLeaf)).toSigmaProp
    val v3Tree = ErgoTree.fromProposition(ErgoTree.defaultHeaderWithVersion(3.toByte), prop)
    val v3Box = createBox(1000000L, v3Tree, additionalRegisters = Map(ErgoBox.R4 -> IntConstant(42)))
    val v3Failure = intercept[RuntimeException] {
      interpreter.fullReduction(v3Tree, ErgoLikeContextTesting.dummy(v3Box, activatedVersion = 3))
    }

    val tree = v4Tree(prop)
    val box = createBox(1000000L, tree, additionalRegisters = Map(ErgoBox.R4 -> IntConstant(42)))
    val v4Failure = intercept[RuntimeException] {
      interpreter.fullReduction(tree, ErgoLikeContextTesting.dummy(box, activatedVersion = 4))
    }

    // Matches v0-v3 ErgoLikeInterpreter behavior identically: wrong-typed register never selects default.
    v4Failure.getClass shouldBe v3Failure.getClass
    v4Failure.getMessage shouldBe v3Failure.getMessage
  }

  test("preflightFullReduction exposes plan and enforces single-use continuation") {
    val pid = digest(1)
    val runtime = new RecordingRuntime(pid, result = true)
    val snap = activeSnapshot(runtime)
    val tree = v4Tree(executableNode(pid).toSigmaProp)
    val ctx = ErgoLikeContextTesting.dummy(createBox(1000000L, tree), activatedVersion = 4)
      .withStarkVerificationCapability(snap)

    val Right(preflight) = interpreter.testPreflightFullReduction(tree, ctx)
    preflight.plan.occurrences.length shouldBe 1
    preflight.plan.occurrences.head.profileId match {
      case id: StaticStarkProfileId => id.bytes shouldBe pid
      case other                    => fail(s"expected StaticStarkProfileId, got $other")
    }

    val res = interpreter.testContinueFullReduction(preflight)
    res.value shouldBe TrivialProp.TrueProp
    runtime.calls shouldBe 1

    an[IllegalStateException] should be thrownBy interpreter.testContinueFullReduction(preflight)
  }

  test("v4 DeserializeContext scans substituted VerifyStark and enforces capability") {
    val pid = digest(1)
    val insertedBytes = VersionContext.withVersions(4, 4) {
      ValueSerializer.serialize(executableNode(pid))
    }
    val prop = DeserializeContext(1, SBoolean).toSigmaProp
    val ext = ContextExtension(Map(1.toByte -> ByteArrayConstant(insertedBytes)))

    // Unavailable fails closed.
    an[OpcodeUnavailableException] should be thrownBy runV4(prop, Unavailable, extension = ext)

    // Active snapshot verifies cleanly.
    val runtime = new RecordingRuntime(pid, result = true)
    val res = runV4(prop, activeSnapshot(runtime), extension = ext)
    res.value shouldBe TrivialProp.TrueProp
    runtime.calls shouldBe 1
  }

  test("Interpreter defense-in-depth rejects synthetic in-memory v0-v3 AST containing VerifyStark in dead branch, lambda, or register default") {
    val call = executableNode(digest(1))
    val deadBranch = If(TrueLeaf, TrueLeaf, call).toSigmaProp
    val emptyBooleans = ConcreteCollection[SBoolean.type](Vector.empty, SBoolean)
    val lambdaBody = Exists(emptyBooleans, FuncValue(Vector((1, SBoolean)), call)).toSigmaProp
    val registerDefault = DeserializeRegister(ErgoBox.R4, SBoolean, Some(call)).toSigmaProp
    val dummyBox = createBox(1000000L, ErgoTree.fromProposition(ErgoTree.defaultHeaderWithVersion(3.toByte), TrueLeaf.toSigmaProp))

    Seq(call.toSigmaProp, deadBranch, lambdaBody, registerDefault).foreach { prop =>
      val header = ErgoTree.setRequiredBits(ErgoTree.defaultHeaderWithVersion(3.toByte))
      val syntheticLegacy = ErgoTree(
        header,
        ErgoTree.EmptyConstants,
        Right(prop),
        Array[Byte](header, 0x01, 0x7f),
        Some(false),
        Some(false))
      val failure = the[sigma.exceptions.StarkOpcodeErgoTreeVersionException] thrownBy
        interpreter.fullReduction(syntheticLegacy, ErgoLikeContextTesting.dummy(dummyBox, activatedVersion = 3))
      failure.actualVersion shouldBe 3
      failure.requiredVersion shouldBe 4
    }
  }

  test("v4 DeserializeRegister preflight scans both non-shadowed and shadowed defaults exactly once") {
    val pid = digest(1)
    val defaultCall = executableNode(pid)
    val prop = DeserializeRegister(ErgoBox.R4, SBoolean, Some(defaultCall)).toSigmaProp
    val tree = v4Tree(prop)

    // Case 1: R4 absent -> non-shadowed default is returned and must appear ONCE in plan.occurrences.
    val boxWithoutR4 = createBox(1000000L, tree)
    val runtime1 = new RecordingRuntime(pid, result = true)
    val ctxWithoutR4 = ErgoLikeContextTesting.dummy(boxWithoutR4, activatedVersion = 4)
      .withStarkVerificationCapability(activeSnapshot(runtime1))
    val Right(preflight1) = interpreter.testPreflightFullReduction(tree, ctxWithoutR4)
    preflight1.plan.occurrences.length shouldBe 1
    interpreter.testContinueFullReduction(preflight1).value shouldBe TrivialProp.TrueProp
    runtime1.calls shouldBe 1

    // Case 2: R4 present with TrueLeaf -> defaultCall is shadowed, yet STILL scanned once in plan.occurrences
    // so Unavailable / future-generation policy cannot be bypassed via shadowed defaults.
    val trueBytes = VersionContext.withVersions(4, 4) { ValueSerializer.serialize(TrueLeaf) }
    val boxWithR4 = createBox(1000000L, tree, additionalRegisters = Map(ErgoBox.R4 -> ByteArrayConstant(trueBytes)))
    val ctxWithR4 = ErgoLikeContextTesting.dummy(boxWithR4, activatedVersion = 4)
      .withStarkVerificationCapability(Unavailable)
    val Right(preflight2) = interpreter.testPreflightFullReduction(tree, ctxWithR4)
    preflight2.plan.occurrences.length shouldBe 1
    an[OpcodeUnavailableException] should be thrownBy interpreter.testContinueFullReduction(preflight2)
  }

  test("runtime exception inside StarkProfileRuntime.verify fails closed") {
    val pid = digest(1)
    val runtime = new RecordingRuntime(
      pid,
      thrown = new sigma.exceptions.StarkProfileRuntimeException("simulated verifier failure"))
    val snap = activeSnapshot(runtime)
    val ex = the[sigma.exceptions.StarkProfileRuntimeException] thrownBy
      runV4(executableNode(pid).toSigmaProp, snap)
    ex.getMessage shouldBe "simulated verifier failure"
    runtime.calls shouldBe 1
  }

  test("Generation 1 empty baseline snapshot returns false at G=1 and soft-fork-accepts/fails-closed at G=2") {
    val pid = digest(1)
    val emptyGen1 = right(snapshot(
      ChainDomainId,
      starkGeneration = 1,
      maxSupportedStarkGeneration = 1,
      transitionId = TransitionId,
      validationPurpose = HistoricalBlockValidation,
      dispatchJit = 100,
      entries = Vector.empty))
    // At G=1 (opcode activated, no profiles yet), verifyStark charges dispatchJit and returns false.
    val resGen1 = runV4(callNode(profile = ByteArrayConstant(pid)).toSigmaProp, emptyGen1)
    resGen1.value shouldBe TrivialProp.FalseProp

    // At G=2 > Gmax=1 (stale Part I shell binary holding empty Gen 1 Tmax):
    // HistoricalBlockValidation soft-fork-accepts; Admission/Candidate/Prover fail closed.
    val staleHist = right(snapshot(
      ChainDomainId,
      starkGeneration = 2,
      maxSupportedStarkGeneration = 1,
      transitionId = TransitionId,
      validationPurpose = HistoricalBlockValidation,
      dispatchJit = 100,
      entries = Vector.empty))
    runV4(callNode(profile = ByteArrayConstant(pid)).toSigmaProp, staleHist).value shouldBe TrivialProp.TrueProp

    Seq(AdmissionValidation, CandidateConstruction, ProverReduction).foreach { purpose =>
      val staleNonHist = right(snapshot(
        ChainDomainId,
        starkGeneration = 2,
        maxSupportedStarkGeneration = 1,
        transitionId = TransitionId,
        validationPurpose = purpose,
        dispatchJit = 100,
        entries = Vector.empty))
      val ex = the[StarkUnsupportedFutureGenerationException] thrownBy
        runV4(callNode(profile = ByteArrayConstant(pid)).toSigmaProp, staleNonHist)
      ex.starkGeneration shouldBe 2
      ex.maxSupportedGeneration shouldBe 1
    }
  }

  test("direct CErgoTreeEvaluator.eval enforces v4+ version gate and non-historical future-generation fail-closed guard") {
    val pid = digest(1)
    val runtime = new RecordingRuntime(pid, result = true)
    val node = executableNode(pid).toSigmaProp
    val v4 = v4Tree(node)
    val box = createBox(1000000L, v4)

    // 1. Direct evaluator entry on v3 VersionContext must fail closed with StarkOpcodeErgoTreeVersionException.
    val v3Ctx = ErgoLikeContextTesting.dummy(box, activatedVersion = 4)
      .withErgoTreeVersion(3.toByte)
      .withStarkVerificationCapability(activeSnapshot(runtime))
    VersionContext.withVersions(4, 3) {
      val ex = the[sigma.exceptions.StarkOpcodeErgoTreeVersionException] thrownBy
        sigmastate.interpreter.CErgoTreeEvaluator.eval(
          v3Ctx,
          ErgoTree.EmptyConstants,
          node,
          sigmastate.interpreter.CErgoTreeEvaluator.DefaultEvalSettings)
      ex.actualVersion shouldBe 3
      ex.requiredVersion shouldBe 4
    }
    runtime.calls shouldBe 0

    // 2. Direct evaluator entry with future-generation non-Historical snapshot must fail closed before evaluating children.
    Seq(AdmissionValidation, CandidateConstruction, ProverReduction).foreach { purpose =>
      val staleSnap = activeSnapshot(runtime, purpose = purpose, starkGen = 3, maxSupportedGen = 2)
      val ctx = ErgoLikeContextTesting.dummy(box, activatedVersion = 4)
        .withErgoTreeVersion(4.toByte)
        .withStarkVerificationCapability(staleSnap)
      VersionContext.withVersions(4, 4) {
        val ex = the[StarkUnsupportedFutureGenerationException] thrownBy
          sigmastate.interpreter.CErgoTreeEvaluator.eval(
            ctx,
            ErgoTree.EmptyConstants,
            callNode(profile = inaccessibleBytes).toSigmaProp,
            sigmastate.interpreter.CErgoTreeEvaluator.DefaultEvalSettings)
        ex.starkGeneration shouldBe 3
        ex.maxSupportedGeneration shouldBe 2
      }
    }
    runtime.calls shouldBe 0
  }

  test("ValidationException thrown by StarkProfileRuntime.verify wraps into StarkProfileRuntimeException even inside DeserializeContext with soft-fork-modified rule") {
    val pid = digest(1)
    val softForkedSettings = ValidationRules.currentSettings.updated(
      ValidationRules.CheckValidOpCode.id,
      ChangedRule(Array[Byte](0xb9.toByte)))
    val runtimeVe = ValidationException(
      "simulated validation error inside runtime",
      ValidationRules.CheckValidOpCode,
      Seq(0xb9.toByte))
    val runtime = new RecordingRuntime(pid, thrown = runtimeVe)
    val snap = activeSnapshot(runtime)

    // 1. Direct VerifyStark call must fail closed with StarkProfileRuntimeException.
    val directTree = v4Tree(executableNode(pid).toSigmaProp)
    val directBox = createBox(1000000L, directTree)
    val directCtx = ErgoLikeContextTesting.dummy(directBox, activatedVersion = 4)
      .withValidationSettings(softForkedSettings)
      .withStarkVerificationCapability(snap)
    val directEx = the[StarkProfileRuntimeException] thrownBy interpreter.fullReduction(directTree, directCtx)
    directEx.getMessage should include("simulated validation error inside runtime")
    runtime.calls shouldBe 1

    // 2. VerifyStark inside DeserializeContext under soft-fork-modified rule 1002 MUST NOT reduce to TrueProp.
    val insertedBytes = VersionContext.withVersions(4, 4) {
      ValueSerializer.serialize(executableNode(pid))
    }
    val deserTree = v4Tree(DeserializeContext(1, SBoolean).toSigmaProp)
    val deserBox = createBox(1000000L, deserTree)
    val ext = ContextExtension(Map(1.toByte -> ByteArrayConstant(insertedBytes)))
    val deserCtx = ErgoLikeContextTesting.dummy(deserBox, activatedVersion = 4)
      .withExtension(ext)
      .withValidationSettings(softForkedSettings)
      .withStarkVerificationCapability(snap)
    val deserEx = the[StarkProfileRuntimeException] thrownBy interpreter.fullReduction(deserTree, deserCtx)
    deserEx.getMessage should include("simulated validation error inside runtime")
    runtime.calls shouldBe 2
  }

  test("SDK ReducingInterpreter, AppkitProvingInterpreter, and ProverBuilder support StarkVerificationCapability and default to fail-closed Unavailable") {
    val pid = digest(1)
    val dlog = DLogProverInput.random()
    val recoveryProp = SigmaOr(Seq(
      executableNode(pid).toSigmaProp,
      SigmaPropConstant(dlog.publicImage)))
    val tree = v4Tree(recoveryProp)
    val inputBox = createBox(1000000L, tree)
    val extInput = ExtendedInputBox(inputBox, ContextExtension.empty)
    val outCandidate = new ErgoBoxCandidate(1000000L, ErgoTree.fromProposition(dlog.publicImage), creationHeight = 1)
    val unsignedTx = UnsignedErgoLikeTransaction(
      IndexedSeq(extInput.toUnsignedInput),
      IndexedSeq.empty,
      IndexedSeq(outCandidate))
    val unreducedTx = UnreducedTransaction(unsignedTx, IndexedSeq(extInput), IndexedSeq.empty, IndexedSeq.empty)

    val params = CBlockchainParameters(
      storageFeeFactor = 1250000,
      minValuePerByte = 360,
      maxBlockSize = 1271009,
      tokenAccessCost = 100,
      inputCost = 2000,
      dataInputCost = 100,
      outputCost = 100,
      maxBlockCost = 7000000,
      softForkStartingHeight = None,
      softForkVotesCollected = None,
      blockVersion = 5.toByte)
    val stateCtx = CBlockchainStateContext(
      sigmaLastHeaders = ErgoLikeContextTesting.noHeaders,
      previousStateDigest = AvlTreeData.dummy.digest,
      sigmaPreHeader = ErgoLikeContextTesting.dummyPreHeader(1, ErgoLikeContextTesting.dummyPubkey))

    // 1. Default binary-compatible constructors fail closed with OpcodeUnavailableException.
    val defaultReducer = new ReducingInterpreter(params)
    an[OpcodeUnavailableException] should be thrownBy
      defaultReducer.reduceTransaction(unreducedTx, stateCtx, baseCost = 0)

    val defaultProver = new AppkitProvingInterpreter(
      IndexedSeq.empty, IndexedSeq(dlog), IndexedSeq.empty, params)
    an[OpcodeUnavailableException] should be thrownBy
      defaultProver.sign(unreducedTx, stateCtx, baseCost = 0).get
    an[OpcodeUnavailableException] should be thrownBy
      defaultProver.reduceTransaction(
        unsignedTx, IndexedSeq(extInput), IndexedSeq.empty, stateCtx, baseCost = 0, IndexedSeq.empty)

    val defaultBuilderProver = ProverBuilder.forMainnet(params).withDLogSecret(dlog.w).build()
    an[OpcodeUnavailableException] should be thrownBy
      defaultBuilderProver.sign(stateCtx, unreducedTx)

    // Null capability is rejected eagerly.
    an[IllegalArgumentException] should be thrownBy new ReducingInterpreter(params, null)
    an[IllegalArgumentException] should be thrownBy
      ProverBuilder.forMainnet(params).withStarkVerificationCapability(null)

    // Non-ProverReduction snapshots (e.g. HistoricalBlockValidation, which can fall back to TrueProp
    // on unknown future generations) are rejected eagerly by SDK reducers and ProverBuilder.
    val nonProverRuntime = new RecordingRuntime(pid, result = false)
    Seq(HistoricalBlockValidation, AdmissionValidation, CandidateConstruction).foreach { badPurpose =>
      val badSnap = activeSnapshot(nonProverRuntime, purpose = badPurpose, starkGen = 2, maxSupportedGen = 1)
      an[IllegalArgumentException] should be thrownBy new ReducingInterpreter(params, badSnap)
      an[IllegalArgumentException] should be thrownBy new AppkitProvingInterpreter(
        IndexedSeq.empty, IndexedSeq(dlog), IndexedSeq.empty, params, badSnap)
      an[IllegalArgumentException] should be thrownBy
        ProverBuilder.forMainnet(params).withStarkVerificationCapability(badSnap)
    }

    // 2. Configured ProverReduction snapshot lets SDK reduce and sign the recovery branch cleanly.
    val runtime = new RecordingRuntime(pid, result = false)
    val proverSnap = activeSnapshot(runtime, purpose = ProverReduction, starkGen = 1, maxSupportedGen = 1)

    val capReducer = new ReducingInterpreter(params, proverSnap)
    val reduced = capReducer.reduceTransaction(unreducedTx, stateCtx, baseCost = 0)
    reduced.ergoTx.reducedInputs.length shouldBe 1
    reduced.ergoTx.reducedInputs.head.reductionResult.value shouldBe dlog.publicImage
    runtime.calls shouldBe 1

    val capProver = new AppkitProvingInterpreter(
      IndexedSeq.empty, IndexedSeq(dlog), IndexedSeq.empty, params, proverSnap)
    val reduced6 = capProver.reduceTransaction(
      unsignedTx, IndexedSeq(extInput), IndexedSeq.empty, stateCtx, baseCost = 0, IndexedSeq.empty)
    reduced6.reducedInputs.length shouldBe 1
    reduced6.reducedInputs.head.reductionResult.value shouldBe dlog.publicImage
    runtime.calls shouldBe 2

    val signedTry = capProver.sign(unreducedTx, stateCtx, baseCost = 0)
    signedTry.isSuccess shouldBe true
    runtime.calls shouldBe 3

    val builderProver = ProverBuilder.forMainnet(params)
      .withDLogSecret(dlog.w)
      .withStarkVerificationCapability(proverSnap)
      .build()
    val builderSigned = builderProver.sign(stateCtx, unreducedTx)
    builderSigned.ergoTx.inputs.length shouldBe 1
    runtime.calls shouldBe 4

    // Verify signed transaction end-to-end with HistoricalBlockValidation verifier snapshot.
    val verifierRuntime = new RecordingRuntime(pid, result = false)
    val verifySnap = activeSnapshot(verifierRuntime, purpose = HistoricalBlockValidation, starkGen = 1, maxSupportedGen = 1)
    val verifyCtx = ErgoLikeContextTesting(
      currentHeight = 1,
      lastBlockUtxoRoot = AvlTreeData.dummy,
      minerPubkey = ErgoLikeContextTesting.dummyPubkey,
      boxesToSpend = IndexedSeq(inputBox),
      spendingTransaction = builderSigned.ergoTx,
      self = inputBox,
      activatedVersion = 4).withStarkVerificationCapability(verifySnap)
    val (verified, _) = interpreter.verify(
      emptyEnv,
      tree,
      verifyCtx,
      builderSigned.ergoTx.inputs.head.spendingProof,
      builderSigned.ergoTx.messageToSign).get
    verified shouldBe true
    verifierRuntime.calls shouldBe 1
  }

  test("caller-supplied contexts cannot bypass ProverReduction on ReducingInterpreter or ProverInterpreter") {
    val unknownPid = digest(99)
    val dlog = DLogProverInput.random()
    val tree = v4Tree(executableNode(unknownPid).toSigmaProp)
    val inputBox = createBox(1000000L, tree)
    val outCandidate = new ErgoBoxCandidate(1000000L, ErgoTree.fromProposition(dlog.publicImage), creationHeight = 1)
    val unsignedTx = UnsignedErgoLikeTransaction(
      IndexedSeq(ExtendedInputBox(inputBox, ContextExtension.empty).toUnsignedInput),
      IndexedSeq.empty,
      IndexedSeq(outCandidate))
    val params = CBlockchainParameters(
      storageFeeFactor = 1250000,
      minValuePerByte = 360,
      maxBlockSize = 1271009,
      tokenAccessCost = 100,
      inputCost = 2000,
      dataInputCost = 100,
      outputCost = 100,
      maxBlockCost = 7000000,
      softForkStartingHeight = None,
      softForkVotesCollected = None,
      blockVersion = 5.toByte)

    val proverSnap = right(snapshot(
      ChainDomainId,
      starkGeneration = 2,
      maxSupportedStarkGeneration = 1,
      transitionId = TransitionId,
      ProverReduction,
      dispatchJit = 100,
      Vector.empty))
    val reducer = new ReducingInterpreter(params, proverSnap)
    val appkitProver = new AppkitProvingInterpreter(
      IndexedSeq.empty, IndexedSeq(dlog), IndexedSeq.empty, params, proverSnap)
    val sigmaProver = new org.ergoplatform.SigmaPropProver(Seq(dlog))
    val testProver = new ErgoLikeTestProvingInterpreter()
    val msg = unsignedTx.messageToSign

    // Even when configured with ProverReduction, caller-supplied non-ProverReduction snapshots
    // (especially HistoricalBlockValidation with G > Gmax, which would soft-fork to TrueProp on
    // a historical node) must be rejected by reduce, fullReduction, prove, and multisig helpers.
    Seq(HistoricalBlockValidation, AdmissionValidation, CandidateConstruction).foreach { badPurpose =>
      val badSnap = right(snapshot(
        ChainDomainId,
        starkGeneration = 2,
        maxSupportedStarkGeneration = 1,
        transitionId = TransitionId,
        badPurpose,
        dispatchJit = 100,
        Vector.empty))
      val badCtx = ErgoLikeContextTesting(
        currentHeight = 1,
        lastBlockUtxoRoot = AvlTreeData.dummy,
        minerPubkey = ErgoLikeContextTesting.dummyPubkey,
        boxesToSpend = IndexedSeq(inputBox),
        spendingTransaction = unsignedTx,
        self = inputBox,
        activatedVersion = 4).withStarkVerificationCapability(badSnap)

      an[IllegalArgumentException] should be thrownBy reducer.reduce(emptyEnv, tree, badCtx)
      an[IllegalArgumentException] should be thrownBy reducer.fullReduction(tree, badCtx, emptyEnv)
      an[IllegalArgumentException] should be thrownBy appkitProver.reduce(emptyEnv, tree, badCtx)
      an[IllegalArgumentException] should be thrownBy appkitProver.fullReduction(tree, badCtx, emptyEnv)
      an[IllegalArgumentException] should be thrownBy appkitProver.prove(emptyEnv, tree, badCtx, msg).get
      an[IllegalArgumentException] should be thrownBy testProver.fullReduction(tree, badCtx, emptyEnv)
      an[IllegalArgumentException] should be thrownBy testProver.prove(emptyEnv, tree, badCtx, msg).get
      an[IllegalArgumentException] should be thrownBy sigmaProver.fullReduction(tree, badCtx, emptyEnv)
      an[IllegalArgumentException] should be thrownBy sigmaProver.prove(emptyEnv, tree, badCtx, msg).get
      an[IllegalArgumentException] should be thrownBy sigmaProver.generateCommitments(tree, badCtx)
      an[IllegalArgumentException] should be thrownBy sigmaProver.generateCommitmentsFor(tree, badCtx, Seq(dlog.publicImage))
      an[IllegalArgumentException] should be thrownBy sigmaProver.bagForMultisig(badCtx, tree, Array.emptyByteArray, Seq(dlog.publicImage))
    }

    // With ProverReduction at G=2 > Gmax=1, all provers fail closed with StarkUnsupportedFutureGenerationException.
    val proverCtx = ErgoLikeContextTesting(
      currentHeight = 1,
      lastBlockUtxoRoot = AvlTreeData.dummy,
      minerPubkey = ErgoLikeContextTesting.dummyPubkey,
      boxesToSpend = IndexedSeq(inputBox),
      spendingTransaction = unsignedTx,
      self = inputBox,
      activatedVersion = 4).withStarkVerificationCapability(proverSnap)
    an[StarkUnsupportedFutureGenerationException] should be thrownBy reducer.reduce(emptyEnv, tree, proverCtx)
    an[StarkUnsupportedFutureGenerationException] should be thrownBy appkitProver.prove(emptyEnv, tree, proverCtx, msg).get
    an[StarkUnsupportedFutureGenerationException] should be thrownBy testProver.fullReduction(tree, proverCtx, emptyEnv)
    an[StarkUnsupportedFutureGenerationException] should be thrownBy testProver.prove(emptyEnv, tree, proverCtx, msg).get
    an[StarkUnsupportedFutureGenerationException] should be thrownBy sigmaProver.fullReduction(tree, proverCtx, emptyEnv)
    an[StarkUnsupportedFutureGenerationException] should be thrownBy sigmaProver.prove(emptyEnv, tree, proverCtx, msg).get
  }

  test("two-stage preflightFullReduction and continueFullReduction cannot bypass ProverReduction") {
    val unknownPid = digest(99)
    val dlog = DLogProverInput.random()
    val tree = v4Tree(executableNode(unknownPid).toSigmaProp)
    val inputBox = createBox(1000000L, tree)
    val outCandidate = new ErgoBoxCandidate(1000000L, ErgoTree.fromProposition(dlog.publicImage), creationHeight = 1)
    val unsignedTx = UnsignedErgoLikeTransaction(
      IndexedSeq(ExtendedInputBox(inputBox, ContextExtension.empty).toUnsignedInput),
      IndexedSeq.empty,
      IndexedSeq(outCandidate))
    val params = CBlockchainParameters(
      storageFeeFactor = 1250000,
      minValuePerByte = 360,
      maxBlockSize = 1271009,
      tokenAccessCost = 100,
      inputCost = 2000,
      dataInputCost = 100,
      outputCost = 100,
      maxBlockCost = 7000000,
      softForkStartingHeight = None,
      softForkVotesCollected = None,
      blockVersion = 5.toByte)

    val proverSnap = right(snapshot(
      ChainDomainId,
      starkGeneration = 2,
      maxSupportedStarkGeneration = 1,
      transitionId = TransitionId,
      ProverReduction,
      dispatchJit = 100,
      Vector.empty))
    val reducer = new ReducingInterpreter(params, proverSnap)
    val appkitProver = new AppkitProvingInterpreter(
      IndexedSeq.empty, IndexedSeq(dlog), IndexedSeq.empty, params, proverSnap)
    val sigmaProver = new org.ergoplatform.SigmaPropProver(Seq(dlog))
    val testProver = new ErgoLikeTestProvingInterpreter()
    val verifier = new ErgoLikeTestInterpreter()

    Seq(HistoricalBlockValidation, AdmissionValidation, CandidateConstruction).foreach { badPurpose =>
      val badSnap = right(snapshot(
        ChainDomainId,
        starkGeneration = 2,
        maxSupportedStarkGeneration = 1,
        transitionId = TransitionId,
        badPurpose,
        dispatchJit = 100,
        Vector.empty))
      val badCtx = ErgoLikeContextTesting(
        currentHeight = 1,
        lastBlockUtxoRoot = AvlTreeData.dummy,
        minerPubkey = ErgoLikeContextTesting.dummyPubkey,
        boxesToSpend = IndexedSeq(inputBox),
        spendingTransaction = unsignedTx,
        self = inputBox,
        activatedVersion = 4).withStarkVerificationCapability(badSnap)

      an[IllegalArgumentException] should be thrownBy ErgoLikeTestInterpreter.preflight(reducer)(tree, badCtx)
      an[IllegalArgumentException] should be thrownBy ErgoLikeTestInterpreter.preflight(appkitProver)(tree, badCtx)
      an[IllegalArgumentException] should be thrownBy ErgoLikeTestInterpreter.preflight(testProver)(tree, badCtx)
      an[IllegalArgumentException] should be thrownBy ErgoLikeTestInterpreter.preflight(sigmaProver)(tree, badCtx)

      // Even if a separate verifier creates a preflight continuation, a prover must reject it in continueFullReduction.
      Seq[sigmastate.interpreter.Interpreter](reducer, appkitProver, testProver, sigmaProver).foreach { target =>
        val Right(verPreflight) = verifier.testPreflightFullReduction(tree, badCtx)
        an[IllegalArgumentException] should be thrownBy
          ErgoLikeTestInterpreter.continuePreflight(target)(verPreflight.asInstanceOf[target.StarkPreflightResult])
      }
    }

    val proverCtx = ErgoLikeContextTesting(
      currentHeight = 1,
      lastBlockUtxoRoot = AvlTreeData.dummy,
      minerPubkey = ErgoLikeContextTesting.dummyPubkey,
      boxesToSpend = IndexedSeq(inputBox),
      spendingTransaction = unsignedTx,
      self = inputBox,
      activatedVersion = 4).withStarkVerificationCapability(proverSnap)
    val Right(reducerPre) = ErgoLikeTestInterpreter.preflight(reducer)(tree, proverCtx)
    an[StarkUnsupportedFutureGenerationException] should be thrownBy
      ErgoLikeTestInterpreter.continuePreflight(reducer)(reducerPre)
    val Right(appkitPre) = ErgoLikeTestInterpreter.preflight(appkitProver)(tree, proverCtx)
    an[StarkUnsupportedFutureGenerationException] should be thrownBy
      ErgoLikeTestInterpreter.continuePreflight(appkitProver)(appkitPre)
    val Right(sigmaPre) = ErgoLikeTestInterpreter.preflight(sigmaProver)(tree, proverCtx)
    an[StarkUnsupportedFutureGenerationException] should be thrownBy
      ErgoLikeTestInterpreter.continuePreflight(sigmaProver)(sigmaPre)
  }

  test("v4 fullReduction and continueFullReduction enforce SigmaBoolean depth and size limits") {
    val pk = ProveDlog(CryptoConstants.dlogGroup.generator)
    var overDepth: SigmaBoolean = pk
    (1 to SigmaBoolean.MaxDepth).foreach(_ => overDepth = CAND(Seq(overDepth, pk)))
    overDepth.depth shouldBe (SigmaBoolean.MaxDepth + 1)

    var sizeChecks = 0
    val sizeTrackedLeaf: SigmaBoolean = new ProveDlog(CryptoConstants.dlogGroup.generator) {
      override def size: Int = {
        sizeChecks += 1
        super.size
      }
    }

    val header = ErgoTree.setRequiredBits(ErgoTree.defaultHeaderWithVersion(VersionContext.StarkVerificationVersion))
    val box = createBox(1000000L, v4Tree(TrueSigmaProp))
    val ctx = ErgoLikeContextTesting.dummy(box, activatedVersion = VersionContext.StarkVerificationVersion)

    val overDepthTree = ErgoTree(
      header, ErgoTree.EmptyConstants, Right(SigmaPropConstant(overDepth)),
      Array[Byte](header, 2, 8, 0xd3.toByte), Some(false), Some(false))
    val sizeTrackedTree = ErgoTree(
      header, ErgoTree.EmptyConstants, Right(SigmaPropConstant(sizeTrackedLeaf)),
      Array[Byte](header, 2, 8, 0xd3.toByte), Some(false), Some(false))

    a[SigmaTreeDepthExceeded] should be thrownBy interpreter.fullReduction(overDepthTree, ctx)
    val Right(depthPreflight) = interpreter.testPreflightFullReduction(overDepthTree, ctx)
    a[SigmaTreeDepthExceeded] should be thrownBy interpreter.testContinueFullReduction(depthPreflight)

    sizeChecks = 0
    interpreter.fullReduction(sizeTrackedTree, ctx).value shouldBe sizeTrackedLeaf
    sizeChecks shouldBe 1

    sizeChecks = 0
    val Right(sizePreflight) = interpreter.testPreflightFullReduction(sizeTrackedTree, ctx)
    sizeChecks shouldBe 0
    interpreter.testContinueFullReduction(sizePreflight).value shouldBe sizeTrackedLeaf
    sizeChecks shouldBe 1
  }
}
