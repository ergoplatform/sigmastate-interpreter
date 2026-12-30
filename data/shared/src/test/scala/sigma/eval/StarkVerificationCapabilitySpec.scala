package sigma.eval

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers
import scorex.crypto.hash.Blake2b256
import scorex.util.encode.Base16

import java.nio.{ByteBuffer, ByteOrder}

class StarkVerificationCapabilitySpec extends AnyFunSuite with Matchers {
  import StarkVerificationCapability._

  private def digest(first: Int): Array[Byte] = {
    val out = new Array[Byte](DigestBytes)
    out(0) = first.toByte
    out
  }

  private def stubRuntime(
      id: Array[Byte],
      minBytes: Int = 100,
      maxBytes: Int = 100,
      maxPayload: Int = 16384): StarkProfileRuntime = new StarkProfileRuntime {
    override private[sigma] def profileId: Array[Byte] = id
    override private[sigma] def minProofBytes: Int = minBytes
    override private[sigma] def maxProofBytes: Int = maxBytes
    override private[sigma] def maxApplicationPayloadBytes: Int = maxPayload
    override private[sigma] def verify(
        statement: Array[Byte],
        programId: Array[Byte],
        proofChunks: Array[Array[Byte]]): Boolean = true
  }

  test("validates snapshot generation, transitionId, sorted entries, and overflow") {
    val id1 = digest(1)
    val id2 = digest(2)
    val chain = digest(0xaa)
    val txId = digest(0xbb)

    val Right(e1) = active(stubRuntime(id1), fixedJit = 500)
    val Right(e2) = quarantined(id2)

    val Right(snap) = snapshot(
      chain,
      starkGeneration = 2,
      maxSupportedStarkGeneration = 2,
      transitionId = txId,
      HistoricalBlockValidation,
      dispatchJit = 100,
      Vector(e1, e2))
    snap.isFutureGeneration shouldBe false
    snap.starkGeneration shouldBe 2
    snap.maxSupportedStarkGeneration shouldBe 2
    snap.transitionId shouldBe txId
    snap.isKnownProfile(id1) shouldBe true
    snap.isKnownProfile(id2) shouldBe true
    snap.isKnownProfile(digest(3)) shouldBe false

    val Right(futureSnap) = snapshot(
      chain,
      starkGeneration = 3,
      maxSupportedStarkGeneration = 2,
      transitionId = txId,
      HistoricalBlockValidation,
      dispatchJit = 100,
      Vector(e1))
    futureSnap.isFutureGeneration shouldBe true

    // Unsigned byte-order across the signed Byte boundary: 0x7f (127) < 0x80 (-128 signed).
    val id7f = digest(0x7f)
    val id80 = digest(0x80)
    val Right(e7f) = active(stubRuntime(id7f), fixedJit = 200)
    val Right(e80) = quarantined(id80)
    val Right(unsignedSnap) = snapshot(chain, 1, txId, HistoricalBlockValidation, 100, Vector(e7f, e80))
    unsignedSnap.dispatchJit shouldBe sigma.ast.JitCost(100)
    unsignedSnap.isKnownProfile(id7f) shouldBe true
    unsignedSnap.isKnownProfile(id80) shouldBe true
    e7f.isActive shouldBe true
    e7f.isQuarantined shouldBe false
    e7f.fixedJitOpt shouldBe Some(sigma.ast.JitCost(200))
    e80.isActive shouldBe false
    e80.isQuarantined shouldBe true
    e80.fixedJitOpt shouldBe None
    snapshot(chain, 1, txId, HistoricalBlockValidation, 100, Vector(e80, e7f)) shouldBe
      Left(EntriesNotStrictlySorted(1))

    // Unsorted or duplicate entries rejected.
    snapshot(chain, 1, txId, HistoricalBlockValidation, 100, Vector(e2, e1)) shouldBe
      Left(EntriesNotStrictlySorted(1))
    snapshot(chain, 1, txId, HistoricalBlockValidation, 100, Vector(e1, e1)) shouldBe
      Left(EntriesNotStrictlySorted(1))

    // Zero/negative generations and wrong transitionId rejected.
    snapshot(chain, 0, txId, HistoricalBlockValidation, 100, Vector(e1)) shouldBe
      Left(InvalidStarkGeneration("stark-generation", 0))
    snapshot(chain, 1, new Array[Byte](31), HistoricalBlockValidation, 100, Vector(e1)) shouldBe
      Left(WrongDigestLength("transition-id", 32, 31))

    // dispatchJit + fixedJit overflow rejected at snapshot construction.
    val Right(maxEntry) = active(stubRuntime(id1), fixedJit = Int.MaxValue)
    snapshot(chain, 1, txId, HistoricalBlockValidation, dispatchJit = 1, Vector(maxEntry)) shouldBe
      Left(JitCostSumOverflow(1, Int.MaxValue))
  }

  test("supports both fixed-size seals and bounded-size multiproof chunk partitioning") {
    // Fixed-size seal: 222,668 bytes => [65535, 65535, 65535, 26063]
    val Right(fixedEntry) = active(stubRuntime(digest(1), minBytes = 222668, maxBytes = 222668), 100)
    val fixedLc = fixedEntry.lifecycle.asInstanceOf[ActiveLifecycle]
    fixedLc.isCanonicalChunkPartition(Array(65535, 65535, 65535, 26063)) shouldBe true
    fixedLc.isCanonicalChunkPartition(Array(65535, 65535, 65534, 26064)) shouldBe false
    fixedLc.isCanonicalChunkPartition(Array(65535, 65535, 65535, 26062)) shouldBe false

    // Bounded multiproof (e.g., 128-bit STIR/WHIR 200..253,000 bytes)
    val Right(boundedEntry) = active(stubRuntime(digest(2), minBytes = 200000, maxBytes = 253000), 100)
    val boundedLc = boundedEntry.lifecycle.asInstanceOf[ActiveLifecycle]
    boundedLc.isCanonicalChunkPartition(Array(65535, 65535, 65535, 40000)) shouldBe true
    boundedLc.isCanonicalChunkPartition(Array(65535, 65535, 65535, 56395)) shouldBe true
    boundedLc.isCanonicalChunkPartition(Array(65535, 65535, 65535, 56396)) shouldBe false
    boundedLc.isCanonicalChunkPartition(Array(65535, 65535, 65535, 3394)) shouldBe false
    boundedLc.isCanonicalChunkPartition(Array(65534, 65535, 65535, 40001)) shouldBe false
    boundedLc.isCanonicalChunkPartition(Array.emptyIntArray) shouldBe false
  }

  test("2.2: reject invalid proof intervals and payload bounds at profile construction") {
    val id = digest(1)
    active(stubRuntime(id, 0, 1), 1) shouldBe
      Left(RuntimeMetadataRejected("min-proof-bytes", "must be positive"))
    active(stubRuntime(id, 2, 1), 1) shouldBe
      Left(RuntimeMetadataRejected("max-proof-bytes", "must be >= min-proof-bytes"))
    for (n <- Seq(-1, Int.MaxValue - 158))
      active(stubRuntime(id, maxPayload = n), 1).isLeft shouldBe true
    active(stubRuntime(id, maxPayload = 0), 1).isRight shouldBe true
  }

  test("2.2: only a full non-final chunk can carry a proof past 65535 bytes") {
    def accepts(min: Int, max: Int, sizes: Int*): Boolean = {
      val Right(entry) = active(stubRuntime(digest(1), min, max), 1)
      entry.lifecycle.asInstanceOf[ActiveLifecycle].isCanonicalChunkPartition(sizes.toArray)
    }

    accepts(1, 1, 1) shouldBe true
    accepts(65534, 65536, 65533) shouldBe false
    accepts(65534, 65536, 65534) shouldBe true
    accepts(65534, 65536, 65535) shouldBe true
    accepts(65534, 65536, 65536) shouldBe false
    accepts(65534, 65536, 65534, 1) shouldBe false
    accepts(65534, 65536, 65535, 0) shouldBe false
    accepts(65534, 65536, 65535, 1) shouldBe true
    accepts(65534, 65536, 65535, 2) shouldBe false

    // Exercise the length sum at the signed limit without allocating the proof.
    val full = Vector.fill(Int.MaxValue / 65535)(65535)
    val end = Int.MaxValue % 65535
    accepts(Int.MaxValue, Int.MaxValue, (full :+ end): _*) shouldBe true
    accepts(1, Int.MaxValue, (full :+ (end + 1)): _*) shouldBe false
  }

  test("3.2: validate generation, prices, digest widths and every unsigned ordering byte") {
    val id = digest(1)
    def make(gmax: Int = 1, price: Int = 1, chain: Array[Byte] = id, tid: Array[Byte] = id) =
      snapshot(chain, 1, gmax, tid, HistoricalBlockValidation, price, Vector.empty)

    for (n <- Seq(-1, 0)) {
      make(gmax = n) shouldBe Left(InvalidStarkGeneration("max-supported-stark-generation", n))
      make(price = n) shouldBe Left(InvalidJitCost("dispatch-jit", n))
      active(stubRuntime(id), n) shouldBe Left(InvalidJitCost("fixed-jit", n))
    }
    for (n <- Seq(0, 31, 33)) {
      val bad = new Array[Byte](n)
      make(chain = bad) shouldBe Left(WrongDigestLength("chain-domain-id", 32, n))
      make(tid = bad) shouldBe Left(WrongDigestLength("transition-id", 32, n))
      active(stubRuntime(bad), 1) shouldBe Left(WrongDigestLength("runtime-profile-id", 32, n))
      quarantined(bad) shouldBe Left(WrongDigestLength("quarantined-profile-id", 32, n))
    }
    for (i <- 0 until 32) {
      def key(n: Int) = {
        val bytes = new Array[Byte](32)
        bytes(i) = n.toByte
        bytes
      }
      val Right(a) = active(stubRuntime(key(0x7f)), 1)
      val Right(q) = quarantined(key(0x80))
      val Right(snap) = snapshot(id, 2, id, HistoricalBlockValidation, 1, Vector(a, q))
      snap.lookup(key(0x7f)) shouldBe Some(a)
      snap.lookup(key(0x80)) shouldBe Some(q)
      snap.lookup(key(0x81)) shouldBe None
    }
  }

  test("4.2: the transition count fits exactly in an unsigned 16-bit field") {
    val entries = Vector.tabulate(65536) { i =>
      val id = digest(i >>> 8)
      id(1) = i.toByte
      val Right(entry) = quarantined(id)
      entry
    }
    def make(es: Vector[ProfileEntry]) =
      snapshot(digest(1), 2, digest(2), HistoricalBlockValidation, 1, es)
    make(entries.init).isRight shouldBe true
    make(entries) shouldBe Left(TooManyEntries(65536, 65535))
  }

  test("4.2: snapshot fields reproduce the empty and mixed transition commitments") {
    // The host supplies the authenticated digest. Reconstruct the committed bytes from the view.
    def check(g: Int, dispatch: Int, entries: Vector[ProfileEntry], hex: String): Unit = {
      val commitment = Base16.decode(hex).get
      val Right(snap) = snapshot(digest(0xaa), g, commitment, HistoricalBlockValidation, dispatch, entries)
      val bytes = ByteBuffer.allocate(70 + entries.map(e => if (e.isActive) 37 else 33).sum)
        .order(ByteOrder.LITTLE_ENDIAN)
      bytes.put("Ergo.VerifyStark.Transition".getBytes("US-ASCII")).put(1.toByte)
      bytes.put(snap.chainDomainId).putInt(snap.starkGeneration).putInt(snap.dispatchJit.value)
      bytes.putShort(snap.entries.size.toShort)
      snap.entries.foreach { entry =>
        bytes.put(entry.profileId)
        entry.fixedJitOpt match {
          case Some(price) => bytes.put(1.toByte).putInt(price.value)
          case None        => bytes.put(2.toByte)
        }
      }
      bytes.remaining() shouldBe 0
      commitment(0) = 0
      Base16.encode(snap.transitionId) shouldBe hex
      Blake2b256.hash(bytes.array()) shouldBe snap.transitionId
    }

    check(1, 11, Vector.empty, "c42c6ff522a47b969bd8c003db393fcfe504fb5610e84f9bbd30a563507363b4")
    val Right(a) = active(stubRuntime(digest(0x7f)), 0x05060708)
    val Right(q) = quarantined(digest(0x80))
    check(0x01020304, 0x11223344, Vector(a, q),
      "9f5213d80fee53d3928d1fca49f7f4c524e47ec952a0dafbd5e9470edeced115")
  }

  test("ProverReduction purpose has a distinct stable code") {
    Set(
      HistoricalBlockValidation.code,
      AdmissionValidation.code,
      CandidateConstruction.code,
      ProverReduction.code
    ).size shouldBe 4
  }
}
