package sigma.serialization

import org.ergoplatform.{ErgoBox, ErgoBoxCandidate}
import org.ergoplatform.validation.ValidationRules.{CheckDeserializedScriptIsSigmaProp, CheckHeaderSizeBit}
import sigma.{Colls, Environment, SigmaProp, VersionContext}
import sigma.ast._
import sigma.ast.syntax.SigmaPropValue
import sigma.data.{CBigInt, Digest32Coll}
import sigma.util.Extensions.SigmaPropOps
import sigma.validation.ValidationException
import ErgoTree.EmptyConstants
import ErgoTree.HeaderType
import scorex.crypto.hash.Sha256
import scorex.util.encode.Base16
import sigma.compiler.ir.IRContext
import sigma.eval.Extensions.SigmaBooleanOps
import sigmastate._
import sigmastate.helpers.CompilerTestingCommons
import sigma.serialization.ErgoTreeSerializer.DefaultSerializer

import java.math.BigInteger
import scala.collection.mutable.ArrayBuffer
import scala.util.{Random, Try}

class ErgoTreeSerializerSpecification extends SerializationSpecification
  with CompilerTestingCommons with CompilerCrossVersionProps {

  implicit lazy val IR: TestingIRContext = new TestingIRContext {
    beginPass(noConstPropagationPass)
  }



  private def extractConstants(prop: SigmaPropValue)(implicit IR: IRContext): Seq[ErgoTree] = {
    import ErgoTree._
    val env = Map[String, Any]()
    val res = compiler.compileTyped(env, prop)
    checkCompilerResult(res)
    val calcF = res.compiledGraph
    val constantsStore = new ConstantStore()
    val outExpr = IR.buildTree(calcF, Some(constantsStore))
    val constants = constantsStore.getAll
    val trees = if (constants.isEmpty) {
      Seq(ErgoTree(ergoTreeHeaderInTests, constants, outExpr))
    } else {
      Seq(
        ErgoTree(setConstantSegregation(ergoTreeHeaderInTests), constants, outExpr),
        ErgoTree(ergoTreeHeaderInTests, EmptyConstants, prop)
      )
    }
    trees
  }

  property("(de)serialization round trip using treeBytes()") {
    val exprs = Seq(
      EQ(Plus(10.toByte, 20.toByte), ByteConstant(30)).toSigmaProp,
      EQ(Plus(10.toShort, 20.toShort), ShortConstant(30)).toSigmaProp,
      EQ(Plus(10, 20), IntConstant(30)).toSigmaProp,
      EQ(Plus(CBigInt(BigInteger.valueOf(10L)), BigIntConstant(20L)), BigIntConstant(30L)).toSigmaProp
    )
    exprs.foreach { expr =>
      extractConstants(expr).foreach { ergoTree =>
        val bytes = DefaultSerializer.serializeErgoTree(ergoTree)
        val (_, _, deserializedConstants, treeBytes) = DefaultSerializer
          .deserializeHeaderWithTreeBytes(SigmaSerializer.startReader(bytes))
        deserializedConstants shouldEqual ergoTree.constants
        val r = SigmaSerializer.startReader(
          treeBytes,
          new ConstantStore(deserializedConstants),
          resolvePlaceholdersToConstants = true)
        val deserializedTree = ValueSerializer.deserialize(r)
        deserializedTree shouldEqual expr
      }
    }
  }

  property("Constant extraction via compiler pass: (de)serialization round trip") {
    val prop = EQ(Plus(10, 20), IntConstant(30)).toSigmaProp
    extractConstants(prop).foreach { ergoTree =>
      val bytes = DefaultSerializer.serializeErgoTree(ergoTree)
      val deserializedTree = DefaultSerializer.deserializeErgoTree(bytes)
      deserializedTree shouldEqual ergoTree
    }
  }

  property("failed type check on tree deserialization") {
    forAll(numExprTreeNodeGen) { numProp =>
      val prop = numProp.asInstanceOf[SigmaPropValue] // this typecast doesn't check the actual type
      extractConstants(prop).foreach { ergoTree =>
        val bytes = DefaultSerializer.serializeErgoTree(ergoTree)

        if (ergoTreeVersionInTests == 0) {
          assertExceptionThrown(
            DefaultSerializer.deserializeErgoTree(bytes),
            rootCauseLike[SerializerException]("Failed deserialization, expected deserialized script to have type SigmaProp;"))
        } else {
          val tree = DefaultSerializer.deserializeErgoTree(bytes)
          tree.root match {
            case Left(UnparsedErgoTree(unparsedBytes,
                ValidationException(_, CheckDeserializedScriptIsSigmaProp, _, Some(cause)))) =>
              unparsedBytes shouldBe bytes
              rootCauseLike[SerializerException](
                "Failed deserialization, expected deserialized script to have type SigmaProp;")
                .apply(cause) shouldBe true
            case _ => fail()
          }
        }
      }
    }
  }

  property("Constant extraction during serialization: (de)serialization round trip") {
    val tree = mkTestErgoTree(EQ(Plus(10, 20), IntConstant(30)).toSigmaProp)
    val bytes = DefaultSerializer.serializeErgoTree(tree)
    val (_, _, deserializedConstants, _) = DefaultSerializer.
      deserializeHeaderWithTreeBytes(SigmaSerializer.startReader(bytes))
    deserializedConstants.length shouldBe 3
    val deserializedTree = DefaultSerializer.deserializeErgoTree(bytes)
    deserializedTree shouldEqual tree
  }

  property("tree with placeholders bytes should be equal if only constants are different") {
    val tree1 = mkTestErgoTree(EQ(Plus(10, 20), IntConstant(30)).toSigmaProp)
    val tree2 = mkTestErgoTree(EQ(Plus(30, 40), IntConstant(70)).toSigmaProp)
    val bytes1 = DefaultSerializer.serializeErgoTree(tree1)
    val bytes2 = DefaultSerializer.serializeErgoTree(tree2)
    val (_, _, _, treeBytes1) = DefaultSerializer
      .deserializeHeaderWithTreeBytes(SigmaSerializer.startReader(bytes1))
    val (_, _, _, treeBytes2) = DefaultSerializer
      .deserializeHeaderWithTreeBytes(SigmaSerializer.startReader(bytes2))
    treeBytes1 shouldEqual treeBytes2
  }

  property("(de)serialize round trip") {
    // increased minimum number of successes
    // for better coverage of all possible combinations (with/without constants, segregation option, etc.)
    forAll(ergoTreeGen, minSuccessful(500)) { tree: ErgoTree =>
      val bytes = DefaultSerializer.serializeErgoTree(tree)
      val deserializedTree = DefaultSerializer.deserializeErgoTree(bytes)
      deserializedTree shouldEqual tree
    }
  }

  // JVM only: in the JS test build a negative array length is a fatal error, which Try does not catch
  if (Environment.current.isJVM) property("100000 deterministic tree vectors preserve the accepted set") {
    val random = new Random(42)
    val accepted = ArrayBuffer.empty[String]
    var rejected = 0
    (1 to 100000).foreach { _ =>
      val bytes = Array.fill[Byte](random.nextInt(301))(random.nextInt(256).toByte)
      val outcome = VersionContext.withVersions(3, 3) {
        Try(DefaultSerializer.deserializeErgoTree(bytes))
      }
      if (outcome.isSuccess) accepted += Base16.encode(bytes) else rejected += 1
    }

    accepted.size shouldBe 6673
    rejected shouldBe 93327
    val digest = Sha256.hash(accepted.sorted.mkString("\n").getBytes("UTF-8"))
    Base16.encode(digest) shouldBe "338011cf4381641b2b5dd3d9396b16dee06473cc97bdc0bef740aad4eac2c9be"
  }

  property("size flag rejects tree parsing beyond declared body") {
    val creationHeight = 1944319
    val realTokenId = Digest32Coll @@ Colls.fromArray(
      Base16.decode("9a0e22d7239b1b32fe9c8a5d9ffdd6983c43859b4854ddd88852e03a75a1e381").get)
    val fakeTokenId = Array.fill[Byte](32)(0xaa.toByte)
    val rawTree = Array[Byte](0x09, 0x04, 0xd1.toByte, 0x94.toByte, 0x0e, 0x05)

    val forgedTailWriter = SigmaSerializer.startWriter()
    forgedTailWriter.putUInt(creationHeight)
    forgedTailWriter.putUByte(1)
    forgedTailWriter.putBytes(fakeTokenId)
    forgedTailWriter.putULong(Long.MaxValue)
    forgedTailWriter.putUByte(0)

    val candidateWriter = SigmaSerializer.startWriter()
    candidateWriter.putULong(1000000000L)
    candidateWriter.putBytes(rawTree)
    candidateWriter.putUInt(creationHeight)
    candidateWriter.putUByte(1)
    candidateWriter.putUInt(0)
    candidateWriter.putULong(250L)
    candidateWriter.putUByte(1)
    candidateWriter.putValue(ByteArrayConstant(Colls.fromArray(forgedTailWriter.toBytes)))

    assertExceptionThrown(
      VersionContext.withVersions(3, 3) {
        val reader = SigmaSerializer.startReader(candidateWriter.toBytes)
        ErgoBoxCandidate.serializer.parseBodyWithIndexedDigests(Array(realTokenId), reader)
      },
      {
        case se: SerializerException => se.message.contains("declared size")
        case _ => false
      }
    )
  }

  property("size flag rejects unread bytes after parsed tree") {
    VersionContext.withVersions(3, 3) {
      val tree = ErgoTree.withSegregation(
        ErgoTree.setSizeBit(ErgoTree.ZeroHeader),
        EQ(IntConstant(10), IntConstant(20)).toSigmaProp)
      val serialized = DefaultSerializer.serializeErgoTree(tree)
      val reader = SigmaSerializer.startReader(serialized)
      val header = reader.getByte()
      val bodySize = reader.getUInt()
      val body = reader.getBytes(bodySize.toInt)

      val malformedWriter = SigmaSerializer.startWriter()
      malformedWriter.put(header)
      malformedWriter.putUInt(bodySize + 1)
      malformedWriter.putBytes(body)
      malformedWriter.put(0)

      assertExceptionThrown(
        DefaultSerializer.deserializeErgoTree(malformedWriter.toBytes),
        {
          case se: SerializerException => se.message.contains("does not match declared size")
          case _ => false
        }
      )
    }
  }

  property("oversized tuple type fails with SerializerException") {
    val n = 128
    val body = Array[Byte](0x60, n.toByte) ++
      Array.fill[Byte](n - 1)(0x04) ++ Array[Byte](0x07) ++
      Array.fill[Byte](n - 1)(0x02) ++ Array[Byte](0x02) ++ Array.fill[Byte](32)(0xff.toByte)
    val writer = SigmaSerializer.startWriter()
    writer.put(0x08)
    writer.putUInt(body.length)
    writer.putBytes(body)

    assertExceptionThrown(
      VersionContext.withVersions(3, 3) {
        DefaultSerializer.deserializeErgoTree(writer.toBytes)
      },
      {
        case se: SerializerException => se.message.contains("expanded size 129")
        case _ => false
      }
    )
  }

  property("constructed type depth fails with SerializerException") {
    val bytes = Base16.decode("082c860218181818181804000702ffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff").get
    assertExceptionThrown(
      VersionContext.withVersions(3, 3) {
        DefaultSerializer.deserializeErgoTree(bytes)
      },
      {
        case se: SerializerException => se.message.contains("depth 11")
        case _ => false
      }
    )
  }

  property("historical invalid sigma prop tree keeps its declared bytes") {
    val bytes = Base16.decode("cd07021a8e6f59fd4a").get
    val parsed = VersionContext.withVersions(1, 1) {
      DefaultSerializer.deserializeErgoTree(bytes)
    }
    parsed.root.isLeft shouldBe true
    parsed.bytes shouldEqual bytes
    DefaultSerializer.serializeErgoTree(parsed) shouldEqual bytes
  }

  property("historical invalid sigma prop tree preserves following box fields") {
    val writer = SigmaSerializer.startWriter()
    writer.putULong(1000000L)
    writer.putBytes(Base16.decode("cd07021a8e6f59fd4a").get)
    writer.putUInt(545682)
    writer.putUByte(0)
    writer.putUByte(0)
    val bytes = writer.toBytes
    val reader = SigmaSerializer.startReader(bytes)
    val candidate = VersionContext.withVersions(1, 1) {
      ErgoBoxCandidate.serializer.parse(reader)
    }
    candidate.ergoTree.root.isLeft shouldBe true
    candidate.creationHeight shouldBe 545682
    reader.remaining shouldBe 0
    ErgoBoxCandidate.serializer.toBytes(candidate) shouldEqual bytes
  }

  property("invalid declared size restores reader's positionLimit") {
    val writer = SigmaSerializer.startWriter()
    writer.put(0x09)
    writer.putUInt(Int.MaxValue.toLong + 1)
    val r = SigmaSerializer.startReader(writer.toBytes)
    r.positionLimit = 17
    assertExceptionThrown(
      DefaultSerializer.deserializeErgoTree(r, SigmaSerializer.MaxPropositionSize),
      {
        case _: SerializerException => true
        case _ => false
      }
    )
    r.positionLimit shouldBe 17
  }

  property("box parsing restores reader's positionLimit after an invalid tree") {
    val writer = SigmaSerializer.startWriter()
    writer.putULong(1000000000L)
    writer.put(0x09)
    writer.putUInt(Int.MaxValue.toLong + 1)
    val r = SigmaSerializer.startReader(writer.toBytes)
    val previousLimit = r.positionLimit
    assertExceptionThrown(
      ErgoBoxCandidate.serializer.parse(r),
      {
        case _: SerializerException => true
        case _ => false
      }
    )
    r.positionLimit shouldBe previousLimit
  }

  property("early header validation restores reader's positionLimit") {
    val r = SigmaSerializer.startReader(Array[Byte](0x01))
    r.positionLimit = 17
    assertExceptionThrown(
      DefaultSerializer.deserializeErgoTree(r, SigmaSerializer.MaxPropositionSize),
      {
        case ve: ValidationException => ve.rule == CheckHeaderSizeBit
        case _ => false
      }
    )
    r.positionLimit shouldBe 17
  }

  property("invalid token digest index restores reader's positionLimit") {
    val tree = mkTestErgoTree(EQ(Plus(10, 20), IntConstant(30)).toSigmaProp)
    val writer = SigmaSerializer.startWriter()
    writer.putULong(1000000000L)
    writer.putBytes(DefaultSerializer.serializeErgoTree(tree))
    writer.putUInt(1)
    writer.putUByte(1)
    writer.putUInt(1)
    val r = SigmaSerializer.startReader(writer.toBytes)
    val previousLimit = r.positionLimit
    val tokenId = Digest32Coll @@ Colls.fromArray(Array.fill[Byte](32)(0x01))
    assertExceptionThrown(
      ErgoBoxCandidate.serializer.parseBodyWithIndexedDigests(Array(tokenId), r),
      {
        case _: RuntimeException => true
        case _ => false
      }
    )
    r.positionLimit shouldBe previousLimit
  }

  property("invalid register type restores reader's positionLimit") {
    val tree = mkTestErgoTree(EQ(Plus(10, 20), IntConstant(30)).toSigmaProp)
    val parseVersion = math.max(VersionContext.V6SoftForkVersion, tree.version).toByte
    val writer = SigmaSerializer.startWriter()
    writer.putULong(1000000000L)
    writer.putBytes(DefaultSerializer.serializeErgoTree(tree))
    writer.putUInt(1)
    writer.putUByte(0)
    writer.putUByte(1)
    VersionContext.withVersions(parseVersion, parseVersion) {
      writer.putValue(UnsignedBigIntConstant(new BigInteger("2")))
    }
    val r = SigmaSerializer.startReader(writer.toBytes)
    val previousLimit = r.positionLimit
    VersionContext.withVersions(parseVersion, parseVersion) {
      assertExceptionThrown(
        ErgoBoxCandidate.serializer.parse(r),
        {
          case _: ValidationException => true
          case _ => false
        }
      )
    }
    r.positionLimit shouldBe previousLimit
  }

  property("reader remains usable after invalid declared size") {
    val expected = mkTestErgoTree(EQ(Plus(10, 20), IntConstant(30)).toSigmaProp)
    val writer = SigmaSerializer.startWriter()
    writer.put(0x09)
    writer.putUInt(Int.MaxValue.toLong + 1)
    writer.putBytes(DefaultSerializer.serializeErgoTree(expected))
    val r = SigmaSerializer.startReader(writer.toBytes)
    r.positionLimit = 10000
    assertExceptionThrown(
      DefaultSerializer.deserializeErgoTree(r, SigmaSerializer.MaxPropositionSize),
      {
        case _: SerializerException => true
        case _ => false
      }
    )
    DefaultSerializer.deserializeErgoTree(r, SigmaSerializer.MaxPropositionSize) shouldEqual expected
    r.positionLimit shouldBe 10000
  }

  property("max ergo tree byte size check") {
    val tree = mkTestErgoTree(EQ(Plus(10, 20), IntConstant(30)).toSigmaProp)
    val r = SigmaSerializer.startReader(DefaultSerializer.serializeErgoTree(tree))
    if (ergoTreeVersionInTests == 0) {
      assertExceptionThrown({
        DefaultSerializer.deserializeErgoTree(r, 1)
      }, {
        case e: SerializerException => rootCause(e).isInstanceOf[ReaderPositionLimitExceeded]
      })
    } else {
      val tree = DefaultSerializer.deserializeErgoTree(r, 1)
      tree.root match {
        case Left(UnparsedErgoTree(_, ve: ValidationException)) =>
          rootCauseLike[ReaderPositionLimitExceeded]().apply(ve.cause.get) shouldBe true
        case _ => fail()
      }
    }
  }

  property("restore reader's positionLimit") {
    val tree = mkTestErgoTree(EQ(Plus(10, 20), IntConstant(30)).toSigmaProp)
    val r = SigmaSerializer.startReader(DefaultSerializer.serializeErgoTree(tree))
    r.positionLimit = 1
    DefaultSerializer.deserializeErgoTree(r, SigmaSerializer.MaxPropositionSize) shouldEqual tree
    r.positionLimit shouldBe 1
  }

  property("should compute hasDeserialize during parsing") {
    val const = IntConstant(10)
    val dc = DeserializeContext(1.toByte, SInt)
    val dr = DeserializeRegister(ErgoBox.R4, SInt)

    val samples = Table(("exp", "hasDeserialize"),
      const -> false,
      dc -> true,
      dr -> true,
      Plus(Plus(const, dc), dr) -> true,
      Plus(Plus(const, const), const) -> false
    )

    forAll(samples) { (exp, hasDeserialize) =>
      val t = new ErgoTree(
        HeaderType @@ 16.toByte,
        Array(IntConstant(1)),
        Right(BoolToSigmaProp(EQ(ConstantPlaceholder(0, SInt), exp)))
      )
      t._hasDeserialize shouldBe None

      val parsedTree = ErgoTreeSerializer.DefaultSerializer.deserializeErgoTree(t.bytes)
      parsedTree shouldBe t
      parsedTree._hasDeserialize.isDefined shouldBe true
      parsedTree.hasDeserialize shouldBe hasDeserialize
    }
  }

  property("getPositionsBackref") {
    def test(positions: Array[Int], expected: Array[Int]) = {
      val backrefs = ErgoTreeSerializer.DefaultSerializer.getPositionsBackref(positions, expected.length)
      backrefs shouldBe expected
    }

    test(positions = Array(), expected = Array()) // no positions, no constants
    test(positions = Array(), expected = Array(-1)) // no positions, 1 constant
    test(positions = Array(0), expected = Array())  // 1 position, no constants
    test(positions = Array(1), expected = Array(-1)) // 1 position, but out of range
    test(positions = Array(0), expected = Array(0))  // 1 position, 1 constant
    test(positions = Array(-1), expected = Array())  // 1 invalid (out of range) position, no constants
    test(positions = Array(-2), expected = Array(-1))  // 1 invalid position, 1 constants

    test(positions = Array(0, 0), expected = Array(0))  // duplicate positions, 1 constant
    test(positions = Array(-1, 0), expected = Array(1))  // invalid positions ignored
    test(positions = Array(-1, 0, 0), expected = Array(1))  // only first of the duplicates used
     
    test(positions = Array(), expected = Array(-1, -1, -1, -1, -1))  // no positions => no backrefs

    test(positions = Array(1, 2), expected = Array(-1, 0, 1, -1, -1))
    test(positions = Array(1, 2, 4), expected = Array(-1, 0, 1, -1, 2))
  }

  property("SigmaProp.propBytes vs ErgoTree.serializer equivalence") {
    forAll(MinSuccessful(100)) { sp: SigmaProp =>
      val propBytes = sp.propBytes
      val ergoTree = new ErgoTree(ErgoTree.DefaultHeader, EmptyConstants, Right(sp.toSigmaBoolean.toSigmaPropValue), null, None, None)
      val treeBytes = DefaultSerializer.serializeErgoTree(ergoTree)
      treeBytes shouldBe propBytes.toArray
    }
  }

  property("v3 tree with upcast") {
    val treeBytes = Base16.decode("0b15ea02e4dc650cfe020300020008b20e020102020100").get

    VersionContext.withVersions(3, 3) {
      val tree = DefaultSerializer.deserializeErgoTree(treeBytes)
      val treeBytes2 = DefaultSerializer.serializeErgoTree(tree)

      treeBytes.sameElements(treeBytes2) shouldBe true
    }
  }

}
