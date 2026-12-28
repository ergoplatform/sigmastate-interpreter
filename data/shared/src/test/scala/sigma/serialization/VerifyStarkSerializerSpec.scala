package sigma.serialization

import org.ergoplatform.validation.ValidationRules.{CheckHeaderSizeBit, CheckValidOpCode}
import org.scalatest.matchers.should.Matchers
import org.scalatest.propspec.AnyPropSpec
import scorex.util.encode.Base16
import sigma.VersionContext
import sigma.ast.SCollection.SByteArray
import sigma.ast._
import sigma.exceptions.ConstraintFailed
import sigma.validation.ValidationException

class VerifyStarkSerializerSpec extends AnyPropSpec with Matchers {

  private val chunks = ConcreteCollection[SByteArray](
    Vector(ByteArrayConstant(Array[Byte](1, 2, 3))),
    SByteArray
  ).asInstanceOf[Value[SCollection[SCollection[SByte.type]]]]
  private val payload = ByteArrayConstant(Array[Byte](4, 5))
  private val programId = ByteArrayConstant(Array.fill[Byte](32)(6))
  private val profileId = ByteArrayConstant(Array.fill[Byte](32)(7))
  private val verifyStark = VerifyStark(chunks, payload, programId, profileId)

  private def v4SerializedNodeBytes(): Array[Byte] =
    VersionContext.withVersions(4, 4) {
      ValueSerializer.serialize(verifyStark)
    }

  private val body = Base16.decode(
    "d1b983010e0e030102030e0204050e20" + "06" * 32 + "0e20" + "07" * 32).get

  property("1.1: the v4 wire vector has four ordered children and no extra fields") {
    val wire = Array[Byte](0x0c, 0x52) ++ body
    val codec = ErgoTreeSerializer.DefaultSerializer
    val tree = ErgoTree.withoutSegregation(ErgoTree.defaultHeaderWithVersion(4), verifyStark.toSigmaProp)
    codec.serializeErgoTree(tree) shouldBe wire
    VersionContext.withVersions(4, 4) {
      codec.deserializeErgoTree(wire).toProposition(replaceConstants = false) shouldBe verifyStark.toSigmaProp
    }
  }

  property("1.2.1: check size, activation and the B9 gate for every three-bit version") {
    val codec = ErgoTreeSerializer.DefaultSerializer
    for (activated <- 0 to 7; version <- 0 to 7; sized <- Seq(false, true)) {
      val header = if (sized) Array((8 | version).toByte, body.length.toByte) else Array(version.toByte)
      val wire = header ++ body
      withClue(s"activated=$activated version=$version sized=$sized: ") {
        VersionContext.withVersions(activated.toByte, activated.toByte) {
          def decode() = codec.deserializeErgoTree(wire)
          if (!sized && version != 0) {
            val ex = the[ValidationException] thrownBy decode()
            ex.rule shouldBe CheckHeaderSizeBit
          } else if (activated >= 2 && version > activated) {
            val ex = the[SerializerException] thrownBy decode()
            ex.getCause shouldBe a[IllegalArgumentException]
          } else if (!sized) {
            val ex = the[SerializerException] thrownBy decode()
            val ve = ex.getCause.asInstanceOf[ValidationException]
            ve.rule shouldBe CheckValidOpCode
            ve.args shouldBe Seq(OpCodes.VerifyStarkCode)
          } else if (version < 4) {
            val tree = decode()
            val Left(UnparsedErgoTree(_, ve)) = tree.root
            ve.rule shouldBe CheckValidOpCode
            ve.args shouldBe Seq(OpCodes.VerifyStarkCode)
            codec.serializeErgoTree(tree) shouldBe wire
          } else {
            val tree = decode()
            tree.version shouldBe version
            tree.toProposition(replaceConstants = false) shouldBe verifyStark.toSigmaProp
            codec.serializeErgoTree(tree) shouldBe wire
          }
        }
      }
    }
  }

  property("1.2.1: a single mistyped child fails the whole v4+ wire decode") {
    val children = Vector("83010e0e03010203", "0e020405", "0e20" + "06" * 32, "0e20" + "07" * 32)
    for (version <- 4 to 7; slot <- children.indices) {
      val bad = Base16.decode("d1b9" + children.updated(slot, "0400").mkString).get
      val wire = Array((8 | version).toByte, bad.length.toByte) ++ bad
      withClue(s"version=$version slot=$slot: ") {
        VersionContext.withVersions(version.toByte, version.toByte) {
          an[ConstraintFailed] should be thrownBy ErgoTreeSerializer.DefaultSerializer.deserializeErgoTree(wire)
        }
      }
    }
  }

  property("VerifyStark roundtrips cleanly under ErgoTree v4 with exact raw opcode 0xB9") {
    val bytes = v4SerializedNodeBytes()
    (bytes(0) & 0xff) shouldBe 0xb9

    VersionContext.withVersions(4, 4) {
      ValueSerializer.deserialize(bytes) shouldBe verifyStark
    }

    val v4Tree = ErgoTree.fromProposition(
      ErgoTree.defaultHeaderWithVersion(VersionContext.StarkVerificationVersion),
      verifyStark.toSigmaProp)
    val encodedTree = ErgoTreeSerializer.DefaultSerializer.serializeErgoTree(v4Tree)
    VersionContext.withVersions(4, 4) {
      val decoded = ErgoTreeSerializer.DefaultSerializer.deserializeErgoTree(encodedTree)
      decoded.isRightParsed shouldBe true
      decoded shouldBe v4Tree
      decoded.toProposition(replaceConstants = true) shouldBe verifyStark.toSigmaProp
    }
  }

  property("0xB9 in v0-v3 ValueSerializer throws CheckValidOpCode ValidationException matching pre-EIP nodes") {
    val bytes = v4SerializedNodeBytes()
    (0 to 3).foreach { version =>
      VersionContext.withVersions(3, version.toByte) {
        val ve = the[ValidationException] thrownBy ValueSerializer.deserialize(bytes)
        ve.rule shouldBe CheckValidOpCode
        ve.args shouldBe Seq(OpCodes.VerifyStarkCode)
      }
    }
  }

  property("0xB9 cannot be serialized into v0-v3 ErgoTree versions") {
    (0 to 3).foreach { version =>
      VersionContext.withVersions(3, version.toByte) {
        val ve = the[ValidationException] thrownBy ValueSerializer.serialize(verifyStark)
        ve.rule shouldBe CheckValidOpCode
        ve.args shouldBe Seq(OpCodes.VerifyStarkCode)
      }
    }
  }

  property("0xB9 in a v0 output without size bit throws SerializerException (no unvoted split)") {
    val propBytes = VersionContext.withVersions(4, 4) {
      ValueSerializer.serialize(verifyStark.toSigmaProp)
    }
    // Header 0x00 = v0, no size bit, no constant segregation.
    val v0NoSizeBytes = Array[Byte](0x00) ++ propBytes

    VersionContext.withVersions(3, 0) {
      val ex = the[SerializerException] thrownBy
        ErgoTreeSerializer.DefaultSerializer.deserializeErgoTree(v0NoSizeBytes)
      ex.getCause shouldBe a[ValidationException]
      val ve = ex.getCause.asInstanceOf[ValidationException]
      ve.rule shouldBe CheckValidOpCode
      ve.args shouldBe Seq(OpCodes.VerifyStarkCode)
    }
  }

  property("0xB9 in a v1-v3 output with size bit yields UnparsedErgoTree matching pre-EIP nodes") {
    val propBytes = VersionContext.withVersions(4, 4) {
      ValueSerializer.serialize(verifyStark.toSigmaProp)
    }
    (1 to 3).foreach { version =>
      val header = (ErgoTree.SizeFlag | version.toByte).toByte
      val w = SigmaSerializer.startWriter()
      w.put(header)
      w.putUInt(propBytes.length.toLong)
      w.putBytes(propBytes)
      val encoded = w.toBytes

      VersionContext.withVersions(3, version.toByte) {
        val decoded = ErgoTreeSerializer.DefaultSerializer.deserializeErgoTree(encoded)
        decoded.isRightParsed shouldBe false
        val Left(UnparsedErgoTree(_, ve)) = decoded.root
        ve.rule shouldBe CheckValidOpCode
        ve.args shouldBe Seq(OpCodes.VerifyStarkCode)
      }
    }
  }

  property("v4 VerifyStark ErgoTree deserializes under default VersionContext(1, 1) for UTXO state loads") {
    val v4Tree = ErgoTree.fromProposition(
      ErgoTree.defaultHeaderWithVersion(VersionContext.StarkVerificationVersion),
      verifyStark.toSigmaProp)
    val encoded = ErgoTreeSerializer.DefaultSerializer.serializeErgoTree(v4Tree)

    // UtxoStateReader / DigestState load serialized boxes under default VersionContext(1, 1).
    VersionContext.withVersions(1, 1) {
      val decoded = ErgoTreeSerializer.DefaultSerializer.deserializeErgoTree(encoded)
      decoded.isRightParsed shouldBe true
      decoded shouldBe v4Tree
    }
  }

  property("ill-typed 0xB9 operands in a v4 ErgoTree fail deserialization with ConstraintFailed (non-soft-forkable)") {
    val wBody = SigmaSerializer.startWriter()
    wBody.put(OpCodes.BoolToSigmaPropCode)
    wBody.put(OpCodes.VerifyStarkCode)
    // Four IntConstants instead of (Coll[Coll[Byte]], Coll[Byte], Coll[Byte], Coll[Byte]).
    var i = 0
    while (i < 4) {
      ValueSerializer.serialize(IntConstant(i), wBody)
      i += 1
    }
    val propBytes = wBody.toBytes

    val header = (ErgoTree.SizeFlag | VersionContext.StarkVerificationVersion).toByte
    val w = SigmaSerializer.startWriter()
    w.put(header)
    w.putUInt(propBytes.length.toLong)
    w.putBytes(propBytes)
    val encoded = w.toBytes

    Seq((4.toByte, 4.toByte), (1.toByte, 1.toByte)).foreach { case (act, tree) =>
      VersionContext.withVersions(act, tree) {
        an[ConstraintFailed] should be thrownBy
          ErgoTreeSerializer.DefaultSerializer.deserializeErgoTree(encoded)
      }
    }
  }
}
