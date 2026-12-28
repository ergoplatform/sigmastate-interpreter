package sigma.stark

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

class ErgoStarkStatementSpec extends AnyFunSuite with Matchers {

  private def digest(seed: Int): Array[Byte] =
    Array.tabulate[Byte](ErgoStarkStatement.DigestBytes)(i => ((seed + i) & 0xff).toByte)

  test("builds exact 159-byte prefix ending with little-endian payload length, followed by payload") {
    val chain = digest(0x10)
    val profile = digest(0x30)
    val program = digest(0x50)
    val contract = digest(0x70)
    val payload = Array[Byte](0xde.toByte, 0xad.toByte, 0xbe.toByte, 0xef.toByte, 0x42)

    val Right(statement) = ErgoStarkStatement.build(chain, profile, program, contract, payload)
    statement.length shouldBe ErgoStarkStatement.StatementPrefixBytes + payload.length

    new String(statement.slice(0, 26), "US-ASCII") shouldBe "Ergo.VerifyStark.Statement"
    statement(26) shouldBe 0x01.toByte
    statement.slice(27, 59) shouldBe chain
    statement.slice(59, 91) shouldBe profile
    statement.slice(91, 123) shouldBe program
    statement.slice(123, 155) shouldBe contract
    statement.slice(155, 159) shouldBe Array[Byte](5, 0, 0, 0)
    statement.slice(159, 164) shouldBe payload
  }

  test("2.1: empty and multibyte payload lengths start at offset 155") {
    val d = digest(1)
    for (n <- Seq(0, 0x0102, 0x010203)) {
      val payload = Array.tabulate[Byte](n)(_.toByte)
      val Right(bytes) = ErgoStarkStatement.build(d, d, d, d, payload, n)
      bytes.length shouldBe 159 + n
      bytes.slice(155, 159) shouldBe Array[Byte](n.toByte, (n >> 8).toByte, (n >> 16).toByte, 0)
      bytes.drop(159) shouldBe payload
    }
    // The host builder can also set the high byte without a wire collection.
    val Right(wide) = ErgoStarkStatement.build(d, d, d, d, new Array[Byte](1 << 24))
    wide.slice(155, 159) shouldBe Array[Byte](0, 0, 0, 1)
  }

  test("2.1: digest widths and the largest representable statement length") {
    import ErgoStarkStatement._
    val fields = Vector("chain-domain-id", "profile-id", "program-id", "contract-id")
    for (i <- fields.indices; n <- Seq(0, 31, 33)) {
      val ids = Vector.fill(4)(digest(1)).updated(i, new Array[Byte](n))
      build(ids(0), ids(1), ids(2), ids(3), Array.emptyByteArray) shouldBe
        Left(WrongDigestLength(fields(i), 32, n))
    }
    val d = digest(1)
    val limit = Int.MaxValue - 159
    build(d, d, d, d, Array.emptyByteArray, limit).isRight shouldBe true
    build(d, d, d, d, Array.emptyByteArray, limit + 1) shouldBe Left(InvalidPayloadMaximum(limit + 1))
  }

  test("rejects null inputs, wrong digest lengths, and oversized payloads") {
    val d = digest(1)
    val empty = Array.emptyByteArray

    ErgoStarkStatement.build(null, d, d, d, empty) shouldBe Left(ErgoStarkStatement.NullInput("chain-domain-id"))
    ErgoStarkStatement.build(d, null, d, d, empty) shouldBe Left(ErgoStarkStatement.NullInput("profile-id"))
    ErgoStarkStatement.build(d, d, null, d, empty) shouldBe Left(ErgoStarkStatement.NullInput("program-id"))
    ErgoStarkStatement.build(d, d, d, null, empty) shouldBe Left(ErgoStarkStatement.NullInput("contract-id"))
    ErgoStarkStatement.build(d, d, d, d, null) shouldBe Left(ErgoStarkStatement.NullInput("application-payload"))

    ErgoStarkStatement.build(new Array[Byte](31), d, d, d, empty) shouldBe
      Left(ErgoStarkStatement.WrongDigestLength("chain-domain-id", 32, 31))
    ErgoStarkStatement.build(d, d, d, d, new Array[Byte](17), maxApplicationPayloadBytes = 16) shouldBe
      Left(ErgoStarkStatement.ApplicationPayloadTooLarge(17, 16))
    ErgoStarkStatement.build(d, d, d, d, empty, maxApplicationPayloadBytes = -1) shouldBe
      Left(ErgoStarkStatement.InvalidPayloadMaximum(-1))
  }
}
