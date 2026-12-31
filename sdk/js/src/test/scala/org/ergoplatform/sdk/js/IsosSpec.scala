package org.ergoplatform.sdk.js

import org.ergoplatform.ErgoBox.{AdditionalRegisters, BoxId, TokenId}
import org.ergoplatform._
import org.ergoplatform.sdk.ExtendedInputBox
import org.ergoplatform.sdk.wallet.protocol.context.BlockchainStateContext
import org.scalacheck.Arbitrary
import sigma.ast.{Constant, EvaluatedValue, IntConstant, SType}
import sigma.data.Iso
import sigma.interpreter.{ContextExtension, ProverResult, SigmaMap}
import sigma.js.AvlTree
import sigma.{Coll, GroupElement}
import sigma.data.js.{Isos => DataIsos}
import sigmastate.fleetSdkCommon.{distEsmTypesCommonMod => commonMod}

import scala.scalajs.js

class IsosSpec extends IsosSpecBase with sdk.generators.ObjectGenerators {

  override implicit val generatorDrivenConfig: PropertyCheckConfiguration = PropertyCheckConfiguration(minSuccessful = 30)

  property("Iso.isoStringToArray") {
    forAll() { (bytes: Array[Byte]) =>
      roundtrip(Iso.isoStringToArray)(bytes)
    }
  }

  property("Iso.isoStringToColl") {
    forAll() { (bytes: Coll[Byte]) =>
      roundtrip(Iso.isoStringToColl)(bytes)
    }
  }

  property("Iso.isoStringToGroupElement") {
    forAll() { (bytes: GroupElement) =>
      roundtrip(DataIsos.isoStringToGroupElement)(bytes)
    }
  }

  property("Iso.isoBoxId") {
    forAll(boxIdGen) { (id: BoxId) =>
      roundtrip(DataIsos.isoBoxId)(id)
    }
  }

  property("Iso.isoHexStringToConstant") {
    forAll(constantGen, MinSuccessful(100)) { (c: Constant[SType]) =>
      roundtrip(DataIsos.isoHexStringToConstant)(c)
    }
  }

  property("Iso.avlTree") {
    forAll { (c: sigma.AvlTree) =>
      roundtrip(AvlTree.isoAvlTree)(c)
    }
  }

  property("Iso.isoHeader") {
    forAll { (c: sigma.Header) =>
      roundtrip(Isos.isoHeader)(c)
    }
  }

  property("Iso.isoPreHeader") {
    forAll { (c: sigma.PreHeader) =>
      roundtrip(Isos.isoPreHeader)(c)
    }
  }

  property("Iso.isoBlockchainStateContext") {
    forAll(blockchainStateContextGen) { (c: BlockchainStateContext) =>
      roundtrip(Isos.isoBlockchainStateContext)(c)
    }
  }

  property("Iso.isoContextExtension") {
    forAll { (c: ContextExtension) =>
      roundtrip(Isos.isoContextExtension)(c)
    }
  }

  property("Iso.isoContextExtension from returns a plain Fleet object that JSON.stringify serializes") {
    val ext = ContextExtension(SigmaMap(Map[Byte, EvaluatedValue[SType]](
      0.toByte -> IntConstant(0),
      1.toByte -> IntConstant(0)
    )))
    val jsObj = Isos.isoContextExtension.from(ext)
    jsObj.asInstanceOf[js.Any].isInstanceOf[js.Map[_, _]] shouldBe false
    js.JSON.stringify(jsObj) shouldBe """{"0":"0400","1":"0400"}"""

    val signedInput = Input(
      boxIdGen.sample.get,
      ProverResult(Array.emptyByteArray, ext)
    )
    val signedInputJson = js.JSON.stringify(Isos.isoSignedInput.from(signedInput))
    signedInputJson should include(""""extension":{"0":"0400","1":"0400"}""")
  }

  property("Iso.isoContextExtension to accepts native JS Map and preserves insertion order") {
    val jsMap = new sigmastate.std.global.Map[Double, commonMod.HexString]()
    jsMap.set(3.0, DataIsos.isoHexStringToConstant.from(IntConstant(3)))
    jsMap.set(1.0, DataIsos.isoHexStringToConstant.from(IntConstant(1)))
    jsMap.set(2.0, DataIsos.isoHexStringToConstant.from(IntConstant(2)))

    val restored = Isos.isoContextExtension.to(jsMap.asInstanceOf[sigmastate.fleetSdkCommon.distEsmTypesContextExtensionMod.ContextExtension])
    restored.values.iterator.toList.map(_._1) shouldBe Seq[Byte](3, 1, 2)
  }

  property("Iso.isoContextExtension round-trip preserves large-map traversal order") {
    val ext = ContextExtension(SigmaMap(Map[Byte, EvaluatedValue[SType]](
      10.toByte -> IntConstant(10),
      20.toByte -> IntConstant(20),
      30.toByte -> IntConstant(30),
      40.toByte -> IntConstant(40),
      50.toByte -> IntConstant(50)
    )))
    val jsObj = Isos.isoContextExtension.from(ext)
    val restored = Isos.isoContextExtension.to(jsObj)
    restored shouldBe ext
    restored.values.iterator.toList.map(_._1) shouldBe Seq[Byte](10, 20, 50, 40, 30)
  }

  property("Iso.isoContextExtension round-trip for small maps preserves content") {
    val ext = ContextExtension(SigmaMap(Map[Byte, EvaluatedValue[SType]](
      73.toByte -> IntConstant(73),
      35.toByte -> IntConstant(35),
      31.toByte -> IntConstant(31),
      0.toByte -> IntConstant(0)
    )))
    val restored = Isos.isoContextExtension.to(Isos.isoContextExtension.from(ext))
    restored shouldBe ext
  }

  property("Iso.isoProverResult") {
    forAll { (c: ProverResult) =>
      roundtrip(Isos.isoProverResult)(c)
    }
  }

  property("Iso.isoUnsignedInput") {
    forAll { (c: UnsignedInput) =>
      roundtrip(Isos.isoUnsignedInput)(c)
    }
  }

  property("Iso.isoSignedInput") {
    forAll { (c: Input) =>
      roundtrip(Isos.isoSignedInput)(c)
    }
  }

  property("Iso.isoDataInput") {
    forAll { (c: DataInput) =>
      roundtrip(Isos.isoDataInput)(c)
    }
  }

  property("Iso.isoBigInt") {
    forAll { (c: sigma.BigInt) =>
      roundtrip(sigma.js.Isos.isoBigInt)(c)
    }
  }

  property("Iso.isoBigIntToLong") {
    forAll { (c: Long) =>
      roundtrip(sigma.js.Isos.isoBigIntToLong)(c)
    }
  }

  property("Iso.isoAmount") {
    forAll { (c: Long) =>
      roundtrip(DataIsos.isoAmount)(c)
      DataIsos.isoAmount.to(js.BigInt(c.toString)) shouldBe c
    }
  }

  property("Iso.isoAmount rejects amounts outside of the Long range") {
    val amounts = Seq("9223372036854775808", "-9223372036854775809", "18446744073709551621")
    amounts.foreach { amount =>
      an[NumberFormatException] should be thrownBy DataIsos.isoAmount.to(amount)
      an[NumberFormatException] should be thrownBy DataIsos.isoAmount.to(js.BigInt(amount))
    }
  }

  property("Iso.isoToken") {
    forAll(tokenIdGen, Arbitrary.arbLong.arbitrary) { (id: TokenId, amount: Long) =>
      roundtrip(DataIsos.isoToken)((id, amount))
    }
  }

  property("Iso.isoTokenArray") {
    forAll(ergoBoxTokens(tokensGen.sample.get)) { tokens =>
      roundtrip(DataIsos.isoTokenArray)(tokens)
    }
  }

  property("Iso.isoUndefOr") {
    forAll { opt: Option[Long] =>
      roundtrip(sigma.js.Isos.isoUndefOr(Iso.identityIso[Long]))(opt)
    }
  }

  property("Iso.isoNonMandatoryRegisters") {
    forAll(additionalRegistersGen) { (x: AdditionalRegisters) =>
      roundtrip(DataIsos.isoNonMandatoryRegisters)(x)
    }
  }

  property("Iso.isoBoxCandidate") {
    forAll { (box: ErgoBoxCandidate) =>
      roundtrip(DataIsos.isoBoxCandidate)(box)
    }
  }

  property("Iso.isoBox") {
    forAll { (b: ErgoBox) =>
      roundtrip(sigma.js.Box.isoBox)(b)
    }
  }

  property("Iso.isoEIP12UnsignedInput") {
    forAll(extendedInputBoxGen) { (b: ExtendedInputBox) =>
      roundtrip(Isos.isoEIP12UnsignedInput)(b)
    }
  }

  property("Iso.isoUnsignedTransaction") {
    forAll { (tx: UnsignedErgoLikeTransaction) =>
      roundtrip(Isos.isoUnsignedTransaction)(tx)
    }
  }

  property("Iso.isoSignedTransaction") {
    forAll { (tx: ErgoLikeTransaction) =>
      roundtrip(Isos.isoSignedTransaction)(tx)
    }
  }

  property("Iso.isoContractTemplate") {
    forAll(contractTemplateGen) { (tx: sdk.ContractTemplate) =>
      roundtrip(ContractTemplate.isoToSdk)(tx)
    }
  }

}
