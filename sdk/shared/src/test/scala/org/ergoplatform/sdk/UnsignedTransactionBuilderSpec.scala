package org.ergoplatform.sdk

import org.ergoplatform.{ErgoAddressEncoder, ErgoBox, ErgoBoxCandidate, Pay2SAddress}
import org.scalatest.matchers.should.Matchers
import org.scalatest.propspec.AnyPropSpec
import scorex.crypto.hash.Blake2b256
import scorex.util.bytesToId
import sigma.Colls
import sigma.ast.{ErgoTree, TrueLeaf}
import sigma.data.Digest32Coll

class UnsignedTransactionBuilderSpec extends AnyPropSpec with Matchers {

  property("change is correct when an output lists the same token twice") {
    val oneErg = BlockchainParameters.OneErg
    val script = ErgoTree.fromProposition(TrueLeaf.toSigmaProp)
    val tokenId = Digest32Coll @@ Colls.fromArray(Blake2b256("token"))
    val input = new ErgoBox(oneErg, script, Colls.fromItems(tokenId -> 10L), Map.empty,
      bytesToId(Blake2b256("tx")), 0.toShort, 1)
    val output = new ErgoBoxCandidate(oneErg / 2, script, 1, Colls.fromItems(tokenId -> 4L, tokenId -> 5L))

    val tx = UnsignedTransactionBuilder.buildUnsignedTx(
      inputs = IndexedSeq(input),
      dataInputs = IndexedSeq.empty,
      outputCandidates = Seq(output),
      currentHeight = 1,
      createFeeOutput = Some(BlockchainParameters.MinFee),
      changeAddress = Pay2SAddress(script)(new ErgoAddressEncoder(ErgoAddressEncoder.TestnetNetworkPrefix)),
      minChangeValue = BlockchainParameters.MinChangeValue,
      minerRewardDelay = BlockchainParameters.MinerRewardDelay_Testnet).get

    // two outputs with tokens: the requested one and the change
    tx.outputCandidates.map(_.tokens.values.sum).filter(_ > 0) shouldBe Seq(9L, 1L)
  }
}
