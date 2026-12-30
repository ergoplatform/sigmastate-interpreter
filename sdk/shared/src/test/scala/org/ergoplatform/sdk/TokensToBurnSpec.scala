package org.ergoplatform.sdk

import org.ergoplatform.sdk.wallet.protocol.context.CBlockchainStateContext
import org.ergoplatform.{ErgoAddressEncoder, ErgoBox, Pay2SAddress}
import scorex.crypto.hash.Blake2b256
import scorex.util.bytesToId
import sigma.ast.{ErgoTree, TrueLeaf}
import sigma.data.Digest32Coll
import sigma.interpreter.ContextExtension
import sigma.serialization.SerializationSpecification
import sigma.Colls

class TokensToBurnSpec extends SerializationSpecification {

  property("amounts are added up when the same token is burnt twice") {
    val header = headerGen.sample.get
    val parameters = CBlockchainParameters(1250000, 360, 1271009, 100, 2407, 100, 184, 8001091, None, None, 4)
    val stateContext = CBlockchainStateContext(Colls.fromItems(header), header.stateRoot.digest,
      preHeaderGen(header.id).sample.get)
    val ctx = BlockchainContext(NetworkType.Testnet, parameters, stateContext)

    val oneErg = BlockchainParameters.OneErg
    val script = ErgoTree.fromProposition(TrueLeaf.toSigmaProp)
    val token = Blake2b256("token")
    val input = new ErgoBox(oneErg, script, Colls.fromItems((Digest32Coll @@ Colls.fromArray(token)) -> 10L), Map.empty,
      bytesToId(Blake2b256("tx")), 0.toShort, 1)

    val txB = UnsignedTransactionBuilder(ctx)
    val unreduced = txB
      .addInputs(ExtendedInputBox(input, ContextExtension.empty))
      .addOutputs(txB.outBoxBuilder.value(oneErg / 2).contract(script).build())
      .addTokensToBurn(new ErgoToken(token, 4L))
      .addTokensToBurn(new ErgoToken(token, 5L))
      .fee(BlockchainParameters.MinFee)
      .sendChangeTo(Pay2SAddress(script)(new ErgoAddressEncoder(ErgoAddressEncoder.TestnetNetworkPrefix)))
      .build()

    // the only token left is in the change output
    unreduced.unsignedTx.outputCandidates.flatMap(_.tokens.values) shouldBe Seq(1L)

    // checks that the transaction burns what was requested
    new ReducingInterpreter(parameters).reduceTransaction(unreduced, stateContext, 0)
  }
}
