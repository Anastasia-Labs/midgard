-- | Port of the @mint@ handler of @onchain/aiken/validators/fraud-proof.ak@.
module Midgard.Validators.FraudProof (fraudProofMint) where

import Midgard.Lib.Context (pindexFrom0, pisSingleToken, pscriptContext, txMint, txRedeemers)
import Midgard.Lib.Data (pat, pats, pcaseInt, pcheck, pconstr, pconstrFields, pisEmpty, pnonEmpty, punpair, (#&&))
import Plutarch.Prelude hiding ((#&&), (#||))

{- | @fraud_proof.mint@: a fraud proof token is minted only by burning the
computation thread token of the same asset name, in a transaction where that
thread runs its @Success@ redeemer, and nothing else is minted or burned.

Parameter: @computation_thread_script_hash@. The redeemer is a record of the
thread token's asset name and the position of the thread's redeemer in the
transaction's redeemers. Any purpose but minting fails.
-}
fraudProofMint :: Term s (PData :--> PData :--> PUnit)
fraudProofMint = plam $ \computationThread ctx ->
  pscriptContext ctx $ \txFields redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ pnonEmpty (pconstrFields redeemer) $ \tokenName afterName ->
          plet (pasInt # pat 0 afterName) $ \index ->
            pats [txMint, txRedeemers] txFields $ \case
              [mint, redeemers] ->
                plet (pasByteStr # computationThread) $ \thread ->
                  plet (pasByteStr # tokenName) $ \name ->
                    plet (pasByteStr # pat 0 purposeFields) $ \own ->
                      pcheck
                        ( -- Aiken's list.at gives nothing for a negative index.
                          pthreadSucceeds # thread # pindexFrom0 index (pasMap # redeemers)
                            #&& pexactMint # thread # own # name # (pasMap # mint)
                        )
              _ -> perror
      ]

{- | Whether the redeemers entry is the computation thread's minting redeemer
and it is @Success@ (constructor 1). The thread's own script reads the same
redeemer in this transaction, so its fields are left to it.
-}
pthreadSucceeds :: Term s (PByteString :--> PBuiltinPair PData PData :--> PBool)
pthreadSucceeds = phoistAcyclic $ plam $ \thread entry ->
  punpair entry $ \purpose redeemer ->
    pconstr purpose $ \purposeTag purposeFields ->
      pconstr redeemer $ \redeemerTag _ ->
        purposeTag #== 0 #&& pasByteStr # pat 0 purposeFields #== thread #&& redeemerTag #== 1

{- | Whether the mint is exactly one thread token burned and one fraud proof
token minted, both under the given asset name. L4 and L7: the mint's policies
ascend and none repeats, so with two entries holding these two policies the
Aiken value comparison, which expects them in ascending order, holds whichever
policy is smaller. Equal policies cannot give two entries, and Aiken's merge of
them is empty, which the mint of a running policy never equals.
-}
pexactMint ::
  Term
    s
    ( PByteString
        :--> PByteString
        :--> PByteString
        :--> PBuiltinList (PBuiltinPair PData PData)
        :--> PBool
    )
pexactMint = phoistAcyclic $ plam $ \thread own name mint ->
  pnonEmpty mint $ \first afterFirst ->
    pnonEmpty afterFirst $ \second afterSecond ->
      pisEmpty afterSecond
        #&& punpair first
          ( \firstPolicy firstTokens ->
              punpair second $ \secondPolicy secondTokens ->
                plet (pasByteStr # firstPolicy) $ \policy ->
                  pif
                    (policy #== thread)
                    ( pasByteStr # secondPolicy #== own
                        #&& pisSingleToken # name # (-1) # (pasMap # firstTokens)
                        #&& pisSingleToken # name # 1 # (pasMap # secondTokens)
                    )
                    ( policy #== own
                        #&& pasByteStr # secondPolicy #== thread
                        #&& pisSingleToken # name # 1 # (pasMap # firstTokens)
                        #&& pisSingleToken # name # (-1) # (pasMap # secondTokens)
                    )
          )
