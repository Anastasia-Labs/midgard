-- | Port of the @mint@ handler of @onchain/aiken/validators/fraud-proof-catalogue.ak@.
module Midgard.Validators.FraudProofCatalogue (fraudProofCatalogueMint) where

import Midgard.Lib.Context (pisSingleToken, pquantity, pscriptContext, ptokens, ptokensPresent, txMint)
import Midgard.Lib.Data (pat, pcaseInt, pcheck, (#&&))
import Plutarch.Prelude hiding ((#&&), (#||))

{- | @fraud_proof_catalogue.mint@: the catalogue token is minted once, in the
same transaction as the hub oracle token, and never again.

Parameter: @hub_oracle_script_hash@. The redeemer is not read. Any other
purpose fails.
-}
fraudProofCatalogueMint :: Term s (PData :--> PData :--> PUnit)
fraudProofCatalogueMint = plam $ \hubOracle ctx ->
  pscriptContext ctx $ \txFields _ purpose purposeFields ->
    pcaseInt
      purpose
      [ plet (pasMap # pat txMint txFields) $ \mint ->
          pcheck
            ( pquantity # pconstant "MIDGARD_HUB_ORACLE" # (ptokens # (pasByteStr # hubOracle) # mint) #== 1
                #&& pisSingleToken
                  # pconstant "MIDGARD_FRAUD_PROOF_CATALOGUE"
                  # 1
                  -- L15: the minted policy is in the mint field.
                  # (ptokensPresent # (pasByteStr # pat 0 purposeFields) # mint)
            )
      ]
