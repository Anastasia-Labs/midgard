-- | Port of the @mint@ handler of @onchain/aiken/validators/scheduler.ak@.
module Midgard.Validators.Scheduler (schedulerMint) where

import Midgard.Lib.Context (pisSingleToken, pquantity, pscriptContext, ptokens, ptokensPresent, txMint)
import Midgard.Lib.Data (pat, pcaseInt, pcheck, pconstr, (#&&))
import Plutarch.Prelude hiding ((#&&), (#||))

{- | @scheduler.mint@: the scheduler token is minted (@Init@) together with the
hub oracle token, one of each. @Deinit@ (constructor index 1) is permanently
unreachable on chain because @hub_oracle@ has no spend handler and is rejected
directly.

Parameter: @hub_oracle_script_hash@. Any purpose but minting fails.
-}
schedulerMint :: Term s (PData :--> PData :--> PUnit)
schedulerMint = plam $ \hubOracle ctx ->
  pscriptContext ctx $ \txFields redeemer purpose purposeFields ->
    pcaseInt
      purpose
      [ -- The redeemer's constructor selects the arm: 0 is Init (one of each
        -- minted), 1 is Deinit (retired/rejected; constructor index preserved).
        pconstr redeemer $ \arm _ ->
          pcaseInt
            arm
            [ plet (pasMap # pat txMint txFields) $ \mint ->
                pcheck
                  ( pquantity # pconstant "MIDGARD_HUB_ORACLE" # (ptokens # (pasByteStr # hubOracle) # mint) #== 1
                      #&& pisSingleToken
                        # pconstant "MIDGARD_SCHEDULER"
                        # 1
                        -- L15: the minted policy is in the mint field.
                        # (ptokensPresent # (pasByteStr # pat 0 purposeFields) # mint)
                  )
            , perror
            ]
      ]
