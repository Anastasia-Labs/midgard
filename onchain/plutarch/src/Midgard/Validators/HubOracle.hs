-- | Port of @onchain/aiken/validators/hub-oracle.ak@.
module Midgard.Validators.HubOracle (hubOracleMint) where

import Midgard.Lib.Context (pspendsRef, ptokensPresent)
import Midgard.Lib.Data (pat, pcaseInt, pcheck, pconstr, pconstrFields, pisEmpty, pnonEmpty, punpair, (#&&))
import Plutarch.Prelude hiding ((#&&), (#||))

{- | @hub_oracle.mint@: the hub oracle token and the correction lock are minted
together, once, by spending @init_utxo@, and burned together.

Parameters, in blueprint order: @init_utxo@, @hub_oracle_asset_name@.
-}
hubOracleMint :: Term s (PData :--> PData :--> PData :--> PUnit)
hubOracleMint = plam $ \initUtxo hubAssetName ctx ->
  pnonEmpty (pconstrFields ctx) $ \txInfo afterTxInfo ->
    pconstr (pat 1 afterTxInfo) $ \purpose purposeFields ->
      -- Only the minting purpose (index 0) is handled; every other one fails.
      pcaseInt
        purpose
        [ plet (pasByteStr # (pat 0 purposeFields)) $ \ownPolicy ->
            plet (pconstrFields txInfo) $ \txFields ->
              -- The own policy's assets are exactly the correction lock, then
              -- the hub oracle token, in equal quantity. L7: the asset names
              -- of a minted policy ascend, which is the order Aiken compares
              -- against (docs/ledger-invariants.md).
              -- L15: the minted policy is in the mint field.
              pnonEmpty (ptokensPresent # ownPolicy # (pasMap # pat 4 txFields)) $ \lock afterLock ->
                pnonEmpty afterLock $ \hub afterHub ->
                  punpair lock $ \lockName lockQuantity ->
                    punpair hub $ \hubName hubQuantity ->
                      plet (pasInt # hubQuantity) $ \quantity ->
                        pif
                          ( pisEmpty afterHub
                              #&& pasByteStr # lockName #== pconstant "MIDGARD_CORRECTION_LOCK"
                              #&& pasByteStr # hubName #== pasByteStr # hubAssetName
                              #&& pasInt # lockQuantity #== quantity
                          )
                          ( pif
                              (quantity #== 1)
                              (pcheck (pspendsRef # initUtxo # (pasList # pat 0 txFields)))
                              (pcheck (quantity #== (-1)))
                          )
                          perror
        ]
