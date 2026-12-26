{- | Readers of the governed DA params UTxO
(@onchain/aiken/lib/midgard/da-params.ak@).
-}
module Midgard.Lib.DaParams (
  pdaParams,
  pquorum,
) where

import Midgard.Lib.Context (pindexFrom0, pinlineDatum, pinput, poutput, pquantityIn, psignedBy)
import Midgard.Lib.Data (pcaseList, pconstrFields, pguard)
import Plutarch.Prelude hiding ((#&&), (#||))

{- | @get_da_params@: the fields of the params datum in the reference input at
the given index, which must hold the params NFT.

S1 (docs/cross-validator-facts.md): the params NFT only ever sits at the
governor's script, with no reference script and an inline datum the governor
has checked in full. So the address, the reference script and the datum's
shape are not checked again here; a reader takes the fields it needs.
-}
pdaParams :: Term s (PByteString :--> PBuiltinList PData :--> PInteger :--> PBuiltinList PData)
pdaParams = phoistAcyclic $ plam $ \paramsPolicy referenceInputs index ->
  pinput (pindexFrom0 index referenceInputs) $ \_ params ->
    poutput params $ \_ value datum _ ->
      pguard (pquantityIn # paramsPolicy # pconstant "MIDGARD_DA_PARAMS" # value #== 1) $
        pconstrFields (pinlineDatum datum)

{- | @owner_quorum_met(owners, signers, threshold, 0)@, counting down from the
threshold: done as soon as nothing more is needed, so a threshold of zero or
less passes with any owners. It walks the owners, so an owner listed twice
who signed counts twice.
-}
pquorum :: Term s (PBuiltinList PData :--> PBuiltinList PData :--> PInteger :--> PBool)
pquorum = phoistAcyclic $ pfix $ \self -> plam $ \owners signers needed ->
  pif
    (needed #<= 0)
    (pconstant True)
    ( pcaseList owners (pconstant False) $ \owner rest ->
        self # rest # signers # pif (psignedBy # (pasByteStr # owner) # signers) (needed - 1) needed
    )
