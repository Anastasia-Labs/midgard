{- | Staged CanonicalDecode item state constructors and well-formedness checks
(K085-vm-decode): ports 100% of
@onchain/aiken/lib/midgard/canonical-decode-item-staging-v1.ak@ (52/52 live
lines).

Wire layouts (all single-constructor @Constr 0@ records):

* @AuthenticatedCanonicalDecodeItemV1@: @[version, base, transition]@
* @PreparedCanonicalDecodeItemV1@: @[version, authenticated, source]@
* @ObservedCanonicalDecodeItemV1@: @[version, prepared, observation]@
* @VerifiedCanonicalDecodeItemV1@: @[version, observed, proof]@

As in Aiken, 'pprepare', 'pobserve', and 'pverify' do not check their input;
calling validators check the corresponding @*IsWellFormed@ predicate in the
same conjunction.
-}
module Midgard.FaultProof.ValidationMachine.CanonicalDecodeStaging (
  stagingVersion,
  pauthenticate,
  pauthenticatedIsWellFormed,
  pprepare,
  ppreparedIsWellFormed,
  pobserve,
  pobservedIsWellFormed,
  pverify,
  pverifiedIsWellFormed,
) where

import Midgard.FaultProof.ValidationTrace.Core (pconstrTag, phaseCanonicalDecode)
import Midgard.Lib.Data (pat, pconstrFields, pconstrOf, pfieldsN, pguard, (#&&))
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (I))

-- | @canonical_decode_item_staging_v1.version@.
stagingVersion :: Integer
stagingVersion = 1

-- | Check @base.resolution.pre_state.phase == CanonicalDecode@.
pbaseIsCanonicalDecode :: Term s PData -> Term s PBool
pbaseIsCanonicalDecode base =
  let resolution = pat 1 (pconstrFields base)
      preState = pat 1 (pconstrFields resolution)
      phase = pat 7 (pconstrFields preState)
   in pconstrTag phase #== pconstant phaseCanonicalDecode

-- | Build a 3-field staged state @[version=1, prev, payload]@.
pstage3 :: Term s (PData :--> PData :--> PData)
pstage3 = phoistAcyclic $ plam $ \prev payload ->
  pconstrOf 0 [pconstant (I stagingVersion), prev, payload]

-- | @canonical_decode_item_staging_v1.authenticate@.
pauthenticate :: Term s (PData :--> PData :--> PData)
pauthenticate = phoistAcyclic $ plam $ \base transition ->
  pguard (pbaseIsCanonicalDecode base) (pstage3 # base # transition)

-- | @canonical_decode_item_staging_v1.authenticated_is_well_formed@.
pauthenticatedIsWellFormed :: Term s (PData :--> PBool)
pauthenticatedIsWellFormed = phoistAcyclic $ plam $ \state ->
  pfieldsN 2 (pconstrFields state) $ \case
    [verD, base] -> \_ ->
      pasInt # verD #== pconstant stagingVersion #&& pbaseIsCanonicalDecode base
    _ -> \_ -> error "pfieldsN 2 binds two fields"

-- | @canonical_decode_item_staging_v1.prepare@.
pprepare :: Term s (PData :--> PData :--> PData)
pprepare = pstage3

-- | @canonical_decode_item_staging_v1.prepared_is_well_formed@.
ppreparedIsWellFormed :: Term s (PData :--> PBool)
ppreparedIsWellFormed = phoistAcyclic $ plam $ \state ->
  pfieldsN 2 (pconstrFields state) $ \case
    [verD, auth] -> \_ ->
      pasInt # verD #== pconstant stagingVersion #&& pauthenticatedIsWellFormed # auth
    _ -> \_ -> error "pfieldsN 2 binds two fields"

-- | @canonical_decode_item_staging_v1.observe@.
pobserve :: Term s (PData :--> PData :--> PData)
pobserve = pstage3

-- | @canonical_decode_item_staging_v1.observed_is_well_formed@.
pobservedIsWellFormed :: Term s (PData :--> PBool)
pobservedIsWellFormed = phoistAcyclic $ plam $ \state ->
  pfieldsN 2 (pconstrFields state) $ \case
    [verD, prep] -> \_ ->
      pasInt # verD #== pconstant stagingVersion #&& ppreparedIsWellFormed # prep
    _ -> \_ -> error "pfieldsN 2 binds two fields"

-- | @canonical_decode_item_staging_v1.verify@.
pverify :: Term s (PData :--> PData :--> PData)
pverify = pstage3

-- | @canonical_decode_item_staging_v1.verified_is_well_formed@.
pverifiedIsWellFormed :: Term s (PData :--> PBool)
pverifiedIsWellFormed = phoistAcyclic $ plam $ \state ->
  pfieldsN 2 (pconstrFields state) $ \case
    [verD, obs] -> \_ ->
      pasInt # verD #== pconstant stagingVersion #&& pobservedIsWellFormed # obs
    _ -> \_ -> error "pfieldsN 2 binds two fields"
