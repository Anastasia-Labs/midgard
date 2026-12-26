{- | Claim custody shared by the direct purpose families: the states of
@onchain/aiken/lib/midgard/fraud-proofs/direct-script-derivation/claim.ak@ a
family writes when it hands a thread to claim start. Constructor and field
order is wire format.

A written state is built here from parts of the spent one, taken as they are
stored, and compared with the continued output's as @Data@, as the Aiken
build compares it.
-}
module Midgard.FaultProof.DirectScriptDerivation.Claim (
  pclaimedContext,
  pobservedContext,
) where

import Midgard.Lib.Data (pat, pconstrFields, pconstrOf, pnonEmpty)
import Plutarch.Prelude
import PlutusCore.Data (Data (Constr))

-- | @ClaimContextV1 { bound, observed, target: LeafPurpose }@.
pclaimContext :: Term s PData -> Term s PData -> Term s PData
pclaimContext bound observed = pconstrOf 0 [bound, observed, pconstant @PData (Constr 0 [])]

{- | The claimed-only context of a @BoundIndexV1@: no observed route ran.
@ClaimContextV1 { bound, observed: None, target: LeafPurpose }@.
-}
pclaimedContext :: Term s PData -> Term s PData
pclaimedContext bound = pclaimContext bound (pconstant @PData (Constr 1 []))

{- | @observed_context_v1@ of @DecisionStateV1 { authenticated,
redeemer_missing }@: the decision, under the binding its selection was derived
from (@bound_index_v1@). @authenticated@, a @SourceSelectionV1@, is bound;
@redeemerMissing@ is the flag as it is stored.
-}
pobservedContext :: Term s PData -> Term s PData -> Term s PData
pobservedContext authenticated redeemerMissing =
  pnonEmpty (pconstrFields (pat 0 (pconstrFields authenticated))) $ \bound afterBound ->
    pclaimContext
      (pconstrOf 0 [bound, pat 0 afterBound])
      (pconstrOf 0 [pconstrOf 0 [authenticated, redeemerMissing]])
