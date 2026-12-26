{- | The first step of the canonical-decodability fault proof: port of
@onchain/aiken/validators/fraud-proofs/canonical-decodability/step-01.ak@.
Its last step is
'Midgard.Validators.FaultProofs.Finalizers.canonicalDecodabilityStep02'.

The step binds a normal leaf of the disputed block's @transactions_root@
('envelopeStep01'), authenticates the committed bytes of the field the prover
accuses and reads one batch of the §5.1 walk over them
("Midgard.FaultProof.CanonicalDecodability.Rule"). A walk with items still
owed continues at this script under @WalkState { bad_tx_id, field_index,
remaining, offset }@; a finished one moves to step 2 under @State {
bad_tx_id, field_index, verdict }@.
-}
module Midgard.Validators.FaultProofs.CanonicalDecodability (canonicalDecodabilityStep01) where

import Midgard.Env (Env)
import Midgard.FaultProof.CanonicalDecodability.Rule (envelopeStep01)
import Plutarch.Prelude

{- | @fraud_proofs/canonical_decodability/step_01.main@. Parameters, in
blueprint order: @step_02_validator_script_hash@,
@computation_thread_token_policy_id@, @hub_oracle@,
@field_preimage_certificate_policy_id@.

@Continue(Args { inclusion, claim })@ is read by position (D1): nothing off
chain decodes this redeemer.
-}
canonicalDecodabilityStep01 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
canonicalDecodabilityStep01 = envelopeStep01 (\_ _ v -> v)
