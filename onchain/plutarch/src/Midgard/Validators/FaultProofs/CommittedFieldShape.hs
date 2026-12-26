{- | The first step of the committed-field-shape fault proof: port of
@onchain/aiken/validators/fraud-proofs/committed-field-shape/step-01.ak@.
Its last step is
'Midgard.Validators.FaultProofs.Finalizers.committedFieldShapeStep02'.

Shares the §5.1 batched envelope walk of
"Midgard.FaultProof.CanonicalDecodability.Rule" ('envelopeStep01') and
renders the finished walk's envelope verdict into slot @field_index@'s
§7.4/§5.4 shape verdict ('pshapeVerdictAfterWalk') before handing it to
step 2.
-}
module Midgard.Validators.FaultProofs.CommittedFieldShape (committedFieldShapeStep01) where

import Midgard.Env (Env)
import Midgard.FaultProof.CanonicalDecodability.Rule (envelopeStep01)
import Midgard.FaultProof.CommittedFieldShape.Rule (pshapeVerdictAfterWalk)
import Plutarch.Prelude

{- | @fraud_proofs/committed_field_shape/step_01.main@. Parameters, in
blueprint order: @step_02_validator_script_hash@,
@computation_thread_token_policy_id@, @hub_oracle@,
@field_preimage_certificate_policy_id@.

@Continue(Args { inclusion, claim })@ is read by position (D1): nothing off
chain decodes this redeemer; the thread datum is write-checked in full
(@demo/midgard-fault-proofs/src/committed-field-shape/derive-committed-field-shape-next-output.ts@).
-}
committedFieldShapeStep01 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
committedFieldShapeStep01 = envelopeStep01 pshapeVerdictAfterWalk
