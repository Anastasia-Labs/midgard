{- | The last steps of seven fault-proof families: ports of
@onchain/aiken/validators/fraud-proofs/<family>/step-NN.ak@. Each is
'finalStep' with the family's check of the state its thread arrives with.

Parameters, in blueprint order: @fraud_proof_token_policy_id@,
@fraud_proof_token_address@, @computation_thread_token_policy_id@.

The spent step datum is read by position: the option's constructor, then only
the state fields a family uses.
-}
module Midgard.Validators.FaultProofs.Finalizers (
  Finalizer (..),
  finalizers,
  minAdaStep04,
  l2TxMistagStep02,
  daHashPreimageStep02,
  mintAuthorizationStep05,
  canonicalDecodabilityStep02,
  committedFieldShapeStep02,
  valueNotPreservedStep04,
) where

import Data.ByteString qualified as BS
import Data.Text (Text)
import Midgard.FaultProof.Step (finalizer)
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Data (pat, pats, pcaseInt, pconstr, pconstrFields, pinvert, pisBare, (#&&), (#||))
import Plutarch.Prelude hiding ((#&&), (#||))

-- | A finalizer under its blueprint title without the handler suffix.
data Finalizer = Finalizer
  { title :: Text
  , term :: forall s. Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
  }

finalizers :: [Finalizer]
finalizers =
  [ Finalizer "fraud_proofs/canonical_decodability/step_02.main" canonicalDecodabilityStep02
  , Finalizer "fraud_proofs/committed_field_shape/step_02.main" committedFieldShapeStep02
  , Finalizer "fraud_proofs/da_hash_preimage/step_02.main" daHashPreimageStep02
  , Finalizer "fraud_proofs/l2_tx_mistag/step_02.main" l2TxMistagStep02
  , Finalizer "fraud_proofs/min_ada/step_04.main" minAdaStep04
  , Finalizer "fraud_proofs/mint_authorization/step_05.main" mintAuthorizationStep05
  , Finalizer "fraud_proofs/value_not_preserved/step_04.main" valueNotPreservedStep04
  ]

-- | `expect Some(State { .. }) = m_input_state_data`: the state's fields.
pstateFields :: Thread s -> Term s (PBuiltinList PData)
pstateFields thread =
  pconstr thread.state $ \tag fields -> pcaseInt tag [pconstrFields (pat 0 fields)]

-- | @native_tx_field_access_v1.field_count@
fieldCount :: Term s PInteger
fieldCount = 9

-- | `expect Some(_) = m_input_state_data`: any state.
minAdaStep04 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
minAdaStep04 = finalizer $ \thread -> pconstr thread.state $ \tag _ -> tag #== 0

-- | @State { bad_tx_id, committed_validity_code }@ with a code other than 0.
l2TxMistagStep02 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
l2TxMistagStep02 = finalizer $ \thread -> pinvert (pasInt # pat 1 (pstateFields thread) #== 0)

{- | @State { verdict }@ with a verdict other than @NoViolation@ (constructor
4, no fields). Aiken compares the verdict as @Data@, so anything else passes.
-}
daHashPreimageStep02 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
daHashPreimageStep02 = finalizer $ \thread ->
  plet (pat 0 (pstateFields thread)) $ \verdict ->
    -- Non-constructor verdicts also differ from NoViolation.
    let other = pconstant False
     in pinvert (pchooseData # verdict # pconstant True # other # other # other # other #&& pisBare 4 # verdict)

-- | @State { policy_id, direction }@ with a direction of 0 or 1.
mintAuthorizationStep05 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
mintAuthorizationStep05 = finalizer $ \thread ->
  plet (pasInt # pat 1 (pstateFields thread)) $ \direction -> direction #== 0 #|| direction #== 1

{- | @State { bad_tx_id, field_index, verdict }@ under
@is_canonical_decodability_violation_v1@: a field index below 'fieldCount'
and a verdict code from 1 to 10 (0 is @verdict_grammatical@).
-}
canonicalDecodabilityStep02 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
canonicalDecodabilityStep02 = finalizer $ \thread ->
  pats [1, 2] (pstateFields thread) $ \case
    [fieldIndex, verdict] ->
      plet (pasInt # fieldIndex) $ \fieldIndex ->
        plet (pasInt # verdict) $ \verdict ->
          0 #<= fieldIndex #&& fieldIndex #< fieldCount #&& 0 #< verdict #&& verdict #< 11
    _ -> perror

{- | @State { bad_tx_id, field_index, verdict }@ under
@is_committed_field_shape_violation_v1@: a field index below 'fieldCount' and
the verdict @shape_verdict_field_byte_bound@ (2) or
@shape_verdict_wrong_stride@ (3).
-}
committedFieldShapeStep02 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
committedFieldShapeStep02 = finalizer $ \thread ->
  pats [1, 2] (pstateFields thread) $ \case
    [fieldIndex, verdict] ->
      plet (pasInt # fieldIndex) $ \fieldIndex ->
        plet (pasInt # verdict) $ \verdict ->
          0 #<= fieldIndex #&& fieldIndex #< fieldCount #&& (verdict #== 2 #|| verdict #== 3)
    _ -> perror

{- | @State { bad_tx_id, claimed_asset, claimed_direction, final_delta }@: the
thread token is named under this family's category (@00000019@, then a
28-byte header hash) and the fold ended below zero for a claimed inflation
(constructor 0) or above it otherwise.
-}
valueNotPreservedStep04 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
valueNotPreservedStep04 = finalizer $ \thread ->
  pats [2, 3] (pstateFields thread) $ \case
    [direction, delta] ->
      plengthBS # thread.name #== 32
        #&& psliceBS # 0 # 4 # thread.name #== pconstant (BS.pack [0, 0, 0, 0x19])
        #&& plet (pasInt # delta) (\delta -> pif (pconstr direction (\tag _ -> tag #== 0)) (delta #< 0) (0 #< delta))
    _ -> perror
