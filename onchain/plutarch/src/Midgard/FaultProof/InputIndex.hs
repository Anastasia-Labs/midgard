{-# LANGUAGE DuplicateRecordFields #-}

{- | The four steps of the input-by-index fault proofs: an input of a
committed transaction names an output index its producing transaction, in
the same block, does not have. Ports of
@onchain/aiken/validators/fraud-proofs/input-no-idx/step-0{1,2,3,4}.ak@ with
the state types of @onchain/aiken/lib/midgard/fraud-proofs/input-no-idx/@.

@reference-input-no-idx@ is the same proof over reference inputs: its steps
1, 3 and 4 are these (its step 3 makes the same two @expect@s in the other
order), and its step 2 is 'selectInput' of field 1 where this family's is of
field 0. The field index is the only thing a family supplies.

The thread's states, each a write of the step before, read by position:

1. 'forwardDisputedTx' binds a committed normal leaf whose validity code is
   0 and writes @State { verified_tx_id }@: the leaf's tx-id.
2. 'selectInput' opens the field of that tx-id, decodes the input at the
   redeemer's index and writes @State { bad_input_tx_id,
   bad_input_output_index }@: that input's two parts.
3. 'forwardProducingTx' binds a second committed leaf of the same block,
   valid, whose tx-id is @bad_input_tx_id@, and writes @State {
   producing_tx_id, bad_input_output_index }@: that tx-id and the index
   unchanged.
4. 'outputIndexAbsent' closes the thread when the index is at least the
   authenticated output count of @producing_tx_id@.

No written field comes from a redeemer unchecked: each tx-id is one a
membership or an opening authenticated, and the output index is decoded from
an authenticated field. A written state is compared by parts with exactly the
fields above (the continued thread's datum is a write: 'pcontinues').
-}
module Midgard.FaultProof.InputIndex (
  forwardDisputedTx,
  selectInput,
  forwardProducingTx,
  outputIndexAbsent,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.FieldOpening (Anchor (BodyAnchor), outputsFieldIndex, popenedCertifiedFieldItemCount, popenedFieldView)
import Midgard.FaultProof.NativeTx (NativeTxMove (..), nativeTxStep)
import Midgard.FaultProof.Step (Final (..), Finish (..), Move (..), finalStep, indexedStep)
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (pat, pats, pcaseInt, pconstr, pconstrFields, pisEmpty, pnonEmpty, pwrapsBytes, (#&&))
import Midgard.Lib.NativeTx.Compact (TxCompactView (..))
import Midgard.Lib.NativeTx.Components (MidgardTxInput (..))
import Midgard.Lib.NativeTx.MachineWalk.Advance (pspendInputAt)
import Plutarch.Prelude hiding ((#&&), (#||))

{- | Step 1. Parameters, in blueprint order: @step_02_validator_script_hash@,
@computation_thread_token_policy_id@, @hub_oracle@.

The spent state is not read: Aiken ignores it (@_m_input_state_data@).
-}
forwardDisputedTx :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
forwardDisputedTx env = plam $ \next threadPolicy hub ->
  nativeTxStep env threadPolicy hub [] $ \m ->
    pvalid m.view
      #&& m.move.nextHash #== pasByteStr # next
      #&& pwrapsBytes # m.txId # m.move.nextState

{- | Step 2, opening the given field (0 spend inputs, 1 reference inputs).
Parameters, in blueprint order: @step_03_validator_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@.

@Continue(Args { input_index, output_index, opening, index })@ over
@Some(State { verified_tx_id })@: the field of @verified_tx_id@ (source kind
0) opened through the walked door, and the input at @index@
(@spend_input_at@, which refuses an index outside the count).
-}
selectInput :: Integer -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
selectInput field = plam $ \next threadPolicy certificatePolicy ->
  indexedStep threadPolicy [txReferenceInputs] $ \_ args state move ->
    pnonEmpty args $ \opening afterOpening ->
      popenedFieldView
        opening
        (BodyAnchor (pasByteStr # pat 0 (pconstrFields state)) 0)
        (pconstant field)
        (pasList # move.field txReferenceInputs)
        (pasByteStr # certificatePolicy)
        $ \view ->
          pspendInputAt view (pasInt # pat 0 afterOpening) $ \input ->
            move.nextHash #== pasByteStr # next
              #&& pwritesInput input.inputTxId input.inputOutputIndex move.nextState

{- | Step 3. Parameters, in blueprint order: @step_04_validator_script_hash@,
@computation_thread_token_policy_id@, @hub_oracle@.

The spent state is @Some(State { bad_input_tx_id, bad_input_output_index })@;
the bound leaf is valid and its tx-id is @bad_input_tx_id@.
-}
forwardProducingTx :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
forwardProducingTx env = plam $ \next threadPolicy hub ->
  nativeTxStep env threadPolicy hub [] $ \m ->
    pstate m.move.thread.state $ \badTxId index ->
      pvalid m.view
        #&& m.txId #== pasByteStr # badTxId
        #&& m.move.nextHash #== pasByteStr # next
        #&& pwritesInput m.txId (pasInt # index) m.move.nextState

{- | Step 4, the finalizer. Parameters, in blueprint order:
@computation_thread_token_policy_id@, @fraud_proof_token_policy_id@,
@fraud_proof_token_address@, @field_preimage_certificate_policy_id@,
@field_grammar_certificate_policy_id@.

@Continue(Args { input_index, output_index, fraud_proof_mint_redeemer_index,
outputs_opening, grammar_ref_input_index })@ over @Some(State {
producing_tx_id, bad_input_output_index })@: @finalize@, then the index is at
least the output count of @producing_tx_id@ (@opened_certified_field_item_count@
of field 2, walked for @None@, from the grammar certificate for @Some@).
-}
outputIndexAbsent :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
outputIndexAbsent = plam $ \threadPolicy proofPolicy proofAddress certificatePolicy grammarPolicy ->
  finalStep Final {proofPolicy, proofAddress, threadPolicy} [txReferenceInputs] $ \finish ->
    pats [0, 1, 2, 3] finish.arguments $ \case
      [outputIndex, proofIndex, opening, route] ->
        finish.closes (pasInt # outputIndex) (pasInt # proofIndex)
          #&& pstate finish.thread.state (\producingTxId index ->
            popenedCertifiedFieldItemCount
              opening
              (BodyAnchor (pasByteStr # producingTxId) 0)
              (pconstant outputsFieldIndex)
              -- Any constructor but 0 (`Some`) is the walked route, as `None` is (D1):
              -- the walked door authenticates its own count, so nothing is taken on trust.
              route
              (pasList # finish.field txReferenceInputs)
              (pasByteStr # certificatePolicy)
              (pasByteStr # grammarPolicy)
              #<= pasInt # index)
      _ -> perror

{- | @expect Some(State { a, b }) = input_state@: the option must be @Some@
(@None@ and any other constructor fail); the record is read by position.
-}
pstate :: Term s PData -> (Term s PData -> Term s PData -> Term s PBool) -> Term s PBool
pstate option k =
  pconstr option $ \tag fields ->
    pcaseInt tag [pnonEmpty (pconstrFields (pat 0 fields)) $ \first rest -> k first (pat 0 rest)]

{- | @validity_code == Some(0)@ of a normal leaf's compact, whose code the
codec has already limited to 0 or 1. Twin: the transition of
"Midgard.Validators.FaultProofs.L2TxMistag".
-}
pvalid :: TxCompactView s -> Term s PBool
pvalid view = pmatch view.validityCode $ \case
  PJust code -> code #== 0
  PNothing -> pconstant False

{- | The written state is exactly @Constr 0 [B txId, I index]@: Aiken compares
it with that @Data@. Twin: the written-state check of
"Midgard.Validators.FaultProofs.L2TxMistag" (bytes and an integer).
-}
pwritesInput :: Term s PByteString -> Term s PInteger -> Term s PData -> Term s PBool
pwritesInput txId index written =
  pconstr written $ \tag fields ->
    tag #== 0
      #&& pnonEmpty fields (\txIdData afterTxId ->
        pnonEmpty afterTxId (\indexData more ->
          pisEmpty more
            #&& pasByteStr # txIdData #== txId
            #&& pasInt # indexData #== index))
