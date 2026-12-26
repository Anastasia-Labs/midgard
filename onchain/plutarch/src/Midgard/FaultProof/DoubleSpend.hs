{-# LANGUAGE DuplicateRecordFields #-}

{- | The four steps of the @double_spend@ fault proof (Section 5.1.1): two
distinct valid transactions committed in the same block spend the same L2 UTxO.
Ports of @onchain/aiken/validators/fraud-proofs/double-spend/step-0{1,2,3,4}.ak@
with @onchain/aiken/lib/midgard/fraud-proofs/double-spend/step-0{1,2,3,4}.ak@.

1. 'doubleSpendStep01' requires @None@ input state, binds a committed valid
   native leaf via @NativeTxInclusionCarriage@, and writes @State {
   verified_tx1_id }@.
2. 'doubleSpendStep02' binds a second committed valid native leaf whose tx-id
   differs from @verified_tx1_id@ and writes @State { verified_tx1_id,
   verified_tx2_id }@.
3. 'doubleSpendStep03' opens @verified_tx1_id@'s field 0 through the §8.8 door,
   reads the input at @double_spent_input_index@, and writes @State {
   verified_tx2_id, double_spent_input }@.
4. 'doubleSpendStep04' opens @verified_tx2_id@'s field 0 through the §8.8 door,
   checks that the input at @double_spent_input_index@ equals the carried
   @double_spent_input@, and finalizes the thread.
-}
module Midgard.FaultProof.DoubleSpend (
  doubleSpendStep01,
  doubleSpendStep02,
  doubleSpendStep03,
  doubleSpendStep04,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.FieldOpening (Anchor (BodyAnchor), popenedFieldView, spendInputsFieldIndex)
import Midgard.FaultProof.NativeTx (NativeTxMove (..), nativeTxStep)
import Midgard.FaultProof.Step (Final (..), Finish (..), Move (..), finalStep, indexedStep)
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (pat, pats, pcaseInt, pconstr, pconstrFields, pconstrOf, pinvert, pnonEmpty, pwrapsBytes, (#&&))
import Midgard.Lib.NativeTx.Compact (TxCompactView (..))
import Midgard.Lib.NativeTx.Components (MidgardTxInput (..))
import Midgard.Lib.NativeTx.MachineWalk.Advance (pspendInputAt)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))

{- | Step 1. Parameters, in blueprint order: @step_02_validator_script_hash@,
@computation_thread_token_policy_id@, @hub_oracle@.
-}
doubleSpendStep01 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
doubleSpendStep01 env = plam $ \next threadPolicy hub ->
  nativeTxStep env threadPolicy hub [] $ \m ->
    m.move.thread.state #== pconstant (Constr 1 [])
      #&& pvalid m.view
      #&& m.move.nextHash #== pasByteStr # next
      #&& pwrapsBytes # m.txId # m.move.nextState

{- | Step 2. Parameters, in blueprint order: @step_03_validator_script_hash@,
@computation_thread_token_policy_id@, @hub_oracle@.
-}
doubleSpendStep02 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
doubleSpendStep02 env = plam $ \next threadPolicy hub ->
  nativeTxStep env threadPolicy hub [] $ \m ->
    pconstr m.move.thread.state $ \optTag optFields ->
      pcaseInt
        optTag
        [ plet (pasByteStr # pat 0 (pconstrFields (pat 0 optFields))) $ \tx1Id ->
            pvalid m.view
              #&& pinvert (tx1Id #== m.txId)
              #&& m.move.nextHash #== pasByteStr # next
              #&& m.move.nextState #== pconstrOf 0 [pforgetData (pdata tx1Id), pforgetData (pdata m.txId)]
        ]

{- | Step 3. Parameters, in blueprint order: @step_04_validator_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@.
-}
doubleSpendStep03 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
doubleSpendStep03 = plam $ \next threadPolicy certificatePolicy ->
  indexedStep threadPolicy [txReferenceInputs] $ \_ args state move ->
    pats [0, 1] (pconstrFields state) $ \case
      [tx1IdData, tx2IdData] ->
        pnonEmpty args $ \opening afterOpening ->
          popenedFieldView
            opening
            (BodyAnchor (pasByteStr # tx1IdData) 0)
            (pconstant spendInputsFieldIndex)
            (pasList # move.field txReferenceInputs)
            (pasByteStr # certificatePolicy)
            $ \view ->
              pspendInputAt view (pasInt # pat 0 afterOpening) $ \input ->
                move.nextHash #== pasByteStr # next
                  #&& move.nextState
                    #== pconstrOf
                      0
                      [ tx2IdData
                      , pconstrOf 0 [pforgetData (pdata input.inputTxId), pforgetData (pdata input.inputOutputIndex)]
                      ]
      _ -> perror

{- | Step 4, the finalizer. Parameters, in blueprint order:
@computation_thread_token_policy_id@, @fraud_proof_token_policy_id@,
@fraud_proof_token_address@, @field_preimage_certificate_policy_id@.
-}
doubleSpendStep04 :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
doubleSpendStep04 = plam $ \threadPolicy proofPolicy proofAddress certificatePolicy ->
  finalStep Final {proofPolicy, proofAddress, threadPolicy} [txReferenceInputs] $ \finish ->
    pats [0, 1, 2, 3] finish.arguments $ \case
      [outputIndex, proofIndex, opening, inputIdx] ->
        finish.closes (pasInt # outputIndex) (pasInt # proofIndex)
          #&& pconstr
            finish.thread.state
            ( \optTag optFields ->
                pcaseInt
                  optTag
                  [ pats [0, 1] (pconstrFields (pat 0 optFields)) $ \case
                      [tx2IdData, doubleSpentInputData] ->
                        popenedFieldView
                          opening
                          (BodyAnchor (pasByteStr # tx2IdData) 0)
                          (pconstant spendInputsFieldIndex)
                          (pasList # finish.field txReferenceInputs)
                          (pasByteStr # certificatePolicy)
                          $ \view ->
                            pspendInputAt view (pasInt # inputIdx) $ \input ->
                              pconstrOf 0 [pforgetData (pdata input.inputTxId), pforgetData (pdata input.inputOutputIndex)] #== doubleSpentInputData
                      _ -> perror
                  ]
            )
      _ -> perror

pvalid :: TxCompactView s -> Term s PBool
pvalid view = pmatch view.validityCode $ \case
  PJust code -> code #== 0
  PNothing -> pconstant False
