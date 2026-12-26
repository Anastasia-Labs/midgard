{-# LANGUAGE DuplicateRecordFields #-}

{- | The three steps of the withdrawn-input fault proofs (@withdrawn_input@ on
field 0 and @withdrawn_reference_input@ on field 1): a committed transaction
spends or references an L2 UTxO that a valid withdrawal event in the same block
already drained. Ports of
@onchain/aiken/validators/fraud-proofs/withdrawn-input/step-0{1,2,3}.ak@ and
@onchain/aiken/validators/fraud-proofs/withdrawn-reference-input/step-0{1,2,3}.ak@.

1. Step 1 ('withdrawnInputStep01' and 'withdrawnReferenceInputStep01', both via
   @NativeTxInclusionCarriage@) binds a committed normal leaf whose validity
   code is 0 and writes @State { bad_tx_id, blocks_withdrawals_root,
   blocks_withdrawal_count }@.
2. Step 2 ('withdrawnSelectInput' of field 0 or 1) opens the disputed
   transaction's spend or reference inputs through the §8.8 door, reads the
   input at @bad_input_index@, and writes @State { withdrawn_input,
   blocks_withdrawals_root, blocks_withdrawal_count }@.
3. Step 3 ('withdrawnFinalize', identical across both families) closes the
   thread when a @WithdrawalIsValid@ leaf committed under the carried counted
   @withdrawals_root@ drains that exact L2 outref (accepting either raw
   @RootMembershipProof@ or @StructuredDataCarriage@).
-}
module Midgard.FaultProof.WithdrawnInput (
  withdrawnInputStep01,
  withdrawnReferenceInputStep01,
  withdrawnSelectInput,
  withdrawnFinalize,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.FieldOpening (Anchor (BodyAnchor), popenedFieldView)
import Midgard.FaultProof.NativeTx (NativeTxMove (..), nativeTxStep)
import Midgard.FaultProof.Step (Final (..), Finish (..), Move (..), finalStep, indexedStep)
import Midgard.FaultProof.StructuredDataCarriage (presolve)
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (pat, pats, pcaseInt, pconstr, pconstrFields, pconstrOf, pinvert, pisEmpty, pnonEmpty, (#&&))
import Midgard.Lib.NativeTx.Compact (TxCompactView (..))
import Midgard.Lib.NativeTx.Components (MidgardTxInput (..))
import Midgard.Lib.NativeTx.MachineWalk.Advance (pspendInputAt)
import Midgard.Lib.TransitionTrace (pverifyRootMembershipWithBytesOf, withdrawalsRootDomain)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))

{- | @withdrawn_input/step_01@. Parameters, in blueprint order:
@step_02_validator_script_hash@, @computation_thread_token_policy_id@,
@hub_oracle@. Takes @NativeTxInclusionCarriage@.
-}
withdrawnInputStep01 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
withdrawnInputStep01 env = plam $ \next threadPolicy hub ->
  nativeTxStep env threadPolicy hub [] (forwardWithdrawnStep01 next)

{- | @withdrawn_reference_input/step_01@. Parameters, in blueprint order:
@step_02_validator_script_hash@, @computation_thread_token_policy_id@,
@hub_oracle@. Takes @NativeTxInclusionCarriage@.
-}
withdrawnReferenceInputStep01 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
withdrawnReferenceInputStep01 env = plam $ \next threadPolicy hub ->
  nativeTxStep env threadPolicy hub [] (forwardWithdrawnStep01 next)

forwardWithdrawnStep01 :: Term s PData -> NativeTxMove s -> Term s PBool
forwardWithdrawnStep01 next m =
  pvalid m.view
    #&& m.move.nextHash #== pasByteStr # next
    #&& pats [2, 9] m.header
      ( \case
          [withdrawalsRoot, withdrawalCount] ->
            m.move.nextState #== pconstrOf 0 [pforgetData (pdata m.txId), withdrawalsRoot, withdrawalCount]
          _ -> perror
      )

{- | Step 2, opening the given field (0 spend inputs, 1 reference inputs).
Parameters, in blueprint order: @step_03_validator_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@.

@Continue(Args { input_index, output_index, opening, index })@ over
@Some(State { bad_tx_id, blocks_withdrawals_root, blocks_withdrawal_count })@.
-}
withdrawnSelectInput :: Integer -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
withdrawnSelectInput field = plam $ \next threadPolicy certificatePolicy ->
  indexedStep threadPolicy [txReferenceInputs] $ \_ args state move ->
    pats [0, 1, 2] (pconstrFields state) $ \case
      [badTxId, withdrawalsRoot, withdrawalCount] ->
        pnonEmpty args $ \opening afterOpening ->
          popenedFieldView
            opening
            (BodyAnchor (pasByteStr # badTxId) 0)
            (pconstant field)
            (pasList # move.field txReferenceInputs)
            (pasByteStr # certificatePolicy)
            $ \view ->
              pspendInputAt view (pasInt # pat 0 afterOpening) $ \input ->
                move.nextHash #== pasByteStr # next
                  #&& move.nextState
                    #== pconstrOf
                      0
                      [ pconstrOf 0 [pforgetData (pdata input.inputTxId), pforgetData (pdata input.inputOutputIndex)]
                      , withdrawalsRoot
                      , withdrawalCount
                      ]
      _ -> perror

{- | Step 3, shared by @withdrawn_input@ and @withdrawn_reference_input@
(byte-identical in the Aiken blueprint). Parameters, in blueprint order:
@fraud_proof_token_policy_id@, @fraud_proof_token_address@,
@computation_thread_token_policy_id@.

@Continue(Args { input_index, output_index, fraud_proof_mint_redeemer_index,
withdrawal_membership })@ over @Some(State { input, blocks_withdrawals_root,
blocks_withdrawal_count })@.
-}
withdrawnFinalize :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
withdrawnFinalize = plam $ \proofPolicy proofAddress threadPolicy ->
  finalStep Final {proofPolicy, proofAddress, threadPolicy} [txReferenceInputs] $ \finish ->
    pats [0, 1, 2] finish.arguments $ \case
      [outputIndex, proofIndex, membership] ->
        finish.closes (pasInt # outputIndex) (pasInt # proofIndex)
          #&& pconstr
            finish.thread.state
            ( \optTag optFields ->
                pcaseInt
                  optTag
                  [ pats [0, 1, 2] (pconstrFields (pat 0 optFields)) $ \case
                      [withdrawnInput, withdrawalsRoot, withdrawalCount] ->
                        plet
                          ( pconstr membership $ \mTag mFields ->
                              pif
                                (mTag #== 0 #&& pnonEmpty mFields (\_ rest -> pinvert (pisEmpty rest)))
                                membership
                                (presolve # membership # (pasList # finish.field txReferenceInputs))
                          )
                          $ \mem ->
                            pats [4, 5] (pconstrFields mem) $ \case
                              [keyData, valueData] ->
                                pats [0, 2] (pconstrFields valueData) $ \case
                                  [bodyData, validityData] ->
                                    validityData #== pconstant (Constr 0 [])
                                      #&& pat 0 (pconstrFields bodyData) #== withdrawnInput
                                      #&& pverifyRootMembershipWithBytesOf withdrawalsRootDomain
                                        # mem
                                        # (pasByteStr # withdrawalsRoot)
                                        # (pasInt # withdrawalCount)
                                        # (pserialiseData # keyData)
                                        # (pserialiseData # valueData)
                                  _ -> perror
                              _ -> perror
                      _ -> perror
                  ]
            )
      _ -> perror

pvalid :: TxCompactView s -> Term s PBool
pvalid view = pmatch view.validityCode $ \case
  PJust code -> code #== 0
  PNothing -> pconstant False
