{-# LANGUAGE DuplicateRecordFields #-}

{- | Zero-input fault-proof family (P015):
ports @onchain/aiken/validators/fraud-proofs/zero-input/step-01.ak@,
@step-02.ak@, and @onchain/aiken/lib/midgard/fraud-proofs/zero-input/rule.ak@.
-}
module Midgard.FaultProof.ZeroInput (
  zeroInputStep01,
  zeroInputStep02,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.FieldOpening (Anchor (BodyAnchor), popenedFieldView, spendInputsFieldIndex)
import Midgard.FaultProof.FirstFault (pbindPhaseReason, pterminalPhaseContradictionV1)
import Midgard.FaultProof.Step (Final (..), Finish (..), finalStep)
import Midgard.FaultProof.SubjectStep (SubjectSource (..), psubjectStep01)
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (pat, pats, pconstr, pconstrFields, pconstrOf, pfieldsN, pguard, (#&&))
import Midgard.Lib.NativeTx.FieldAccess.Views (pfieldItemCount)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))

-- | @EmptyInputs@ constructor of @RejectionReasonV1@.
emptyInputsReason :: Data
emptyInputsReason = Constr 2 []

{- | @zero_input/step_01@. Parameters, in blueprint order:
@step_02_validator_script_hash@, @computation_thread_token_policy_id@, @hub_oracle@.
-}
zeroInputStep01 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
zeroInputStep01 env = plam $ \step02Hash threadPolicy hub ctx ->
  plet (plam $ \subject -> pconstrOf 0 [pbindPhaseReason subject (pconstant emptyInputsReason) 3]) $ \mkState ->
    psubjectStep01 env False step02Hash threadPolicy hub (\src -> mkState # src.ssSubject) ctx

{- | @zero_input/step_02@. Parameters, in blueprint order:
@fraud_proof_token_policy_id@, @fraud_proof_token_address@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@.
-}
zeroInputStep02 :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
zeroInputStep02 = plam $ \proofPolicy proofAddress threadPolicy certPolicy ctx ->
  finalStep
    Final {proofPolicy, proofAddress, threadPolicy}
    [txReferenceInputs]
    ( \finish ->
        pfieldsN 3 finish.arguments $ \case
          [outputIndex, proofIndex, spendInputsOpening] -> \_ ->
            finish.closes (pasInt # outputIndex) (pasInt # proofIndex)
              #&& pconstr finish.thread.state
                ( \optTag optFields ->
                    pguard (optTag #== 0) $
                      plet (pat 0 (pconstrFields (pat 0 optFields))) $ \subject ->
                        pats [2, 3] (pconstrFields subject) $ \case
                          [kindD, txIdD] ->
                            popenedFieldView
                              spendInputsOpening
                              (BodyAnchor (pasByteStr # txIdD) (pasInt # kindD))
                              (pconstant spendInputsFieldIndex)
                              (pasList # finish.field txReferenceInputs)
                              (pasByteStr # certPolicy)
                              $ \view ->
                                pterminalPhaseContradictionV1 subject (pconstant emptyInputsReason) 3 (pfieldItemCount view #== 0)
                          _ -> perror
                )
          _ -> error "pfieldsN 3 binds three fields"
    )
    ctx
