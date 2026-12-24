{-# LANGUAGE DuplicateRecordFields #-}

{- | Observer-order-invalid fault-proof family (P032): ports
@onchain/aiken/lib/midgard/fraud-proofs/observer-order-invalid/rule.ak@ and
all four validators under
@onchain/aiken/validators/fraud-proofs/observer-order-invalid/@:

* @step_01.main@: opens an accepted or forced @VerdictSubjectV1@ and binds
  @observer_index@ into @AuthenticationStateV1.Bound { bound }@.
* @step_02.main@: opens field 3 (fixed 30-byte stride, non-provisional) and
  initialises @ScanStateV1@.
* @step_03.main@: resumes the field-3 walk up to 24 items per transaction,
  checking strict ascending order up to @observer_index@; self-loops while
  scanning, or routes @DecisionStateV1@ to @step_04@.
* @step_04.main@: finalizer verifying @terminal_contradiction_v1@ (also
  byte-identical to @mint_declared_asset_limit/step_04.main@ in @plutus.json@).

Off-chain decoder audit: @demo/midgard-fault-proofs/src/observer-order-invalid/@
decodes only step datums (@VerdictSubjectV1@, @ScanStateV1@) and MPF proofs,
never any spend redeemer. All written datums match the canonical wire layout;
spend redeemers are read by position (D1).
-}
module Midgard.FaultProof.ObserverOrderInvalid (
  observerOrderInvalidReasonTag,
  stagedObserverBudget,
  observerOrderInvalidStep01,
  observerOrderInvalidStep02,
  observerOrderInvalidStep03,
  observerOrderInvalidStep04,
  mintDeclaredAssetLimitStep04,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.FieldOpening (
  Anchor (BodyAnchor),
  popenedFieldWalk,
  presumeOpenedFieldWalk,
  requiredObserversFieldIndex,
 )
import Midgard.FaultProof.FirstFault (pleafAdmitsPhase, pterminalPhaseContradictionByTagV1)
import Midgard.FaultProof.Step (Move (..), classicStep, finalizer, indexedStep)
import Midgard.FaultProof.SubjectStep (SubjectSource (..), pboolData, pfromBoolData, psubjectStep01)
import Midgard.FaultProof.Substrate.Proof (
  directionWrongfulRejection,
  popenedRejectionReasonV1,
  pterminalContradictionV1,
 )
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (
  pat,
  pats,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  (#&&),
  (#||),
 )
import Midgard.Lib.NativeTx.FieldAccess.Views (FieldView (..))
import Midgard.Lib.NativeTx.MachineWalk.Advance (pwalkIsComplete, pwalkNext)
import Midgard.Lib.NativeTx.MachineWalk.Opening (FieldWalkCheckpoint (..), pfieldWalkCheckpointHash)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (B, I))

-- | Constructor index of @RejectionReasonV1.ObserverOrderInvalid { observer_index }@.
observerOrderInvalidReasonTag :: Integer
observerOrderInvalidReasonTag = 16

-- | @staged_observer_budget@.
stagedObserverBudget :: Integer
stagedObserverBudget = 24

-- | @observer_order_invalid/step_01.main@.
-- Parameters: @step_02_validator_script_hash@, @computation_thread_token_policy_id@, @hub_oracle@.
observerOrderInvalidStep01 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
observerOrderInvalidStep01 env = plam $ \step02Hash threadPolicy hub ctx ->
  psubjectStep01
    env
    False
    step02Hash
    threadPolicy
    hub
    ( \src ->
        plet (pat 0 src.ssExtraArgs) $ \obsIdxD ->
          pguard
            ( pif
                (pasInt # pat 1 (pconstrFields src.ssSubject) #== pconstant directionWrongfulRejection)
                ( popenedRejectionReasonV1 # src.ssSubject #== pconstrOf observerOrderInvalidReasonTag [obsIdxD]
                    #|| (0 #< pasInt # obsIdxD #&& pinvert (pleafAdmitsPhase src.ssSubject (pconstant True) 6))
                )
                (0 #< pasInt # obsIdxD)
            )
            (pconstrOf 0 [pconstrOf 0 [src.ssSubject, obsIdxD]])
    )
    ctx

-- | @observer_order_invalid/step_02.main@.
-- Parameters: @step_03_validator_script_hash@, @computation_thread_token_policy_id@,
-- @field_preimage_certificate_policy_id@.
observerOrderInvalidStep02 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
observerOrderInvalidStep02 = plam $ \step03HashData threadPolicy certPolicyData ctx ->
  classicStep
    threadPolicy
    [txReferenceInputs]
    ( \args cont ->
        pconstr args $ \actTag actFields ->
          pguard (actTag #== 0) $
            pfieldsN 3 actFields $ \case
              [inIdxD, outIdxD, opening] -> \_ ->
                cont (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
                  pconstr move.thread.state $ \optTag optFields ->
                    pguard (optTag #== 0) $
                      pconstr (pat 0 optFields) $ \stTag stFields ->
                        pguard (stTag #== 0) $
                          pats [0, 1] (pconstrFields (pat 0 stFields)) $ \case
                            [subject, obsIdxD] ->
                              pats [2, 3] (pconstrFields subject) $ \case
                                [kindD, txIdD] ->
                                  popenedFieldWalk
                                    opening
                                    (BodyAnchor (pasByteStr # txIdD) (pasInt # kindD))
                                    (pconstant requiredObserversFieldIndex)
                                    (pasList # move.field txReferenceInputs)
                                    (pasByteStr # certPolicyData)
                                    $ \view start ->
                                      pguard (pinvert view.fvProvisional) $
                                        plet (pfieldWalkCheckpointHash start) $ \ckHash ->
                                          move.nextHash #== pasByteStr # step03HashData
                                            #&& move.nextState
                                              #== pconstrOf
                                                0
                                                [ subject
                                                , obsIdxD
                                                , pB ckHash
                                                , pconstant (I 0)
                                                , pconstant (B "")
                                                , pconstant (I 0)
                                                ]
                                _ -> perror
                            _ -> perror
              _ -> error "pfieldsN 3 binds three fields"
    )
    ctx

-- | @observer_order_invalid/step_03.main@.
-- Parameters: @step_04_validator_script_hash@, @computation_thread_token_policy_id@,
-- @field_preimage_certificate_policy_id@.
observerOrderInvalidStep03 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
observerOrderInvalidStep03 = plam $ \step04HashData threadPolicy certPolicyData ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest state move ->
        pfieldsN 3 rest $ \case
          [opening, ckBytesD, budgetD] -> \_ ->
            plet (pasInt # budgetD) $ \budget ->
              pguard (0 #< budget #&& budget #<= pconstant stagedObserverBudget) $
                pfieldsN 6 (pconstrFields state) $ \case
                  [subject, obsIdxD, ckHashD, seenD, prevObsD, outcomeD] -> \_ ->
                    pguard (pasInt # outcomeD #== 0) $
                      pats [1, 2, 3] (pconstrFields subject) $ \case
                        [dirD, kindD, txIdD] ->
                          plet (pasInt # obsIdxD) $ \obsIdx ->
                            plet (pasInt # dirD #== pconstant directionWrongfulRejection) $ \isDirB ->
                              presumeOpenedFieldWalk
                                opening
                                (BodyAnchor (pasByteStr # txIdD) (pasInt # kindD))
                                (pconstant requiredObserversFieldIndex)
                                (pasByteStr # ckHashD)
                                (pasByteStr # ckBytesD)
                                (pasList # move.field txReferenceInputs)
                                (pasByteStr # certPolicyData)
                                $ \view resumed ->
                                  plet
                                    ( plam $ \isViolation ->
                                        move.nextHash #== pasByteStr # step04HashData
                                          #&& move.nextState #== pconstrOf 0 [subject, obsIdxD, pboolData isViolation]
                                    )
                                    $ \finishDecision ->
                                      let go = pfix $ \self -> plam $ \seen prevObs left wcNext wcOffset ->
                                            let here = resumed {wcNext, wcOffset}
                                             in pif
                                                  (obsIdx #< 0 #|| pwalkIsComplete here)
                                                  ( pguard (obsIdx #< 0 #|| seen #<= obsIdx) $
                                                      finishDecision # pconstant False
                                                  )
                                                  $ pif
                                                    (left #== 0)
                                                    ( pguard (pinvert (pwalkIsComplete here)) $
                                                        move.nextHash #== move.thread.ownHash
                                                          #&& move.nextState
                                                            #== pconstrOf
                                                              0
                                                              [ subject
                                                              , obsIdxD
                                                              , pB (pfieldWalkCheckpointHash here)
                                                              , pI seen
                                                              , pB prevObs
                                                              , pconstant (I 0)
                                                              ]
                                                    )
                                                    ( pwalkNext view here $ \item advanced ->
                                                        pguard
                                                          ( wcNext #== seen
                                                              #&& wcNext #<= obsIdx
                                                              #&& plengthBS # item #== 28
                                                              #&& (wcNext #== 0 #|| plengthBS # prevObs #== 28)
                                                          )
                                                          $ pif
                                                            (wcNext #== obsIdx)
                                                            (finishDecision # pinvert (prevObs #< item))
                                                            ( pif
                                                                (wcNext #== 0 #|| prevObs #< item)
                                                                (self # (seen + 1) # item # (left - 1) # advanced.wcNext # advanced.wcOffset)
                                                                (pguard isDirB (finishDecision # pconstant False))
                                                            )
                                                    )
                                       in pif
                                            (isDirB #&& (obsIdx #< 0 #|| resumed.wcItemCount #<= obsIdx))
                                            (finishDecision # pconstant False)
                                            (go # (pasInt # seenD) # (pasByteStr # prevObsD) # budget # resumed.wcNext # resumed.wcOffset)
                        _ -> perror
                  _ -> \_ -> perror
          _ -> error "pfieldsN 3 binds three fields"
    )
    ctx

{- | @observer_order_invalid/step_04.main@.
Parameters: @fraud_proof_token_policy_id@, @fraud_proof_token_address@,
@computation_thread_token_policy_id@.
-}
observerOrderInvalidStep04 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
observerOrderInvalidStep04 = finalizer $ \thread ->
  pconstr thread.state $ \optTag optFields ->
    pguard (optTag #== 0) $
      pats [0, 2] (pconstrFields (pat 0 optFields)) $ \case
        [subjectD, violationD] -> pterminalPhaseContradictionByTagV1 subjectD observerOrderInvalidReasonTag 6 (pfromBoolData # violationD)
        _ -> perror

{- | @mint_declared_asset_limit/step_04.main@.
Parameters: @fraud_proof_token_policy_id@, @fraud_proof_token_address@,
@computation_thread_token_policy_id@.
-}
mintDeclaredAssetLimitStep04 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
mintDeclaredAssetLimitStep04 = finalizer $ \thread ->
  pconstr thread.state $ \optTag optFields ->
    pguard (optTag #== 0) $
      pats [0, 2] (pconstrFields (pat 0 optFields)) $ \case
        [subjectD, violationD] -> pterminalContradictionV1 # subjectD # (pfromBoolData # violationD)
        _ -> perror
