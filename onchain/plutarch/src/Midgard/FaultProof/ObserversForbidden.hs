{-# LANGUAGE DuplicateRecordFields #-}

{- | Observers-forbidden-on-untagged-network fault-proof family (P017):
ports @onchain/aiken/validators/fraud-proofs/observers-forbidden-on-untagged-network/step-01.ak@,
@step-02.ak@, and @rule.ak@.
-}
module Midgard.FaultProof.ObserversForbidden (
  observersForbiddenStep01,
  observersForbiddenStep02,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.FieldOpening (requiredObserversFieldIndex)
import Midgard.FaultProof.FirstFault (pbindPhaseReason, pterminalPhaseContradictionV1)
import Midgard.FaultProof.Step (Final (..), Finish (..), finalStep)
import Midgard.FaultProof.SubjectStep (SubjectSource (..), psubjectStep01)
import Midgard.FaultProof.Substrate.Proof (directionWrongfulRejection, popenedRejectionReasonV1)
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (pat, pats, pcaseInt, pconstr, pconstrFields, pconstrOf, pfieldsN, pguard, pinvert, pisBare, (#&&), (#/=), (#||))
import Midgard.Lib.NativeTx.Compact (NativeTxBodyCompact (..), TxCompactView (..), pverifyTxCompactCborV1)
import Midgard.Lib.NativeTx.FieldAccess.Views (Door (Walked), Half (BodyField), Verified (..), noWitnessSet, pfieldItemCount, pfieldView)
import Midgard.Lib.ScriptLanguageViews (emptyScriptIntegrityHash)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))

-- | @ObserversForbiddenOnUntaggedNetwork@ constructor of @RejectionReasonV1@.
observersForbiddenReason :: Data
observersForbiddenReason = Constr observersForbiddenTag []

observersForbiddenTag :: Integer
observersForbiddenTag = 15

-- | @untagged_network_id@: scalar 255.
untaggedNetworkId :: Integer
untaggedNetworkId = 255

{- | @observers_forbidden_on_untagged_network/step_01@. Parameters, in blueprint order:
@step_02_validator_script_hash@, @computation_thread_token_policy_id@, @hub_oracle@.
-}
observersForbiddenStep01 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
observersForbiddenStep01 env = plam $ \step02Hash threadPolicy hub ctx ->
  plet
    ( plam $ \subject networkId ->
        pconstrOf
          0
          [ pbindPhaseReason subject (pconstant observersForbiddenReason) 6
          , pforgetData (pdata networkId)
          ]
    )
    $ \mkState ->
      psubjectStep01 env False step02Hash threadPolicy hub (\src -> mkState # src.ssSubject # src.ssView.body.networkId) ctx

{- | @observers_forbidden_on_untagged_network/step_02@. Parameters, in blueprint order:
@fraud_proof_token_policy_id@, @fraud_proof_token_address@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@.

Verifies the compact CBOR once and reuses the resulting 'TxCompactView' for
both the body checks (@network_id@, @script_integrity_hash@) and the field-3
door, where Aiken calls @verify_tx_compact_cbor_v1@ twice.
-}
observersForbiddenStep02 :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
observersForbiddenStep02 = plam $ \proofPolicy proofAddress threadPolicy certPolicy ctx ->
  finalStep
    Final {proofPolicy, proofAddress, threadPolicy}
    [txReferenceInputs]
    ( \finish ->
        pfieldsN 3 finish.arguments $ \case
          [outputIndex, proofIndex, thirdArg] -> \_ ->
            finish.closes (pasInt # outputIndex) (pasInt # proofIndex)
              #&& pconstr finish.thread.state
                ( \optTag optFields ->
                    pguard (optTag #== 0) $
                      pats [0, 1] (pconstrFields (pat 0 optFields)) $ \case
                        [subject, networkIdD] ->
                          pats [1, 2, 3] (pconstrFields subject) $ \case
                            [dirD, kindD, txIdD] ->
                              plet (pasByteStr # txIdD) $ \txId ->
                                plet (pasInt # kindD) $ \kind ->
                                  plet (pasInt # networkIdD) $ \networkId ->
                                    pconstr finish.payload $ \pTag _ ->
                                      plet
                                        ( pcaseInt pTag
                                            [ pconstr thirdArg $ \tag fields -> pguard (tag #== 0) (pat 0 fields)
                                            , thirdArg
                                            ]
                                        )
                                        $ \compactD ->
                                          pverifyTxCompactCborV1 kind txId (pasByteStr # compactD) $ \compactView ->
                                            pguard (compactView.body.networkId #== networkId) $
                                              pterminalPhaseContradictionV1 subject (pconstant observersForbiddenReason) 6 $
                                                pif
                                                  (pTag #== 0)
                                                  ( pfieldView
                                                        BodyField
                                                        Walked
                                                        (Verified txId compactView)
                                                        noWitnessSet
                                                        (pconstant requiredObserversFieldIndex)
                                                        (pat 1 (pconstrFields thirdArg))
                                                        (pasList # finish.field txReferenceInputs)
                                                        (pasByteStr # certPolicy)
                                                        $ \_ fieldView ->
                                                          pinvert (compactView.body.scriptIntegrityHash #== pconstant emptyScriptIntegrityHash)
                                                            #&& 0 #< pfieldItemCount fieldView
                                                            #&& networkId #== pconstant untaggedNetworkId
                                                  )
                                                  ( pguard
                                                      ( pasInt # dirD #== pconstant directionWrongfulRejection
                                                          #&& pisBare observersForbiddenTag # (popenedRejectionReasonV1 # subject)
                                                          #&& ( networkId #/= pconstant untaggedNetworkId
                                                                  #|| compactView.body.scriptIntegrityHash #== pconstant emptyScriptIntegrityHash
                                                              )
                                                      )
                                                      (pconstant False)
                                                  )
                            _ -> perror
                        _ -> perror
                )
          _ -> error "pfieldsN 3 binds three fields"
    )
    ctx
