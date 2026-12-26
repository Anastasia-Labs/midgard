{-# LANGUAGE DuplicateRecordFields #-}

{- | Invalid-signature fault-proof family (P018):
ports @onchain/aiken/validators/fraud-proofs/invalid-signature/step-01.ak@,
@step-02.ak@, and @onchain/aiken/lib/midgard/fraud-proofs/invalid-signature/rule.ak@.
-}
module Midgard.FaultProof.InvalidSignature (
  invalidSignatureStep01,
  invalidSignatureStep02,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.FieldOpening (Anchor (WitnessAnchor), addressWitnessesFieldIndex, popenedFieldView)
import Midgard.FaultProof.FirstFault (pleafAdmitsPhase)
import Midgard.FaultProof.Step (Final (..), Finish (..), finalStep)
import Midgard.FaultProof.SubjectStep (SubjectSource (..), psubjectStep01)
import Midgard.FaultProof.Substrate.Proof (
  directionWrongfulAcceptance,
  popenedRejectionReasonV1,
  psubjectIsCanonical,
 )
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (pat, pats, pconstr, pconstrFields, pconstrOf, pfieldsN, pguard, pinvert, (#&&), (#||))
import Midgard.Lib.NativeTx.Compact (TxCompactView (..))
import Midgard.Lib.NativeTx.Components.Decode (MidgardAddressWitness (..), pdecodeMidgardAddressWitnessCbor)
import Midgard.Lib.NativeTx.FieldAccess.Views (pfieldItemAt, pfieldItemCount)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC

pverifyEd25519 :: Term s (PByteString :--> PByteString :--> PByteString :--> PBool)
pverifyEd25519 = punsafeBuiltin PLC.VerifyEd25519Signature

{- | @invalid_signature/step_01@. Parameters, in blueprint order:
@step_02_validator_script_hash@, @computation_thread_token_policy_id@, @hub_oracle@.
-}
invalidSignatureStep01 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
invalidSignatureStep01 env = plam $ \step02Hash threadPolicy hub ctx ->
  plet (plam $ \subject wsHash -> pconstrOf 0 [subject, pforgetData (pdata wsHash)]) $ \mkState ->
    psubjectStep01 env True step02Hash threadPolicy hub (\src -> mkState # src.ssSubject # src.ssView.witnessSetHash) ctx

{- | @invalid_signature/step_02@. Parameters, in blueprint order:
@computation_thread_token_policy_id@, @fraud_proof_token_policy_id@,
@fraud_proof_token_address@, @field_preimage_certificate_policy_id@
(note @threadPolicy@ is first, unlike the other step-02 finalizers).
-}
invalidSignatureStep02 :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
invalidSignatureStep02 = plam $ \threadPolicy proofPolicy proofAddress certPolicy ctx ->
  finalStep
    Final {proofPolicy, proofAddress, threadPolicy}
    [txReferenceInputs]
    ( \finish ->
        pfieldsN 4 finish.arguments $ \case
          [outputIndex, proofIndex, addrTxWitsOpening, badWitIndexD] -> \_ ->
            finish.closes (pasInt # outputIndex) (pasInt # proofIndex)
              #&& pconstr finish.thread.state
                ( \optTag optFields ->
                    pguard (optTag #== 0) $
                      pats [0, 1] (pconstrFields (pat 0 optFields)) $ \case
                        [subject, wsHashD] ->
                          pats [1, 2, 3] (pconstrFields subject) $ \case
                            [dirD, kindD, txIdD] ->
                              plet (pasByteStr # txIdD) $ \txId ->
                                popenedFieldView
                                  addrTxWitsOpening
                                  (WitnessAnchor txId (pasByteStr # wsHashD) (pasInt # kindD))
                                  (pconstant addressWitnessesFieldIndex)
                                  (pasList # finish.field txReferenceInputs)
                                  (pasByteStr # certPolicy)
                                  $ \view ->
                                    plet (pasInt # badWitIndexD) $ \witIdx ->
                                      plet (0 #<= witIdx #&& witIdx #< pfieldItemCount view) $ \inRange ->
                                        plet
                                          ( pif
                                              inRange
                                              ( pdecodeMidgardAddressWitnessCbor (pfieldItemAt view witIdx) $ \w ->
                                                  pverifyEd25519 # w.verificationKey # txId # w.signature
                                              )
                                              (pconstant False)
                                          )
                                          $ \sigValid ->
                                            pguard (psubjectIsCanonical # subject) $
                                              plet (inRange #&& pinvert sigValid) $ \faultHolds ->
                                                pif
                                                  (pasInt # dirD #== pconstant directionWrongfulAcceptance)
                                                  faultHolds
                                                  ( plet (popenedRejectionReasonV1 # subject) $ \reason ->
                                                      pif
                                                        (reason #== pconstrOf 7 [badWitIndexD])
                                                        (pinvert faultHolds)
                                                        ( faultHolds
                                                            #&& ( pinvert (pleafAdmitsPhase subject (pconstant True) 4)
                                                                    #|| pconstr reason (\rTag rFs -> rTag #== 7 #&& witIdx #< pasInt # pat 0 rFs)
                                                                )
                                                        )
                                                  )
                            _ -> perror
                        _ -> perror
                )
          _ -> error "pfieldsN 4 binds four fields"
    )
    ctx
