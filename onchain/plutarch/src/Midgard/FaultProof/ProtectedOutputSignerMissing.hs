{-# LANGUAGE DuplicateRecordFields #-}

{- | Protected-output-signer-missing fault-proof family (P019):
ports @onchain/aiken/validators/fraud-proofs/protected-output-signer-missing/step-01.ak@,
@step-02.ak@, and @rule.ak@.
-}
module Midgard.FaultProof.ProtectedOutputSignerMissing (
  protectedOutputSignerMissingStep01,
  protectedOutputSignerMissingStep02,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.FieldOpening (
  Anchor (BodyAnchor),
  outputsFieldIndex,
  popenedCertifiedFieldItem,
  popenedCertifiedFieldItemCount,
 )
import Midgard.FaultProof.Step (Move (..), indexedStep)
import Midgard.FaultProof.SubjectStep (SubjectSource (..), pbindOpenedOptionalReason, pfromBoolData, psubjectStep01)
import Midgard.FaultProof.Substrate.Proof (directionWrongfulRejection)
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (pat, pats, pconstrFields, pconstrOf, pfieldsN, pguard, pinvert, (#&&), (#||))
import Midgard.Lib.NativeTx.Compact (TxCompactView (..))
import Midgard.Lib.NativeTx.Components.Decode (MidgardAddress (..), pdecodeMidgardTxOutputAddressCbor)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (B, Constr))

{- | @protected_output_signer_missing/step_01@. Parameters, in blueprint order:
@step_02_hash@, @computation_thread_policy@, @hub_oracle@.
-}
protectedOutputSignerMissingStep01 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
protectedOutputSignerMissingStep01 env = plam $ \step02Hash threadPolicy hub ctx ->
  plet
    ( plam $ \subject outputIndexD wsHash ->
        plet (pasInt # outputIndexD) $ \_ ->
          plet (pbindOpenedOptionalReason # subject # pconstrOf 29 [outputIndexD]) $ \boundSubject ->
            pconstrOf
              0
              [ pconstrOf 0 [boundSubject, outputIndexD]
              , pforgetData (pdata wsHash)
              ]
    )
    $ \mkState ->
      psubjectStep01
        env
        False
        step02Hash
        threadPolicy
        hub
        (\src -> mkState # src.ssSubject # pat 0 src.ssExtraArgs # src.ssView.witnessSetHash)
        ctx

{- | @protected_output_signer_missing/step_02@. Parameters, in blueprint order:
@scan_hash@, @terminal_hash@, @computation_thread_policy@,
@certificate_policy@, @grammar_certificate_policy@.
-}
protectedOutputSignerMissingStep02 :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
protectedOutputSignerMissingStep02 = plam $ \scanHashData terminalHashData threadPolicy certPolicyData grammarPolicyData ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest state move ->
        pfieldsN 3 rest $ \case
          [opening, outOfRangeD, grammarRefD] -> \_ ->
            pats [0, 1] (pconstrFields state) $ \case
              [boundD, wsHashD] ->
                pats [0, 1] (pconstrFields boundD) $ \case
                  [subject, boundOutputIndexD] ->
                    pats [1, 2, 3] (pconstrFields subject) $ \case
                      [dirD, kindD, txIdD] ->
                        plet (pasInt # boundOutputIndexD) $ \boundOutputIndex ->
                          plet (pasList # move.field txReferenceInputs) $ \refs ->
                            plet (pasByteStr # certPolicyData) $ \certPolicy ->
                              plet (pasByteStr # grammarPolicyData) $ \grammarPolicy ->
                                let anchor = BodyAnchor (pasByteStr # txIdD) (pasInt # kindD)
                                 in plet
                                      ( pdelay $
                                          pguard (pasInt # dirD #== pconstant directionWrongfulRejection) $
                                            move.nextHash #== pasByteStr # terminalHashData
                                              #&& move.nextState
                                              #== pconstrOf 0 [subject, pconstant (Constr 0 []), pconstant (Constr 0 [])]
                                      )
                                      $ \directExit ->
                                        pif
                                          (pfromBoolData # outOfRangeD)
                                          ( pguard
                                              ( boundOutputIndex #< 0
                                                  #|| popenedCertifiedFieldItemCount
                                                    opening
                                                    anchor
                                                    (pconstant outputsFieldIndex)
                                                    grammarRefD
                                                    refs
                                                    certPolicy
                                                    grammarPolicy
                                                  #<= boundOutputIndex
                                              )
                                              (pforce directExit)
                                          )
                                          ( pdecodeMidgardTxOutputAddressCbor
                                              ( popenedCertifiedFieldItem
                                                  opening
                                                  anchor
                                                  (pconstant outputsFieldIndex)
                                                  boundOutputIndex
                                                  grammarRefD
                                                  refs
                                                  certPolicy
                                                  grammarPolicy
                                              )
                                              $ \addr ->
                                                pif
                                                  (addr.protected #&& pinvert addr.paymentIsScript)
                                                  ( move.nextHash #== pasByteStr # scanHashData
                                                      #&& move.nextState
                                                      #== pconstrOf
                                                        0
                                                        [ subject
                                                        , wsHashD
                                                        , pforgetData (pdata addr.paymentHash)
                                                        , pconstant (B "")
                                                        ]
                                                  )
                                                  (pforce directExit)
                                          )
                      _ -> perror
                  _ -> perror
              _ -> perror
          _ -> error "pfieldsN 3 binds three fields"
    )
    ctx
