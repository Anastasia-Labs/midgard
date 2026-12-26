{-# LANGUAGE DuplicateRecordFields #-}

{- | Spend-input-signer-missing fault-proof family (P025): ports
@onchain/aiken/validators/fraud-proofs/spend-input-signer-missing/{step-01,step-01-pre-state,step-02}.ak@
and @onchain/aiken/lib/midgard/fraud-proofs/spend-input-signer-missing/rule.ak@.
-}
module Midgard.FaultProof.SpendInputSignerMissing (
  spendInputSignerMissingStep01,
  spendInputSignerMissingStep01PreState,
  spendInputSignerMissingStep02,
) where

import Midgard.Env (Env, defaultProfile)
import Midgard.FaultProof.Common (phash28)
import Midgard.FaultProof.FieldOpening (Anchor (BodyAnchor), popenedFieldView, spendInputsFieldIndex)
import Midgard.FaultProof.Inclusion (pverifyMembershipCarried)
import Midgard.FaultProof.Step (Move (..), indexedStep)
import Midgard.FaultProof.SubjectStep (SubjectSource (..), pbindOpenedOptionalReason, psubjectStep01)
import Midgard.FaultProof.Substrate.Proof (
  EventPreState (..),
  directionWrongfulRejection,
  psubjectEventPreRootV1,
  psubjectEventStepIndexV1,
  psubjectSelectedEventPreStateV1,
 )
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Context (txRedeemers, txReferenceInputs)
import Midgard.Lib.Data (pat, pats, pcaseInt, pconstr, pconstrFields, pconstrOf, pfieldsN, pguard, (#&&), (#||))
import Midgard.Lib.LedgerOutput (CanonicalAddress (..), pcanonicalAddress)
import Midgard.Lib.LedgerOutput.Commitment (PCommitment (..), pdecodeCommitment)
import Midgard.Lib.LinkedList (pnodeKey)
import Midgard.Lib.NativeTx.Compact (TxCompactView (..))
import Midgard.Lib.NativeTx.Components (MidgardTxInput (..))
import Midgard.Lib.NativeTx.MachineWalk.Advance (pspendInputAt, pspendInputCount)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptProof (pencodeMidgardTxInput)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (B, Constr))

{- | @spend_input_signer_missing/step_01@. Parameters, in blueprint order:
@step_01_pre_state_hash@, @thread_policy@, @hub_oracle@.
-}
spendInputSignerMissingStep01 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
spendInputSignerMissingStep01 env = plam $ \nextHash threadPolicy hub ctx ->
  plet
    ( plam $ \subject inputIndexD wsHash ->
        plet (pasInt # inputIndexD) $ \_ ->
          -- SpendInputSignerMissing { input_index } = Constr 23 [I input_index].
          plet (pbindOpenedOptionalReason # subject # pconstrOf 23 [inputIndexD]) $ \boundSubject ->
            pconstrOf 0 [boundSubject, inputIndexD, pforgetData (pdata wsHash)]
    )
    $ \mkState ->
      psubjectStep01
        env
        False
        nextHash
        threadPolicy
        hub
        (\src -> mkState # src.ssSubject # pat 0 src.ssExtraArgs # src.ssView.witnessSetHash)
        ctx

{- | @spend_input_signer_missing/step_01_pre_state@. Parameters, in blueprint
order: @step_02_hash@, @thread_policy@.

Supports both the 1-hop inline fast path (arm 0) and a resumable 2-hop
self-loop (arm 1 @StageEvent@ -> arm 2 @FinishStep@) that verifies each MPF
proof separately via carried counted membership (@phas@ or
@mpf_chunked_verify@).
-}
spendInputSignerMissingStep01PreState :: Term s (PData :--> PData :--> PData :--> PUnit)
spendInputSignerMissingStep01PreState = plam $ \step02Hash threadPolicy ctx ->
  indexedStep
    threadPolicy
    [txRedeemers]
    ( \arm args state move ->
        pconstr state $ \sTag sFs ->
          pcaseInt
            arm
            [ -- 0: inline 1-hop fast path (State = Constr 0 [subject, inputIdx, wsHash])
              pguard (sTag #== 0) $
                pfieldsN 3 args $ \case
                  [header, eventMembership, stepMembership] -> \_ ->
                    pats [0, 1, 2] sFs $ \case
                      [subject, inputIndexD, wsHashD] ->
                        plet (psubjectEventPreRootV1 # move.thread.name # subject # header # eventMembership # stepMembership) $ \priorRoot ->
                          pguard (plengthBS # priorRoot #== 32) $
                            move.nextHash #== pasByteStr # step02Hash
                              #&& move.nextState #== pconstrOf 0 [subject, inputIndexD, pB priorRoot, wsHashD]
                      _ -> perror
                  _ -> error "pfieldsN 3 binds three fields"
            , -- 1: StageEvent { input_index, output_index, header, carried_event_membership }
              pguard (sTag #== 0) $
                pfieldsN 2 args $ \case
                  [header, eventMembership] -> \_ ->
                    pats [0, 1, 2] sFs $ \case
                      [subject, inputIndexD, wsHashD] ->
                        pguard (phash28 header #== pnodeKey 4 move.thread.name) $
                          plet (psubjectEventStepIndexV1 defaultProfile header subject eventMembership (pasMap # move.field txRedeemers)) $ \stepIdx ->
                            move.nextHash #== move.thread.ownHash
                              #&& move.nextState #== pconstrOf 1 [subject, inputIndexD, wsHashD, pI stepIdx]
                      _ -> perror
                  _ -> error "pfieldsN 2 binds two fields"
            , -- 2: FinishStep { input_index, output_index, header, carried_step_membership }
              pguard (sTag #== 1) $
                pfieldsN 2 args $ \case
                  [header, stepMembership] -> \_ ->
                    pats [0, 1, 2, 3] sFs $ \case
                      [subject, inputIndexD, wsHashD, stepIdxD] ->
                        pguard (phash28 header #== pnodeKey 4 move.thread.name) $
                          psubjectSelectedEventPreStateV1 defaultProfile header subject (pasInt # stepIdxD) stepMembership (pasMap # move.field txRedeemers) $ \preSt ->
                            pguard (plengthBS # preSt.preRoot #== 32) $
                              move.nextHash #== pasByteStr # step02Hash
                                #&& move.nextState #== pconstrOf 0 [subject, inputIndexD, pB preSt.preRoot, wsHashD]
                      _ -> perror
                  _ -> error "pfieldsN 2 binds two fields"
            ]
    )
    ctx

{- | @spend_input_signer_missing/step_02@. Parameters, in blueprint order:
@scan_hash@, @terminal_hash@, @thread_policy@, @certificate_policy@.
-}
spendInputSignerMissingStep02 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
spendInputSignerMissingStep02 env = plam $ \scanHashData terminalHashData threadPolicy certPolicyData ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs, txRedeemers]
    ( \_ args state move ->
        pfieldsN 3 args $ \case
          [opening, descriptorCborD, membership] -> \_ ->
            pats [0, 1, 2, 3] (pconstrFields state) $ \case
              [subject, inputIndexD, priorRootD, wsHashD] ->
                pats [1, 2, 3] (pconstrFields subject) $ \case
                  [dirD, kindD, txIdD] ->
                    plet (pasInt # inputIndexD) $ \inputIdx ->
                      popenedFieldView
                        opening
                        (BodyAnchor (pasByteStr # txIdD) (pasInt # kindD))
                        (pconstant spendInputsFieldIndex)
                        (pasList # move.field txReferenceInputs)
                        (pasByteStr # certPolicyData)
                        $ \view ->
                          plet
                            ( pdelay $
                                pguard (pasInt # dirD #== pconstant directionWrongfulRejection) $
                                  move.nextHash #== pasByteStr # terminalHashData
                                    #&& move.nextState #== pconstrOf 0 [subject, pconstant (Constr 0 []), pconstant (Constr 0 [])]
                            )
                            $ \directExit ->
                              pif
                                (inputIdx #< 0 #|| pspendInputCount view #<= inputIdx)
                                (pforce directExit)
                                ( pspendInputAt view inputIdx $ \inp ->
                                    plet (pasByteStr # descriptorCborD) $ \descriptorCbor ->
                                      pguard
                                        ( pverifyMembershipCarried
                                            env
                                            membership
                                            (pasByteStr # priorRootD)
                                            (pencodeMidgardTxInput inp.inputTxId inp.inputOutputIndex)
                                            descriptorCbor
                                            (pasMap # move.field txRedeemers)
                                        )
                                        $ pmatch (pdecodeCommitment # descriptorCbor)
                                        $ \desc ->
                                          pguard (desc.outputIndex #== inp.inputOutputIndex) $
                                            pcanonicalAddress desc.address perror $ \addr ->
                                              pif
                                                addr.paymentIsScript
                                                (pforce directExit)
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
                                )
                  _ -> perror
              _ -> perror
          _ -> error "pfieldsN 3 binds three fields"
    )
    ctx
