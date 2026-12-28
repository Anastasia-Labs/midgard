{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Port of the @native_script_decoding@ fault-proof family (P073: all six
validators under @validators/fraud-proofs/native-script-decoding/@, sharing
"Midgard.FaultProof.NativeScriptDecoding.Engine"):

* @fraud_proofs/native_script_decoding/step_01.main@ ('nativeScriptDecodingStep01')
* @fraud_proofs/native_script_decoding/step_02.main@ ('nativeScriptDecodingStep02')
* @fraud_proofs/native_script_decoding/step_03_open_subject.main@ ('nativeScriptDecodingStep03OpenSubject')
* @fraud_proofs/native_script_decoding/step_03_bind_descriptor.main@ ('nativeScriptDecodingStep03BindDescriptor')
* @fraud_proofs/native_script_decoding/step_03_advance_or_close.main@ ('nativeScriptDecodingStep03AdvanceOrClose')
* @fraud_proofs/native_script_decoding/step_04.main@ ('nativeScriptDecodingStep04')

Off-chain decoder audit: @demo/midgard-fault-proofs/src/native-script-decoding/@
decodes only step datums (@Step02..Step04DatumSchema@) and MPF proofs, never
spend redeemers. All six validators enforce D2 same-name sibling-thread
uniqueness via "Midgard.FaultProof.Step" / 'Midgard.FaultProof.Thread.pthreadInput'.
-}
module Midgard.FaultProof.NativeScriptDecoding (
  nativeScriptDecodingStep01,
  nativeScriptDecodingStep02,
  nativeScriptDecodingStep03OpenSubject,
  nativeScriptDecodingStep03BindDescriptor,
  nativeScriptDecodingStep03AdvanceOrClose,
  nativeScriptDecodingStep04,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.Common (phash28)
import Midgard.FaultProof.FieldOpening (
  Anchor (..),
  popenedFieldView,
  referenceInputsFieldIndex,
  spendInputsFieldIndex,
 )
import Midgard.FaultProof.FirstFault (pleafAdmitsPhase, pnetworkOrderContext)
import Midgard.FaultProof.NativeScriptDecoding.Engine (
  PMachineBindResultV1 (..),
  PScanOutcomeV1 (..),
  classPending,
  languageUnbound,
  outpointSourceReference,
  outpointSourceSpend,
  pauthenticatedScanWindowV1,
  pbindMachineV1,
  pbudgetedScanV1,
  phashMachineControlV1,
  ppreBindScanStateV1,
  refusalClassMalformed,
 )
import Midgard.FaultProof.NativeTx (NativeTxMove (..), nativeTxContinue)
import Midgard.FaultProof.Step (Final (..), Finish (..), Move (..), classicStep, finalStep, indexedStep)
import Midgard.FaultProof.SubjectStep (pboolData, pfromBoolData)
import Midgard.FaultProof.Substrate.Proof (
  EventPreState (..),
  directionWrongfulAcceptance,
  directionWrongfulRejection,
  peventPreStateV1,
  popenAcceptedSubjectV1Of,
  popenForcedSubjectV1,
  psubjectEventStepIndexV1,
  psubjectIsCanonical,
  psubjectSelectedEventPreStateV1,
  sourceKindAccepted,
  sourceKindForced,
 )
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Context (txRedeemers, txReferenceInputs)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  pisEmpty,
  pisNone,
  pnoMore,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.LedgerOutput.Commitment (
  PCommitment (..),
  pdecodeCommitment,
  pverifyReferenceScriptChunk,
 )
import Midgard.Lib.LinkedList (pnodeKey)
import Midgard.Lib.Mpf.Proof (phas)
import Midgard.Lib.NativeScript.Scan (
  PStructureControlV1 (..),
  pdecodeStructureControlV1,
  pencodeStructureControlV1,
  pstructureTerminalIsExactV1,
 )
import Midgard.Lib.NativeTx.Compact (TxCompactView (..))
import Midgard.Lib.NativeTx.Components (MidgardTxInput (..))
import Midgard.Lib.NativeTx.MachineWalk.Advance (pspendInputAt, pspendInputCount)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptProof (pencodeMidgardTxInput)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (B, Constr, I))

-- Helpers ---------------------------------------------------------------------

pexpectSome :: Term s PData -> (Term s PData -> Term s r) -> Term s r
pexpectSome optD k =
  pconstr optD $ \tag fs -> pguard (tag #== 0) (k (pat 0 fs))

pconstrWithTail :: Integer -> [Term s PData] -> Term s (PBuiltinList PData) -> Term s PData
pconstrWithTail tag fields tailFs =
  pforgetData (pconstrBuiltin # pconstant tag # foldr (\x xs -> pconsBuiltin # x # xs) tailFs fields)

-- Step 01 ---------------------------------------------------------------------

{- | @fraud_proofs/native_script_decoding/step_01.main@.

Parameters: @step_02_validator_script_hash@, @computation_thread_token_policy_id@,
@hub_oracle@.
-}
nativeScriptDecodingStep01 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
nativeScriptDecodingStep01 env = plam $ \step02HashD threadPolicy hub ctx ->
  classicStep
    threadPolicy
    [txReferenceInputs]
    ( \args continue ->
        plet (pasByteStr # step02HashD) $ \step02Hash ->
          pconstr args $ \tag argFs ->
            pcaseInt
              tag
              [ -- 0: BindNormalTransaction { carriage }
                nativeTxContinue env hub (pat 0 argFs) continue $ \ntx ->
                  pguard (pisNone # ntx.move.thread.state) $
                    ntx.move.nextHash #== step02Hash
                      #&& ntx.move.nextState #== pconstrOf 0 [popenAcceptedSubjectV1Of ntx.txId ntx.view]
              , -- 1: RecordForcedSource { input_index, output_index }
                pfieldsN 2 argFs $ \case
                  [inIdxD, outIdxD] -> \_ ->
                    continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
                      pguard (pisNone # move.thread.state) $
                        move.nextHash #== step02Hash
                          #&& move.nextState #== pconstant (Constr 1 [])
                  _ -> \_ -> perror
              ]
    )
    ctx

-- Step 02 ---------------------------------------------------------------------

{- | @fraud_proofs/native_script_decoding/step_02.main@.

Parameters: @step_03_open_subject_validator_script_hash@,
@computation_thread_token_policy_id@.

Supports both the existing 1-hop inline fast path (arm 0) and a resumable
self-loop (arm 1 @OpenForced@ -> arm 2 @StageEvent@ -> arm 3 @FinishStep@) so
at most one MPF proof runs per transaction. Also supports Phase-7 compound
faults on Phase 8..12 forced rejections (emitting a 17-field state carrying
@[subject, body_network_mismatch]@ after the 15 canonical scan fields).
-}
nativeScriptDecodingStep02 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
nativeScriptDecodingStep02 env = plam $ \step03OpenHashD threadPolicy ctx ->
  indexedStep
    threadPolicy
    [txRedeemers]
    ( \arm args bound move ->
        plet
          ( plam $ \kindD curD ->
              plet (pasInt # kindD) $ \k ->
                (k #== pconstant outpointSourceSpend #|| k #== pconstant outpointSourceReference)
                  #&& 0 #<= pasInt # curD
          )
          $ \validPair ->
            plet
              ( plam $ \subject preRoot mismatchD chosenKindD chosenCurD ->
                  pats [1, 2, 3, 4, 5] (pconstrFields subject) $ \case
                    [dirD, srcKindD, txIdD, srcKeyD, reasonOptD] ->
                      pif
                        (pasInt # dirD #== pconstant directionWrongfulAcceptance)
                        ( pguard (validPair # chosenKindD # chosenCurD) $
                            ppreBindScanStateV1
                              dirD
                              srcKindD
                              txIdD
                              srcKeyD
                              (pconstant (I classPending))
                              (pB preRoot)
                              chosenKindD
                              chosenCurD
                        )
                        ( pexpectSome reasonOptD $ \reason ->
                            pconstr reason $ \rTag rFs ->
                              pif
                                (20 #<= rTag #&& rTag #<= 22)
                                ( pfieldsN 2 rFs $ \case
                                    [accKindD, accCurD] -> \_ ->
                                      ppreBindScanStateV1
                                        dirD
                                        srcKindD
                                        txIdD
                                        srcKeyD
                                        (pI (rTag - 20))
                                        (pB preRoot)
                                        (pI (pasInt # accKindD))
                                        (pI (pasInt # accCurD))
                                    _ -> \_ -> perror
                                )
                                ( pguard
                                    ( validPair # chosenKindD # chosenCurD
                                        #&& pinvert (pleafAdmitsPhase subject (pfromBoolData # mismatchD) 7)
                                    )
                                    $ pconstrOf
                                      0
                                      [ dirD
                                      , srcKindD
                                      , txIdD
                                      , srcKeyD
                                      , pconstant (I classPending)
                                      , pB preRoot
                                      , chosenKindD
                                      , chosenCurD
                                      , pconstant (B "")
                                      , pconstant (I languageUnbound)
                                      , pconstant (I (-1))
                                      , pconstant (I (-1))
                                      , pconstant (B "")
                                      , pconstant (B "")
                                      , pconstant (I classPending)
                                      , subject
                                      , mismatchD
                                      ]
                                )
                        )
                    _ -> perror
              )
              $ \buildScanState ->
                plet
                  ( plam $ \hdrD forcedD ->
                      popenForcedSubjectV1 move.thread.name hdrD forcedD $ \subject view ->
                        pcon (PPair subject (pboolData (pnetworkOrderContext env view.body)))
                  )
                  $ \openForced ->
                    pcaseInt
                      arm
                      [ -- 0: 1-hop inline fast path (BoundAccepted or PendingForced)
                        pfieldsN 6 args $ \case
                          [hdrD, evMembD, stepMembD, forcedMembOptD, chosenKindD, chosenCurD] -> \_ ->
                            plet (plam $ \evKey -> peventPreStateV1 hdrD evKey evMembD stepMembD (.preRoot)) $ \preRootOf ->
                              plet
                                ( pconstr bound $ \bTag bFs ->
                                    pcaseInt
                                      bTag
                                      [ -- 0: BoundAccepted { subject }
                                        plet (pat 0 bFs) $ \subject ->
                                          pguard
                                            ( phash28 hdrD #== pnodeKey 4 move.thread.name
                                                #&& psubjectIsCanonical # subject
                                                #&& pisNone # forcedMembOptD
                                            )
                                            $ pats [2, 3] (pconstrFields subject)
                                            $ \case
                                              [srcKindD, txIdD] ->
                                                pguard (pasInt # srcKindD #== pconstant sourceKindAccepted) $
                                                  buildScanState # subject # (preRootOf # pconstrOf 2 [txIdD]) # pconstant (Constr 0 []) # chosenKindD # chosenCurD
                                              _ -> perror
                                      , -- 1: PendingForced
                                        pexpectSome forcedMembOptD $ \forced ->
                                          plet (pat 1 (pconstrFields forced)) $ \forcedKeyD ->
                                            plet (preRootOf # pconstrOf 1 [forcedKeyD]) $ \preRoot ->
                                              pmatch (openForced # hdrD # forced) $ \(PPair subject mismatchD) ->
                                                buildScanState # subject # preRoot # mismatchD # chosenKindD # chosenCurD
                                      ]
                                )
                                $ \expectedState ->
                                  move.nextHash #== pasByteStr # step03OpenHashD #&& move.nextState #== expectedState
                          _ -> \_ -> perror
                      , -- 1: OpenForced { input_index, output_index, header, forced_membership }
                        pconstr bound $ \bTag _ ->
                          pguard (bTag #== 1) $
                            pfieldsN 2 args $ \case
                              [hdrD, forcedMembD] -> \_ ->
                                pmatch (openForced # hdrD # forcedMembD) $ \(PPair subject mismatchD) ->
                                  move.nextHash #== move.thread.ownHash
                                    #&& move.nextState #== pconstrOf 2 [subject, mismatchD]
                              _ -> \_ -> perror
                      , -- 2: StageEvent { input_index, output_index, header, carried_event_membership }
                        pfieldsN 2 args $ \case
                          [hdrD, evMembD] -> \_ ->
                            pguard (phash28 hdrD #== pnodeKey 4 move.thread.name) $
                              plet
                                ( plam $ \subj mismatchD ->
                                    plet (psubjectEventStepIndexV1 env hdrD subj evMembD (pasMap # move.field txRedeemers)) $ \stepIdx ->
                                      move.nextHash #== move.thread.ownHash
                                        #&& move.nextState #== pconstrOf 3 [subj, pI stepIdx, mismatchD]
                                )
                                $ \stage ->
                                  pconstr bound $ \bTag bFs ->
                                    pcaseInt
                                      bTag
                                      [ -- 0: BoundAccepted { subject }
                                        plet (pat 0 bFs) $ \subject ->
                                          pguard (pasInt # pat 2 (pconstrFields subject) #== pconstant sourceKindAccepted) $
                                            stage # subject # pconstant (Constr 0 [])
                                      , -- 1: PendingForced must run OpenForced first
                                        perror
                                      , -- 2: OpenedForced { subject, body_network_mismatch }
                                        pfieldsN 2 bFs $ \case
                                          [subject, mismatchD] -> \_ -> stage # subject # mismatchD
                                          _ -> \_ -> perror
                                      ]
                          _ -> \_ -> perror
                      , -- 3: FinishStep { input_index, output_index, header, carried_step_membership, chosen_kind, chosen_cursor }
                        pconstr bound $ \bTag bFs ->
                          pguard (bTag #== 3) $
                            pfieldsN 3 bFs $ \case
                              [subject, stepIdxD, mismatchD] -> \_ ->
                                pfieldsN 4 args $ \case
                                  [hdrD, stepMembD, chosenKindD, chosenCurD] -> \_ ->
                                    pguard (phash28 hdrD #== pnodeKey 4 move.thread.name) $
                                      psubjectSelectedEventPreStateV1 env hdrD subject (pasInt # stepIdxD) stepMembD (pasMap # move.field txRedeemers) $ \preSt ->
                                        move.nextHash #== pasByteStr # step03OpenHashD
                                          #&& move.nextState #== (buildScanState # subject # preSt.preRoot # mismatchD # chosenKindD # chosenCurD)
                                  _ -> \_ -> perror
                              _ -> \_ -> perror
                      ]
    )
    ctx

-- Step 03 / Open Subject ------------------------------------------------------

{- | @fraud_proofs/native_script_decoding/step_03_open_subject.main@.

Parameters: @step_03_bind_descriptor_validator_script_hash@,
@step_04_validator_script_hash@, @computation_thread_token_policy_id@,
@field_preimage_certificate_policy_id@.
-}
nativeScriptDecodingStep03OpenSubject :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
nativeScriptDecodingStep03OpenSubject = plam $ \bindDescHashD step04HashD threadPolicy certPolD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \arm args stateD move ->
        pguard (arm #== 0) $
          pfieldsN 15 (pconstrFields stateD) $ \case
            [dirD, srcKindD, txIdD, orderIdD, reasonClsD, priorD, opSrcKindD, opCurD, opKeyHashD, refLangD, outIdxD, totLenD, itemCommD, machHashD, refClsD] -> \extra ->
              pguard
                ( pasByteStr # machHashD #== mempty
                    #&& pasInt # refClsD #== pconstant classPending
                    #&& pasByteStr # opKeyHashD #== mempty
                    #&& pasInt # refLangD #== pconstant languageUnbound
                    #&& pasInt # outIdxD #== -1
                    #&& pasInt # totLenD #== -1
                    #&& pasByteStr # itemCommD #== mempty
                )
                $ plet (pat 0 args)
                $ \openingOptD ->
                  plet (pasInt # opSrcKindD) $ \opSrcKind ->
                    plet (pasInt # opCurD) $ \opCur ->
                      let closeOutOfDomain =
                            pasInt # dirD #== pconstant directionWrongfulRejection
                              #&& pasInt # reasonClsD #/= pconstant classPending
                              #&& move.nextHash #== pasByteStr # step04HashD
                              #&& move.nextState
                                #== pconstrWithTail
                                  0
                                  [ dirD
                                  , srcKindD
                                  , txIdD
                                  , orderIdD
                                  , reasonClsD
                                  , priorD
                                  , opSrcKindD
                                  , opCurD
                                  , opKeyHashD
                                  , refLangD
                                  , outIdxD
                                  , totLenD
                                  , itemCommD
                                  , machHashD
                                  , pconstant (I refusalClassMalformed)
                                  ]
                                  extra
                       in pif
                            ((opSrcKind #/= pconstant outpointSourceSpend #&& opSrcKind #/= pconstant outpointSourceReference) #|| opCur #< 0)
                            (pisNone # openingOptD #&& closeOutOfDomain)
                            ( pexpectSome openingOptD $ \opening ->
                                popenedFieldView
                                  opening
                                  (BodyAnchor (pasByteStr # txIdD) (pasInt # srcKindD))
                                  (pif (opSrcKind #== pconstant outpointSourceSpend) (pconstant spendInputsFieldIndex) (pconstant referenceInputsFieldIndex))
                                  (pasList # move.field txReferenceInputs)
                                  (pasByteStr # certPolD)
                                  $ \view ->
                                    pif
                                      (pspendInputCount view #<= opCur)
                                      closeOutOfDomain
                                      ( pspendInputAt view opCur $ \outpoint ->
                                          plet (pencodeMidgardTxInput outpoint.inputTxId outpoint.inputOutputIndex) $ \outKeyCbor ->
                                            move.nextHash #== pasByteStr # bindDescHashD
                                              #&& move.nextState
                                                #== pconstrWithTail
                                                  0
                                                  [ dirD
                                                  , srcKindD
                                                  , txIdD
                                                  , orderIdD
                                                  , reasonClsD
                                                  , priorD
                                                  , opSrcKindD
                                                  , opCurD
                                                  , pB (pblake2b_256 # outKeyCbor)
                                                  , refLangD
                                                  , pI outpoint.inputOutputIndex
                                                  , totLenD
                                                  , itemCommD
                                                  , machHashD
                                                  , refClsD
                                                  ]
                                                  extra
                                      )
                            )
            _ -> \_ -> perror
    )
    ctx

-- Step 03 / Bind Descriptor ---------------------------------------------------

{- | @fraud_proofs/native_script_decoding/step_03_bind_descriptor.main@.

Parameters: @step_03_advance_or_close_validator_script_hash@,
@step_04_validator_script_hash@, @computation_thread_token_policy_id@.
-}
nativeScriptDecodingStep03BindDescriptor :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
nativeScriptDecodingStep03BindDescriptor = plam $ \advHashD step04HashD threadPolicy ctx ->
  indexedStep
    threadPolicy
    []
    ( \arm args stateD move ->
        pguard (arm #== 0) $
          pfieldsN 4 args $ \case
            [outKeyD, descCborD, mpfProofD, firstChunkOptD] -> \_ ->
              pfieldsN 15 (pconstrFields stateD) $ \case
                [dirD, srcKindD, txIdD, orderIdD, reasonClsD, priorD, opSrcKindD, opCurD, opKeyHashD, refLangD, outIdxD, totLenD, itemCommD, machHashD, refClsD] -> \extra ->
                  plet (pasByteStr # opKeyHashD) $ \opKeyHash ->
                    plet (pasInt # outIdxD) $ \stOutIdx ->
                      plet (pasByteStr # outKeyD) $ \outKey ->
                        pguard
                          ( pasByteStr # machHashD #== mempty
                              #&& pasInt # refClsD #== pconstant classPending
                              #&& pinvert (opKeyHash #== mempty)
                              #&& pasInt # refLangD #== pconstant languageUnbound
                              #&& 0 #<= stOutIdx
                              #&& pasInt # totLenD #== -1
                              #&& pasByteStr # itemCommD #== mempty
                              #&& pblake2b_256 # outKey #== opKeyHash
                          )
                          $ plet (pasByteStr # descCborD)
                          $ \descCbor ->
                            pmatch (pdecodeCommitment # descCbor) $ \c ->
                              pguard
                                ( c.outputIndex #== stOutIdx
                                    #&& 0 #< c.totalLength
                                    #&& phas # (pasByteStr # priorD) # outKey # descCbor # (pasList # mpfProofD)
                                )
                                $ let mkBound nextMachD nextRefD =
                                        pconstrWithTail
                                          0
                                          [ dirD
                                          , srcKindD
                                          , txIdD
                                          , orderIdD
                                          , reasonClsD
                                          , priorD
                                          , opSrcKindD
                                          , opCurD
                                          , opKeyHashD
                                          , pI c.referenceScriptLanguage
                                          , outIdxD
                                          , pI c.referenceScriptTotalLength
                                          , pB c.referenceScriptItemCommitment
                                          , nextMachD
                                          , nextRefD
                                          ]
                                          extra
                                   in pif
                                        (c.referenceScriptLanguage #== 0)
                                        ( pexpectSome firstChunkOptD $ \firstProof ->
                                            plet (pconstrFields firstProof) $ \fpFs ->
                                              pguard
                                                ( pasInt # pat 4 fpFs #== 0
                                                    #&& pverifyReferenceScriptChunk c firstProof
                                                )
                                                $ pmatch (pbindMachineV1 # (pasByteStr # pat 5 fpFs) # c.referenceScriptTotalLength)
                                                $ \case
                                                  PMachineBound ctrl ->
                                                    move.nextHash #== pasByteStr # advHashD
                                                      #&& move.nextState
                                                        #== mkBound (pB (phashMachineControlV1 # (pencodeStructureControlV1 # ctrl))) refClsD
                                                  PMachineBindMalformed ->
                                                    ( pasInt # dirD #== pconstant directionWrongfulAcceptance
                                                        #|| pasInt # reasonClsD #/= pconstant refusalClassMalformed
                                                    )
                                                      #&& move.nextHash #== pasByteStr # step04HashD
                                                      #&& move.nextState #== mkBound machHashD (pconstant (I refusalClassMalformed))
                                                  PMachineBindNonNative _ -> perror
                                        )
                                        ( pasInt # dirD #== pconstant directionWrongfulRejection
                                            #&& pasInt # reasonClsD #/= pconstant classPending
                                            #&& pisNone # firstChunkOptD
                                            #&& move.nextHash #== pasByteStr # step04HashD
                                            #&& move.nextState #== mkBound machHashD (pconstant (I refusalClassMalformed))
                                        )
                _ -> \_ -> perror
            _ -> \_ -> perror
    )
    ctx

-- Step 03 / Advance Or Close --------------------------------------------------

{- | @fraud_proofs/native_script_decoding/step_03_advance_or_close.main@.

Parameters: @step_04_validator_script_hash@, @computation_thread_token_policy_id@.
-}
nativeScriptDecodingStep03AdvanceOrClose :: Term s (PData :--> PData :--> PData :--> PUnit)
nativeScriptDecodingStep03AdvanceOrClose = plam $ \step04HashD threadPolicy ctx ->
  indexedStep
    threadPolicy
    []
    ( \arm args stateD move ->
        pguard (arm #== 0) $
          pfieldsN 5 args $ \case
            [ctrlCborD, chunkOptD, nextChunkOptD, framesD, budgetD] -> \_ ->
              pfieldsN 15 (pconstrFields stateD) $ \case
                [dirD, srcKindD, txIdD, orderIdD, reasonClsD, priorD, opSrcKindD, opCurD, opKeyHashD, refLangD, outIdxD, totLenD, itemCommD, machHashD, refClsD] -> \extra ->
                  plet phashMachineControlV1 $ \hashCtrl ->
                    plet (pasInt # outIdxD) $ \stOutIdx ->
                      plet (pasInt # totLenD) $ \stTotLen ->
                        plet (pasByteStr # itemCommD) $ \stComm ->
                          plet (pasByteStr # machHashD) $ \stMachHash ->
                            plet (pasByteStr # ctrlCborD) $ \ctrlCbor ->
                              pguard
                                ( pasInt # refClsD #== pconstant classPending
                                    #&& pinvert (pasByteStr # opKeyHashD #== mempty)
                                    #&& pasInt # refLangD #== 0
                                    #&& 0 #<= stOutIdx
                                    #&& 0 #< stTotLen
                                    #&& pinvert (stComm #== mempty)
                                    #&& pinvert (stMachHash #== mempty)
                                    #&& hashCtrl # ctrlCbor #== stMachHash
                                )
                                $ plet (pdecodeStructureControlV1 # ctrlCbor)
                                $ \ctrl ->
                                  plet (pasInt # dirD) $ \stDir ->
                                    plet (pasInt # reasonClsD) $ \stReasonCls ->
                                      plet (pasList # framesD) $ \frames ->
                                        plet (pasInt # budgetD) $ \budget ->
                                          let mkState nextMachD nextRefD =
                                                pconstrWithTail
                                                  0
                                                  [ dirD
                                                  , srcKindD
                                                  , txIdD
                                                  , orderIdD
                                                  , reasonClsD
                                                  , priorD
                                                  , opSrcKindD
                                                  , opCurD
                                                  , opKeyHashD
                                                  , refLangD
                                                  , outIdxD
                                                  , totLenD
                                                  , itemCommD
                                                  , nextMachD
                                                  , nextRefD
                                                  ]
                                                  extra
                                              isExactDirB =
                                                stDir #== pconstant directionWrongfulRejection
                                                  #&& stReasonCls #/= pconstant classPending
                                              closeDirB =
                                                move.nextHash #== pasByteStr # step04HashD
                                                  #&& move.nextState #== mkState machHashD (pconstant (I refusalClassMalformed))
                                           in pif
                                                (isExactDirB #&& pstructureTerminalIsExactV1 # ctrl)
                                                ( pisNone # chunkOptD
                                                    #&& pisNone # nextChunkOptD
                                                    #&& pisEmpty frames
                                                    #&& budget #== 0
                                                    #&& closeDirB
                                                )
                                                ( plet
                                                    ( pconstr chunkOptD $ \cTag cFs ->
                                                        pcaseInt
                                                          cTag
                                                          [ pmatch ctrl $ \(PStructureControlV1 _ _ _ cursor _ _ _ _) ->
                                                              pcon
                                                                ( PJust
                                                                    (pauthenticatedScanWindowV1 # stOutIdx # stTotLen # stComm # cursor # pat 0 cFs # nextChunkOptD)
                                                                )
                                                          , pguard (pisNone # nextChunkOptD) (pcon PNothing)
                                                          ]
                                                    )
                                                    $ \mWin ->
                                                      pmatch (pbudgetedScanV1 # ctrl # mWin # frames # budget) $ \case
                                                        PScanAdvanced nextCtrl ->
                                                          pif
                                                            (isExactDirB #&& pstructureTerminalIsExactV1 # nextCtrl)
                                                            closeDirB
                                                            ( move.nextHash #== move.thread.ownHash
                                                                #&& move.nextState
                                                                  #== mkState (pB (hashCtrl # (pencodeStructureControlV1 # nextCtrl))) refClsD
                                                            )
                                                        PScanRefused refCls ->
                                                          (stDir #== pconstant directionWrongfulAcceptance #|| refCls #/= stReasonCls)
                                                            #&& move.nextHash #== pasByteStr # step04HashD
                                                            #&& move.nextState #== mkState machHashD (pI refCls)
                                                )
                _ -> \_ -> perror
            _ -> \_ -> perror
    )
    ctx

-- Step 04 ---------------------------------------------------------------------

{- | @fraud_proofs/native_script_decoding/step_04.main@.

Parameters: @computation_thread_token_policy_id@,
@fraud_proof_token_policy_id@, @fraud_proof_token_address@ (thread policy first).
-}
nativeScriptDecodingStep04 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
nativeScriptDecodingStep04 = plam $ \threadPolicy proofPolicy proofAddress ctx ->
  finalStep
    Final {proofPolicy, proofAddress, threadPolicy}
    []
    ( \finish ->
        pfieldsN 2 finish.arguments $ \case
          [outIdxD, fpMintIdxD] -> \_ ->
            finish.closes (pasInt # outIdxD) (pasInt # fpMintIdxD)
              #&& pexpectSome finish.thread.state
                ( \stateD ->
                    pfieldsN 15 (pconstrFields stateD) $ \case
                      [dirD, srcKindD, _, _, reasonClsD, _, _, _, _, _, _, _, _, _, refClsD] -> \extra ->
                        plet (pasInt # dirD) $ \dir ->
                          plet (pasInt # refClsD) $ \refCls ->
                            0 #<= refCls
                              #&& refCls #<= 2
                              #&& pif
                                (dir #== pconstant directionWrongfulRejection)
                                ( pasInt # srcKindD #== pconstant sourceKindForced
                                    #&& plet (pasInt # reasonClsD)
                                      ( \rc ->
                                          pif
                                            (rc #== pconstant classPending)
                                            ( pfieldsN 2 extra $ \case
                                                [subjD, mismatchD] -> \more ->
                                                  pnoMore more $
                                                    pasInt # pat 1 (pconstrFields subjD) #== pconstant directionWrongfulRejection
                                                      #&& pinvert (pleafAdmitsPhase subjD (pfromBoolData # mismatchD) 7)
                                                _ -> \_ -> perror
                                            )
                                            ( pnoMore extra $
                                                0 #<= rc
                                                  #&& rc #<= 2
                                                  #&& (refCls #== pconstant refusalClassMalformed #|| refCls #/= rc)
                                            )
                                      )
                                )
                                ( dir #== pconstant directionWrongfulAcceptance
                                    #&& pnoMore extra (pconstant True)
                                )
                      _ -> \_ -> perror
                )
          _ -> \_ -> perror
    )
    ctx
