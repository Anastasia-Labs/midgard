{-# LANGUAGE DuplicateRecordFields #-}

{- | Script-integrity-hash-missing fault-proof family (P047): ports all seven
validators under
@onchain/aiken/validators/fraud-proofs/script-integrity-hash-missing/@ and
their shared rule/state modules under
@onchain/aiken/lib/midgard/fraud-proofs/script-integrity-hash-missing/@:

* @step_01.main@ ('scriptIntegrityHashMissingStep01'): opens accepted source
  (@BindAccepted@) or records forced dispatch (@RecordForced@)
* @step_02.main@ ('scriptIntegrityHashMissingStep02'): passes through
  @BoundAccepted@ or opens @PendingForced@ via 'popenForcedSubjectV1' and binds
  @RejectionReasonV1.ScriptIntegrityHashMissing@ (constructor 14) on wrongful
  rejection
* @step_03.main@ ('scriptIntegrityHashMissingStep03'): @Direct@ (both fields 6
  and 8 <= 64 items) or @StartStaged@ (opens field-6 grammar certification with
  batch budget 1..32)
* @script_grammar.main@ ('scriptIntegrityHashMissingScriptGrammar'): @Resume@
  grammar certification or @StartScan@ on field 6
* @script_scan.main@ ('scriptIntegrityHashMissingScriptScan'): resumes field-6
  non-native script scan in batches of 1..32 items
* @redeemer_grammar.main@ ('scriptIntegrityHashMissingRedeemerGrammar'):
  @Start@, @Resume@, and @Finish@ grammar certification of field 8, producing
  @DecisionStateV1@
* @step_04.main@ ('scriptIntegrityHashMissingStep04'): finalizes via
  @terminal_contradiction_v1@ and @fault_holds_v1@

Off-chain decoder audit: off-chain builders encode spend redeemers via
@Data.to@ and decode only step datums, never spend redeemers. All written
output datums match Aiken's wire layout byte for byte, spend redeemers are read
by position (D1), and all seven validators enforce D2 same-name sibling-thread
uniqueness via 'pthreadInput'.
-}
module Midgard.FaultProof.ScriptIntegrityHashMissing (
  -- * Constants
  scriptIntegrityHashMissingReasonTag,

  -- * Validators (P047)
  scriptIntegrityHashMissingStep01,
  scriptIntegrityHashMissingStep02,
  scriptIntegrityHashMissingStep03,
  scriptIntegrityHashMissingScriptGrammar,
  scriptIntegrityHashMissingScriptScan,
  scriptIntegrityHashMissingRedeemerGrammar,
  scriptIntegrityHashMissingStep04,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.FieldOpening (
  Anchor (WitnessAnchor),
  presumeOpenedFieldGrammarCertification,
  presumeOpenedFieldWalk,
  redeemersFieldIndex,
  scriptWitnessesFieldIndex,
 )
import Midgard.FaultProof.FirstFault (pbindPhaseReason, pterminalPhaseContradictionV1)
import Midgard.FaultProof.NativeTx (NativeTxMove (..), nativeTxContinue)
import Midgard.FaultProof.Step (Final (..), Finish (..), Move (..), classicStep, finalStep, indexedStep)
import Midgard.FaultProof.SubjectStep (pboolData, pfromBoolData)
import Midgard.FaultProof.Substrate.Proof (
  directionWrongfulRejection,
  popenAcceptedSubjectV1Of,
  popenForcedSubjectV1,
  popenedRejectionReasonV1,
 )
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pguardNot,
  pisBare,
  pisNone,
  pnonEmpty,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.NativeTx.Compact (
  NativeTxBodyCompact (..),
  TxCompactView (..),
  pverifyTxCompactCborV1,
 )
import Midgard.Lib.NativeTx.Components.Decode (
  VersionedScript (..),
  pdecodeMidgardVersionedScriptAt,
 )
import Midgard.Lib.NativeTx.FieldAccess (pitemsEnd)
import Midgard.Lib.NativeTx.FieldAccess.Views (
  Door (Resumable, Walked),
  FieldView (..),
  Half (WitnessField),
  Verified (Verified),
  pfieldItemCount,
  pfieldItemHeaderAt,
  pfieldView,
  pprovisionalFieldItemCount,
  pwitnessSetFromData,
 )
import Midgard.Lib.NativeTx.MachineWalk (grammarCheckpointDomain)
import Midgard.Lib.NativeTx.MachineWalk.Advance (pwalkFold, pwalkIsComplete, pwalkNext)
import Midgard.Lib.NativeTx.MachineWalk.Opening (
  FieldGrammarCheckpoint (..),
  FieldWalkCheckpoint (..),
  pcertifyFieldGrammarBudget,
  pdecodeFieldGrammarCheckpoint,
  pfieldGrammarCheckpointHash,
  pfieldGrammarIsComplete,
  pfieldWalkCheckpointHash,
  pwalkAtStart,
  pwalkAtStartWithCount,
 )
import Midgard.Lib.ScriptDecode.Exec (pB)
import Midgard.Lib.ScriptLanguageViews (emptyScriptIntegrityHash)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))

-- Constants -------------------------------------------------------------------

-- | Constructor index of @RejectionReasonV1.ScriptIntegrityHashMissing@.
scriptIntegrityHashMissingReasonTag :: Integer
scriptIntegrityHashMissingReasonTag = 14

stagedBatchLimit, directFieldItemLimit :: Integer
stagedBatchLimit = 32
directFieldItemLimit = 64

-- Rule & shared helpers -------------------------------------------------------

-- | @0 < budget <= staged_batch_limit@.
pvalidBudget :: Term s PInteger -> Term s PBool
pvalidBudget b = 0 #< b #&& b #<= pconstant stagedBatchLimit

-- | Check a single field-6 script item decodes fully and is non-native (@languageTag /= 0@).
pitemIsNonNativeScript :: Term s (PByteString :--> PBool)
pitemIsNonNativeScript = phoistAcyclic $ plam $ \item ->
  pdecodeMidgardVersionedScriptAt item 0 $ \end script ->
    pguard (end #== plengthBS # item) (script.languageTag #/= 0)

-- | Linear @O(n)@ scan of a walked field-6 view, stopping at the first non-native script
-- (matching Aiken's @view_contains_non_native@ short-circuit).
pviewContainsNonNative :: Term s PByteString -> FieldView s -> Term s PBool
pviewContainsNonNative txId view =
  pwalkAtStart txId (pconstant scriptWitnessesFieldIndex) view $ \start ->
    ( pfix $ \self -> plam $ \next offset ->
        pif
          (next #== start.wcItemCount)
          (pconstant False)
          ( pwalkNext view start {wcNext = next, wcOffset = offset} $ \item advanced ->
              pif (pitemIsNonNativeScript # item) (pconstant True) (self # advanced.wcNext # advanced.wcOffset)
          )
    )
      # start.wcNext
      # start.wcOffset

-- | Extract @(txId, witnessSetHash, sourceKind)@ from @StagedStateV1@ and build a 'WitnessAnchor'.
pwithStagedState ::
  Term s PData ->
  (Term s PData -> Term s PData -> Term s PData -> Term s PData -> Anchor s -> Term s r) ->
  Term s r
pwithStagedState stateD k =
  pfieldsN 4 (pconstrFields stateD) $ \case
    [subjectD, wsHashD, sihD, phaseD] -> \_ ->
      pats [2, 3] (pconstrFields subjectD) $ \case
        [srcKindD, txIdD] ->
          k subjectD wsHashD sihD phaseD (WitnessAnchor (pasByteStr # txIdD) (pasByteStr # wsHashD) (pasInt # srcKindD))
        _ -> perror
    _ -> \_ -> perror

-- 1. script_integrity_hash_missing/step_01.main -------------------------------

{- | @fraud_proofs/script_integrity_hash_missing/step_01.main@.

Parameters in blueprint order: @step_02_validator_script_hash@,
@computation_thread_token_policy_id@, @hub_oracle@.
-}
scriptIntegrityHashMissingStep01 ::
  Env ->
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
scriptIntegrityHashMissingStep01 env = plam $ \step02HashD threadPolicy hubOracle ctx ->
  plet (pasByteStr # step02HashD) $ \step02Hash ->
    classicStep
      threadPolicy
      [txReferenceInputs]
      ( \args continue ->
          pconstr args $ \arm armFs ->
            pcaseInt
              arm
              [ -- 0: BindAccepted { carriage }
                nativeTxContinue env hubOracle (pat 0 armFs) continue $ \ntx ->
                  pisNone # ntx.move.thread.state
                    #&& ntx.move.nextHash #== step02Hash
                    #&& ntx.move.nextState #== pconstrOf 0 [popenAcceptedSubjectV1Of ntx.txId ntx.view, pB ntx.view.witnessSetHash]
              , -- 1: RecordForced { input_index, output_index }
                pfieldsN 2 armFs $ \case
                  [inIdxD, outIdxD] -> \_ ->
                    continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
                      pisNone # move.thread.state
                        #&& move.nextHash #== step02Hash
                        #&& pisNone # move.nextState
                  _ -> \_ -> perror
              ]
      )
      ctx

-- 2. script_integrity_hash_missing/step_02.main -------------------------------

{- | @fraud_proofs/script_integrity_hash_missing/step_02.main@.

Parameters in blueprint order: @step_03_validator_script_hash@,
@computation_thread_token_policy_id@.
-}
scriptIntegrityHashMissingStep02 :: Term s (PData :--> PData :--> PData :--> PUnit)
scriptIntegrityHashMissingStep02 = plam $ \step03HashD threadPolicy ctx ->
  indexedStep
    threadPolicy
    []
    ( \_ rest state move ->
        pfieldsN 2 rest $ \case
          [headerD, forcedMemOptD] -> \_ ->
            plet (plam $ \subject wsHashD -> move.nextHash #== pasByteStr # step03HashD #&& move.nextState #== pconstrOf 0 [pbindPhaseReason subject (pconstant (Constr scriptIntegrityHashMissingReasonTag [])) 6, wsHashD]) $ \finish ->
              pconstr state $ \sTag sFs ->
                pcaseInt
                  sTag
                  [ -- 0: BoundAccepted { subject, witness_set_hash }
                    pguard (pisNone # forcedMemOptD) $
                      pfieldsN 2 sFs $ \case
                        [subjectD, wsHashD] -> \_ -> finish # subjectD # wsHashD
                        _ -> \_ -> perror
                  , -- 1: PendingForced
                    pconstr forcedMemOptD $ \mTag mFs ->
                      pguard (mTag #== 0) $
                        popenForcedSubjectV1 move.thread.name headerD (pat 0 mFs) $ \subject view ->
                          finish # subject # pB view.witnessSetHash
                  ]
          _ -> \_ -> perror
    )
    ctx

-- 3. script_integrity_hash_missing/step_03.main -------------------------------

{- | @fraud_proofs/script_integrity_hash_missing/step_03.main@.

Parameters in blueprint order: @step_04_validator_script_hash@,
@script_grammar_validator_script_hash@, @computation_thread_token_policy_id@,
@field_preimage_certificate_policy_id@.
-}
scriptIntegrityHashMissingStep03 :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
scriptIntegrityHashMissingStep03 = plam $ \step04HashD scriptGrammarHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \arm rest state move ->
        pfieldsN 2 (pconstrFields state) $ \case
          [subjectD, wsHashD] -> \_ ->
            pats [1, 2, 3] (pconstrFields subjectD) $ \case
              [dirD, srcKindD, txIdD] ->
                plet (pasByteStr # txIdD) $ \txId ->
                  plet (pasByteStr # wsHashD) $ \wsHash ->
                    plet (pasInt # srcKindD) $ \srcKind ->
                      plet (pasList # move.field txReferenceInputs) $ \refs ->
                        plet (pasByteStr # certPolicyD) $ \certPolicy ->
                          -- StartStaged wraps the compact and witness fields in a witness opening.
                          plet
                            ( pcaseInt
                                arm
                                [ rest
                                , pconstr (pat 0 rest) $ \tag fields -> pguard (tag #== 1) fields
                                , rest
                                ]
                            )
                            $ \fields ->
                              pnonEmpty fields $ \compactD afterCompact ->
                                pverifyTxCompactCborV1 srcKind txId (pasByteStr # compactD) $ \view ->
                                  pguard (view.witnessSetHash #== wsHash) $
                                    pif
                                      (arm #== 2)
                                      ( -- DirectNonEmptyHash needs no witness opening.
                                        pguard
                                          ( pasInt # dirD #== pconstant directionWrongfulRejection
                                              #&& pisBare scriptIntegrityHashMissingReasonTag # (popenedRejectionReasonV1 # subjectD)
                                          ) $
                                          pguardNot (view.body.scriptIntegrityHash #== pconstant emptyScriptIntegrityHash) $
                                            move.nextHash #== pasByteStr # step04HashD
                                              #&& move.nextState
                                                #== pconstrOf
                                                  0
                                                  [ subjectD
                                                  , pB view.body.scriptIntegrityHash
                                                  , pboolData (pconstant False)
                                                  , pboolData (pconstant False)
                                                  ]
                                      )
                                      ( pfieldsN 2 afterCompact $ \case
                                          [wsD, carriageD] -> \afterScript ->
                                            pwitnessSetFromData wsD $ \ws ->
                                              pfieldView WitnessField Resumable (Verified txId view) ws (pconstant scriptWitnessesFieldIndex) carriageD refs certPolicy $ \commitment fv ->
                                                  pif
                                                    (arm #== 1)
                                                    ( plet (pasInt # pat 1 rest) $ \budget ->
                                                        pguard (pvalidBudget budget) $
                                                          plet (pprovisionalFieldItemCount fv) $ \declared ->
                                                            let start = FieldGrammarCheckpoint txId (pconstant scriptWitnessesFieldIndex) commitment fv.fvTotal declared 0 fv.fvHeaderLen
                                                             in pcertifyFieldGrammarBudget fv start budget $ \nextCp ->
                                                                  move.nextHash #== pasByteStr # scriptGrammarHashD
                                                                    #&& move.nextState
                                                                      #== pconstrOf
                                                                        0
                                                                        [ subjectD
                                                                        , wsHashD
                                                                        , pB view.body.scriptIntegrityHash
                                                                        , pconstrOf 0 [pB (pfieldGrammarCheckpointHash nextCp)]
                                                                        ]
                                                    )
                                                    ( pnonEmpty afterScript $ \redCarriageD _ ->
                                                        pfieldView WitnessField Walked (Verified txId view) ws (pconstant redeemersFieldIndex) redCarriageD refs certPolicy $ \_ redView ->
                                                          plet (pfieldItemCount redView) $ \redCount ->
                                                            -- A direct count must be walked and cannot come from a tier-3 certificate.
                                                            pguard
                                                              ( fv.fvDeclared #<= pconstant directFieldItemLimit
                                                                  #&& redCount #<= pconstant directFieldItemLimit
                                                                  #&& pconstr carriageD (\tier _ -> tier #/= 2)
                                                                  #&& pitemsEnd # (fv.fvRead # 0 # fv.fvTotal) # fv.fvHeaderLen # fv.fvDeclared #== fv.fvTotal
                                                              ) $
                                                              move.nextHash #== pasByteStr # step04HashD
                                                                #&& move.nextState
                                                                  #== pconstrOf
                                                                    0
                                                                    [ subjectD
                                                                    , pB view.body.scriptIntegrityHash
                                                                    , pboolData (pviewContainsNonNative txId fv {fvProvisional = pconstant False})
                                                                    , pboolData (0 #< redCount)
                                                                    ]
                                                    )
                                          _ -> \_ -> perror
                                      )
              _ -> perror
          _ -> \_ -> perror
    )
    ctx

-- 4. script_integrity_hash_missing/script_grammar.main ------------------------

{- | @fraud_proofs/script_integrity_hash_missing/script_grammar.main@.

Parameters in blueprint order: @script_scan_validator_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@.
-}
scriptIntegrityHashMissingScriptGrammar :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
scriptIntegrityHashMissingScriptGrammar = plam $ \scriptScanHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \arm rest state move ->
        pwithStagedState state $ \subjectD wsHashD sihD phaseD anchor ->
          pconstr phaseD $ \pTag pFs ->
            pguard (pTag #== 0) $ -- ScriptGrammar { checkpoint_hash }
              plet (pasByteStr # pat 0 pFs) $ \cpHash ->
                pfieldsN 3 rest $ \case
                  [openingD, cpBytesD, budgetD] -> \_ ->
                    plet (pasInt # budgetD) $ \budget ->
                      pguard (pvalidBudget budget) $
                        plet (pasList # move.field txReferenceInputs) $ \refs ->
                          plet (pasByteStr # certPolicyD) $ \certPolicy ->
                            presumeOpenedFieldGrammarCertification openingD anchor (pconstant scriptWitnessesFieldIndex) cpHash (pasByteStr # cpBytesD) refs certPolicy $ \view resumed ->
                              pcaseInt
                                arm
                                [ -- 0: Resume { input_index, output_index, opening, checkpoint_bytes, item_budget }
                                  pguardNot (pfieldGrammarIsComplete resumed) $
                                    pcertifyFieldGrammarBudget view resumed budget $ \nextCp ->
                                      move.nextHash #== move.thread.ownHash
                                        #&& move.nextState #== pconstrOf 0 [subjectD, wsHashD, sihD, pconstrOf 0 [pB (pfieldGrammarCheckpointHash nextCp)]]
                                , -- 1: StartScan { input_index, output_index, opening, checkpoint_bytes, item_budget }
                                  pguard (pfieldGrammarIsComplete resumed) $
                                    let start = pwalkAtStartWithCount resumed.gcTxId resumed.gcFieldIndex view resumed.gcDeclared
                                     in pwalkFold
                                          view
                                          start
                                          budget
                                          (pconstant False)
                                          (\found _ item -> pif found (pconstant True) (pitemIsNonNativeScript # item))
                                          $ \found nextCp ->
                                            move.nextHash #== pasByteStr # scriptScanHashD
                                              #&& move.nextState #== pconstrOf 0 [subjectD, wsHashD, sihD, pconstrOf 1 [pB (pfieldWalkCheckpointHash nextCp), pboolData found]]
                                ]
                  _ -> \_ -> perror
    )
    ctx

-- 5. script_integrity_hash_missing/script_scan.main ---------------------------

{- | @fraud_proofs/script_integrity_hash_missing/script_scan.main@.

Parameters in blueprint order: @redeemer_grammar_validator_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@.
-}
scriptIntegrityHashMissingScriptScan :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
scriptIntegrityHashMissingScriptScan = plam $ \redeemerGrammarHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest state move ->
        pfieldsN 3 rest $ \case
          [openingD, cpBytesD, budgetD] -> \_ ->
            plet (pasInt # budgetD) $ \budget ->
              pguard (pvalidBudget budget) $
                pwithStagedState state $ \subjectD wsHashD sihD phaseD anchor ->
                  pconstr phaseD $ \pTag pFs ->
                    pguard (pTag #== 1) $ -- ScriptScan { checkpoint_hash, contains_non_native_script }
                      pfieldsN 2 pFs $ \case
                        [cpHashD, initFoundD] -> \_ ->
                          presumeOpenedFieldWalk
                            openingD
                            anchor
                            (pconstant scriptWitnessesFieldIndex)
                            (pasByteStr # cpHashD)
                            (pasByteStr # cpBytesD)
                            (pasList # move.field txReferenceInputs)
                            (pasByteStr # certPolicyD)
                            $ \view resumed ->
                              pwalkFold
                                view
                                resumed
                                budget
                                (pfromBoolData # initFoundD)
                                (\found _ item -> pif found (pconstant True) (pitemIsNonNativeScript # item))
                                $ \found nextCp ->
                                  pif
                                    (pwalkIsComplete nextCp)
                                    ( move.nextHash #== pasByteStr # redeemerGrammarHashD
                                        #&& move.nextState #== pconstrOf 0 [subjectD, wsHashD, sihD, pconstrOf 2 [pboolData found]]
                                    )
                                    ( move.nextHash #== move.thread.ownHash
                                        #&& move.nextState #== pconstrOf 0 [subjectD, wsHashD, sihD, pconstrOf 1 [pB (pfieldWalkCheckpointHash nextCp), pboolData found]]
                                    )
                        _ -> \_ -> perror
          _ -> \_ -> perror
    )
    ctx

-- 6. script_integrity_hash_missing/redeemer_grammar.main ----------------------

{- | @fraud_proofs/script_integrity_hash_missing/redeemer_grammar.main@.

Parameters in blueprint order: @step_04_validator_script_hash@,
@computation_thread_token_policy_id@, @field_preimage_certificate_policy_id@.
-}
scriptIntegrityHashMissingRedeemerGrammar :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
scriptIntegrityHashMissingRedeemerGrammar = plam $ \step04HashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \arm rest state move ->
        pfieldsN 4 (pconstrFields state) $ \case
          [subjectD, wsHashD, sihD, phaseD] -> \_ ->
            pats [2, 3] (pconstrFields subjectD) $ \case
              [srcKindD, txIdD] ->
                plet (pasByteStr # txIdD) $ \txId ->
                  plet (pasByteStr # wsHashD) $ \wsHash ->
                    plet (pasInt # srcKindD) $ \srcKind ->
                      plet (pasList # move.field txReferenceInputs) $ \refs ->
                        plet (pasByteStr # certPolicyD) $ \certPolicy ->
                          plet
                            ( plam $ \openingD fIdx onOpened ->
                                pconstr openingD $ \oTag oFs ->
                                  pguard (oTag #== 1) $
                                    pfieldsN 3 oFs $ \case
                                      [compactD, wsD, carriageD] -> \_ ->
                                        pverifyTxCompactCborV1 srcKind txId (pasByteStr # compactD) $ \compactView ->
                                          pguard (compactView.witnessSetHash #== wsHash) $
                                            pwitnessSetFromData wsD $ \ws ->
                                              pfieldView WitnessField Resumable (Verified txId compactView) ws fIdx carriageD refs certPolicy $ \commitment fv ->
                                                  onOpened # commitment # fv.fvStride # fv.fvDeclared # fv.fvHeaderLen # fv.fvTotal # fv.fvProvisional # fv.fvRead # fv.fvByteAt
                                      _ -> \_ -> perror
                            )
                            $ \openWitnessResumable ->
                              plet
                                ( plam $ \openingD cpHash cpBytes onGrammar ->
                                    pdecodeFieldGrammarCheckpoint cpBytes $ \gc ->
                                      pguard
                                        ( pblake2b_256 # (pconstant grammarCheckpointDomain <> cpBytes) #== cpHash
                                            #&& gc.gcTxId #== txId
                                        )
                                        $ openWitnessResumable
                                          # openingD
                                          # gc.gcFieldIndex
                                          # plam
                                            ( \commitment stride declared headerLen total provisional readRange byteAt ->
                                                let view = FieldView stride declared headerLen total provisional readRange byteAt
                                                 in pguard
                                                      ( pprovisionalFieldItemCount view #== gc.gcDeclared
                                                          #&& gc.gcCommitment #== commitment
                                                          #&& gc.gcTotal #== total
                                                          #&& headerLen #<= gc.gcOffset
                                                          #&& pif
                                                            (gc.gcNext #== gc.gcDeclared)
                                                            (gc.gcOffset #== gc.gcTotal)
                                                            (pfieldItemHeaderAt view gc.gcOffset $ \payload len -> payload + len #<= gc.gcTotal)
                                                      )
                                                      (onGrammar # stride # readRange # byteAt # gc.gcFieldIndex # commitment # total # gc.gcDeclared # gc.gcNext # gc.gcOffset)
                                            )
                                )
                                $ \resumeGrammar ->
                                  plet
                                    ( plam $ \stride readRange byteAt fIdx comm total decl next off budget cNonNatD ->
                                        let view = FieldView stride decl 0 total (pconstant True) readRange byteAt
                                            prior = FieldGrammarCheckpoint txId fIdx comm total decl next off
                                         in pcertifyFieldGrammarBudget view prior budget $ \nextCp ->
                                              move.nextHash #== move.thread.ownHash
                                                #&& move.nextState #== pconstrOf 0 [subjectD, wsHashD, sihD, pconstrOf 3 [pB (pfieldGrammarCheckpointHash nextCp), cNonNatD]]
                                    )
                                    $ \runGrammar ->
                                      pcaseInt
                                        arm
                                        [ -- 0: Start { input_index, output_index, opening, item_budget }
                                          pfieldsN 2 rest $ \case
                                            [openingD, budgetD] -> \_ ->
                                              plet (pasInt # budgetD) $ \budget ->
                                                pguard (pvalidBudget budget) $
                                                  pconstr phaseD $ \pTag pFs ->
                                                    pguard (pTag #== 2) $ -- ScriptComplete { contains_non_native_script }
                                                      openWitnessResumable
                                                        # openingD
                                                        # pconstant redeemersFieldIndex
                                                        # plam
                                                          ( \commitment stride declared headerLen total provisional readRange byteAt ->
                                                              let view = FieldView stride declared headerLen total provisional readRange byteAt
                                                               in plet (pprovisionalFieldItemCount view) $ \decl ->
                                                                    runGrammar # stride # readRange # byteAt # pconstant redeemersFieldIndex # commitment # total # decl # 0 # headerLen # budget # pat 0 pFs
                                                          )
                                            _ -> \_ -> perror
                                        , -- 1: Resume { input_index, output_index, opening, checkpoint_bytes, item_budget }
                                          pfieldsN 3 rest $ \case
                                            [openingD, cpBytesD, budgetD] -> \_ ->
                                              plet (pasInt # budgetD) $ \budget ->
                                                pguard (pvalidBudget budget) $
                                                  pconstr phaseD $ \pTag pFs ->
                                                    pguard (pTag #== 3) $ -- RedeemerGrammar { checkpoint_hash, contains_non_native_script }
                                                      pfieldsN 2 pFs $ \case
                                                        [cpHashD, cNonNatD] -> \_ ->
                                                          resumeGrammar
                                                            # openingD
                                                            # (pasByteStr # cpHashD)
                                                            # (pasByteStr # cpBytesD)
                                                            # plam
                                                              ( \stride readRange byteAt fIdx comm total decl next off ->
                                                                  pguardNot (next #== decl #&& off #== total) $
                                                                    runGrammar # stride # readRange # byteAt # fIdx # comm # total # decl # next # off # budget # cNonNatD
                                                              )
                                                        _ -> \_ -> perror
                                            _ -> \_ -> perror
                                        , -- 2: Finish { input_index, output_index, opening, checkpoint_bytes }
                                          pfieldsN 2 rest $ \case
                                            [openingD, cpBytesD] -> \_ ->
                                              pconstr phaseD $ \pTag pFs ->
                                                pguard (pTag #== 3) $ -- RedeemerGrammar { checkpoint_hash, contains_non_native_script }
                                                  pfieldsN 2 pFs $ \case
                                                    [cpHashD, cNonNatD] -> \_ ->
                                                      resumeGrammar
                                                        # openingD
                                                        # (pasByteStr # cpHashD)
                                                        # (pasByteStr # cpBytesD)
                                                        # plam
                                                          ( \_ _ _ _ _ total decl next off ->
                                                              pguard (next #== decl #&& off #== total) $
                                                                move.nextHash #== pasByteStr # step04HashD
                                                                  #&& move.nextState
                                                                    #== pconstrOf
                                                                      0
                                                                      [ subjectD
                                                                      , sihD
                                                                      , cNonNatD
                                                                      , pboolData (0 #< decl)
                                                                      ]
                                                          )
                                                    _ -> \_ -> perror
                                            _ -> \_ -> perror
                                        ]
              _ -> perror
          _ -> \_ -> perror
    )
    ctx

-- 7. script_integrity_hash_missing/step_04.main -------------------------------

{- | @fraud_proofs/script_integrity_hash_missing/step_04.main@.

Parameters in blueprint order: @fraud_proof_token_policy_id@,
@fraud_proof_token_address@, @computation_thread_token_policy_id@.
-}
scriptIntegrityHashMissingStep04 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
scriptIntegrityHashMissingStep04 = plam $ \proofPolicy proofAddress threadPolicy ctx ->
  finalStep
    Final {proofPolicy, proofAddress, threadPolicy}
    []
    ( \finish ->
        pfieldsN 2 finish.arguments $ \case
          [outIdxD, fpRedIdxD] -> \_ ->
            finish.closes (pasInt # outIdxD) (pasInt # fpRedIdxD)
              #&& pconstr
                finish.thread.state
                ( \optTag optFs ->
                    pguard (optTag #== 0) $
                      pfieldsN 4 (pconstrFields (pat 0 optFs)) $ \case
                        [subjectD, sihD, cNonNatD, hasRedD] -> \_ ->
                          plet (pasByteStr # sihD) $ \sih ->
                            pguard (plengthBS # sih #== 32) $
                              pterminalPhaseContradictionV1
                                subjectD
                                (pconstant (Constr scriptIntegrityHashMissingReasonTag []))
                                6
                                ((pfromBoolData # cNonNatD #|| pfromBoolData # hasRedD) #&& sih #== pconstant emptyScriptIntegrityHash)
                        _ -> \_ -> perror
                )
          _ -> \_ -> perror
    )
    ctx
