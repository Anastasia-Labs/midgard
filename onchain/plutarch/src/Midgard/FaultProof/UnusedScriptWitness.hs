{-# LANGUAGE DuplicateRecordFields #-}

{- | Unused-script-witness fault-proof family (P039): ports
@onchain/aiken/lib/midgard/fraud-proofs/unused-script-witness/{entry,walk,terminal}.ak@
and all five validators under
@onchain/aiken/validators/fraud-proofs/unused-script-witness/@:

* @family_entry.main@: opens the shared all-purposes scan with the prover's
  @probe@ hash (forced to @ByteArray@ before writing into thread state),
  routing directly to @mint_grammar_hash@ when the spend field is empty and to
  @spend_scan_hash@ otherwise.
* @witness_entry.main@: takes the completed all-purposes scan state, opens
  field 6 for grammar certification, and seeds @WalkStateV1@ with
  @script_index@ (forced to @Int@), @witness_hash = None@, @complete = False@.
* @witness_grammar.main@: certifies up to 16 field-6 envelopes per batch,
  looping to itself while certifying and routing to @witness_scan_hash@ once
  the grammar pass completes.
* @witness_scan.main@: walks field 6 in bounded batches (at most 16 items) by
  item extent until @script_index@ is reached (decoding its versioned script
  and recording @Some(versioned_script_hash)@) or the field is exhausted;
  routes to @terminal_hash@ once finished and loops to itself otherwise.
* @terminal.main@: checks whether the witness at @script_index@ is unused via
  the source-map MPF proof and all-purposes @probe@/@probe_reached@ facts, and
  closes the thread into a fraud-proof token when @convicts_v1@ holds.

Off-chain decoder audit: @demo/midgard-fault-proofs/src/unused-script-witness/@
decodes only step datums (@WalkStateV1@, all-purposes @StateV1@,
@BoundIndexV1@), never any of the five spend redeemers. Every written output
datum matches the canonical wire layout byte for byte, and spend redeemers are
read by position (D1).
-}
module Midgard.FaultProof.UnusedScriptWitness (
  -- * Constants
  unusedScriptWitnessReasonTag,

  -- * Rule helpers
  pconvictsV1,

  -- * Validators
  unusedScriptWitnessFamilyEntry,
  unusedScriptWitnessWitnessEntry,
  unusedScriptWitnessWitnessGrammar,
  unusedScriptWitnessWitnessScan,
  unusedScriptWitnessTerminal,
) where

import Midgard.FaultProof.DirectScriptDerivation.Core (
  pallPurposesInitialV1,
  pallPurposesResultV1,
 )
import Midgard.FaultProof.DirectScriptDerivation.RedeemerScan (
  pcursorAfterWalkV1,
  pcursorCertifyWitnessV1,
  pcursorResumeWitnessV1,
  pwitnessAnchorV1,
  scanBatch,
 )
import Midgard.FaultProof.FieldOpening (
  popenedFieldGrammarCertification,
  scriptWitnessesFieldIndex,
 )
import Midgard.FaultProof.FirstFault (
  LaterFaultPosition (UnusedAuditFault),
  UnusedAuditPosition (..),
  pleafAdmitsLaterFault,
 )
import Midgard.FaultProof.Step (Final (..), Finish (..), Move (..), finalStep, indexedStep)
import Midgard.FaultProof.SubjectStep (pboolData, pfromBoolData)
import Midgard.FaultProof.Substrate.Proof (pterminalContradictionV1)
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (
  pcaseInt,
  pat,
  pats,
  pconstr,
  pconstrFields,
  pconstrOf,
  pevaluated,
  pfieldsN,
  pguard,
  pinvert,
  pisNone,
  (#&&),
  (#||),
 )
import Midgard.Lib.Mpf.Proof (phas)
import Midgard.Lib.NativeTx.Components.Decode (VersionedScript (..), pdecodeMidgardVersionedScriptAt)
import Midgard.Lib.NativeTx.FieldAccess.Views (FieldView (..))
import Midgard.Lib.NativeTx.MachineWalk.Advance (pwalkIsComplete, pwalkNextExtent)
import Midgard.Lib.NativeTx.MachineWalk.Opening (
  FieldWalkCheckpoint (..),
  pfieldGrammarCheckpointHash,
 )
import Midgard.Lib.ScriptDecode.Exec (pB)
import Midgard.Lib.ScriptDecode.Machine (pscriptHash)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr, I))

-- Constants -------------------------------------------------------------------

-- | Constructor index of @RejectionReasonV1.UnusedScriptWitness { script_index }@.
unusedScriptWitnessReasonTag :: Integer
unusedScriptWitnessReasonTag = 33

-- Internal helpers ------------------------------------------------------------

-- | @cursor.initial_with_completion_v1@ specialized to field 6 (variable width).
pcursorInitialScriptWitnessesV1 ::
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PData -> Term s r) ->
  Term s r
pcursorInitialScriptWitnessesV1 boundD opening refs certPolicy k =
  pwitnessAnchorV1 boundD $ \anchor ->
    popenedFieldGrammarCertification opening anchor (pconstant scriptWitnessesFieldIndex) refs certPolicy $ \_ position ->
      k $
        pconstrOf
          0
          [ boundD
          , pconstant (I scriptWitnessesFieldIndex)
          , pconstant (Constr 0 []) -- Certifying
          , pB (pfieldGrammarCheckpointHash position)
          ]

-- | @unused_script_witness/terminal.convicts_v1(state, selection)@.
pconvictsV1 :: Term s PData -> Term s PData -> Term s PBool
pconvictsV1 stateD selectionD =
  pats [0, 1, 3] (pconstrFields stateD) $ \case
    [resultD, scriptIdxD, witnessHashOptD] ->
      pfieldsN 3 (pconstrFields resultD) $ \case
        [boundD, sourceIndexD, factsD] -> \_ ->
          pats [0, 2] (pconstrFields boundD) $ \case
            [subjectD, netOrderCtxD] ->
              plet (pasInt # scriptIdxD) $ \scriptIdx ->
                plet
                  ( pconstr witnessHashOptD $ \wTag wFields ->
                      pcaseInt
                        wTag
                        [ plet (pat 0 wFields) $ \hashD ->
                            plet (pasByteStr # hashD) $ \hash ->
                              pconstr selectionD $ \selTag selFields ->
                                pguard (selTag #== 0) $
                                  pfieldsN 2 (pconstrFields (pat 0 selFields)) $ \case
                                    [sourceD, proofD] -> \_ ->
                                      pguard
                                        ( phas
                                            # (pasByteStr # pat 0 (pconstrFields sourceIndexD))
                                            # hash
                                            # (pserialiseData # sourceD)
                                            # (pasList # proofD)
                                        )
                                        $ pats [0, 1] (pconstrFields sourceD)
                                        $ \case
                                          [srcFieldIdxD, srcItemIdxD] ->
                                            pif
                                              ( pasInt # srcFieldIdxD #== pconstant scriptWitnessesFieldIndex
                                                  #&& pasInt # srcItemIdxD #== scriptIdx
                                              )
                                              ( pats [1, 2] (pconstrFields factsD) $ \case
                                                  [probeOptD, probeReachedD] ->
                                                    pguard (probeOptD #== pconstrOf 0 [hashD]) $
                                                      pinvert (pfromBoolData # probeReachedD)
                                                  _ -> perror
                                              )
                                              (pconstant True)
                                          _ -> perror
                                    _ -> \_ -> perror
                        , pconstant False
                        ]
                  )
                  $ \isUnused ->
                    plet
                      ( pconstr (pat 5 (pconstrFields subjectD)) $ \optTag optFields ->
                          pcaseInt
                            optTag
                            [ pif
                                (pat 0 optFields #== pconstrOf unusedScriptWitnessReasonTag [scriptIdxD])
                                isUnused
                                ( pinvert isUnused
                                    #|| pleafAdmitsLaterFault
                                      subjectD
                                      (pfromBoolData # pat 0 (pconstrFields netOrderCtxD))
                                      (UnusedAuditFault (UnusedAuditPosition 0 scriptIdx))
                                )
                            , isUnused
                            ]
                      )
                      $ \faultPresent ->
                        pterminalContradictionV1 # subjectD # faultPresent
            _ -> perror
        _ -> \_ -> perror
    _ -> perror

-- Validators ------------------------------------------------------------------

{- | @fraud_proofs/unused_script_witness/family_entry.main@.

Parameters in blueprint order: @spend_scan_hash@, @mint_grammar_hash@,
@thread_policy@, @certificate_policy@.
-}
unusedScriptWitnessFamilyEntry ::
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
unusedScriptWitnessFamilyEntry = plam $ \spendScanHashD mintGrammarHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest boundIndex move ->
        pfieldsN 2 rest $ \case
          [probeD, openingD] -> \_ ->
            pevaluated (pasByteStr # probeD) $
              pallPurposesInitialV1
                boundIndex
                (pconstrOf 0 [probeD])
                openingD
                (pasList # move.field txReferenceInputs)
                (pasByteStr # certPolicyD)
                $ \opened complete ->
                  move.nextHash #== pif complete (pasByteStr # mintGrammarHashD) (pasByteStr # spendScanHashD)
                    #&& move.nextState #== opened
          _ -> \_ -> perror
    )
    ctx

{- | @fraud_proofs/unused_script_witness/witness_entry.main@.

Parameters in blueprint order: @witness_grammar_hash@, @thread_policy@,
@certificate_policy@.
-}
unusedScriptWitnessWitnessEntry ::
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
unusedScriptWitnessWitnessEntry = plam $ \witnessGrammarHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest state move ->
        pfieldsN 2 rest $ \case
          [scriptIdxD, openingD] -> \_ ->
            pevaluated (pasInt # scriptIdxD) $
              pallPurposesResultV1 state $ \boundD sourceIndexD factsD ->
                pcursorInitialScriptWitnessesV1
                  boundD
                  openingD
                  (pasList # move.field txReferenceInputs)
                  (pasByteStr # certPolicyD)
                  $ \cursorD ->
                    move.nextHash #== pasByteStr # witnessGrammarHashD
                      #&& move.nextState
                        #== pconstrOf
                          0
                          [ pconstrOf 0 [boundD, sourceIndexD, factsD]
                          , scriptIdxD
                          , cursorD
                          , pconstant (Constr 1 []) -- witness_hash: None
                          , pconstant (Constr 0 []) -- complete: False
                          ]
          _ -> \_ -> perror
    )
    ctx

{- | @fraud_proofs/unused_script_witness/witness_grammar.main@.

Parameters in blueprint order: @witness_scan_hash@, @thread_policy@,
@certificate_policy@.
-}
unusedScriptWitnessWitnessGrammar ::
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
unusedScriptWitnessWitnessGrammar = plam $ \witnessScanHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest state move ->
        pfieldsN 3 rest $ \case
          [openingD, cpBytesD, budgetD] -> \_ ->
            plet (pasInt # budgetD) $ \budget ->
              pguard (budget #<= pconstant scanBatch) $
                pfieldsN 5 (pconstrFields state) $ \case
                  [resultD, scriptIdxD, cursorD, witnessHashD, _] -> \_ ->
                    pcursorCertifyWitnessV1
                      cursorD
                      scriptWitnessesFieldIndex
                      openingD
                      (pasByteStr # cpBytesD)
                      budget
                      (pasList # move.field txReferenceInputs)
                      (pasByteStr # certPolicyD)
                      $ \nextCursor isWalking complete ->
                        move.nextHash #== pif isWalking (pasByteStr # witnessScanHashD) move.thread.ownHash
                          #&& move.nextState
                            #== pconstrOf 0 [resultD, scriptIdxD, nextCursor, witnessHashD, pboolData complete]
                  _ -> \_ -> perror
          _ -> \_ -> perror
    )
    ctx

{- | @fraud_proofs/unused_script_witness/witness_scan.main@.

Parameters in blueprint order: @terminal_hash@, @thread_policy@,
@certificate_policy@.
-}
unusedScriptWitnessWitnessScan ::
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
unusedScriptWitnessWitnessScan = plam $ \terminalHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest state move ->
        pfieldsN 3 rest $ \case
          [openingD, cpBytesD, budgetD] -> \_ ->
            plet (pasInt # budgetD) $ \budget ->
              pguard (budget #<= pconstant scanBatch) $
                pfieldsN 5 (pconstrFields state) $ \case
                  [resultD, scriptIdxD, cursorD, witnessHashD, _] -> \_ ->
                    pcursorResumeWitnessV1
                      cursorD
                      scriptWitnessesFieldIndex
                      openingD
                      (pasByteStr # cpBytesD)
                      (pasList # move.field txReferenceInputs)
                      (pasByteStr # certPolicyD)
                      $ \boundD view position ->
                        plet (pasInt # scriptIdxD) $ \targetIdx ->
                          plet
                            ( plam $ \wHashD hasHash next off ->
                                let endPos = position {wcNext = next, wcOffset = off}
                                 in plet (pwalkIsComplete endPos) $ \done ->
                                      move.nextHash #== pif (hasHash #|| done) (pasByteStr # terminalHashD) move.thread.ownHash
                                        #&& move.nextState
                                          #== pconstrOf
                                            0
                                            [ resultD
                                            , scriptIdxD
                                            , pcursorAfterWalkV1 boundD scriptWitnessesFieldIndex endPos
                                            , wHashD
                                            , pboolData done
                                            ]
                            )
                            $ \finish ->
                              ( pfix $ \self -> plam $ \left next offset ->
                                  let here = position {wcNext = next, wcOffset = offset}
                                   in pif
                                        (left #== 0 #|| pwalkIsComplete here)
                                        (finish # witnessHashD # pinvert (pisNone # witnessHashD) # next # offset)
                                        ( pwalkNextExtent view here $ \itemOff itemLen advanced ->
                                            pif
                                              (next #== targetIdx)
                                              ( pdecodeMidgardVersionedScriptAt (view.fvRead # itemOff # itemLen) 0 $ \_ script ->
                                                  finish
                                                    # pconstrOf 0 [pB (pscriptHash script.languageTag script.scriptBytes)]
                                                    # pconstant True
                                                    # advanced.wcNext
                                                    # advanced.wcOffset
                                              )
                                              (self # (left - 1) # advanced.wcNext # advanced.wcOffset)
                                        )
                              )
                                # budget
                                # position.wcNext
                                # position.wcOffset
                  _ -> \_ -> perror
          _ -> \_ -> perror
    )
    ctx

{- | @fraud_proofs/unused_script_witness/terminal.main@.

Parameters in blueprint order: @fraud_policy@, @fraud_address@, @thread_policy@.
-}
unusedScriptWitnessTerminal ::
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
unusedScriptWitnessTerminal = plam $ \fraudPolicy fraudAddress threadPolicy ctx ->
  finalStep
    Final {proofPolicy = fraudPolicy, proofAddress = fraudAddress, threadPolicy}
    []
    ( \finish ->
        pfieldsN 3 finish.arguments $ \case
          [outIdxD, proofIdxD, selectionD] -> \_ ->
            finish.closes (pasInt # outIdxD) (pasInt # proofIdxD)
              #&& pconstr finish.thread.state
                ( \optTag optFields ->
                    pguard (optTag #== 0) (pconvictsV1 (pat 0 optFields) selectionD)
                )
          _ -> \_ -> perror
    )
    ctx
