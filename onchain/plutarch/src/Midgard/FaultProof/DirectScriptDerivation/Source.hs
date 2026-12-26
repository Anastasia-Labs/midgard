{-# LANGUAGE DuplicateRecordFields #-}

{- | Source discovery, source-index priority map, and bounded source-pass state
transitions for the @direct_script_derivation@ family (P050 + P051):

* @onchain/aiken/lib/midgard/fraud-proofs/direct-script-derivation/source.ak@
  (@witness_source_v1@, @resolved_source_v1@)
* @onchain/aiken/lib/midgard/fraud-proofs/direct-script-derivation/source-index.ak@
  (@initial_v1@, @priority_precedes_v1@, @admit_v1@, @lookup_v1@)
* @onchain/aiken/lib/midgard/fraud-proofs/direct-script-derivation/source-scan.ak@
  (@initial_v1@, @select_resolved_inputs_v1@, @authenticate_resolved_inputs_v1@,
  @select_witness_batch_v1@, @admit_pending_v1@, @certify_witnesses_v1@,
  @advance_field_v1@, @finish_v1@)
* @onchain/aiken/lib/midgard/fraud-proofs/direct-script-derivation/purpose-workers.ak@
  (@lookup_v1@ with strict @Option<SourceV1>@ shape check per @PORT-STATE.md@)

Reusable by @P050-dsd-source@, @P051-dsd-source@, and downstream DSD families.
-}
module Midgard.FaultProof.DirectScriptDerivation.Source (
  -- * Strict @SourceV1@ shape validation (for @source_lookup@)
  pcheckSourceV1Shape,
  ppurposeWorkersStrictLookupV1,

  -- * Cursor helpers (body fields 0\/1)
  pcursorResumeBodyV1,

  -- * Source scan state machine (@source-scan.ak@)
  psourceScanInitialV1,
  pselectResolvedInputsV1,
  pauthenticateResolvedInputsV1,
  pselectWitnessBatchV1,
  padmitPendingV1,
  pcertifyWitnessesV1,
  padvanceFieldV1,
  psourceScanFinishV1,
) where

import Midgard.FaultProof.DirectScriptDerivation.Core (
  pcursorInitialWalkV1,
  ppurposeCoordinateIsValidV1,
 )
import Midgard.FaultProof.DirectScriptDerivation.RedeemerScan (
  pcursorAfterWalkV1,
  pcursorCertifyWitnessV1,
  pcursorResumeWitnessV1,
  pwitnessAnchorV1,
 )
import Midgard.FaultProof.FieldOpening (
  Anchor (BodyAnchor),
  popenedFieldGrammarCertification,
  presumeOpenedBodyFieldWalk,
  referenceInputsFieldIndex,
  scriptWitnessesFieldIndex,
  spendInputsFieldIndex,
 )
import Midgard.FaultProof.SubjectStep (pboolData, pfromBoolData)
import Midgard.Lib.Cbor.BoundedItem (pfromBytes)
import Midgard.Lib.Data (
  (#&&),
  (#||),
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pconstr,
  pconstrFields,
  pconstrOf,
  pevaluated,
  pfieldsN,
  pguard,
  pguardNot,
  pinvert,
  pisEmpty,
  pnoMore,
  pnonEmpty,
 )
import Midgard.Lib.LedgerOutput.Commitment (PCommitment (..), pdecodeCommitment)
import Midgard.Lib.LedgerOutput.Descriptor (pencodeMidgardVersionedScript)
import Midgard.Lib.Mpf.Proof (
  emptyMerkleTreeRoot,
  pdoesNotHaveFast,
  phas,
  phasFast,
  pinsertRootPairedFold,
  pupdateRootPairedFold,
 )
import Midgard.Lib.NativeTx.Components (MidgardTxInput (..), pdecodeMidgardTxInputCbor)
import Midgard.Lib.NativeTx.Components.Decode (VersionedScript (..), pdecodeMidgardVersionedScriptAt)
import Midgard.Lib.NativeTx.FieldAccess.Views (FieldView)
import Midgard.Lib.NativeTx.MachineWalk.Advance (pwalkIsComplete, pwalkNext)
import Midgard.Lib.NativeTx.MachineWalk.Opening (
  FieldWalkCheckpoint (..),
  pfieldGrammarCheckpointHash,
  pfieldWalkCheckpointHash,
 )
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptDecode.Machine (pscriptHash)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3 (Data (B, Constr, I))

plistToData :: Term s (PBuiltinList PData :--> PData)
plistToData = punsafeBuiltin PLC.ListData

-- Strict SourceV1 shape validation (PORT-STATE.md obligation for source_lookup)

{- | Verifies that @srcD@ has the exact wire shape of @SourceV1@: constructor 0,
exactly 7 fields with exact Plutus Data kinds @(Int, Int, ByteString, Int,
ByteString, Int, ByteString)@, and no trailing fields. Passes @script_hash@
bytes to @k@.

Kept in @direct_script_derivation/source_lookup.main@ because @source_lookup@
writes the redeemer's @source@ directly into the @SourceSelectionV1@ thread
state read by position by @missing_script_source@ and @claim_terminal@.
-}
pcheckSourceV1Shape :: Term s PData -> (Term s PByteString -> Term s r) -> Term s r
pcheckSourceV1Shape srcD k =
  pconstr srcD $ \tag fields ->
    pguard (tag #== 0) $
      pfieldsN 7 fields $ \case
        [fIdxD, itemIdxD, keyD, langD, hashD, lenD, commD] -> \rest ->
          pnoMore rest $
            pevaluated (pasInt # fIdxD) $
              pevaluated (pasInt # itemIdxD) $
                pevaluated (pasByteStr # keyD) $
                  pevaluated (pasInt # langD) $
                    plet (pasByteStr # hashD) $ \scriptHash ->
                      pevaluated (pasInt # lenD) $
                        pevaluated (pasByteStr # commD) $
                          k scriptHash
        _ -> \_ -> perror

{- | Verifies that @optD@ has the exact wire shape of @Option<SourceV1>@:
either @Constr 0 [validSourceV1]@ with no trailing field, or @Constr 1 []@
with no fields.
-}
pcheckOptionSourceV1Shape ::
  Term s PData ->
  (Maybe (Term s PData, Term s PByteString) -> Term s r) ->
  Term s r
pcheckOptionSourceV1Shape optD k =
  pconstr optD $ \tag fields ->
    pcaseInt
      tag
      [ pfieldsN 1 fields $ \case
          [srcD] -> \rest -> pnoMore rest $ pcheckSourceV1Shape srcD $ \sh -> k (Just (srcD, sh))
          _ -> \_ -> perror
      , pnoMore fields (k Nothing)
      ]

{- | @purpose_workers.lookup_v1(selection, source, proof)@ with strict
@Option<SourceV1>@ shape checking on @source@ (per @PORT-STATE.md@).
-}
ppurposeWorkersStrictLookupV1 ::
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PData
ppurposeWorkersStrictLookupV1 selectionD sourceOptD proof =
  pats [1, 2, 3] (pconstrFields selectionD) $ \case
    [sourceIndexD, coordD, purposeOptD] ->
      pconstr purposeOptD $ \pTag pFields ->
        pguard (pTag #== 0) $
          pnonEmpty pFields $ \actualD _ ->
            pats [0, 1] (pconstrFields actualD) $ \case
              [actualCoordD, scriptHashD] ->
                plet (pasByteStr # scriptHashD) $ \scriptHash ->
                  pguard (ppurposeCoordinateIsValidV1 # coordD) $
                    pguard (actualCoordD #== coordD) $
                      pguard (plengthBS # scriptHash #== 28) $
                        plet (pasByteStr # pat 0 (pconstrFields sourceIndexD)) $ \root ->
                      pcheckOptionSourceV1Shape sourceOptD $ \case
                        Just (srcD, srcHash) ->
                          pguard (srcHash #== scriptHash) $
                            phasFast root scriptHash (pserialiseData # srcD) proof $
                              pconstrOf 0 [selectionD, sourceOptD]
                        Nothing ->
                          pdoesNotHaveFast root scriptHash proof $
                            pconstrOf 0 [selectionD, sourceOptD]
              _ -> perror
    _ -> perror

-- Cursor helpers (body fields 0/1 and witness field 6) ------------------------

{- | @cursor.initial_with_completion_v1@ specialized to a variable-width
witness-set field (e.g. field 6 @script_witnesses@): always starts in
@Certifying@ phase with @complete = False@.
-}
pcursorInitialWitnessCertV1 ::
  Integer ->
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PData -> Term s r) ->
  Term s r
pcursorInitialWitnessCertV1 fieldIndex boundD opening refs certPolicy k =
  pwitnessAnchorV1 boundD $ \anchor ->
    popenedFieldGrammarCertification opening anchor (pconstant fieldIndex) refs certPolicy $ \_ position ->
      k $
        pconstrOf
          0
          [ boundD
          , pconstant (I fieldIndex)
          , pconstant (Constr 0 []) -- Certifying
          , pB (pfieldGrammarCheckpointHash position)
          ]

{- | @cursor.resume_v1@ specialized to a body field (e.g. field 0 or 1), using
the body-only door so no witness-set code is linked.
-}
pcursorResumeBodyV1 ::
  Term s PData ->
  Term s PInteger ->
  Term s PData ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PData -> Term s PData -> FieldView s -> FieldWalkCheckpoint s -> Term s r) ->
  Term s r
pcursorResumeBodyV1 cursorD fieldIdxTerm opening cpBytes refs certPolicy k =
  plet fieldIdxTerm $ \fieldIdx ->
    pfieldsN 4 (pconstrFields cursorD) $ \case
      [boundD, curFieldIdxD, phaseD, cpHashD] -> \_ ->
        pguard (pasInt # curFieldIdxD #== fieldIdx #&& pconstr phaseD (\t _ -> t #== 1)) $
          pats [2, 3] (pconstrFields (pat 0 (pconstrFields boundD))) $ \case
            [sourceKindD, txIdD] ->
              presumeOpenedBodyFieldWalk
                opening
                (BodyAnchor (pasByteStr # txIdD) (pasInt # sourceKindD))
                (pasByteStr # cpHashD)
                cpBytes
                refs
                certPolicy
                $ \view position ->
                  pguard (position.wcFieldIndex #== fieldIdx) $
                    k boundD curFieldIdxD view position
            _ -> perror
      _ -> \_ -> perror

-- | @cursor.after_v1@ preserving a runtime @field_index@ @Data@ term.
pcursorAfterWalkAtV1 :: Term s PData -> Term s PData -> FieldWalkCheckpoint s -> Term s PData
pcursorAfterWalkAtV1 boundD fieldIdxD advanced =
  pconstrOf
    0
    [ boundD
    , fieldIdxD
    , pconstant (Constr 1 []) -- Walking
    , pB (pfieldWalkCheckpointHash advanced)
    ]

-- | Walk up to @budget@ items forward in order without reversing.
pwalkCollect ::
  FieldView s ->
  FieldWalkCheckpoint s ->
  Term s PInteger ->
  (Term s PInteger -> Term s PByteString -> Term s PData) ->
  (Term s (PBuiltinList PData) -> FieldWalkCheckpoint s -> Term s r) ->
  Term s r
pwalkCollect view position budget onItem k =
  pmatch
    ( ( pfix $ \self -> plam $ \left next offset ->
          let here = position {wcNext = next, wcOffset = offset}
           in pif
                (left #== 0 #|| pwalkIsComplete here)
                (pcon (PPair (pcon PNil) (pcon (PPair next offset))))
                ( pwalkNext view here $ \item advanced ->
                    plet (onItem next item) $ \el ->
                      pmatch (self # (left - 1) # advanced.wcNext # advanced.wcOffset) $ \(PPair rest endPos) ->
                        pcon (PPair (pconsBuiltin # el # rest) endPos)
                )
      )
        # budget
        # position.wcNext
        # position.wcOffset
    )
    $ \(PPair items endPos) ->
      pmatch endPos $ \(PPair endNext endOff) ->
        k items position {wcNext = endNext, wcOffset = endOff}

-- Source discovery (source.ak) ------------------------------------------------

-- | @source.witness_source_v1(item_index, item)@.
pwitnessSourceV1 :: Term s PInteger -> Term s PByteString -> Term s PData
pwitnessSourceV1 itemIndexTerm itemTerm =
  plet itemIndexTerm $ \itemIndex ->
    plet itemTerm $ \item ->
      pdecodeMidgardVersionedScriptAt item 0 $ \endOffset script ->
        plet (plengthBS # item) $ \totalLen ->
          pguard (endOffset #== totalLen #&& pencodeMidgardVersionedScript # script.languageTag # script.scriptBytes #== item) $
            pconstrOf
              0
              [ pconstant (I scriptWitnessesFieldIndex)
              , pI itemIndex
              , pB (pserialiseData # pI itemIndex)
              , pI script.languageTag
              , pB (pscriptHash script.languageTag script.scriptBytes)
              , pI totalLen
              , pB (pfromBytes # pconstant scriptWitnessesFieldIndex # itemIndex # item)
              ]

{- | @source.resolved_source_v1(event_pre_root, field_index, item_index,
out_ref_cbor, witness)@.

After 'pdecodeMidgardTxInputCbor' validates @out_ref_cbor@ as the unique
canonical 38-byte encoding @82 58 20 <txId> 19 <be2 outIdx>@,
@ledger_outref_key(OutputReference { transaction_id, output_index })@ is
byte-for-byte identical to @out_ref_cbor@, avoiding redundant re-encoding.
-}
presolvedSourceV1 ::
  Term s PByteString ->
  Term s PData ->
  Term s PInteger ->
  Term s PData ->
  Term s PData ->
  Term s PData
presolvedSourceV1 eventPreRoot fieldIdxD itemIdx outRefD witnessD =
  plet (pasByteStr # outRefD) $ \outRefBytes ->
    pdecodeMidgardTxInputCbor outRefBytes $ \inp ->
      pfieldsN 2 (pconstrFields witnessD) $ \case
        [descCborD, proofD] -> \_ ->
          plet (pasByteStr # descCborD) $ \descBytes ->
            pguard (phas # eventPreRoot # outRefBytes # descBytes # (pasList # proofD)) $
              pmatch (pdecodeCommitment # descBytes) $ \desc ->
                pguard (desc.outputIndex #== inp.inputOutputIndex) $
                  pif
                    (desc.referenceScriptLanguage #== -1)
                    (pconstant (Constr 1 [])) -- None
                    ( pconstrOf
                        0
                        [ pconstrOf
                            0
                            [ fieldIdxD
                            , pI itemIdx
                            , outRefD
                            , pI desc.referenceScriptLanguage
                            , pB desc.referenceScriptHash
                            , pI desc.referenceScriptTotalLength
                            , pB desc.referenceScriptItemCommitment
                            ]
                        ]
                    )
        _ -> \_ -> perror

-- Source index (source-index.ak) ----------------------------------------------

-- | @source_index.initial_v1()@.
pemptySourceIndexV1 :: Term s PData
pemptySourceIndexV1 = pconstant (Constr 0 [B emptyMerkleTreeRoot, I 0])

{- | @source_index.priority_precedes_v1(left, right)@: exact closed form of
@script_source_physical_index(inline_count, 2, 0)@ over the 2-entry frontier.

* Reference scripts (field 0/1) always precede inline witnesses (field 6).
* Two inline witnesses compare by @item_index <@.
* Two reference scripts compare by canonical @source_key <@ (unsigned byte order).
-}
ppriorityPrecedesV1 ::
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s PInteger ->
  Term s PData ->
  Term s PData ->
  Term s PBool
ppriorityPrecedesV1 leftField leftItem leftKeyD rightField rightItemD rightKeyD =
  pif
    (leftField #== pconstant scriptWitnessesFieldIndex)
    (rightField #== pconstant scriptWitnessesFieldIndex #&& leftItem #< pasInt # rightItemD)
    (rightField #== pconstant scriptWitnessesFieldIndex #|| pasByteStr # leftKeyD #< pasByteStr # rightKeyD)

-- | @source_index.admit_v1(state, candidate, admission)@.
padmitSourceV1 ::
  Term s PByteString ->
  Term s PInteger ->
  Term s PData ->
  Term s PData ->
  (Term s PByteString -> Term s PInteger -> Term s r) ->
  Term s r
padmitSourceV1 curRoot curCount candD admD k =
  pats [0, 1, 2, 4] (pconstrFields candD) $ \case
    [cFieldD, cItemD, cKeyD, cHashD] ->
      plet (pasInt # cFieldD) $ \cField ->
        plet (pasInt # cItemD) $ \cItem ->
          plet (pasByteStr # cHashD) $ \cHash ->
            pguard
              ( plengthBS # cHash #== 28
                  #&& 0 #<= cItem
                  #&& ( cField #== pconstant scriptWitnessesFieldIndex
                          #|| cField #== pconstant spendInputsFieldIndex
                          #|| cField #== pconstant referenceInputsFieldIndex
                      )
              )
              $ pconstr admD $ \tag af ->
                pcaseInt
                  tag
                  [ -- 0: First { proof }
                    pmatch (pinsertRootPairedFold # curRoot # cHash # (pserialiseData # candD) # (pasList # pat 0 af)) $ \case
                      PJust newRoot -> k newRoot (curCount + 1)
                      PNothing -> perror
                  , -- 1: Existing { previous, proof }
                    pfieldsN 2 af $ \case
                      [prevD, proofD] -> \_ ->
                        pats [0, 1, 2] (pconstrFields prevD) $ \case
                          [pFieldD, pItemD, pKeyD] ->
                            plet (pasInt # pFieldD) $ \pField ->
                              pif
                                (ppriorityPrecedesV1 cField cItem cKeyD pField pItemD pKeyD)
                                ( pmatch
                                    ( pupdateRootPairedFold
                                        # curRoot
                                        # cHash
                                        # (pserialiseData # prevD)
                                        # (pserialiseData # candD)
                                        # (pasList # proofD)
                                    )
                                    $ \case
                                      PJust newRoot -> k newRoot curCount
                                      PNothing -> perror
                                )
                                ( pguard
                                    (phas # curRoot # cHash # (pserialiseData # prevD) # (pasList # proofD))
                                    (k curRoot curCount)
                                )
                          _ -> perror
                      _ -> \_ -> perror
                  ]
    _ -> perror

-- Source scan state machine (source-scan.ak) ----------------------------------

-- | @source_scan.initial_v1(bound, opening, refs, certPolicy)@ (state only).
psourceScanInitialV1 ::
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PData
psourceScanInitialV1 boundD opening refs certPolicy =
  pcursorInitialWalkV1 boundD spendInputsFieldIndex opening refs certPolicy $ \cursorD complete ->
    pconstrOf 0 [cursorD, pemptySourceIndexV1, pboolData complete]

-- | @source_scan.select_resolved_inputs_v1@.
pselectResolvedInputsV1 ::
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PData
pselectResolvedInputsV1 stateD opening cpBytes budgetTerm refs certPolicy =
  plet budgetTerm $ \budget ->
    pfieldsN 3 (pconstrFields stateD) $ \case
      [cursorD, sourceIndexD, completeD] -> \_ ->
        pguard (pinvert (pfromBoolData # completeD) #&& 0 #< budget) $
          plet (pasInt # pat 1 (pconstrFields cursorD)) $ \fieldIdx ->
            pguard (fieldIdx #== pconstant spendInputsFieldIndex #|| fieldIdx #== pconstant referenceInputsFieldIndex) $
              pcursorResumeBodyV1 cursorD fieldIdx opening cpBytes refs certPolicy $ \boundD fieldIdxD view position ->
                pguardNot (pwalkIsComplete position) $
                  pwalkCollect view position budget (\_ item -> pB item) $ \outRefs advanced ->
                    let advancedState =
                          pconstrOf
                            0
                            [ pcursorAfterWalkAtV1 boundD fieldIdxD advanced
                            , sourceIndexD
                            , pboolData (pwalkIsComplete advanced)
                            ]
                     in pconstrOf 0 [advancedState, pI position.wcNext, plistToData # outRefs]
      _ -> \_ -> perror

-- | @source_scan.authenticate_resolved_inputs_v1@.
pauthenticateResolvedInputsV1 ::
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PData
pauthenticateResolvedInputsV1 resolvedD witnesses =
  pfieldsN 3 (pconstrFields resolvedD) $ \case
    [advancedD, firstIdxD, outRefsD] -> \_ ->
      plet (pasInt # firstIdxD) $ \firstIdx ->
        plet (pasList # outRefsD) $ \outRefs ->
          pguard (0 #<= firstIdx #&& pinvert (pisEmpty outRefs)) $
            let cursorD = pat 0 (pconstrFields advancedD)
             in pats [0, 1] (pconstrFields cursorD) $ \case
                  [boundD, fieldIdxD] ->
                    plet (pasInt # fieldIdxD) $ \fieldIdx ->
                      pguard (fieldIdx #== pconstant spendInputsFieldIndex #|| fieldIdx #== pconstant referenceInputsFieldIndex) $
                        plet (pasByteStr # pat 3 (pconstrFields boundD)) $ \eventPreRoot ->
                          let candidates =
                                ( pfix $ \self -> plam $ \idx refs ws ->
                                    pcaseList
                                      refs
                                      (pguard (pisEmpty ws) (pcon PNil))
                                      ( \outRefD restRefs ->
                                          pnonEmpty ws $ \wD restWs ->
                                            plet (presolvedSourceV1 eventPreRoot fieldIdxD idx outRefD wD) $ \cand ->
                                              pconsBuiltin # cand # (self # (idx + 1) # restRefs # restWs)
                                      )
                                )
                                  # firstIdx
                                  # outRefs
                                  # witnesses
                           in pconstrOf 0 [advancedD, plistToData # candidates]
                  _ -> perror
    _ -> \_ -> perror

-- | @source_scan.select_witness_batch_v1@.
pselectWitnessBatchV1 ::
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PData
pselectWitnessBatchV1 stateD opening cpBytes budgetTerm refs certPolicy =
  plet budgetTerm $ \budget ->
    pfieldsN 3 (pconstrFields stateD) $ \case
      [cursorD, sourceIndexD, completeD] -> \_ ->
        pguard (pinvert (pfromBoolData # completeD) #&& 0 #< budget) $
          pcursorResumeWitnessV1 cursorD scriptWitnessesFieldIndex opening cpBytes refs certPolicy $ \boundD view position ->
            pwalkCollect view position budget (\idx item -> pconstrOf 0 [pwitnessSourceV1 idx item]) $ \candidates advanced ->
              let advancedState =
                    pconstrOf
                      0
                      [ pcursorAfterWalkV1 boundD scriptWitnessesFieldIndex advanced
                      , sourceIndexD
                      , pboolData (pwalkIsComplete advanced)
                      ]
               in pconstrOf 0 [advancedState, plistToData # candidates]
      _ -> \_ -> perror

-- | @source_scan.admit_pending_v1@.
padmitPendingV1 ::
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PData
padmitPendingV1 pendingD admissions =
  pfieldsN 2 (pconstrFields pendingD) $ \case
    [advancedD, candidatesD] -> \_ ->
      plet (pasList # candidatesD) $ \candidates ->
        pguardNot (pisEmpty candidates) $
          pfieldsN 3 (pconstrFields advancedD) $ \case
            [cursorD, sourceIndexD, completeD] -> \_ ->
              pfieldsN 2 (pconstrFields sourceIndexD) $ \case
                [rootD, countD] -> \_ ->
                  let nextIndex =
                        ( pfix $ \self -> plam $ \curRoot curCount cands adms ->
                            pcaseList
                              cands
                              (pguard (pisEmpty adms) (pconstrOf 0 [pB curRoot, pI curCount]))
                              ( \candOptD restC ->
                                  pnonEmpty adms $ \admOptD restA ->
                                    pconstr candOptD $ \cTag cFields ->
                                      pcaseInt
                                        cTag
                                        [ -- 0: Some(candidate)
                                          pnonEmpty cFields $ \candD _ ->
                                            pconstr admOptD $ \aTag aFields ->
                                              pguard (aTag #== 0) $
                                                pnonEmpty aFields $ \admD _ ->
                                                  padmitSourceV1 curRoot curCount candD admD $ \nextRoot nextCount ->
                                                    self # nextRoot # nextCount # restC # restA
                                        , -- 1: None
                                          pguard (admOptD #== pconstant (Constr 1 [])) $
                                            self # curRoot # curCount # restC # restA
                                        ]
                              )
                        )
                          # (pasByteStr # rootD)
                          # (pasInt # countD)
                          # candidates
                          # admissions
                   in pconstrOf 0 [cursorD, nextIndex, completeD]
                _ -> \_ -> perror
            _ -> \_ -> perror
    _ -> \_ -> perror

-- | @source_scan.certify_witnesses_v1@, passing @(nextStateD, isWalking)@.
pcertifyWitnessesV1 ::
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PData -> Term s PBool -> Term s r) ->
  Term s r
pcertifyWitnessesV1 stateD opening cpBytes budget refs certPolicy k =
  pfieldsN 3 (pconstrFields stateD) $ \case
    [cursorD, sourceIndexD, completeD] -> \_ ->
      pguardNot (pfromBoolData # completeD) $
        pcursorCertifyWitnessV1 cursorD scriptWitnessesFieldIndex opening cpBytes budget refs certPolicy $ \nextCursor isWalking complete ->
          k (pconstrOf 0 [nextCursor, sourceIndexD, pboolData complete]) isWalking
    _ -> \_ -> perror

{- | @source_scan.advance_field_v1@, passing @(nextStateD, isField6)@.
Independently reopens the old body field (0 or 1) and verifies actual walk
exhaustion without trusting @state.complete@, then opens field 1 (body walk) or
field 6 (witness grammar certification) statically.
-}
padvanceFieldV1 ::
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PData -> Term s PBool -> Term s r) ->
  Term s r
padvanceFieldV1 stateD opening cpBytes nextOpening refs certPolicy k =
  pfieldsN 3 (pconstrFields stateD) $ \case
    [cursorD, sourceIndexD, _] -> \_ ->
      plet (pasInt # pat 1 (pconstrFields cursorD)) $ \fieldIdx ->
        pguard (fieldIdx #== pconstant spendInputsFieldIndex #|| fieldIdx #== pconstant referenceInputsFieldIndex) $
          pcursorResumeBodyV1 cursorD fieldIdx opening cpBytes refs certPolicy $ \boundD _ _ position ->
            pguard (pwalkIsComplete position) $
              plet (plam $ \nextCursor complete isField6 -> k (pconstrOf 0 [nextCursor, sourceIndexD, pboolData complete]) isField6) $ \done ->
                pif
                  (fieldIdx #== pconstant spendInputsFieldIndex)
                  ( pcursorInitialWalkV1 boundD referenceInputsFieldIndex nextOpening refs certPolicy $ \nextCursor complete ->
                      done # nextCursor # complete # pconstant False
                  )
                  ( pcursorInitialWitnessCertV1 scriptWitnessesFieldIndex boundD nextOpening refs certPolicy $ \nextCursor ->
                      done # nextCursor # pconstant False # pconstant True
                  )
    _ -> \_ -> perror

{- | @source_scan.finish_v1@: independently reopens field 6 and verifies actual
exhaustion without trusting @state.complete@, then emits @BoundIndexV1@.
-}
psourceScanFinishV1 ::
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PData
psourceScanFinishV1 stateD opening cpBytes refs certPolicy =
  pfieldsN 3 (pconstrFields stateD) $ \case
    [cursorD, sourceIndexD, _] -> \_ ->
      pcursorResumeWitnessV1 cursorD scriptWitnessesFieldIndex opening cpBytes refs certPolicy $ \boundD _ position ->
        pguard (pwalkIsComplete position) $
          pconstrOf 0 [boundD, sourceIndexD]
    _ -> \_ -> perror
