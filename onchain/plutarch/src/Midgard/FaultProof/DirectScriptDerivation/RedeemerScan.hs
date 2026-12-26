{-# LANGUAGE DuplicateRecordFields #-}

{- | Shared cursor certification/resume and field-8 redeemer pointer scanning
for the @direct_script_derivation@ families:

* @onchain/aiken/lib/midgard/fraud-proofs/direct-script-derivation/cursor.ak@
  (@certify_with_completion_at_v1@, @resume_at_v1@, @after_v1@ for witness fields)
* @onchain/aiken/lib/midgard/fraud-proofs/direct-script-derivation/redeemer.ak@
  (@pointer_from_prefix_v1@, @pointer_matches_v1@, @advance_pointers_v1@)
* @onchain/aiken/lib/midgard/fraud-proofs/direct-script-derivation/redeemer-scan.ak@
  (@scan_batch@, @is_redeemer_bearing_language_v1@, @initial_scan_v1@,
  @certify_v1@, @advance_v1@, @decision_v1@)

Reused by @P037-unused_redeemer@, @P038-missing_redeemer@, and downstream DSD
claim/scan lanes.
-}
module Midgard.FaultProof.DirectScriptDerivation.RedeemerScan (
  -- * Constants
  scanBatch,

  -- * Cursor witness-field operations
  pwitnessAnchorV1,
  pcursorCertifyWitnessV1,
  pcursorResumeWitnessV1,
  pcursorAfterWalkV1,

  -- * Field-8 redeemer pointer parsing
  ppointerFromPrefixV1,

  -- * @redeemer_scan@ state machine
  pisRedeemerBearingLanguageV1,
  predeemerScanInitialV1,
  predeemerScanCertifyV1,
  predeemerScanAdvanceV1,
  predeemerScanDecisionV1,
) where

import Midgard.FaultProof.DirectScriptDerivation.Core (
  TxCompactDecoded (..),
  midgardV1LanguageTag,
  pdecodeTxCompactViewV1,
  plutusV3LanguageTag,
  predeemerInitialScanV1,
 )
import Midgard.FaultProof.FieldOpening (
  Anchor (WitnessAnchor),
  presumeOpenedFieldGrammarCertification,
  presumeOpenedFieldWalk,
  redeemersFieldIndex,
 )
import Midgard.FaultProof.SubjectStep (pboolData, pfromBoolData)
import Midgard.Lib.Cbor.CanonicalScan (PCborHeadV1 (..), pheadAtMajor)
import Midgard.Lib.Data (
  (#&&),
  (#||),
  pat,
  pats,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pguardNot,
  pinvert,
  pnonEmpty,
 )
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.NativeTx.FieldAccess.Views (FieldView (..))
import Midgard.Lib.NativeTx.MachineWalk.Advance (pwalkIsComplete, pwalkNextExtent)
import Midgard.Lib.NativeTx.MachineWalk.Opening (
  FieldGrammarCheckpoint (..),
  FieldWalkCheckpoint (..),
  pcertifyFieldGrammarBudget,
  pfieldGrammarCheckpointHash,
  pfieldGrammarIsComplete,
  pfieldWalkCheckpointHash,
  pwalkAtStartWithCount,
 )
import Midgard.Lib.ScriptDecode.Exec (pB)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr, I))

-- Constants -------------------------------------------------------------------

-- | @redeemer_scan.scan_batch@: max items certified or walked per step.
scanBatch :: Integer
scanBatch = 16

-- | @redeemer_scan.is_redeemer_bearing_language_v1(language_tag)@.
pisRedeemerBearingLanguageV1 :: Term s PInteger -> Term s PBool
pisRedeemerBearingLanguageV1 langTag =
  langTag #== pconstant plutusV3LanguageTag #|| langTag #== pconstant midgardV1LanguageTag

-- Cursor witness-field helpers ------------------------------------------------

-- | Construct a 'WitnessAnchor' from @BoundV1 { subject, compact_cbor, .. }@.
pwitnessAnchorV1 :: Term s PData -> (Anchor s -> Term s r) -> Term s r
pwitnessAnchorV1 boundD k =
  pats [0, 1] (pconstrFields boundD) $ \case
    [subjectD, compactCborD] ->
      pats [2, 3] (pconstrFields subjectD) $ \case
        [sourceKindD, txIdD] ->
          plet (pasInt # sourceKindD) $ \sourceKind ->
            pdecodeTxCompactViewV1 sourceKind (pasByteStr # compactCborD) $ \compact ->
              k (WitnessAnchor (pasByteStr # txIdD) compact.tcdWitnessSetHash sourceKind)
        _ -> perror
    _ -> perror

{- | @cursor.certify_with_completion_at_v1@ specialized to a witness-set field
(e.g. field 8). When grammar certification completes, builds the initial
semantic walk checkpoint directly from the already-authenticated view and
completed grammar checkpoint rather than re-opening and re-verifying the field
a second time.

Calls @k nextCursor isWalking isComplete@.
-}
pcursorCertifyWitnessV1 ::
  Term s PData ->
  Integer ->
  Term s PData ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PData -> Term s PBool -> Term s PBool -> Term s r) ->
  Term s r
pcursorCertifyWitnessV1 cursorD fieldIndex opening cpBytes budgetTerm refs certPolicy k =
  plet budgetTerm $ \budget ->
    pguard (0 #< budget) $
      pfieldsN 4 (pconstrFields cursorD) $ \case
        [boundD, fieldIdxD, phaseD, cpHashD] -> \_ ->
          pguard (pasInt # fieldIdxD #== pconstant fieldIndex #&& pconstr phaseD (\t _ -> t #== 0)) $
            pwitnessAnchorV1 boundD $ \anchor ->
              presumeOpenedFieldGrammarCertification opening anchor (pconstant fieldIndex) (pasByteStr # cpHashD) cpBytes refs certPolicy $ \view position ->
                pcertifyFieldGrammarBudget view position budget $ \advanced ->
                  plet (plam $ \nextCursor isWalking complete -> k nextCursor isWalking complete) $ \done ->
                    pif
                      (pfieldGrammarIsComplete advanced)
                      ( pguard (advanced.gcFieldIndex #== pconstant fieldIndex) $
                          let semantic = pwalkAtStartWithCount advanced.gcTxId advanced.gcFieldIndex view advanced.gcDeclared
                           in done
                                # pconstrOf
                                  0
                                  [ boundD
                                  , pconstant (I fieldIndex)
                                  , pconstant (Constr 1 []) -- Walking
                                  , pB (pfieldWalkCheckpointHash semantic)
                                  ]
                                # pconstant True
                                # pwalkIsComplete semantic
                      )
                      ( done
                          # pconstrOf
                            0
                            [ boundD
                            , pconstant (I fieldIndex)
                            , pconstant (Constr 0 []) -- Certifying
                            , pB (pfieldGrammarCheckpointHash advanced)
                            ]
                          # pconstant False
                          # pconstant False
                      )
        _ -> \_ -> perror

{- | @cursor.resume_at_v1@ specialized to a witness-set field (e.g. field 8).
Verifies @cursor.field_index == fieldIndex@, @cursor.phase == Walking@, and
@walk_field_index(position) == fieldIndex@, then passes @(boundD, view,
position)@ to the continuation.
-}
pcursorResumeWitnessV1 ::
  Term s PData ->
  Integer ->
  Term s PData ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PData -> FieldView s -> FieldWalkCheckpoint s -> Term s r) ->
  Term s r
pcursorResumeWitnessV1 cursorD fieldIndex opening cpBytes refs certPolicy k =
  pfieldsN 4 (pconstrFields cursorD) $ \case
    [boundD, fieldIdxD, phaseD, cpHashD] -> \_ ->
      pguard (pasInt # fieldIdxD #== pconstant fieldIndex #&& pconstr phaseD (\t _ -> t #== 1)) $
        pwitnessAnchorV1 boundD $ \anchor ->
          presumeOpenedFieldWalk opening anchor (pconstant fieldIndex) (pasByteStr # cpHashD) cpBytes refs certPolicy $ \view position ->
            pguard (position.wcFieldIndex #== pconstant fieldIndex) $
              k boundD view position
    _ -> \_ -> perror

{- | @cursor.after_v1@ after a 'pcursorResumeWitnessV1' walk step: phase,
field index and tx-id are preserved from the resumed checkpoint.
-}
pcursorAfterWalkV1 :: Term s PData -> Integer -> FieldWalkCheckpoint s -> Term s PData
pcursorAfterWalkV1 boundD fieldIndex advanced =
  pconstrOf
    0
    [ boundD
    , pconstant (I fieldIndex)
    , pconstant (Constr 1 []) -- Walking
    , pB (pfieldWalkCheckpointHash advanced)
    ]

-- Field-8 redeemer pointer parsing & scanning ---------------------------------

{- | @redeemer.pointer_from_prefix_v1(prefix)@: a canonical CBOR 4-element
array head (uniquely byte @0x84@) followed by two canonical unsigned integers
@(tag, index)@.
-}
ppointerFromPrefixV1 ::
  Term s PByteString ->
  (Term s PInteger -> Term s PInteger -> Term s r) ->
  Term s r
ppointerFromPrefixV1 prefixTerm k =
  plet prefixTerm $ \prefix ->
    pguard (pbyteAt prefix 0 #== 0x84) $
      pmatch (pheadAtMajor 0 prefix 1) $ \case
        PCborHeadV1 tagNext tagVal ->
          pmatch (pheadAtMajor 0 prefix tagNext) $ \case
            PCborHeadV1 _ idxVal -> k tagVal idxVal
            PNoCborHeadV1 -> perror
        PNoCborHeadV1 -> perror

-- | @redeemer.advance_pointers_v1@ (returning only the updated @PointerStateV1@).
padvancePointersV1 ::
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PData
padvancePointersV1 ptrStateD opening cpBytes budgetTerm refs certPolicy =
  plet budgetTerm $ \budget ->
    pfieldsN 4 (pconstrFields ptrStateD) $ \case
      [cursorD, coordD, foundD, completeD] -> \_ ->
        pguard (pinvert (pfromBoolData # completeD) #&& 0 #< budget) $
          pcursorResumeWitnessV1 cursorD redeemersFieldIndex opening cpBytes refs certPolicy $ \boundD view position ->
            pfieldsN 2 (pconstrFields coordD) $ \case
              [coordKindD, coordIdxD] -> \_ ->
                plet (pasInt # coordKindD) $ \coordKind ->
                  plet (pasInt # coordIdxD) $ \coordIdx ->
                    ( pfix $ \self -> plam $ \left found next offset ->
                        let here = position {wcNext = next, wcOffset = offset}
                         in pif
                              (left #== 0 #|| pwalkIsComplete here)
                              ( pconstrOf
                                  0
                                  [ pcursorAfterWalkV1 boundD redeemersFieldIndex here
                                  , coordD
                                  , pboolData found
                                  , pboolData (pwalkIsComplete here)
                                  ]
                              )
                              ( pwalkNextExtent view here $ \itemOff itemLen advanced ->
                                  plet (view.fvRead # itemOff # pif (itemLen #< 19) itemLen 19) $ \prefix ->
                                    ppointerFromPrefixV1 prefix $ \ptrTag ptrIdx ->
                                      let matches =
                                            ptrIdx #== coordIdx
                                              #&& pif
                                                (coordKind #== 0)
                                                (ptrTag #== 0)
                                                ( pif
                                                    (coordKind #== 1)
                                                    (ptrTag #== 1)
                                                    (pif (coordKind #== 2) (ptrTag #== 3) (coordKind #== 3 #&& ptrTag #== 6))
                                                )
                                       in self
                                            # (left - 1)
                                            # (found #|| matches)
                                            # advanced.wcNext
                                            # advanced.wcOffset
                              )
                    )
                      # budget
                      # (pfromBoolData # foundD)
                      # position.wcNext
                      # position.wcOffset
              _ -> \_ -> perror
      _ -> \_ -> perror

-- redeemer_scan state machine -------------------------------------------------

-- | Equality of two @PurposeCoordinateV1 = Constr 0 [I kind, I index]@ values by parts.
psameCoordinateV1 :: Term s PData -> Term s PData -> Term s PBool
psameCoordinateV1 a b =
  pfieldsN 2 (pconstrFields a) $ \case
    [ak, ai] -> \_ ->
      pfieldsN 2 (pconstrFields b) $ \case
        [bk, bi] -> \_ -> pasInt # ak #== pasInt # bk #&& pasInt # ai #== pasInt # bi
        _ -> \_ -> perror
    _ -> \_ -> perror

{- | @redeemer_scan.initial_scan_v1(authenticated, opening, refs, certPolicy)@
(returning @ScanStateV1@).
-}
predeemerScanInitialV1 ::
  Term s PData ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PData
predeemerScanInitialV1 authenticatedD opening refs certPolicy =
  pfieldsN 2 (pconstrFields authenticatedD) $ \case
    [selectionD, sourceOptD] -> \_ ->
      pats [2, 3] (pconstrFields selectionD) $ \case
        [selCoordD, purposeOptD] ->
          pconstr purposeOptD $ \pTag pFields ->
            pguard (pTag #== 0) $
              pnonEmpty pFields $ \actualD _ ->
                pconstr sourceOptD $ \sTag sFields ->
                  pguard (sTag #== 0) $
                    pnonEmpty sFields $ \srcD _ ->
                      pats [0, 1] (pconstrFields actualD) $ \case
                        [actualCoordD, actualHashD] ->
                          pats [3, 4] (pconstrFields srcD) $ \case
                            [langTagD, srcHashD] ->
                              pguard
                                ( psameCoordinateV1 actualCoordD selCoordD
                                    #&& pasByteStr # srcHashD #== pasByteStr # actualHashD
                                    #&& pisRedeemerBearingLanguageV1 (pasInt # langTagD)
                                )
                                $ predeemerInitialScanV1 authenticatedD selectionD opening refs certPolicy id
                            _ -> perror
                        _ -> perror
        _ -> perror
    _ -> \_ -> perror

{- | @redeemer_scan.certify_v1(state, args, refs, certPolicy)@, passing
@(nextScanStateD, isWalking)@ to the continuation so callers select the next
step hash without re-reading the written cursor.
-}
predeemerScanCertifyV1 ::
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PData -> Term s PBool -> Term s r) ->
  Term s r
predeemerScanCertifyV1 stateD opening cpBytes budgetTerm refs certPolicy k =
  plet budgetTerm $ \budget ->
    pfieldsN 2 (pconstrFields stateD) $ \case
      [authenticatedD, scanD] -> \_ ->
        pfieldsN 4 (pconstrFields scanD) $ \case
          [cursorD, coordD, foundD, completeD] -> \_ ->
            pguardNot (pfromBoolData # completeD #|| pfromBoolData # foundD) $
              pguard (budget #<= pconstant scanBatch) $
                pcursorCertifyWitnessV1 cursorD redeemersFieldIndex opening cpBytes budget refs certPolicy $ \nextCursor isWalking complete ->
                  k
                    (pconstrOf 0 [authenticatedD, pconstrOf 0 [nextCursor, coordD, foundD, pboolData complete]])
                    isWalking
          _ -> \_ -> perror
      _ -> \_ -> perror

-- | @redeemer_scan.advance_v1(state, args, refs, certPolicy)@.
predeemerScanAdvanceV1 ::
  Term s PData ->
  Term s PData ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PData
predeemerScanAdvanceV1 stateD opening cpBytes budgetTerm refs certPolicy =
  plet budgetTerm $ \budget ->
    pguard (budget #<= pconstant scanBatch) $
      pfieldsN 2 (pconstrFields stateD) $ \case
        [authenticatedD, scanD] -> \_ ->
          pconstrOf 0 [authenticatedD, padvancePointersV1 scanD opening cpBytes budget refs certPolicy]
        _ -> \_ -> perror

{- | @redeemer_scan.decision_v1(state)@, passing @(authenticatedD,
redeemerMissingData)@ to the continuation so callers can feed
'Midgard.FaultProof.DirectScriptDerivation.Claim.pobservedContext' directly.
-}
predeemerScanDecisionV1 ::
  Term s PData ->
  (Term s PData -> Term s PData -> Term s r) ->
  Term s r
predeemerScanDecisionV1 stateD k =
  pfieldsN 2 (pconstrFields stateD) $ \case
    [authenticatedD, scanD] -> \_ ->
      pfieldsN 4 (pconstrFields scanD) $ \case
        [cursorD, scanCoordD, foundD, completeD] -> \_ ->
          pguard (pfromBoolData # completeD) $
            pats [0, 1, 2] (pconstrFields cursorD) $ \case
              [curBoundD, curFieldIdxD, curPhaseD] ->
                pats [0, 2] (pconstrFields (pat 0 (pconstrFields authenticatedD))) $ \case
                  [selBoundD, selCoordD] ->
                    pguard
                      ( pconstr curPhaseD (\t _ -> t #== 1) -- Walking
                          #&& pasInt # curFieldIdxD #== pconstant redeemersFieldIndex
                          #&& curBoundD #== selBoundD
                          #&& psameCoordinateV1 scanCoordD selCoordD
                      )
                      (k authenticatedD (pboolData (pinvert (pfromBoolData # foundD))))
                  _ -> perror
              _ -> perror
        _ -> \_ -> perror
    _ -> \_ -> perror
