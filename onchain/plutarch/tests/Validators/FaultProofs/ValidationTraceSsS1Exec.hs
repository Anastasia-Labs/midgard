{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Differential test suite for all 21 ScriptSources stage-one redeemer
semantic executors (42 handlers `.spend` + `.else`) directly against
@onchain/aiken/plutus.json@.
-}
module Validators.FaultProofs.ValidationTraceSsS1Exec (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as Text
import Midgard.FaultProof.ValidationMachine.ScriptSources.ItemNormalization (
  pauxiliaryItemFields,
  pcheckedOptionalTraversalCbor,
  pexecutionOutput,
  pexecutorIndex,
  prawDataHash,
 )
import Midgard.Lib.Data (pat, pcheck, pconstrFields)
import Midgard.Scripts (compiled)
import Plutarch.Prelude
import PlutusLedgerApi.V3 (Data (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort, evaluated)
import Testing.Tx (Tx (..))
import Validators.FaultProofs.ValidationTraceSsS1ExecModel (
  DataFrameSpec (..),
  ItemCtrlSpec (..),
  blake2b256,
  bytesBlobD,
  bytesInitialD,
  bytesSummaryD,
  bytesTerminalD,
  childLeafHashModel,
  d2Defect,
  defBytes,
  deploymentId,
  elseCases,
  emptyListFrame,
  emptyListSeqD,
  emptyMapFrame,
  emptyPairSeqD,
  execOutputD,
  execParams,
  execStateD,
  frameD,
  h32,
  hashFrameModel,
  intBlobD,
  intInitialD,
  intSummaryD,
  intTerminalD,
  itemCtrlD,
  largeConstrFrame,
  listDataSummaryD,
  merkleBranchModel,
  mkExecTx,
  mkItemCtrl,
  mkRedeemerItemCbor,
  mkSpendTx,
  optionD,
  otherH,
  ownH,
  prependListSeqD,
  prependPairSeqD,
  proverVkh,
  sampleAttestationD,
  settleH,
  shapeOnlyAction,
  siblingIn,
  spendCase,
  stepDatumD,
  travD,
 )

-- Shared test harness for one 2-param executor validator ----------------------

execSuite ::
  Ledger ->
  Text ->
  Integer ->
  Data ->
  Data ->
  Data ->
  Maybe ByteString ->
  [Case] ->
  TestTree
execSuite ledger baseTitle fam curD nextD actD srcOpt extraCases =
  let baseTx = mkExecTx fam curD nextD actD srcOpt
      att = sampleAttestationD fam
      st = execStateD (execOutputD deploymentId fam ownH settleH att) curD nextD actD srcOpt
      stWrongDep = execStateD (execOutputD (h32 0xee) fam ownH settleH att) curD nextD actD srcOpt
      stWrongFam = execStateD (execOutputD deploymentId ((fam + 1) `mod` 10) ownH settleH att) curD nextD actD srcOpt
      stWrongExec = execStateD (execOutputD deploymentId fam otherH settleH att) curD nextD actD srcOpt
      stWrongSettle = execStateD (execOutputD deploymentId fam ownH otherH att) curD nextD actD srcOpt
      stWrongAtt = execStateD (execOutputD deploymentId fam ownH settleH (I 999)) curD nextD actD srcOpt
      redOk = Constr 1 [Constr 0 [I 0, I 0]]
      redTrail = Constr 1 [Constr 0 [I 0, I 0, I 77]]
      redCancel = Constr 0 [I 0, I 0]
      mkWithSt s' =
        mkSpendTx
          (Just (stepDatumD proverVkh (Just s')))
          settleH
          (Just (stepDatumD proverVkh (Just att)))
          redOk
          2_000_000
          800_000
          1_200_000
          [proverVkh]
          []
      spendCases =
        [ spendCase execParams "accepts valid execution" Accept baseTx
        , spendCase execParams "rejects wrong deployment_id" Reject (mkWithSt stWrongDep)
        , spendCase execParams "rejects wrong family" Reject (mkWithSt stWrongFam)
        , spendCase execParams "rejects wrong executor_script_hash" Reject (mkWithSt stWrongExec)
        , spendCase execParams "rejects wrong settlement_script_hash" Reject (mkWithSt stWrongSettle)
        , spendCase execParams "rejects mismatched output attestation" Reject (mkWithSt stWrongAtt)
        , spendCase execParams "rejects missing prover signature" Reject baseTx {signatories = []}
        , spendCase execParams "rejects Cancel redeemer" Reject baseTx {redeemers = [(fst (head baseTx.redeemers), redCancel)]}
        , spendCase execParams "rejects missing datum" Reject (mkSpendTx Nothing settleH (Just (stepDatumD proverVkh (Just att))) redOk 2_000_000 800_000 1_200_000 [proverVkh] [])
        , spendCase execParams "rejects fee cap exceeded" Reject (mkSpendTx (Just (stepDatumD proverVkh (Just st))) settleH (Just (stepDatumD proverVkh (Just att))) redOk 2_000_000 799_999 1_200_000 [proverVkh] [])
        , spendCase execParams "D1: trailing field on Execute action" shapeOnlyAction baseTx {redeemers = [(fst (head baseTx.redeemers), redTrail)]}
        , spendCase execParams "D2: same-name sibling thread refused" d2Defect (mkSpendTx (Just (stepDatumD proverVkh (Just st))) settleH (Just (stepDatumD proverVkh (Just att))) redOk 2_000_000 2_000_000 1_200_000 [proverVkh] [siblingIn])
        ]
          <> extraCases
   in testGroup
        (Text.unpack baseTitle)
        [ differentialPort ledger (baseTitle <> ".spend") spendCases
        , differentialPort ledger (baseTitle <> ".else") (elseCases execParams)
        ]

-- Top-level suite (all 21 validators / 42 handlers) ---------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "ScriptSources stage-one redeemer executors (21 validators / 42 handlers)"
    [ itemNormalizationUnitTests
    , -- 1. fold_map_executor_v1 (family 0)
      execSuite
        ledger
        "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_fold_map_executor_v1.main"
        0
        foldMapCur
        foldMapNext
        foldMapAct
        Nothing
        [ spendCase execParams "rejects wrong next frame_root" Reject (mkExecTx 0 foldMapCur foldMapCur foldMapAct Nothing)
        , spendCase execParams "rejects wrong stage (stage_head)" Reject (mkExecTx 0 headCur foldMapNext foldMapAct Nothing)
        , spendCase execParams "rejects Some source_bytes" Reject (mkExecTx 0 foldMapCur foldMapNext foldMapAct (Just "\x00"))
        ]
    , -- 2. finalize_frame_executor_v1 (family 1)
      execSuite
        ledger
        "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_finalize_frame_executor_v1.main"
        1
        finFrameCur
        finFrameNext
        finFrameAct
        Nothing
        [ spendCase execParams "rejects wrong next result" Reject (mkExecTx 1 finFrameCur finFrameCur finFrameAct Nothing)
        , spendCase execParams "rejects non-empty source_bytes" Reject (mkExecTx 1 finFrameCur finFrameNext finFrameAct (Just ""))
        ]
    , -- 3. open_header_executor (family 2)
      execSuite
        ledger
        "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_open_header_executor.main"
        2
        (itemCtrlD icHeaderData)
        (itemCtrlD icTailData)
        (Constr 0 [])
        (Just itemBytes)
        [ spendCase execParams "accepts mode_descriptor open_header" Accept (mkExecTx 2 (itemCtrlD icHeaderDesc) (itemCtrlD icTailDesc) (Constr 0 []) (Just itemBytes))
        , spendCase execParams "rejects wrong next control" Reject (mkExecTx 2 (itemCtrlD icHeaderData) (itemCtrlD icHeaderData) (Constr 0 []) (Just itemBytes))
        , spendCase execParams "rejects wrong stage (stage_tail)" Reject (mkExecTx 2 (itemCtrlD icTailData) (itemCtrlD icTailData) (Constr 0 []) (Just itemBytes))
        , spendCase execParams "rejects missing source_bytes" Reject (mkExecTx 2 (itemCtrlD icHeaderData) (itemCtrlD icTailData) (Constr 0 []) Nothing)
        ]
    , -- 4. open_tail_executor (family 3)
      execSuite
        ledger
        "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_open_tail_executor.main"
        3
        (itemCtrlD icTailData)
        (itemCtrlD icDataStart)
        (Constr 1 [])
        (Just tailBytes)
        [ spendCase execParams "accepts mode_descriptor open_tail -> stage_terminal" Accept (mkExecTx 3 (itemCtrlD icTailDesc) (itemCtrlD icDescTerm) (Constr 1 []) (Just tailBytes))
        , spendCase execParams "rejects wrong next control" Reject (mkExecTx 3 (itemCtrlD icTailData) (itemCtrlD icTailData) (Constr 1 []) (Just tailBytes))
        , spendCase execParams "rejects wrong action (OpenHeader)" Reject (mkExecTx 3 (itemCtrlD icTailData) (itemCtrlD icDataStart) (Constr 0 []) (Just tailBytes))
        ]
    , -- 5. head_scalar_executor (family 4)
      execSuite
        ledger
        "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_head_scalar_executor.main"
        4
        headCur
        headScalarNext
        (Constr 1 [])
        (Just "\x18\x2a")
        [ spendCase execParams "accepts head_scalar from stage_close" Accept (mkExecTx 4 closeHeadCur closeHeadScalarNext (Constr 1 []) (Just "\x18\x2a"))
        , spendCase execParams "rejects wrong action (HeadSequence)" Reject (mkExecTx 4 headCur headScalarNext (Constr 2 []) (Just "\x18\x2a"))
        , spendCase execParams "rejects wrong next control" Reject (mkExecTx 4 headCur headCur (Constr 1 []) (Just "\x18\x2a"))
        ]
    , -- 6. head_sequence_executor (family 4)
      execSuite
        ledger
        "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_head_sequence_executor.main"
        4
        headSeqCur
        headSeqNext
        (Constr 2 [])
        (Just "\x80")
        [ spendCase execParams "rejects non-sequence byte" Reject (mkExecTx 4 headSeqCur headSeqNext (Constr 2 []) (Just "\x00"))
        , spendCase execParams "rejects wrong action (HeadScalar)" Reject (mkExecTx 4 headSeqCur headSeqNext (Constr 1 []) (Just "\x80"))
        ]
    , -- 7. head_map_executor (family 4)
      execSuite
        ledger
        "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_head_map_executor.main"
        4
        headMapCur
        headMapNext
        (Constr 3 [])
        (Just "\xa0")
        [ spendCase execParams "rejects non-map byte" Reject (mkExecTx 4 headMapCur headMapNext (Constr 3 []) (Just "\x80"))
        , spendCase execParams "rejects wrong next control" Reject (mkExecTx 4 headMapCur headMapCur (Constr 3 []) (Just "\xa0"))
        ]
    , -- 8. head_large_constructor_executor (family 4)
      execSuite
        ledger
        "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_head_large_constructor_executor.main"
        4
        headLargeCur
        headLargeNext
        (Constr 4 [])
        (Just "\xd8\x66\x82\x18\x80\x80")
        [ spendCase execParams "rejects constructor < 128" Reject (mkExecTx 4 headLargeCur headLargeNext (Constr 4 []) (Just "\xd8\x66\x82\x18\x7f\x80"))
        , spendCase execParams "rejects wrong action (HeadMap)" Reject (mkExecTx 4 headLargeCur headLargeNext (Constr 3 []) (Just "\xd8\x66\x82\x18\x80\x80"))
        ]
    , -- 9. attach_integer_executor (family 5)
      execSuite
        ledger
        "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_attach_integer_executor.main"
        5
        attIntCur
        attIntNext
        (Constr 5 [optionD Nothing])
        Nothing
        [ spendCase execParams "rejects non-terminal integer control" Reject (mkExecTx 5 advIntCur attIntNext (Constr 5 [optionD Nothing]) Nothing)
        , spendCase execParams "rejects Some source_bytes" Reject (mkExecTx 5 attIntCur attIntNext (Constr 5 [optionD Nothing]) (Just "\x18\x2a"))
        ]
    , -- 10. attach_bytes_executor (family 5)
      execSuite
        ledger
        "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_attach_bytes_executor.main"
        5
        attBytesCur
        attBytesNext
        (Constr 5 [optionD Nothing])
        Nothing
        [ spendCase execParams "rejects wrong next summary" Reject (mkExecTx 5 attBytesCur attIntNext (Constr 5 [optionD Nothing]) Nothing)
        , spendCase execParams "rejects wrong stage (stage_integer)" Reject (mkExecTx 5 attIntCur attBytesNext (Constr 5 [optionD Nothing]) Nothing)
        ]
    , -- 11. fold_list_executor (family 6)
      execSuite
        ledger
        "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_fold_list_executor.main"
        6
        foldListCur
        foldListNext
        foldListAct
        Nothing
        [ spendCase execParams "rejects wrong next frame_root" Reject (mkExecTx 6 foldListCur foldListCur foldListAct Nothing)
        , spendCase execParams "rejects wrong action (FoldMap)" Reject (mkExecTx 6 foldListCur foldListNext foldMapAct Nothing)
        ]
    , -- 12. advance_integer_executor (family 7)
      execSuite
        ledger
        "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_advance_integer_executor.main"
        7
        advIntCur
        advIntNext
        (Constr 0 [])
        (Just "\x18\x2a")
        [ spendCase execParams "rejects terminal integer control" Reject (mkExecTx 7 attIntCur advIntNext (Constr 0 []) Nothing)
        , spendCase execParams "rejects wrong action (HeadScalar)" Reject (mkExecTx 7 advIntCur advIntNext (Constr 1 []) (Just "\x18\x2a"))
        ]
    , -- 13. advance_bytes_executor (family 7)
      execSuite
        ledger
        "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_advance_bytes_executor.main"
        7
        advBytesCur
        advBytesNext
        (Constr 0 [])
        (Just "\x42\xab")
        [ spendCase execParams "rejects terminal bytes control" Reject (mkExecTx 7 attBytesCur advBytesNext (Constr 0 []) Nothing)
        , spendCase execParams "rejects malformed bytes head" Reject (mkExecTx 7 advBytesCur advBytesNext (Constr 0 []) (Just "\x00\x00"))
        ]
    , -- 14. advance_large_constructor_executor (family 7)
      execSuite
        ledger
        "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_advance_large_constructor_executor.main"
        7
        advLargeCtorTermCur
        advLargeCtorTermNext
        (Constr 0 [])
        Nothing
        [ spendCase execParams "accepts stageSyntax -> stageBlob" Accept (mkExecTx 7 advLargeCtorSynCur advLargeCtorSynNext (Constr 0 []) (Just "\x18\x80"))
        , spendCase execParams "rejects Some source_bytes at terminal" Reject (mkExecTx 7 advLargeCtorTermCur advLargeCtorTermNext (Constr 0 []) (Just "\x18\x80"))
        ]
    , -- 15. advance_large_fields_executor (family 7)
      execSuite
        ledger
        "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_advance_large_fields_executor.main"
        7
        advLargeFieldsCur
        advLargeFieldsNext
        (Constr 0 [])
        (Just "\x80")
        [ spendCase execParams "rejects non-sequence fields byte" Reject (mkExecTx 7 advLargeFieldsCur advLargeFieldsNext (Constr 0 []) (Just "\x00"))
        , spendCase execParams "rejects wrong next control" Reject (mkExecTx 7 advLargeFieldsCur advLargeFieldsCur (Constr 0 []) (Just "\x80"))
        ]
    , -- 16. close_executor (family 7)
      execSuite
        ledger
        "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_close_executor.main"
        7
        closeCur
        closeNext
        (Constr 0 [])
        (Just "\xff")
        [ spendCase execParams "rejects non-break byte 0x00" Reject (mkExecTx 7 closeCur closeNext (Constr 0 []) (Just "\x00"))
        , spendCase execParams "rejects wrong stage (stage_head)" Reject (mkExecTx 7 headCur closeNext (Constr 0 []) (Just "\xff"))
        ]
    , -- 17. finish_data_executor (family 8)
      execSuite
        ledger
        "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_finish_data_executor.main"
        8
        (itemCtrlD icDataTravDone)
        (itemCtrlD icDataTerm)
        (Constr 3 [])
        Nothing
        [ spendCase execParams "rejects non-terminal traversal" Reject (mkExecTx 8 (itemCtrlD icDataStart) (itemCtrlD icDataStart {icStage = 3}) (Constr 3 []) Nothing)
        , spendCase execParams "rejects Some source_bytes" Reject (mkExecTx 8 (itemCtrlD icDataTravDone) (itemCtrlD icDataTerm) (Constr 3 []) (Just ""))
        ]
    , -- 18. invalid_header_executor (family 9)
      execSuite
        ledger
        "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_invalid_header_executor.main"
        9
        (itemCtrlD icHeaderData)
        (itemCtrlD icHeaderData)
        (Constr 0 [])
        (Just "\x83\x00\x00\x40")
        [ spendCase execParams "rejects valid header bytes (not invalid)" Reject (mkExecTx 9 (itemCtrlD icHeaderData) (itemCtrlD icHeaderData) (Constr 0 []) (Just itemBytes))
        , spendCase execParams "rejects next /= current" Reject (mkExecTx 9 (itemCtrlD icHeaderData) (itemCtrlD icTailData) (Constr 0 []) (Just "\x83\x00\x00\x40"))
        , spendCase execParams "rejects mode_descriptor" Reject (mkExecTx 9 (itemCtrlD icHeaderDesc) (itemCtrlD icHeaderDesc) (Constr 0 []) (Just "\x83\x00\x00\x40"))
        ]
    , -- 19. invalid_tail_executor (family 9)
      execSuite
        ledger
        "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_invalid_tail_executor.main"
        9
        (itemCtrlD icTailData)
        (itemCtrlD icTailData)
        (Constr 1 [])
        (Just "\x83\x01\x02\x03")
        [ spendCase execParams "rejects valid tail bytes (not invalid)" Reject (mkExecTx 9 (itemCtrlD icTailData) (itemCtrlD icTailData) (Constr 1 []) (Just tailBytes))
        , spendCase execParams "rejects next /= current" Reject (mkExecTx 9 (itemCtrlD icTailData) (itemCtrlD icDataStart) (Constr 1 []) (Just "\x83\x01\x02\x03"))
        ]
    , -- 20. invalid_data_executor (family 9)
      execSuite
        ledger
        "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_invalid_data_executor.main"
        9
        (itemCtrlD icDataStart)
        (itemCtrlD icDataStart)
        (Constr 2 [Constr 0 []])
        (Just "\x61\x61")
        [ spendCase execParams "rejects readable integer bytes (not unreadable)" Reject (mkExecTx 9 (itemCtrlD icDataStart) (itemCtrlD icDataStart) (Constr 2 [Constr 0 []]) (Just "\x18\x2a"))
        , spendCase execParams "rejects scalar stage (handled by invalid_scalar_data)" Reject (mkExecTx 9 (itemCtrlD icDataIntStage) (itemCtrlD icDataIntStage) (Constr 2 [Constr 0 []]) (Just "\x61\x61"))
        ]
    , -- 21. invalid_scalar_data_executor (family 9)
      execSuite
        ledger
        "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_invalid_scalar_data_executor.main"
        9
        (itemCtrlD icDataIntStage)
        (itemCtrlD icDataIntStage)
        (Constr 2 [Constr 0 []])
        (Just "\x61\x61")
        [ spendCase execParams "rejects readable integer bytes (not unreadable)" Reject (mkExecTx 9 (itemCtrlD icDataIntStage) (itemCtrlD icDataIntStage) (Constr 2 [Constr 0 []]) (Just "\x18\x2a"))
        , spendCase execParams "rejects frame stage (handled by invalid_data)" Reject (mkExecTx 9 (itemCtrlD icDataStart) (itemCtrlD icDataStart) (Constr 2 [Constr 0 []]) (Just "\x61\x61"))
        ]
    ]
  where
    -- Redeemer item fixtures
    data42 = "\x18\x2a"
    (itemBytes, dOff, dLen) = mkRedeemerItemCbor 0 0 data42 100 200
    totLen = toInteger (BS.length itemBytes)
    tailBytes = BS.drop (fromInteger (dOff + dLen)) itemBytes

    icHeaderData = mkItemCtrl 1 totLen
    icTailData = icHeaderData {icStage = 1, icPurpTag = 0, icPtrIdx = 0, icDataOff = dOff, icDataLen = dLen}
    icDataStart =
      icTailData
        { icStage = 2
        , icExMem = 100
        , icExSteps = 200
        , icTrav = Just (travD 0 dOff dLen 0 "" Nothing Nothing Nothing)
        }
    icDataIntStage =
      icDataStart {icTrav = Just (travD 1 dOff dLen 0 "" (Just (intInitialD dOff dLen)) Nothing Nothing)}
    icDataTravDone =
      icDataStart {icTrav = Just (travD 7 dOff dLen dLen "" Nothing Nothing (Just (intSummaryD 42)))}
    icDataTerm = icDataTravDone {icStage = 3}

    icHeaderDesc = mkItemCtrl 0 totLen
    icTailDesc = icHeaderDesc {icStage = 1, icPurpTag = 0, icPtrIdx = 0, icDataOff = dOff, icDataLen = dLen}
    icDescTerm = icTailDesc {icStage = 3, icExMem = 100, icExSteps = 200}

    -- Head transitions
    headCur = travD 0 4 2 0 "" Nothing Nothing Nothing
    headScalarNext = travD 1 4 2 0 "" (Just (intInitialD 4 2)) Nothing Nothing

    openListRoot = hashFrameModel (emptyListFrame "")
    closeHeadCur = travD 5 4 4 1 openListRoot Nothing Nothing Nothing
    closeHeadScalarNext = travD 1 4 4 1 openListRoot (Just (intInitialD 5 2)) Nothing Nothing

    headSeqCur = travD 0 4 1 0 "" Nothing Nothing Nothing
    headSeqNext = travD 6 4 1 1 openListRoot Nothing Nothing Nothing

    openMapRoot = hashFrameModel (emptyMapFrame "" 0)
    headMapCur = travD 0 4 1 0 "" Nothing Nothing Nothing
    headMapNext = travD 6 4 1 1 openMapRoot Nothing Nothing Nothing

    headLargeCur = travD 0 4 6 0 "" Nothing Nothing Nothing
    headLargeNext = travD 3 4 6 3 "" (Just (intInitialD 7 2)) Nothing Nothing

    -- Scalar advance & attach
    advIntCur = travD 1 4 2 0 "" (Just (intInitialD 4 2)) Nothing Nothing
    advIntNext = travD 1 4 2 0 "" (Just (intBlobD 4 2 5)) Nothing Nothing

    attIntCur = travD 1 4 2 0 "" (Just (intTerminalD 4 "\x18\x2a" 5)) Nothing Nothing
    attIntNext = travD 7 4 2 2 "" Nothing Nothing (Just (intSummaryD 42))

    advBytesCur = travD 2 4 3 0 "" Nothing (Just (bytesInitialD 4 3)) Nothing
    advBytesNext = travD 2 4 3 0 "" Nothing (Just (bytesBlobD 4 3 2)) Nothing

    attBytesCur = travD 2 4 3 0 "" Nothing (Just (bytesTerminalD 4 3 "\xab\xcd")) Nothing
    attBytesNext = travD 7 4 3 3 "" Nothing Nothing (Just (bytesSummaryD "\xab\xcd"))

    -- Large constructor & large fields & close
    advLargeCtorSynCur = travD 3 4 6 3 "" (Just (intInitialD 7 2)) Nothing Nothing
    advLargeCtorSynNext = travD 3 4 6 3 "" (Just (intBlobD 7 2 5)) Nothing Nothing

    ctorTermInt = intTerminalD 7 "\x18\x80" 5
    advLargeCtorTermCur = travD 3 4 6 3 "" (Just ctorTermInt) Nothing Nothing
    advLargeCtorTermNext = travD 4 4 6 5 "" (Just ctorTermInt) Nothing Nothing

    ctorRoot = blake2b256 ("MidgardCekBlobChunkV1" <> defBytes "\x18\x80")
    largeFrRoot = hashFrameModel (largeConstrFrame ctorRoot 2 5 "")
    advLargeFieldsCur = travD 4 4 6 5 "" (Just ctorTermInt) Nothing Nothing
    advLargeFieldsNext = travD 6 4 6 6 largeFrRoot Nothing Nothing Nothing

    closeCur = travD 5 4 2 1 openListRoot Nothing Nothing Nothing
    closeNext = travD 6 4 2 2 openListRoot Nothing Nothing Nothing

    -- Fold list (1 child: intSummary 42)
    sum42 = intSummaryD 42
    childLeaf0 = childLeafHashModel 0 sum42
    flFrameBefore = (emptyListFrame "") {dfCnt = 1, dfPeaks = [(0, childLeaf0)]}
    flFrameAfter = flFrameBefore {dfCursor = 1, dfSeq = prependListSeqD sum42 emptyListSeqD}
    foldListCur = travD 6 4 4 4 (hashFrameModel flFrameBefore) Nothing Nothing Nothing
    foldListNext = travD 6 4 4 4 (hashFrameModel flFrameAfter) Nothing Nothing Nothing
    foldListAct = Constr 6 [frameD flFrameBefore, I 0, sum42, List []]

    -- Fold map (1 pair: key = intSummary 1, val = intSummary 2)
    sum1 = intSummaryD 1
    sum2 = intSummaryD 2
    leafK = childLeafHashModel 0 sum1
    leafV = childLeafHashModel 1 sum2
    mapPeakRoot = merkleBranchModel leafK leafV
    fmFrameBefore = (emptyMapFrame "" 2) {dfCnt = 2, dfPeaks = [(1, mapPeakRoot)]}
    fmFrameAfter = fmFrameBefore {dfCursor = 1, dfSeq = prependPairSeqD sum1 sum2 emptyPairSeqD}
    foldMapCur = travD 6 4 4 4 (hashFrameModel fmFrameBefore) Nothing Nothing Nothing
    foldMapNext = travD 6 4 4 4 (hashFrameModel fmFrameAfter) Nothing Nothing Nothing
    foldMapAct = Constr 7 [frameD fmFrameBefore, I 0, sum1, sum2, List [B leafV], List [B leafK]]

    -- Finalize frame (empty list frame, off == len)
    finFr = emptyListFrame ""
    finFrameCur = travD 6 4 1 1 (hashFrameModel finFr) Nothing Nothing Nothing
    finFrameNext = travD 7 4 1 1 "" Nothing Nothing (Just (listDataSummaryD emptyListSeqD))
    finFrameAct = Constr 8 [frameD finFr, optionD Nothing]

    -- Direct runtime tests for the remaining ItemNormalization exports
    itemNormalizationUnitTests =
      let runsOk scr args = isJust . fst $ evaluated scr args
          witOf act = Constr 0 [act, optionD Nothing, optionD Nothing]
          ctrlAtTravStage st = itemCtrlD icDataStart {icTrav = Just (travD st dOff dLen 0 "" Nothing Nothing Nothing)}
          idxScript = compiled $ plam $ \c w f expected ->
            pcheck (pexecutorIndex # c # w # (pasInt # f) #== pasInt # expected)
          rosterCases :: [(String, Data, Data, Integer, Integer)]
          rosterCases =
            [ ("0: fold_map", itemCtrlD icDataStart, witOf (Constr 2 [Constr 7 []]), 0, 0)
            , ("1: finalize_frame", itemCtrlD icDataStart, witOf (Constr 2 [Constr 8 []]), 1, 1)
            , ("2: open_header", itemCtrlD icHeaderData, witOf (Constr 0 []), 2, 2)
            , ("3: open_tail", itemCtrlD icTailData, witOf (Constr 1 []), 3, 3)
            , ("4: head_scalar", itemCtrlD icDataStart, witOf (Constr 2 [Constr 1 []]), 4, 4)
            , ("5: head_sequence", itemCtrlD icDataStart, witOf (Constr 2 [Constr 2 []]), 4, 5)
            , ("6: head_map", itemCtrlD icDataStart, witOf (Constr 2 [Constr 3 []]), 4, 6)
            , ("7: head_large_constructor", itemCtrlD icDataStart, witOf (Constr 2 [Constr 4 []]), 4, 7)
            , ("8: attach_integer", ctrlAtTravStage 1, witOf (Constr 2 [Constr 5 []]), 5, 8)
            , ("9: attach_bytes", ctrlAtTravStage 2, witOf (Constr 2 [Constr 5 []]), 5, 9)
            , ("10: fold_list", ctrlAtTravStage 6, witOf (Constr 2 [Constr 6 []]), 6, 10)
            , ("11: advance_integer", ctrlAtTravStage 1, witOf (Constr 2 [Constr 0 []]), 7, 11)
            , ("12: advance_bytes", ctrlAtTravStage 2, witOf (Constr 2 [Constr 0 []]), 7, 12)
            , ("13: advance_large_constructor", ctrlAtTravStage 3, witOf (Constr 2 [Constr 0 []]), 7, 13)
            , ("14: advance_large_fields", ctrlAtTravStage 4, witOf (Constr 2 [Constr 0 []]), 7, 14)
            , ("15: close", ctrlAtTravStage 5, witOf (Constr 2 [Constr 0 []]), 7, 15)
            , ("16: finish_data", itemCtrlD icDataTravDone, witOf (Constr 3 []), 8, 16)
            , ("17: invalid_header", itemCtrlD icHeaderData, witOf (Constr 0 []), 9, 17)
            , ("18: invalid_tail", itemCtrlD icTailData, witOf (Constr 1 []), 9, 18)
            , ("19: invalid_data (stage_head)", ctrlAtTravStage 0, witOf (Constr 2 [Constr 0 []]), 9, 19)
            , ("20: invalid_scalar_data (stage_integer)", ctrlAtTravStage 1, witOf (Constr 2 [Constr 0 []]), 9, 20)
            ]
          auxScript = compiled $ plam $ \auxD expCur expWit ->
            pauxiliaryItemFields auxD $ \cur wit -> pcheck (cur #== expCur #&& wit #== expWit)
          travCborScript = compiled $ plam $ \ctrlD expBytes ->
            pcheck (pcheckedOptionalTraversalCbor # ctrlD #== pasByteStr # expBytes)
          rawHashScript = compiled $ plam $ \d expH ->
            pcheck (prawDataHash d #== pasByteStr # expH)
          execOutScript = compiled $ plam $ \envD witH expDep expFam expExec expSettle ->
            let outD = pexecutionOutput # envD # (pasByteStr # witH)
             in pcheck
                  ( pat 0 (pconstrFields outD) #== expDep
                      #&& pat 1 (pconstrFields outD) #== expFam
                      #&& pat 2 (pconstrFields outD) #== expExec
                      #&& pat 3 (pconstrFields outD) #== expSettle
                      #&& pat 11 (pconstrFields (pat 4 (pconstrFields outD))) #== witH
                  )
          sampleEnvD =
            Constr
              0
              [ I 1
              , B "MidgardScriptSourcesRedeemerEnvelopeV1"
              , B deploymentId
              , I 0
              , I 0
              , B (h32 0x61)
              , B ""
              , I 4
              , B (h32 0x62)
              , B (h32 0x63)
              , B (h32 0x64)
              , B (h32 0x65)
              , I 0
              , I 2
              , B (h28' 0x52)
              , B (h28' 0x53)
              , B (h28' 0x54)
              , B ownH
              , B settleH
              , B (h32 0x66)
              ]
          h28' b = BS.replicate 28 (fromIntegral (b :: Int))
       in testGroup
            "ItemNormalization direct runtime checks"
            [ testCase "pexecutorIndex maps all 21 roster slots 0..20" $
                mapM_
                  (\(lbl, c, w, f, i) -> assertBool lbl (runsOk idxScript [c, w, I f, I i]))
                  rosterCases
            , testCase "pauxiliaryItemFields accepts tag 18 + None and rejects bad tag/Some" $ do
                let c = itemCtrlD icHeaderData
                    w = witOf (Constr 0 [])
                assertBool "valid tag 18" (runsOk auxScript [Constr 18 [optionD Nothing, c, w], c, w])
                assertBool "bad tag 17" (isNothing . fst $ evaluated auxScript [Constr 17 [optionD Nothing, c, w], c, w])
                assertBool "Some redeemer control" (isNothing . fst $ evaluated auxScript [Constr 18 [optionD (Just (I 0)), c, w], c, w])
            , testCase "pcheckedOptionalTraversalCbor encodes None and Some(trav)" $ do
                assertBool "None -> d87a80" (runsOk travCborScript [itemCtrlD icHeaderData, B "\xd8\x7a\x80"])
                let expSome = "\xd8\x79\x9f\x89\x01\x00\x04\x02\x00\x40\xd8\x7a\x80\xd8\x7a\x80\xd8\x7a\x80\xff"
                assertBool "Some -> d8799f..ff" (runsOk travCborScript [itemCtrlD icDataStart, B expSome])
            , testCase "prawDataHash matches blake2b_256(serialiseData)" $
                assertBool "rawDataHash(I 42)" (runsOk rawHashScript [I 42, B (blake2b256 "\x18\x2a")])
            , testCase "pexecutionOutput wires deployment_id, family, hashes, witness_hash" $
                assertBool "executionOutput" (runsOk execOutScript [sampleEnvD, B (h32 0x77), B deploymentId, I 4, B ownH, B settleH])
            ]
