{-# LANGUAGE OverloadedStrings #-}

{- | Differential tests against @onchain/aiken/plutus.json@ for all 18
ledger-output-proof datum, scalar-attestation, and span-attach withdraw yield
validators (36 handlers @.withdraw@ + @.else@).
-}
module Validators.FaultProofs.ValidationTraceLoDatum (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as Text
import Kernels.LoProof1Model (
  SumM (..),
  blake256,
  boundedItemCommitmentM,
  cborBytes,
  chunkProofAt,
  emptyListSeqM,
  encodeRawFrameM,
  hx,
  initChaining224,
  mkBlake224Ctrl,
  mkProofCtrl,
  mkScanCtrl,
  mkValueCtrl,
  mapSumM,
  emptyPairSeqM,
  entProtAddr,
  smallRefOutput,
  sumD,
 )
import PlutusLedgerApi.V3 (
  Data (..),
  Datum (..),
  OutputDatum (..),
  TxId (..),
  TxOutRef (..),
  dataToBuiltinData,
  toBuiltin,
 )
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Validators.FaultProofs.ValidationTraceLoDatumModel (
  DataFrameM (..),
  appendChildM,
  blake256FinalCV,
  blake256InitWorking,
  blobChunkHashM,
  bytesDatumOut,
  bytesSumM,
  datumWithRefOut,
  datumWitnessD,
  dispatcherHash,
  dispatcherListD,
  emptyBytesDatumOut,
  emptyLargeConstrDatumOut,
  emptyListDatumOut,
  emptyMapDatumOut,
  foldListChildM,
  foldMapPairM,
  frameD,
  hashFrameM,
  indefBignumDatumOut,
  indefBytesDatumOut,
  initChaining256,
  initialLargeConstrFrameM,
  initialListFrameM,
  initialMapFrameM,
  initialSmallConstrFrameM,
  intSumM,
  largeConstrDatumOut,
  largeConstrSumM,
  listDatumOut,
  mapDatumOut,
  mkBlake256Ctrl,
  mkBlobFrontier,
  mkBytesScalarCtrl,
  mkElseCases,
  mkIntScalarCtrl,
  mkLopDatumFrame,
  mkLopDatumFrameWithRef,
  mkSourceBlobCtrl,
  mkYieldTxRaw,
  otherDispatcherHash,
  scalarClaimD,
  smallConstr7DatumOut,
  smallConstrDatumOut,
  smallConstrSumM,
  spanAttachWitnessD,
  travWireD,
  withSpanWindowFrame,
  childLeafHashM,
 )

yieldGroup ::
  Ledger ->
  Text ->
  [Case] ->
  TestTree
yieldGroup ledger baseTitle withdrawCases =
  testGroup
    (Text.unpack baseTitle)
    [ differentialPort ledger (baseTitle <> ".withdraw") withdrawCases
    , differentialPort ledger (baseTitle <> ".else") mkElseCases
    ]

mkCase ::
  String ->
  Expect ->
  Data ->
  ByteString ->
  ByteString ->
  Data ->
  Integer ->
  Case
mkCase lbl ex witD preCbor nextCbor claimD role =
  let ref0 = TxOutRef (TxId (toBuiltin (BS.replicate 32 0x31))) 0
      inlineD = OutputDatum (Datum (dataToBuiltinData (Constr 0 [])))
      red =
        Constr
          1
          [ Constr
              0
              [ I 0
              , I 0
              , Constr 0 []
              , witD
              , B preCbor
              , B nextCbor
              , claimD
              , I role
              , List []
              ]
          ]
   in mkYieldTxRaw lbl ex [dispatcherListD] [(ref0, dispatcherHash, inlineD, red)] (Constr 0 [])

noClaim :: Data
noClaim = Constr 1 []

-- Shared datum-traversal fixture values ----------------------------------------

-- Large constructor tag 2^56 (`1b 0100000000000000`, 9 bytes at off 42, len 9)
largeTagBytes :: ByteString
largeTagBytes = hx "1b0100000000000000"

largeTagRoot :: ByteString
largeTagRoot = blobChunkHashM largeTagBytes

intOneSum, intTwoSum :: SumM
intOneSum = intSumM (hx "01") 5
intTwoSum = intSumM (hx "02") 5

abcSum :: SumM
abcSum = bytesSumM "abc"

emptyBytesSum :: SumM
emptyBytesSum = bytesSumM ""

-- 1. P129: fold_map (role 2) ---------------------------------------------------

foldMapTests :: Ledger -> TestTree
foldMapTests ledger =
  let -- Map {1: 2}: initial map frame with 2 children appended (1 key + 1 val)
      f0 = initialMapFrameM "" 2
      f1 = appendChildM f0 intOneSum
      f2 = appendChildM f1 intTwoSum
      fFolded = foldMapPairM f2 intOneSum intTwoSum
      keyLeaf = childLeafHashM 0 intOneSum
      valLeaf = childLeafHashM 1 intTwoSum
      -- 2-leaf Merkle tree: sibling of index 0 is leaf 1, sibling of index 1 is leaf 0
      (_, preCbor) = mkLopDatumFrame mapDatumOut 39 3 (travWireD 6 39 3 3 (hashFrameM f2) Nothing Nothing Nothing) Nothing
      (_, nextCbor) = mkLopDatumFrame mapDatumOut 39 3 (travWireD 6 39 3 3 (hashFrameM fFolded) Nothing Nothing Nothing) Nothing
      witOk = datumWitnessD (Constr 7 [frameD f2, I 0, sumD intOneSum, sumD intTwoSum, List [B valLeaf], List [B keyLeaf]]) Nothing
      witBadSib = datumWitnessD (Constr 7 [frameD f2, I 0, sumD intOneSum, sumD intTwoSum, List [B keyLeaf], List [B keyLeaf]]) Nothing
      witWithWin = datumWitnessD (Constr 7 [frameD f2, I 0, sumD intOneSum, sumD intTwoSum, List [B valLeaf], List [B keyLeaf]]) (Just "x")
   in yieldGroup
        ledger
        "fraud_proofs/validation_trace/ledger_output_proof_datum_fold_map_yield.main"
        [ mkCase "accepts FoldMap pair 0" Accept witOk preCbor nextCbor noClaim 2
        , mkCase "rejects wrong Merkle sibling path" Reject witBadSib preCbor nextCbor noClaim 2
        , mkCase "rejects unexpected non-None window" Reject witWithWin preCbor nextCbor noClaim 2
        , mkCase "rejects wrong role" Reject witOk preCbor nextCbor noClaim 6
        , mkCase "rejects mismatched next_control_cbor" Reject witOk preCbor preCbor noClaim 2
        ]

-- 2. P129: finalize_frame (role 3) ---------------------------------------------

finalizeFrameTests :: Ledger -> TestTree
finalizeFrameTests ledger =
  let -- Case A: finalize root large-constructor frame (1 child already folded) -> stageTerminal (7)
      lf0 = initialLargeConstrFrameM largeTagRoot 9 5 ""
      lf1 = appendChildM lf0 intOneSum
      lfFolded = foldListChildM lf1 intOneSum
      lfSum = largeConstrSumM largeTagRoot 9 5 (dfSeq lfFolded)
      (_, preRoot) = mkLopDatumFrame largeConstrDatumOut 39 15 (travWireD 6 39 15 15 (hashFrameM lfFolded) Nothing Nothing Nothing) Nothing
      (_, nextRoot) = mkLopDatumFrame largeConstrDatumOut 39 15 (travWireD 7 39 15 15 "" Nothing Nothing (Just lfSum)) Nothing
      witRoot = datumWitnessD (Constr 8 [frameD lfFolded, Constr 1 []]) Nothing
      -- Case B: finalize nested Constr 0 [] inside parent list -> stageClose (5)
      parent0 = initialListFrameM ""
      childConstr = initialSmallConstrFrameM 0 (hashFrameM parent0)
      childConstrSum = smallConstrSumM 0 emptyListSeqM
      parentAfter = appendChildM parent0 childConstrSum
      (_, preNest) = mkLopDatumFrame bytesDatumOut 39 4 (travWireD 6 39 4 3 (hashFrameM childConstr) Nothing Nothing Nothing) Nothing
      (_, nextNest) = mkLopDatumFrame bytesDatumOut 39 4 (travWireD 5 39 4 3 (hashFrameM parentAfter) Nothing Nothing Nothing) Nothing
      witNest = datumWitnessD (Constr 8 [frameD childConstr, Constr 0 [frameD parent0]]) Nothing
      witUnfolded = datumWitnessD (Constr 8 [frameD lf1, Constr 1 []]) Nothing
   in yieldGroup
        ledger
        "fraud_proofs/validation_trace/ledger_output_proof_datum_finalize_frame_yield.main"
        [ mkCase "accepts FinalizeFrame at root -> stageTerminal" Accept witRoot preRoot nextRoot noClaim 3
        , mkCase "accepts FinalizeFrame into parent frame -> stageClose" Accept witNest preNest nextNest noClaim 3
        , mkCase "rejects FinalizeFrame on unfolded frame" Reject witUnfolded preRoot nextRoot noClaim 3
        , mkCase "rejects wrong role" Reject witRoot preRoot nextRoot noClaim 2
        ]

-- 3. P129: head_scalar (role 4) ------------------------------------------------

headScalarTests :: Ledger -> TestTree
headScalarTests ledger =
  let -- Case 1: definite integer (`01` inside largeConstrDatumOut at off=13 of 15, abs=52)
      lf = initialLargeConstrFrameM largeTagRoot 9 5 ""
      lfH = hashFrameM lf
      winA = BS.drop 39 largeConstrDatumOut
      (_, preInt) = mkLopDatumFrame largeConstrDatumOut 39 15 (travWireD 0 39 15 13 lfH Nothing Nothing Nothing) (Just (39, 15, blake256 winA))
      (_, nextIntW) = mkIntScalarCtrl 0 52 1 0 Nothing
      (_, nextInt) = mkLopDatumFrame largeConstrDatumOut 39 15 (travWireD 1 39 15 13 lfH (Just nextIntW) Nothing Nothing) (Just (39, 15, blake256 winA))
      witInt = datumWitnessD (Constr 1 []) (Just winA)
      -- Case 2: definite bytes (`43 616263` at off=0 of 4, abs=39)
      winB = BS.drop 39 bytesDatumOut
      (_, preBytes) = mkLopDatumFrame bytesDatumOut 39 4 (travWireD 0 39 4 0 "" Nothing Nothing Nothing) (Just (39, 4, blake256 winB))
      (_, nextBytesW) = mkBytesScalarCtrl 0 39 4 0 Nothing
      (_, nextBytes) = mkLopDatumFrame bytesDatumOut 39 4 (travWireD 2 39 4 0 "" Nothing (Just nextBytesW) Nothing) (Just (39, 4, blake256 winB))
      witBytes = datumWitnessD (Constr 1 []) (Just winB)
      -- Case 3: indefinite bytes (`5f 41 61 ff`)
      winIB = BS.drop 39 indefBytesDatumOut
      (_, preIB) = mkLopDatumFrame indefBytesDatumOut 39 4 (travWireD 0 39 4 0 "" Nothing Nothing Nothing) (Just (39, 4, blake256 winIB))
      (_, nextIBW) = mkBytesScalarCtrl 2 39 1 0 Nothing
      (_, nextIB) = mkLopDatumFrame indefBytesDatumOut 39 4 (travWireD 2 39 4 0 "" Nothing (Just nextIBW) Nothing) (Just (39, 4, blake256 winIB))
      witIB = datumWitnessD (Constr 1 []) (Just winIB)
      -- Case 4: indefinite bignum (`c2 5f 41 01 ff`)
      winIN = BS.drop 39 indefBignumDatumOut
      (_, preIN) = mkLopDatumFrame indefBignumDatumOut 39 5 (travWireD 0 39 5 0 "" Nothing Nothing Nothing) (Just (39, 5, blake256 winIN))
      (_, nextINW) = mkIntScalarCtrl 3 39 2 0 Nothing
      (_, nextIN) = mkLopDatumFrame indefBignumDatumOut 39 5 (travWireD 1 39 5 0 "" (Just nextINW) Nothing Nothing) (Just (39, 5, blake256 winIN))
      witIN = datumWitnessD (Constr 1 []) (Just winIN)
      -- Reject: mutated window digest
      witBadWin = datumWitnessD (Constr 1 []) (Just ("\x00" <> BS.drop 1 winB))
      -- Reject: non-scalar head byte (`a0` map)
      winMap = BS.drop 39 emptyMapDatumOut
      (_, preMap) = mkLopDatumFrame emptyMapDatumOut 39 1 (travWireD 0 39 1 0 "" Nothing Nothing Nothing) (Just (39, 1, blake256 winMap))
      witMap = datumWitnessD (Constr 1 []) (Just winMap)
   in yieldGroup
        ledger
        "fraud_proofs/validation_trace/ledger_output_proof_datum_head_scalar_yield.main"
        [ mkCase "accepts definite integer head" Accept witInt preInt nextInt noClaim 4
        , mkCase "accepts definite bytes head" Accept witBytes preBytes nextBytes noClaim 4
        , mkCase "accepts indefinite bytes head (measure)" Accept witIB preIB nextIB noClaim 4
        , mkCase "accepts indefinite bignum head (measure)" Accept witIN preIN nextIN noClaim 4
        , mkCase "rejects mutated span window bytes" Reject witBadWin preBytes nextBytes noClaim 4
        , mkCase "rejects non-scalar map head" Reject witMap preMap nextBytes noClaim 4
        , mkCase "rejects wrong role" Reject witBytes preBytes nextBytes noClaim 14
        ]

-- 4. P129: fold_list (role 6) --------------------------------------------------

foldListTests :: Ledger -> TestTree
foldListTests ledger =
  let lf0 = initialLargeConstrFrameM largeTagRoot 9 5 ""
      lf1 = appendChildM lf0 intOneSum
      lfFolded = foldListChildM lf1 intOneSum
      (_, preCbor) = mkLopDatumFrame largeConstrDatumOut 39 15 (travWireD 6 39 15 15 (hashFrameM lf1) Nothing Nothing Nothing) Nothing
      (_, nextCbor) = mkLopDatumFrame largeConstrDatumOut 39 15 (travWireD 6 39 15 15 (hashFrameM lfFolded) Nothing Nothing Nothing) Nothing
      witOk = datumWitnessD (Constr 6 [frameD lf1, I 0, sumD intOneSum, List []]) Nothing
      witWrongChild = datumWitnessD (Constr 6 [frameD lf1, I 0, sumD intTwoSum, List []]) Nothing
   in yieldGroup
        ledger
        "fraud_proofs/validation_trace/ledger_output_proof_datum_fold_list_yield.main"
        [ mkCase "accepts FoldList child 0" Accept witOk preCbor nextCbor noClaim 6
        , mkCase "rejects mismatched child summary" Reject witWrongChild preCbor nextCbor noClaim 6
        , mkCase "rejects wrong role" Reject witOk preCbor nextCbor noClaim 2
        ]

-- 5. P129: head_sequence (role 14) ---------------------------------------------

headSequenceTests :: Ledger -> TestTree
headSequenceTests ledger =
  let -- Case 1: Constr 0 [] (`d8 79 80`) -> stageFold (6), off=3
      winC0 = BS.drop 39 smallConstrDatumOut
      (_, preC0) = mkLopDatumFrame smallConstrDatumOut 39 3 (travWireD 0 39 3 0 "" Nothing Nothing Nothing) (Just (39, 3, blake256 winC0))
      (_, nextC0) = mkLopDatumFrame smallConstrDatumOut 39 3 (travWireD 6 39 3 3 (hashFrameM (initialSmallConstrFrameM 0 "")) Nothing Nothing Nothing) (Just (39, 3, blake256 winC0))
      witC0 = datumWitnessD (Constr 2 []) (Just winC0)
      -- Case 2: Constr 7 [1] (`d9 05 00 9f 01 ff`) -> stageHead (0), off=4
      winC7 = BS.drop 39 smallConstr7DatumOut
      (_, preC7) = mkLopDatumFrame smallConstr7DatumOut 39 6 (travWireD 0 39 6 0 "" Nothing Nothing Nothing) (Just (39, 6, blake256 winC7))
      (_, nextC7) = mkLopDatumFrame smallConstr7DatumOut 39 6 (travWireD 0 39 6 4 (hashFrameM (initialSmallConstrFrameM 7 "")) Nothing Nothing Nothing) (Just (39, 6, blake256 winC7))
      witC7 = datumWitnessD (Constr 2 []) (Just winC7)
      -- Case 3: List [1] (`9f 01 ff`) -> stageHead (0), off=1
      winL1 = BS.drop 39 listDatumOut
      (_, preL1) = mkLopDatumFrame listDatumOut 39 3 (travWireD 0 39 3 0 "" Nothing Nothing Nothing) (Just (39, 3, blake256 winL1))
      (_, nextL1) = mkLopDatumFrame listDatumOut 39 3 (travWireD 0 39 3 1 (hashFrameM (initialListFrameM "")) Nothing Nothing Nothing) (Just (39, 3, blake256 winL1))
      witL1 = datumWitnessD (Constr 2 []) (Just winL1)
      -- Case 4: Empty list (`80`) -> stageFold (6), off=1
      winL0 = BS.drop 39 emptyListDatumOut
      (_, preL0) = mkLopDatumFrame emptyListDatumOut 39 1 (travWireD 0 39 1 0 "" Nothing Nothing Nothing) (Just (39, 1, blake256 winL0))
      (_, nextL0) = mkLopDatumFrame emptyListDatumOut 39 1 (travWireD 6 39 1 1 (hashFrameM (initialListFrameM "")) Nothing Nothing Nothing) (Just (39, 1, blake256 winL0))
      witL0 = datumWitnessD (Constr 2 []) (Just winL0)
      -- Reject: non-sequence bytes (`43 616263`)
      winB = BS.drop 39 bytesDatumOut
      (_, preB) = mkLopDatumFrame bytesDatumOut 39 4 (travWireD 0 39 4 0 "" Nothing Nothing Nothing) (Just (39, 4, blake256 winB))
      witB = datumWitnessD (Constr 2 []) (Just winB)
   in yieldGroup
        ledger
        "fraud_proofs/validation_trace/ledger_output_proof_datum_head_sequence_yield.main"
        [ mkCase "accepts Constr 0 [] (tag 121, 0x80 -> stageFold)" Accept witC0 preC0 nextC0 noClaim 14
        , mkCase "accepts Constr 7 [1] (tag 1280, 0x9f -> stageHead)" Accept witC7 preC7 nextC7 noClaim 14
        , mkCase "accepts List [1] (0x9f -> stageHead)" Accept witL1 preL1 nextL1 noClaim 14
        , mkCase "accepts empty List [] (0x80 -> stageFold)" Accept witL0 preL0 nextL0 noClaim 14
        , mkCase "rejects non-sequence bytes head" Reject witB preB nextL0 noClaim 14
        , mkCase "rejects wrong role" Reject witC0 preC0 nextC0 noClaim 15
        ]

-- 6. P129: head_map (role 15) --------------------------------------------------

headMapTests :: Ledger -> TestTree
headMapTests ledger =
  let -- Non-empty map `{1: 2}` (`a1 01 02`) -> stageHead (0), expCh=2
      winM1 = BS.drop 39 mapDatumOut
      (_, preM1) = mkLopDatumFrame mapDatumOut 39 3 (travWireD 0 39 3 0 "" Nothing Nothing Nothing) (Just (39, 3, blake256 winM1))
      (_, nextM1) = mkLopDatumFrame mapDatumOut 39 3 (travWireD 0 39 3 1 (hashFrameM (initialMapFrameM "" 2)) Nothing Nothing Nothing) (Just (39, 3, blake256 winM1))
      witM1 = datumWitnessD (Constr 3 []) (Just winM1)
      -- Empty map `{}` (`a0`) -> stageFold (6), expCh=0
      winM0 = BS.drop 39 emptyMapDatumOut
      (_, preM0) = mkLopDatumFrame emptyMapDatumOut 39 1 (travWireD 0 39 1 0 "" Nothing Nothing Nothing) (Just (39, 1, blake256 winM0))
      (_, nextM0) = mkLopDatumFrame emptyMapDatumOut 39 1 (travWireD 6 39 1 1 (hashFrameM (initialMapFrameM "" 0)) Nothing Nothing Nothing) (Just (39, 1, blake256 winM0))
      witM0 = datumWitnessD (Constr 3 []) (Just winM0)
      -- Reject: non-map bytes (`80`)
      winL0 = BS.drop 39 emptyListDatumOut
      (_, preL0) = mkLopDatumFrame emptyListDatumOut 39 1 (travWireD 0 39 1 0 "" Nothing Nothing Nothing) (Just (39, 1, blake256 winL0))
      witL0 = datumWitnessD (Constr 3 []) (Just winL0)
   in yieldGroup
        ledger
        "fraud_proofs/validation_trace/ledger_output_proof_datum_head_map_yield.main"
        [ mkCase "accepts non-empty Map {1: 2} -> stageHead" Accept witM1 preM1 nextM1 noClaim 15
        , mkCase "accepts empty Map {} -> stageFold" Accept witM0 preM0 nextM0 noClaim 15
        , mkCase "rejects non-map list head" Reject witL0 preL0 nextM0 noClaim 15
        , mkCase "rejects wrong role" Reject witM0 preM0 nextM0 noClaim 14
        ]

-- 7. P129: finish (role 19) ----------------------------------------------------

finishTests :: Ledger -> TestTree
finishTests ledger =
  let datSum = smallConstrSumM 0 emptyListSeqM
      datTermW = travWireD 7 39 3 3 "" Nothing Nothing (Just datSum)
      -- Case A: no ref script -> stageTerminal (6)
      (wPreNoRef, preNoRef) = mkLopDatumFrame smallConstrDatumOut 39 3 datTermW Nothing
      nextNoRef = encodeRawFrameM (take 1 wPreNoRef <> [I 6] <> drop 2 wPreNoRef)
      -- Case B: with ref script (lang 3) -> stageReferenceScriptCommitment (3)
      -- datumWithRefOut: a4 00 581d <29B> 01 82 00 a0 02 43 d87980 03 82 03 43 6b6b6b
      -- ref item at off 43, ref payload at off 46, len 3
      (wPreRef, preRef) = mkLopDatumFrameWithRef datumWithRefOut 39 3 3 43 46 3 datTermW
      nextRef = encodeRawFrameM (take 1 wPreRef <> [I 3] <> drop 2 wPreRef)
      -- Reject: active (non-terminal) datum traversal
      (_, preActive) = mkLopDatumFrame smallConstrDatumOut 39 3 (travWireD 0 39 3 0 "" Nothing Nothing Nothing) Nothing
      -- Reject: non-NoWitness
      witBad = Constr 3 [Constr 0 [], Constr 1 []]
      -- Reject: non-empty facts
      wWithFact = take 13 wPreNoRef <> [Constr 0 [B (BS.replicate 32 0xaa)]] <> drop 14 wPreNoRef
      preWithFact = encodeRawFrameM wWithFact
   in yieldGroup
        ledger
        "fraud_proofs/validation_trace/ledger_output_proof_datum_finish_yield.main"
        [ mkCase "accepts terminal datum (no ref script -> stageTerminal)" Accept (Constr 0 []) preNoRef nextNoRef noClaim 19
        , mkCase "accepts terminal datum (with ref script -> stageRefScript)" Accept (Constr 0 []) preRef nextRef noClaim 19
        , mkCase "rejects non-terminal datum traversal" Reject (Constr 0 []) preActive nextNoRef noClaim 19
        , mkCase "rejects non-NoWitness" Reject witBad preNoRef nextNoRef noClaim 19
        , mkCase "rejects non-empty facts" Reject (Constr 0 []) preWithFact nextNoRef noClaim 19
        , mkCase "rejects wrong role" Reject (Constr 0 []) preNoRef nextNoRef noClaim 22
        ]

-- 8. P129: close (role 22) -----------------------------------------------------

closeTests :: Ledger -> TestTree
closeTests ledger =
  let lf = appendChildM (initialLargeConstrFrameM largeTagRoot 9 5 "") intOneSum
      lfH = hashFrameM lf
      winA = BS.drop 39 largeConstrDatumOut
      -- At off=14 of 15, byte is 0xff -> close transitions stageClose (5) -> stageFold (6), off=15
      (_, preClose) = mkLopDatumFrame largeConstrDatumOut 39 15 (travWireD 5 39 15 14 lfH Nothing Nothing Nothing) (Just (39, 15, blake256 winA))
      (_, nextClose) = mkLopDatumFrame largeConstrDatumOut 39 15 (travWireD 6 39 15 15 lfH Nothing Nothing Nothing) (Just (39, 15, blake256 winA))
      witClose = datumWitnessD (Constr 0 []) (Just winA)
      -- Reject: off=13 is `0x01`, not `0xff`
      (_, preNotBreak) = mkLopDatumFrame largeConstrDatumOut 39 15 (travWireD 5 39 15 13 lfH Nothing Nothing Nothing) (Just (39, 15, blake256 winA))
      -- Reject: wrong stage (stageHead instead of stageClose)
      (_, preHead) = mkLopDatumFrame largeConstrDatumOut 39 15 (travWireD 0 39 15 14 lfH Nothing Nothing Nothing) (Just (39, 15, blake256 winA))
   in yieldGroup
        ledger
        "fraud_proofs/validation_trace/ledger_output_proof_datum_close_yield.main"
        [ mkCase "accepts 0xff break -> stageFold" Accept witClose preClose nextClose noClaim 22
        , mkCase "rejects non-0xff byte at close cursor" Reject witClose preNotBreak nextClose noClaim 22
        , mkCase "rejects non-close stage (stageHead)" Reject witClose preHead nextClose noClaim 22
        , mkCase "rejects wrong role" Reject witClose preClose nextClose noClaim 19
        ]

-- 9. P130: attach_integer (role 5) ---------------------------------------------

attachIntegerTests :: Ledger -> TestTree
attachIntegerTests ledger =
  let -- Case A: attach integer `1` (at off=13, abs=52, len=1) into large constructor parent -> stageClose (5), off=14
      lf0 = initialLargeConstrFrameM largeTagRoot 9 5 ""
      lf1 = appendChildM lf0 intOneSum
      intRoot = blobChunkHashM (hx "01")
      blobF = mkBlobFrontier 1 1 [(0, intRoot, 1)]
      blobT = mkSourceBlobCtrl 1 52 1 blobF Nothing
      (intC, intW) = mkIntScalarCtrl 2 52 1 5 (Just blobT)
      claimA = scalarClaimD 39 15 13 (hashFrameM lf0) intC
      (_, preA) = mkLopDatumFrame largeConstrDatumOut 39 15 (travWireD 1 39 15 13 (hashFrameM lf0) (Just intW) Nothing Nothing) Nothing
      (_, nextA) = mkLopDatumFrame largeConstrDatumOut 39 15 (travWireD 5 39 15 14 (hashFrameM lf1) Nothing Nothing Nothing) Nothing
      witA = datumWitnessD (Constr 5 [Constr 0 [frameD lf0]]) Nothing
      -- Case B: attach integer `1` at root (empty frame_root) -> stageTerminal (7)
      blobRootT = mkSourceBlobCtrl 1 39 1 blobF Nothing
      (intRootC, intRootW) = mkIntScalarCtrl 2 39 1 5 (Just blobRootT)
      claimB = scalarClaimD 39 1 0 "" intRootC
      (_, preB) = mkLopDatumFrame emptyListDatumOut 39 1 (travWireD 1 39 1 0 "" (Just intRootW) Nothing Nothing) Nothing
      (_, nextB) = mkLopDatumFrame emptyListDatumOut 39 1 (travWireD 7 39 1 1 "" Nothing Nothing (Just intOneSum)) Nothing
      witB = datumWitnessD (Constr 5 [Constr 1 []]) Nothing
      -- Reject: non-terminal integer scalar in claim
      (intNonTermC, _) = mkIntScalarCtrl 0 52 1 0 Nothing
      claimNonTerm = scalarClaimD 39 15 13 (hashFrameM lf0) intNonTermC
      -- Reject: mismatched parent frame
      witWrongParent = datumWitnessD (Constr 5 [Constr 0 [frameD lf1]]) Nothing
   in yieldGroup
        ledger
        "fraud_proofs/validation_trace/ledger_output_proof_datum_attach_integer_yield.main"
        [ mkCase "accepts AttachInteger into parent frame -> stageClose" Accept witA preA nextA claimA 5
        , mkCase "accepts AttachInteger at root -> stageTerminal" Accept witB preB nextB claimB 5
        , mkCase "rejects non-terminal integer scalar claim" Reject witA preA nextA claimNonTerm 5
        , mkCase "rejects mismatched parent frame hash" Reject witWrongParent preA nextA claimA 5
        , mkCase "rejects wrong role" Reject witA preA nextA claimA 17
        ]

-- 10. P130: advance_integer (role 7) -------------------------------------------

advanceIntegerTests :: Ledger -> TestTree
advanceIntegerTests ledger =
  let -- Case A: syntax step on `01` at abs=52, len=1 -> stageBlob (1), mem=5, initial source blob
      lf0 = initialLargeConstrFrameM largeTagRoot 9 5 ""
      lfH = hashFrameM lf0
      winA = BS.drop 39 largeConstrDatumOut
      (intSynC, intSynW) = mkIntScalarCtrl 0 52 1 0 Nothing
      hInit = mkBlake256Ctrl 0 0 23 initChaining256 "" 0 "" 0
      blobInit = mkSourceBlobCtrl 0 52 1 (mkBlobFrontier 0 0 []) (Just hInit)
      (_, intBlobW) = mkIntScalarCtrl 1 52 1 5 (Just blobInit)
      (_, preSyn) = mkLopDatumFrame largeConstrDatumOut 39 15 (travWireD 1 39 15 13 lfH (Just intSynW) Nothing Nothing) (Just (39, 15, blake256 winA))
      (_, nextSyn) = mkLopDatumFrame largeConstrDatumOut 39 15 (travWireD 1 39 15 13 lfH (Just intBlobW) Nothing Nothing) (Just (39, 15, blake256 winA))
      claimSyn = scalarClaimD 39 15 13 lfH intSynC
      witSyn = datumWitnessD (Constr 0 []) (Just winA)
      -- Case B: terminal source blob -> stageTerminal (2) (window == None!)
      intRoot = blobChunkHashM (hx "01")
      blobTerm = mkSourceBlobCtrl 1 52 1 (mkBlobFrontier 1 1 [(0, intRoot, 1)]) Nothing
      (intBlobTermC, intBlobTermW) = mkIntScalarCtrl 1 52 1 5 (Just blobTerm)
      (_, intTermW) = mkIntScalarCtrl 2 52 1 5 (Just blobTerm)
      (_, preTerm) = mkLopDatumFrame largeConstrDatumOut 39 15 (travWireD 1 39 15 13 lfH (Just intBlobTermW) Nothing Nothing) (Just (39, 15, blake256 winA))
      (_, nextTerm) = mkLopDatumFrame largeConstrDatumOut 39 15 (travWireD 1 39 15 13 lfH (Just intTermW) Nothing Nothing) (Just (39, 15, blake256 winA))
      claimBlobTerm = scalarClaimD 39 15 13 lfH intBlobTermC
      witNoWin = datumWitnessD (Constr 0 []) Nothing
      -- Reject: terminal integer scalar cannot advance
      (intTermC, _) = mkIntScalarCtrl 2 52 1 5 (Just blobTerm)
      claimAlreadyTerm = scalarClaimD 39 15 13 lfH intTermC
      -- Reject: mutated window on syntax step
      witBadWin = datumWitnessD (Constr 0 []) (Just ("\xff" <> BS.drop 1 winA))
   in yieldGroup
        ledger
        "fraud_proofs/validation_trace/ledger_output_proof_datum_advance_integer_yield.main"
        [ mkCase "accepts syntax -> blob step on integer 1" Accept witSyn preSyn nextSyn claimSyn 7
        , mkCase "accepts terminal blob -> stageTerminal (window=None)" Accept witNoWin preTerm nextTerm claimBlobTerm 7
        , mkCase "rejects already-terminal integer scalar" Reject witNoWin preTerm nextTerm claimAlreadyTerm 7
        , mkCase "rejects mutated span window digest" Reject witBadWin preSyn nextSyn claimSyn 7
        , mkCase "rejects wrong role" Reject witSyn preSyn nextSyn claimSyn 18
        ]

-- 11. P130: head_large_constructor (role 16) -----------------------------------

headLargeConstructorTests :: Ledger -> TestTree
headLargeConstructorTests ledger =
  let winA = BS.drop 39 largeConstrDatumOut
      (_, preA) = mkLopDatumFrame largeConstrDatumOut 39 15 (travWireD 0 39 15 0 "" Nothing Nothing Nothing) (Just (39, 15, blake256 winA))
      (_, nextIntW) = mkIntScalarCtrl 0 42 9 0 Nothing
      (_, nextA) = mkLopDatumFrame largeConstrDatumOut 39 15 (travWireD 3 39 15 3 "" (Just nextIntW) Nothing Nothing) (Just (39, 15, blake256 winA))
      witA = datumWitnessD (Constr 4 []) (Just winA)
      -- Reject: small constructor bytes (`d8 79 80`)
      winSmall = BS.drop 39 smallConstrDatumOut
      (_, preSmall) = mkLopDatumFrame smallConstrDatumOut 39 3 (travWireD 0 39 3 0 "" Nothing Nothing Nothing) (Just (39, 3, blake256 winSmall))
      witSmall = datumWitnessD (Constr 4 []) (Just winSmall)
   in yieldGroup
        ledger
        "fraud_proofs/validation_trace/ledger_output_proof_datum_head_large_constructor_yield.main"
        [ mkCase "accepts large constructor prefix d86682 + 9B index -> stageLargeConstructor" Accept witA preA nextA noClaim 16
        , mkCase "rejects non-large-constructor head (d87980)" Reject witSmall preSmall nextA noClaim 16
        , mkCase "rejects wrong role" Reject witA preA nextA noClaim 4
        ]

-- 12. P130: attach_bytes (role 17) ---------------------------------------------

attachBytesTests :: Ledger -> TestTree
attachBytesTests ledger =
  let -- Case A: attach `"abc"` at root -> stageTerminal (7)
      abcRoot = blobChunkHashM "abc"
      blobT = mkSourceBlobCtrl 1 0 3 (mkBlobFrontier 1 3 [(0, abcRoot, 3)]) Nothing
      (bC, bW) = mkBytesScalarCtrl 3 39 4 3 (Just blobT)
      claimA = scalarClaimD 39 4 0 "" bC
      (_, preA) = mkLopDatumFrame bytesDatumOut 39 4 (travWireD 2 39 4 0 "" Nothing (Just bW) Nothing) Nothing
      (_, nextA) = mkLopDatumFrame bytesDatumOut 39 4 (travWireD 7 39 4 4 "" Nothing Nothing (Just abcSum)) Nothing
      witA = datumWitnessD (Constr 5 [Constr 1 []]) Nothing
      -- Case B: attach empty bytes `""` into parent list frame -> stageClose (5)
      p0 = initialListFrameM ""
      p1 = appendChildM p0 emptyBytesSum
      emptyRoot = blobChunkHashM ""
      blobE = mkSourceBlobCtrl 1 0 0 (mkBlobFrontier 1 0 [(0, emptyRoot, 0)]) Nothing
      (beC, beW) = mkBytesScalarCtrl 3 40 1 0 (Just blobE)
      claimB = scalarClaimD 39 3 1 (hashFrameM p0) beC
      (_, preB) = mkLopDatumFrame listDatumOut 39 3 (travWireD 2 39 3 1 (hashFrameM p0) Nothing (Just beW) Nothing) Nothing
      (_, nextB) = mkLopDatumFrame listDatumOut 39 3 (travWireD 5 39 3 2 (hashFrameM p1) Nothing Nothing Nothing) Nothing
      witB = datumWitnessD (Constr 5 [Constr 0 [frameD p0]]) Nothing
      -- Reject: non-terminal bytes scalar claim
      (bNonTermC, _) = mkBytesScalarCtrl 0 39 4 0 Nothing
      claimBad = scalarClaimD 39 4 0 "" bNonTermC
   in yieldGroup
        ledger
        "fraud_proofs/validation_trace/ledger_output_proof_datum_attach_bytes_yield.main"
        [ mkCase "accepts AttachBytes \"abc\" at root -> stageTerminal" Accept witA preA nextA claimA 17
        , mkCase "accepts AttachBytes \"\" into parent list -> stageClose" Accept witB preB nextB claimB 17
        , mkCase "rejects non-terminal bytes scalar claim" Reject witA preA nextA claimBad 17
        , mkCase "rejects wrong role" Reject witA preA nextA claimA 5
        ]

-- 13. P130: advance_bytes (role 18) --------------------------------------------

advanceBytesTests :: Ledger -> TestTree
advanceBytesTests ledger =
  let -- Case A: syntax step on `"abc"` (`43 616263`) -> stageBlob (1), bytesLen=3
      winB = BS.drop 39 bytesDatumOut
      (bSynC, bSynW) = mkBytesScalarCtrl 0 39 4 0 Nothing
      hInit3 = mkBlake256Ctrl 0 0 25 initChaining256 "" 0 "" 0
      blobInit3 = mkSourceBlobCtrl 0 0 3 (mkBlobFrontier 0 0 []) (Just hInit3)
      (_, bBlobW) = mkBytesScalarCtrl 1 39 4 3 (Just blobInit3)
      (_, preSyn) = mkLopDatumFrame bytesDatumOut 39 4 (travWireD 2 39 4 0 "" Nothing (Just bSynW) Nothing) (Just (39, 4, blake256 winB))
      (_, nextSyn) = mkLopDatumFrame bytesDatumOut 39 4 (travWireD 2 39 4 0 "" Nothing (Just bBlobW) Nothing) (Just (39, 4, blake256 winB))
      claimSyn = scalarClaimD 39 4 0 "" bSynC
      witSyn = datumWitnessD (Constr 0 []) (Just winB)
      -- Case B: empty bytes `""` (`40`) blob-ready step: span.length == 0 -> window MUST be None!
      msgEmpty = "MidgardCekBlobChunkV1" <> cborBytes ""
      hEmptyReady = mkBlake256Ctrl 0 0 22 initChaining256 "" 0 "" 0
      hEmptyRound0 =
        mkBlake256Ctrl
          1
          0
          22
          initChaining256
          (msgEmpty <> BS.replicate (128 - BS.length msgEmpty) 0)
          22
          (blake256InitWorking initChaining256 22 True)
          0
      blobEmptyPre = mkSourceBlobCtrl 0 0 0 (mkBlobFrontier 0 0 []) (Just hEmptyReady)
      blobEmptyNext = mkSourceBlobCtrl 0 0 0 (mkBlobFrontier 0 0 []) (Just hEmptyRound0)
      (beC, beW) = mkBytesScalarCtrl 1 39 1 0 (Just blobEmptyPre)
      (_, beNextW) = mkBytesScalarCtrl 1 39 1 0 (Just blobEmptyNext)
      (_, preEmpty) = mkLopDatumFrame emptyBytesDatumOut 39 1 (travWireD 2 39 1 0 "" Nothing (Just beW) Nothing) Nothing
      (_, nextEmpty) = mkLopDatumFrame emptyBytesDatumOut 39 1 (travWireD 2 39 1 0 "" Nothing (Just beNextW) Nothing) Nothing
      claimEmpty = scalarClaimD 39 1 0 "" beC
      witEmptyOk = datumWitnessD (Constr 0 []) Nothing
      witEmptyBadWin = datumWitnessD (Constr 0 []) (Just "")
      -- Case C: measure step on indefinite bytes `5f 41 61 ff` (`41 61` -> len 1+2=3)
      winIB = BS.drop 39 indefBytesDatumOut
      (bMeasC, bMeasW) = mkBytesScalarCtrl 2 39 1 0 Nothing
      (_, bMeasNextW) = mkBytesScalarCtrl 2 39 3 0 Nothing
      (_, preMeas) = mkLopDatumFrame indefBytesDatumOut 39 4 (travWireD 2 39 4 0 "" Nothing (Just bMeasW) Nothing) (Just (39, 4, blake256 winIB))
      (_, nextMeas) = mkLopDatumFrame indefBytesDatumOut 39 4 (travWireD 2 39 4 0 "" Nothing (Just bMeasNextW) Nothing) (Just (39, 4, blake256 winIB))
      claimMeas = scalarClaimD 39 4 0 "" bMeasC
      witMeas = datumWitnessD (Constr 0 []) (Just winIB)
   in yieldGroup
        ledger
        "fraud_proofs/validation_trace/ledger_output_proof_datum_advance_bytes_yield.main"
        [ mkCase "accepts syntax -> blob step on \"abc\"" Accept witSyn preSyn nextSyn claimSyn 18
        , mkCase "accepts empty-span blob step with window=None (span.length==0)" Accept witEmptyOk preEmpty nextEmpty claimEmpty 18
        , mkCase "accepts measure step on indefinite bytes chunk" Accept witMeas preMeas nextMeas claimMeas 18
        , mkCase "rejects empty-span blob step with Some window" Reject witEmptyBadWin preEmpty nextEmpty claimEmpty 18
        , mkCase "rejects wrong role" Reject witSyn preSyn nextSyn claimSyn 7
        ]

-- 14. P130: large_constructor (role 20) ----------------------------------------

largeConstructorTests :: Ledger -> TestTree
largeConstructorTests ledger =
  let winA = BS.drop 39 largeConstrDatumOut
      -- Case A: syntax step on 9B constructor index `1b 0100000000000000` -> stageBlob (1), mem=5
      (_, intSynW) = mkIntScalarCtrl 0 42 9 0 Nothing
      hInit = mkBlake256Ctrl 0 0 31 initChaining256 "" 0 "" 0
      blobInit = mkSourceBlobCtrl 0 42 9 (mkBlobFrontier 0 0 []) (Just hInit)
      (_, intBlobW) = mkIntScalarCtrl 1 42 9 5 (Just blobInit)
      (_, preSyn) = mkLopDatumFrame largeConstrDatumOut 39 15 (travWireD 3 39 15 3 "" (Just intSynW) Nothing Nothing) (Just (39, 15, blake256 winA))
      (_, nextSyn) = mkLopDatumFrame largeConstrDatumOut 39 15 (travWireD 3 39 15 3 "" (Just intBlobW) Nothing Nothing) (Just (39, 15, blake256 winA))
      witWin = datumWitnessD (Constr 0 []) (Just winA)
      -- Case B: blob ready step (reads 9B `largeTagBytes` from span window -> Blake256 round 0)
      msgTag = "MidgardCekBlobChunkV1" <> cborBytes largeTagBytes
      hRound0 =
        mkBlake256Ctrl
          1
          0
          31
          initChaining256
          (msgTag <> BS.replicate (128 - BS.length msgTag) 0)
          31
          (blake256InitWorking initChaining256 31 True)
          0
      blobRound0 = mkSourceBlobCtrl 0 42 9 (mkBlobFrontier 0 0 []) (Just hRound0)
      (_, intBlobR0W) = mkIntScalarCtrl 1 42 9 5 (Just blobRound0)
      (_, nextBlobR0) = mkLopDatumFrame largeConstrDatumOut 39 15 (travWireD 3 39 15 3 "" (Just intBlobR0W) Nothing Nothing) (Just (39, 15, blake256 winA))
      -- Case C: terminal integer -> stageLargeFields (4), off = 3 + 9 = 12 (window == None!)
      blobTerm = mkSourceBlobCtrl 1 42 9 (mkBlobFrontier 1 9 [(0, largeTagRoot, 9)]) Nothing
      (_, intTermW) = mkIntScalarCtrl 2 42 9 5 (Just blobTerm)
      (_, preDone) = mkLopDatumFrame largeConstrDatumOut 39 15 (travWireD 3 39 15 3 "" (Just intTermW) Nothing Nothing) (Just (39, 15, blake256 winA))
      (_, nextDone) = mkLopDatumFrame largeConstrDatumOut 39 15 (travWireD 4 39 15 12 "" (Just intTermW) Nothing Nothing) (Just (39, 15, blake256 winA))
      witNoWin = datumWitnessD (Constr 0 []) Nothing
      -- Reject: terminal integer with non-None window
      -- Reject: wrong syntax (small integer `01` < 128 rejected by parseLargeConstructorSyntax!)
      winSmallInt = BS.drop 39 smallConstrDatumOut
      (_, intBadSynW) = mkIntScalarCtrl 0 39 1 0 Nothing
      (_, preBadSyn) = mkLopDatumFrame smallConstrDatumOut 39 3 (travWireD 3 39 3 0 "" (Just intBadSynW) Nothing Nothing) (Just (39, 3, blake256 winSmallInt))
      witBadSyn = datumWitnessD (Constr 0 []) (Just winSmallInt)
   in yieldGroup
        ledger
        "fraud_proofs/validation_trace/ledger_output_proof_datum_large_constructor_yield.main"
        [ mkCase "accepts syntax -> blob step on 9B constructor index" Accept witWin preSyn nextSyn noClaim 20
        , mkCase "accepts blob ready -> Blake256 round 0 step" Accept witWin nextSyn nextBlobR0 noClaim 20
        , mkCase "accepts terminal integer -> stageLargeFields (window=None)" Accept witNoWin preDone nextDone noClaim 20
        , mkCase "rejects terminal integer with Some window" Reject witWin preDone nextDone noClaim 20
        , mkCase "rejects invalid large-constructor syntax" Reject witBadSyn preBadSyn nextSyn noClaim 20
        , mkCase "rejects wrong role" Reject witNoWin preDone nextDone noClaim 21
        ]

-- 15. P130: large_fields (role 21) ---------------------------------------------

largeFieldsTests :: Ledger -> TestTree
largeFieldsTests ledger =
  let -- Case A: `0x9f` at off=12 of 15 -> stageHead (0), off=13
      winA = BS.drop 39 largeConstrDatumOut
      blobTermA = mkSourceBlobCtrl 1 42 9 (mkBlobFrontier 1 9 [(0, largeTagRoot, 9)]) Nothing
      (_, intTermAW) = mkIntScalarCtrl 2 42 9 5 (Just blobTermA)
      lfA = initialLargeConstrFrameM largeTagRoot 9 5 ""
      (_, preA) = mkLopDatumFrame largeConstrDatumOut 39 15 (travWireD 4 39 15 12 "" (Just intTermAW) Nothing Nothing) (Just (39, 15, blake256 winA))
      (_, nextA) = mkLopDatumFrame largeConstrDatumOut 39 15 (travWireD 0 39 15 13 (hashFrameM lfA) Nothing Nothing Nothing) (Just (39, 15, blake256 winA))
      witA = datumWitnessD (Constr 0 []) (Just winA)
      -- Case B: `0x80` at off=5 of 6 (`d86682 1880 80`) -> stageFold (6), off=6
      winB = BS.drop 39 emptyLargeConstrDatumOut
      tagB = hx "1880"
      tagBRoot = blobChunkHashM tagB
      blobTermB = mkSourceBlobCtrl 1 42 2 (mkBlobFrontier 1 2 [(0, tagBRoot, 2)]) Nothing
      (_, intTermBW) = mkIntScalarCtrl 2 42 2 5 (Just blobTermB)
      lfB = initialLargeConstrFrameM tagBRoot 2 5 ""
      (_, preB) = mkLopDatumFrame emptyLargeConstrDatumOut 39 6 (travWireD 4 39 6 5 "" (Just intTermBW) Nothing Nothing) (Just (39, 6, blake256 winB))
      (_, nextB) = mkLopDatumFrame emptyLargeConstrDatumOut 39 6 (travWireD 6 39 6 6 (hashFrameM lfB) Nothing Nothing Nothing) (Just (39, 6, blake256 winB))
      witB = datumWitnessD (Constr 0 []) (Just winB)
      -- Reject: mutated window byte
      witBadWin = datumWitnessD (Constr 0 []) (Just ("\x00" <> BS.drop 1 winA))
   in yieldGroup
        ledger
        "fraud_proofs/validation_trace/ledger_output_proof_datum_large_fields_yield.main"
        [ mkCase "accepts 0x9f indefinite fields -> stageHead" Accept witA preA nextA noClaim 21
        , mkCase "accepts 0x80 empty fields -> stageFold" Accept witB preB nextB noClaim 21
        , mkCase "rejects mutated window bytes" Reject witBadWin preA nextA noClaim 21
        , mkCase "rejects wrong role" Reject witA preA nextA noClaim 20
        ]

-- 16. Scalar attestation: scalar_integer (attestation, no role check) ----------

scalarIntegerTests :: Ledger -> TestTree
scalarIntegerTests ledger =
  let lf0 = initialLargeConstrFrameM largeTagRoot 9 5 ""
      lfH = hashFrameM lf0
      msgInt = "MidgardCekBlobChunkV1" <> cborBytes (hx "01")
      hTerm = mkBlake256Ctrl 3 23 23 (blake256FinalCV msgInt) "" 0 "" 0
      blobActive = mkSourceBlobCtrl 0 52 1 (mkBlobFrontier 0 0 []) (Just hTerm)
      (intC, intW) = mkIntScalarCtrl 1 52 1 5 (Just blobActive)
      (_, preCbor) = mkLopDatumFrame largeConstrDatumOut 39 15 (travWireD 1 39 15 13 lfH (Just intW) Nothing Nothing) Nothing
      claimOk = scalarClaimD 39 15 13 lfH intC
      claimBadOff = scalarClaimD 39 15 12 lfH intC
      -- Cross-family: bytes stage control refused by scalar_integer_yield
      (_, bW) = mkBytesScalarCtrl 0 39 4 0 Nothing
      (_, preBytes) = mkLopDatumFrame bytesDatumOut 39 4 (travWireD 2 39 4 0 "" Nothing (Just bW) Nothing) Nothing
      -- Large constructor stage (3) refused by scalar_integer_yield
      (_, intLrgW) = mkIntScalarCtrl 0 42 9 0 Nothing
      (_, preLrg) = mkLopDatumFrame largeConstrDatumOut 39 15 (travWireD 3 39 15 3 "" (Just intLrgW) Nothing Nothing) Nothing
      -- Duplicate dispatcher inputs refused
      ref0 = TxOutRef (TxId (toBuiltin (BS.replicate 32 0x31))) 0
      ref1 = TxOutRef (TxId (toBuiltin (BS.replicate 32 0x32))) 0
      inlineD = OutputDatum (Datum (dataToBuiltinData (Constr 0 [])))
      red = Constr 1 [Constr 0 [I 0, I 0, Constr 0 [], Constr 0 [], B preCbor, B "", claimOk, I 7, List []]]
      dupCase =
        mkYieldTxRaw
          "rejects duplicate dispatcher inputs"
          Reject
          [dispatcherListD]
          [(ref0, dispatcherHash, inlineD, red), (ref1, dispatcherHash, inlineD, red)]
          (Constr 0 [])
      noInlineCase =
        mkYieldTxRaw
          "rejects dispatcher input without InlineDatum"
          Reject
          [dispatcherListD]
          [(ref0, dispatcherHash, NoOutputDatum, red)]
          (Constr 0 [])
      wrongDispCase =
        mkYieldTxRaw
          "rejects non-dispatcher input script hash"
          Reject
          [dispatcherListD]
          [(ref0, otherDispatcherHash, inlineD, red)]
          (Constr 0 [])
   in yieldGroup
        ledger
        "fraud_proofs/validation_trace/ledger_output_proof_scalar_integer_yield.main"
        [ mkCase "accepts exact integer scalar claim (with active Blake2b-256 trace)" Accept (Constr 0 []) preCbor "" claimOk 7
        , mkCase "rejects tampered offset in claimed_scalar" Reject (Constr 0 []) preCbor "" claimBadOff 7
        , mkCase "rejects bytes-stage control (cross-family)" Reject (Constr 0 []) preBytes "" claimOk 18
        , mkCase "rejects large-constructor stage control" Reject (Constr 0 []) preLrg "" claimOk 20
        , dupCase
        , noInlineCase
        , wrongDispCase
        ]

-- 17. Scalar attestation: scalar_bytes (attestation, no role check) ------------

scalarBytesTests :: Ledger -> TestTree
scalarBytesTests ledger =
  let abcRoot = blobChunkHashM "abc"
      blobTerm = mkSourceBlobCtrl 1 0 3 (mkBlobFrontier 1 3 [(0, abcRoot, 3)]) Nothing
      (bC, bW) = mkBytesScalarCtrl 3 39 4 3 (Just blobTerm)
      (_, preCbor) = mkLopDatumFrame bytesDatumOut 39 4 (travWireD 2 39 4 0 "" Nothing (Just bW) Nothing) Nothing
      claimOk = scalarClaimD 39 4 0 "" bC
      claimBadStart = scalarClaimD 38 4 0 "" bC
      -- Cross-family: integer stage control refused
      (_, iW) = mkIntScalarCtrl 0 52 1 0 Nothing
      (_, preInt) = mkLopDatumFrame largeConstrDatumOut 39 15 (travWireD 1 39 15 13 "" (Just iW) Nothing Nothing) Nothing
   in yieldGroup
        ledger
        "fraud_proofs/validation_trace/ledger_output_proof_scalar_bytes_yield.main"
        [ mkCase "accepts exact bytes scalar claim (terminal frontier peak)" Accept (Constr 0 []) preCbor "" claimOk 17
        , mkCase "rejects tampered source_start in claimed_scalar" Reject (Constr 0 []) preCbor "" claimBadStart 17
        , mkCase "rejects integer-stage control (cross-family)" Reject (Constr 0 []) preInt "" claimOk 7
        ]

-- 18. Span attach: span (role 23) ----------------------------------------------

spanTests :: Ledger -> TestTree
spanTests ledger =
  let -- Case A: Stage 2 (datum traversal head) -> records window (39, 15, digest)
      (wPreA, preA) = mkLopDatumFrame largeConstrDatumOut 39 15 (travWireD 0 39 15 0 "" Nothing Nothing Nothing) Nothing
      (_, nextA) = withSpanWindowFrame wPreA 39 15 (BS.drop 39 largeConstrDatumOut)
      witA = spanAttachWitnessD (chunkProofAt 2 0 largeConstrDatumOut 0) Nothing
      -- Case B: Stage 3 (reference_script_commitment on smallRefOutput: ref item at off 38, len 6)
      outLenR = toInteger (BS.length smallRefOutput)
      (commR, _, _) = boundedItemCommitmentM 2 0 smallRefOutput
      scanR = mkScanCtrl 7 outLenR 3 1 entProtAddr 0 1 0 0 0 "" "" "" 0 [] (-1) 0 0 3 38 41 3
      valR = mkValueCtrl 2 0 "" emptyPairSeqM emptyPairSeqM (Just (mapSumM emptyPairSeqM))
      (_, wPreRef, preRef) = mkProofCtrl 3 0 outLenR commR scanR (Just valR) Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing
      (_, nextRef) = withSpanWindowFrame wPreRef 38 6 (BS.drop 38 smallRefOutput)
      witRef = spanAttachWitnessD (chunkProofAt 2 0 smallRefOutput 0) Nothing
      -- Case C: Stage 4 (script_hash ready on smallRefOutput: content at off 41, len 3)
      (_, refPeaks, _) = boundedItemCommitmentM 2 0 (BS.drop 38 smallRefOutput)
      hashReady = mkBlake224Ctrl 0 0 4 initChaining224 "" 0 "" 0
      (_, wPreHash, preHash) = mkProofCtrl 4 0 outLenR commR scanR (Just valR) Nothing 1 refPeaks (Just hashReady) Nothing Nothing Nothing Nothing Nothing Nothing
      (_, nextHash) = withSpanWindowFrame wPreHash 41 3 (BS.drop 41 smallRefOutput)
      -- Reject: already covered by recorded window
      (_, preCovered) = withSpanWindowFrame wPreA 39 15 (BS.drop 39 largeConstrDatumOut)
      -- Reject: empty-span datum step demands no window
      hEmptyReady = mkBlake256Ctrl 0 0 22 initChaining256 "" 0 "" 0
      blobEmptyPre = mkSourceBlobCtrl 0 0 0 (mkBlobFrontier 0 0 []) (Just hEmptyReady)
      (_, beW) = mkBytesScalarCtrl 1 39 1 0 (Just blobEmptyPre)
      (_, preEmptySpan) = mkLopDatumFrame emptyBytesDatumOut 39 1 (travWireD 2 39 1 0 "" Nothing (Just beW) Nothing) Nothing
      witEmpty = spanAttachWitnessD (chunkProofAt 2 0 emptyBytesDatumOut 0) Nothing
      -- Reject: wrong chunk proof (different output bytes)
      witWrongChunk = spanAttachWitnessD (chunkProofAt 2 0 smallRefOutput 0) Nothing
   in yieldGroup
        ledger
        "fraud_proofs/validation_trace/ledger_output_proof_span_yield.main"
        [ mkCase "accepts Stage 2 (datum head) span attach" Accept witA preA nextA noClaim 23
        , mkCase "accepts Stage 3 (ref script commitment) span attach" Accept witRef preRef nextRef noClaim 23
        , mkCase "accepts Stage 4 (script hash ready) span attach" Accept witRef preHash nextHash noClaim 23
        , mkCase "rejects when existing span window already covers demanded span" Reject witA preCovered nextA noClaim 23
        , mkCase "rejects empty-span datum step (no window demanded)" Reject witEmpty preEmptySpan nextA noClaim 23
        , mkCase "rejects chunk proof for wrong output" Reject witWrongChunk preA nextA noClaim 23
        , mkCase "rejects wrong role" Reject witA preA nextA noClaim 19
        ]

-- Top-level group --------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "Ledger-output-proof datum, scalar & span yields (18 validators / 36 handlers)"
    [ foldMapTests ledger
    , finalizeFrameTests ledger
    , headScalarTests ledger
    , foldListTests ledger
    , headSequenceTests ledger
    , headMapTests ledger
    , finishTests ledger
    , closeTests ledger
    , attachIntegerTests ledger
    , advanceIntegerTests ledger
    , headLargeConstructorTests ledger
    , attachBytesTests ledger
    , advanceBytesTests ledger
    , largeConstructorTests ledger
    , largeFieldsTests ledger
    , scalarIntegerTests ledger
    , scalarBytesTests ledger
    , spanTests ledger
    ]
