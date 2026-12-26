{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for all seven @resolved_output_non_canonical@ validators
(P064):

* @step_01.main@
* @step_01_pre_state.main@
* @step_02.main@
* @step_03.main@
* @step_04.main@
* @step_04_datum.main@
* @step_05.main@
-}
module Validators.FaultProofs.ResolvedOutputNonCanonical (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import Kernels.NativeTxSupport (be, blake, encItem, inlineC)
import Midgard.Env (Env (..), preprodTesting)
import Midgard.FaultProof.ResolvedOutputNonCanonical (inputSpentOutputNonCanonicalReasonTag)
import Midgard.Lib.CanonicalPlutusData (emptyStackRoot)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx
import Validators.FaultProofs.StepCases (
  Roles (..),
  bytes,
  cancelCases,
  continueCases,
  none,
  purposeCases,
  roles,
  some,
  stepDatum,
 )
import Validators.FaultProofs.SubjectFixture

cat4 :: [Word8]
cat4 = [0, 0, 0, 0x13]

step03Hash, step04Hash, step04DatumHash, step05Hash :: ByteString
step03Hash = hash28 0x61
step04Hash = hash28 0x62
step04DatumHash = hash28 0x63
step05Hash = terminalHash

roncReason :: Integer -> Integer -> Data
roncReason sk idx = Constr inputSpentOutputNonCanonicalReasonTag [I sk, I idx]

wrongReason :: Data
wrongReason = Constr 18 [I 0, I 0] -- InputNotFound

txPhasRoot :: ByteString
txPhasRoot = bytes 32 0x71

forcedKey :: Data
forcedKey = Constr 0 [B (bytes 32 0x75), I 9]

forcedKeyBytes :: ByteString
forcedKeyBytes = serialise forcedKey

inpTx0, inpTx1 :: ByteString
inpTx0 = bytes 32 0x11
inpTx1 = bytes 32 0x12

txBase, txBaseNet1 :: TxFixture
txBase =
  mkTxFixture
    baseBody
      { bInputs = [inputItem inpTx0 0, inputItem inpTx1 2]
      , bRefInputs = [inputItem inpTx1 1]
      }
txBaseNet1 =
  mkTxFixture
    baseBody
      { bNetworkId = 1
      , bInputs = [inputItem inpTx0 0, inputItem inpTx1 2]
      , bRefInputs = [inputItem inpTx1 1]
      }

-- Bounded item & descriptor helpers -------------------------------------------

cborUint :: Integer -> ByteString
cborUint n
  | n < 24 = BS.singleton (fromInteger n)
  | n < 256 = BS.pack [0x18, fromInteger n]
  | n < 65_536 = "\x19" <> be 2 n
  | n < 4_294_967_296 = "\x1a" <> be 4 n
  | otherwise = "\x1b" <> be 8 n

cborBytes :: ByteString -> ByteString
cborBytes b =
  let n = toInteger (BS.length b)
   in ( if n < 24
          then BS.singleton (fromInteger (64 + n))
          else if n < 256 then BS.pack [0x58, fromInteger n] else "\x59" <> be 2 n
      )
        <> b

chunkHashOf :: Integer -> Integer -> ByteString -> ByteString
chunkHashOf itemIdx chunkIdx chunk =
  blake ("MidgardBoundedItemChunkV1\x85\x01\x02" <> cborUint itemIdx <> cborUint chunkIdx <> cborBytes chunk)

-- | Build @(itemCommitment, [ChunkProofV1])@ for 1- or 2-chunk output bytes.
boundedChunksOf :: Integer -> ByteString -> (ByteString, [Data])
boundedChunksOf itemIdx bs =
  let tot = toInteger (BS.length bs)
      c0 = BS.take 4095 bs
      c1 = BS.drop 4095 bs
   in if BS.null c1
        then
          let h0 = chunkHashOf itemIdx 0 c0
              fr = [Constr 0 [I 0, B h0]]
              fRoot = blake ("MidgardValidationMerkleFrontierV1\x01\x81\x82\x00\x58\x20" <> h0)
              comm = blake ("MidgardBoundedItemCommitmentV1\x85\x01\x02" <> cborUint itemIdx <> cborUint tot <> "\x58\x20" <> fRoot)
              p0 = Constr 0 [I 1, I 2, I itemIdx, I tot, I 0, B c0, List fr, List []]
           in (comm, [p0])
        else
          let h0 = chunkHashOf itemIdx 0 c0
              h1 = chunkHashOf itemIdx 1 c1
              root1 = blake ("MidgardValidationMerkleBranchV1" <> h0 <> h1)
              fr = [Constr 0 [I 1, B root1]]
              fRoot = blake ("MidgardValidationMerkleFrontierV1\x02\x81\x82\x01\x58\x20" <> root1)
              comm = blake ("MidgardBoundedItemCommitmentV1\x85\x01\x02" <> cborUint itemIdx <> cborUint tot <> "\x58\x20" <> fRoot)
              p0 = Constr 0 [I 1, I 2, I itemIdx, I tot, I 0, B c0, List fr, List [B h1]]
              p1 = Constr 0 [I 1, I 2, I itemIdx, I tot, I 1, B c1, List fr, List [B h0]]
           in (comm, [p0, p1])

canonicalAddr :: ByteString
canonicalAddr = hex "6011111111111111111111111111111111111111111111111111111111"

-- | Minimal canonical output (42 bytes, no datum/ref script).
canonOutNoDatum :: ByteString
canonOutNoDatum = hex "a200581d601111111111111111111111111111111111111111111111111111111101821a004c4b40a0"

-- | Non-canonical output (non-minimal map head 0xb8 0x02).
nonCanonOut :: ByteString
nonCanonOut = hex "b80200581d6011111111111111111111111111111111111111111111111111111101821a004c4b40a0"

-- | Canonical 3-entry output carrying an inline datum under key 2.
canonOutWithDatum :: ByteString -> ByteString
canonOutWithDatum datumBytes =
  "\xa3" <> BS.drop 1 canonOutNoDatum <> "\x02" <> encItem datumBytes

-- | Canonical descriptor CBOR for an output byte string at @outIdx@.
descriptorFor :: Integer -> ByteString -> (ByteString, ByteString, [Data])
descriptorFor outIdx outBytes =
  let (comm, proofs) = boundedChunksOf outIdx outBytes
      zeroRoot = bytes 32 0x00
      summary = "\x83" <> h32 zeroRoot <> "\x01\x01"
      desc =
        "\x90\x01"
          <> cborUint outIdx
          <> cborUint (toInteger (BS.length outBytes))
          <> h32 comm
          <> cborBytes canonicalAddr
          <> cborUint 5_000_000
          <> cborUint 0
          <> h32 (blake "MidgardValidationMerkleFrontierV1\x00\x80")
          <> cborUint 5
          <> "\x20"
          <> "\x40"
          <> "\x00"
          <> "\x40"
          <> summary
          <> summary
          <> summary
   in (desc, comm, proofs)

-- Scan controls (matching LedgerOutputScanControlV1) --------------------------

ctrlData ::
  Integer -> -- stage
  Integer -> -- cursor
  Integer -> -- entries
  Integer -> -- optCount
  ByteString -> -- addr
  Integer -> -- coin
  Integer -> -- valSize
  Integer -> -- datumOff
  Integer -> -- datumLen
  Integer -> -- payRem
  Data
ctrlData st cur entries optCnt addr coin vs dOff dLen pRem =
  Constr
    0
    [ I 1
    , I st
    , I cur
    , I entries
    , I optCnt
    , B addr
    , I coin
    , I vs
    , I 0
    , I 0
    , I 0
    , B ""
    , B ""
    , B ""
    , I 0
    , List []
    , I dOff
    , I dLen
    , I pRem
    , I (-1)
    , I (-1)
    , I (-1)
    , I 0
    ]

initCtrlD :: Data
initCtrlD = ctrlData 0 0 0 0 "" 0 0 (-1) 0 0

afterReqCtrlD :: Data
afterReqCtrlD = ctrlData 1 33 2 0 canonicalAddr 0 0 (-1) 0 0

afterValNoDatumCtrlD :: Data
afterValNoDatumCtrlD = ctrlData 4 41 2 0 canonicalAddr 5_000_000 5 (-1) 0 0

afterValWithDatumReadyCtrlD :: Integer -> Integer -> Data
afterValWithDatumReadyCtrlD dOff dLen = ctrlData 4 (dOff + dLen) 3 1 canonicalAddr 5_000_000 5 dOff dLen 0

contEdit :: ByteString -> (Integer -> Integer -> Data) -> ((Integer, Integer) -> (Integer, Integer)) -> Tx -> Data
contEdit targetH mk edit tx =
  let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress targetH) tx)
   in mk i o

-- 1. step_01.main -------------------------------------------------------------

step01Cases :: [Case]
step01Cases =
  let hdrAcc = headerDataFor txPhasRoot 1 emptyRoot 0 10 44 155_381
      accSub = acceptedSubject txBase.tfTxId
      pendD sub sk idx = Constr 0 [sub, I sk, I idx]
      (txDirect, inclDirect) = acceptedBlockTx cat4 hdrAcc txBase txPhasRoot none (pendD accSub 0 0)
      (txChunk, inclChunk) = acceptedChunkedBlockTx cat4 hdrAcc txBase txPhasRoot none (pendD accSub 1 0)
      (txBadSk, inclBadSk) = acceptedBlockTx cat4 hdrAcc txBase txPhasRoot none (pendD accSub 2 0)
      (fRootV, fMemV) = forcedMembership forcedKey (forcedLeaf txBase Nothing)
      (fRootR, fMemR) = forcedMembership forcedKey (forcedLeaf txBase (Just (roncReason 0 1)))
      (fRootOut, fMemOut) = forcedMembership forcedKey (forcedLeaf txBase (Just (roncReason 5 (-3))))
      (fRootWR, fMemWR) = forcedMembership forcedKey (forcedLeaf txBase (Just wrongReason))
      (fRootSameSub2, fMemSameSub2) = forcedMembership forcedKey (forcedLeaf txBase (Just (Constr 20 [I 0, I 1])))
      (fRootSigner, fMemSigner) = forcedMembership forcedKey (forcedLeaf txBase (Just (Constr 23 [I 1])))
      (fRootP12, fMemP12) = forcedMembership forcedKey (forcedLeaf txBase (Just (Constr 46 [])))
      (fRootOutNet, fMemOutNet) = forcedMembership forcedKey (forcedLeaf txBase (Just (Constr 5 [])))
      (fRootBodyNet, fMemBodyNet) = forcedMembership forcedKey (forcedLeaf txBaseNet1 (Just (Constr 5 [])))
      hdrFV = headerDataFor emptyRoot 0 fRootV 1 10 44 155_381
      hdrFR = headerDataFor emptyRoot 0 fRootR 1 10 44 155_381
      hdrFOut = headerDataFor emptyRoot 0 fRootOut 1 10 44 155_381
      hdrFWR = headerDataFor emptyRoot 0 fRootWR 1 10 44 155_381
      hdrFSameSub2 = headerDataFor emptyRoot 0 fRootSameSub2 1 10 44 155_381
      hdrFSigner = headerDataFor emptyRoot 0 fRootSigner 1 10 44 155_381
      hdrFP12 = headerDataFor emptyRoot 0 fRootP12 1 10 44 155_381
      hdrFOutNet = headerDataFor emptyRoot 0 fRootOutNet 1 10 44 155_381
      hdrFBodyNet = headerDataFor emptyRoot 0 fRootBodyNet 1 10 44 155_381
      (txFV, srcFV) = forcedContinueTx cat4 hdrFV fMemV none (pendD (forcedSubject txBase.tfTxId forcedKeyBytes Nothing) 1 0)
      (txFR, srcFR) = forcedContinueTx cat4 hdrFR fMemR none (pendD (forcedSubject txBase.tfTxId forcedKeyBytes (Just (roncReason 0 1))) 0 1)
      (txFOut, srcFOut) = forcedContinueTx cat4 hdrFOut fMemOut none (pendD (forcedSubject txBase.tfTxId forcedKeyBytes (Just (roncReason 5 (-3)))) 5 (-3))
      (txFWR, srcFWR) = forcedContinueTx cat4 hdrFWR fMemWR none (pendD (forcedSubject txBase.tfTxId forcedKeyBytes (Just wrongReason)) 0 0)
      (txFSameSub2, srcFSameSub2) = forcedContinueTx cat4 hdrFSameSub2 fMemSameSub2 none (pendD (forcedSubject txBase.tfTxId forcedKeyBytes (Just (Constr 20 [I 0, I 1]))) 0 1)
      (txFOtherSub2, _) = forcedContinueTx cat4 hdrFSameSub2 fMemSameSub2 none (pendD (forcedSubject txBase.tfTxId forcedKeyBytes (Just (Constr 20 [I 0, I 1]))) 0 0)
      (txFSigner, srcFSigner) = forcedContinueTx cat4 hdrFSigner fMemSigner none (pendD (forcedSubject txBase.tfTxId forcedKeyBytes (Just (Constr 23 [I 1]))) 0 1)
      (txFP12, srcFP12) = forcedContinueTx cat4 hdrFP12 fMemP12 none (pendD (forcedSubject txBase.tfTxId forcedKeyBytes (Just (Constr 46 []))) 1 0)
      (txFP12Ood, _) = forcedContinueTx cat4 hdrFP12 fMemP12 none (pendD (forcedSubject txBase.tfTxId forcedKeyBytes (Just (Constr 46 []))) 2 0)
      (txFOutNet, srcFOutNet) = forcedContinueTx cat4 hdrFOutNet fMemOutNet none (pendD (forcedSubject txBase.tfTxId forcedKeyBytes (Just (Constr 5 []))) 0 0)
      (txFBodyNet, srcFBodyNet) = forcedContinueTx cat4 hdrFBodyNet fMemBodyNet none (pendD (forcedSubject txBaseNet1.tfTxId forcedKeyBytes (Just (Constr 5 []))) 0 0)
      mkRed s sk idx = Constr 1 [Constr 0 [s, I sk, I idx]]
      nameAcc = threadNameFor cat4 hdrAcc
   in [ spend (step1Params threadCs) "AcceptedSource direct: spend input (0, 0)" Accept txDirect (mkRed (acceptedSourceArg inclDirect) 0 0)
      , spend (step1Params threadCs) "AcceptedSource chunked: ref input (1, 0)" Accept txChunk (mkRed (acceptedSourceArg inclChunk) 1 0)
      , spend (step1Params threadCs) "AcceptedSource invalid source_kind 2 refused" Reject txBadSk (mkRed (acceptedSourceArg inclBadSk) 2 0)
      , spend (step1Params threadCs) "ForcedSource valid leaf: (1, 0)" Accept txFV (mkRed srcFV 1 0)
      , spend (step1Params threadCs) "ForcedSource rejected matching InputSpentOutputNonCanonical (0, 1)" Accept txFR (mkRed srcFR 0 1)
      , spend (step1Params threadCs) "ForcedSource rejected out-of-domain coordinate (5, -3) binds" Accept txFOut (mkRed srcFOut 5 (-3))
      , spend (step1Params threadCs) "ForcedSource wrong reason (InputNotFound subcheck 0) refused" Reject txFWR (mkRed srcFWR 0 0)
      , spend (step1Params threadCs) "ForcedSource compound: same-input Phase-7 subcheck 2 (tag 20) accepted" Accept txFSameSub2 (mkRed srcFSameSub2 0 1)
      , spend (step1Params threadCs) "ForcedSource compound: different-input Phase-7 tag 20 refused" Reject txFOtherSub2 (mkRed srcFSameSub2 0 0)
      , spend (step1Params threadCs) "ForcedSource compound: same-input Phase-7 SpendInputSignerMissing (tag 23) accepted" Accept txFSigner (mkRed srcFSigner 0 1)
      , spend (step1Params threadCs) "ForcedSource compound: Phase 12 ValueNotPreserved accepted" Accept txFP12 (mkRed srcFP12 1 0)
      , spend (step1Params threadCs) "ForcedSource compound: Phase 12 out-of-domain source_kind 2 refused" Reject txFP12Ood (mkRed srcFP12 2 0)
      , spend (step1Params threadCs) "ForcedSource compound: Phase 8 output NetworkIdMismatch accepted" Accept txFOutNet (mkRed srcFOutNet 0 0)
      , spend (step1Params threadCs) "ForcedSource compound: Phase 2 body NetworkIdMismatch refused" Reject txFBodyNet (mkRed srcFBodyNet 0 0)
      ]
        <> cancelCases step1Params nameAcc none
        <> continueCases "step_01" (step1Params threadCs) threadCs nameAcc txDirect (acceptedContinueRed txBase txPhasRoot (\s -> mkRed s 0 0))

-- 2. step_01_pre_state.main ---------------------------------------------------

preStateParams :: CurrencySymbol -> [Data]
preStateParams thread = [B nextHash, B (symbolBytes thread)]

step01PreStateCases :: [Case]
step01PreStateCases =
  let priorRoot = bytes 32 0xaa
      postRoot = bytes 32 0xbb
      evKey = Constr 2 [B txBase.tfTxId]
      evVal = Constr 0 [I 0, Constr 2 []]
      stepVal = Constr 0 [I 1, I 0, evKey, Constr 2 [], B priorRoot, B postRoot, I 0, I 0]
      evPhas = singleLeafRoot (serialise evKey) (serialise evVal)
      stPhas = singleLeafRoot (serialise (I 0)) (serialise stepVal)
      evCounted = countedRoot 5 evPhas 1
      stCounted = countedRoot 4 stPhas 1
      hdr =
        Constr
          0
          [ B emptyRoot, B emptyRoot, B emptyRoot, B emptyRoot, B emptyRoot, B emptyRoot
          , B stCounted, B evCounted, B emptyRoot
          , I 0, I 0, I 0, I 0, I 1, I 1, I 0
          , I 1_000, I 2_000, I 10, I 0, I 44, I 155_381, I 0
          , B (hash28 0x00), B (hash28 0x01), I 1
          ]
      evMem = Constr 0 [Constr 5 [], B evCounted, B evPhas, I 1, evKey, evVal, List []]
      stMem = Constr 0 [Constr 4 [], B stCounted, B stPhas, I 1, I 0, stepVal, List []]
      name = threadNameFor cat4 hdr
      accSub = acceptedSubject txBase.tfTxId
      inSt = Constr 0 [accSub, I 0, I 0]
      outSt r = Constr 0 [accSub, I 0, I 0, B r]
      mkTx r =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , outputs = [nextOut nextHash name (stepDatum (some (outSt r)))]
          , signatories = [prover]
          }
      mkRed h e s i o = Constr 1 [Constr 0 [I i, I o, h, e, s]]
      goodTx = mkTx priorRoot
      badRootTx = mkTx postRoot
      -- 2-hop resumable carried self-loop via mpf_chunked_verify (handles 64-depth Branch tries!)
      chunkCred = ScriptCredential (ScriptHash (toBuiltin preprodTesting.mpfChunkedVerifyValidatorHash))
      chunkPurp = Rewarding chunkCred
      evIndices = List [I 0, I 1, I 2, I 3]
      stIndices = List [I 4, I 5, I 6, I 7]
      evCarried = Constr 0 [B evPhas, evKey, evVal, Constr 1 [Constr 0 [evIndices]]]
      stCarried = Constr 0 [B stPhas, I 0, stepVal, Constr 1 [Constr 0 [stIndices]]]
      evClaim = Constr 0 [Constr 0 [], B evPhas, B (serialise evKey), B (blake (serialise evVal)), evIndices]
      stClaim = Constr 0 [Constr 0 [], B stPhas, B (serialise (I 0)), B (blake (serialise stepVal)), stIndices]
      stagedSt = Constr 1 [accSub, I 0, I 0, I 0]
      txStage =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , outputs = [nextOut ownScript name (stepDatum (some stagedSt))]
          , signatories = [prover]
          , withdrawals = [(chunkCred, 0)]
          , redeemers = [(chunkPurp, evClaim)]
          }
      txFinish =
        emptyTx
          { inputs = [threadIn name (stepDatum (some stagedSt))]
          , outputs = [nextOut nextHash name (stepDatum (some (outSt priorRoot)))]
          , signatories = [prover]
          , withdrawals = [(chunkCred, 0)]
          , redeemers = [(chunkPurp, stClaim)]
          }
      txFinishFromPending =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , outputs = [nextOut nextHash name (stepDatum (some (outSt priorRoot)))]
          , signatories = [prover]
          , withdrawals = [(chunkCred, 0)]
          , redeemers = [(chunkPurp, stClaim)]
          }
      redStage i o = Constr 1 [Constr 1 [I i, I o, hdr, evCarried]]
      redFinish i o = Constr 1 [Constr 2 [I i, I o, hdr, stCarried]]
   in [ spend (preStateParams threadCs) "Arm 0 BindInline: binds pre-event UTxO root" Accept goodTx (mkRed hdr evMem stMem (inputAt goodTx) 0)
      , spend (preStateParams threadCs) "Arm 0 BindInline: wrong prior_root rejected" Reject badRootTx (mkRed hdr evMem stMem (inputAt badRootTx) 0)
      , spend (preStateParams threadCs) "Arm 1 StageEvent: 4-chunk depth-64 carried self-loop -> StagedEventV1" Accept txStage (redStage (inputAt txStage) 0)
      , spend (preStateParams threadCs) "Arm 2 FinishStep: 4-chunk depth-64 carried -> BoundInputV1 at step_02" Accept txFinish (redFinish (inputAt txFinish) 0)
      , spend (preStateParams threadCs) "Arm 2 FinishStep from PendingInputV1 (wrong state tag) rejected" Reject txFinishFromPending (redFinish (inputAt txFinishFromPending) 0)
      ]
        <> cancelCases preStateParams name (some inSt)
        <> continueCases "step_01_pre_state" (preStateParams threadCs) threadCs name goodTx (contEdit nextHash (mkRed hdr evMem stMem))

-- 3. step_02.main -------------------------------------------------------------

step02Params :: CurrencySymbol -> [Data]
step02Params thread = [B step03Hash, B step05Hash, B (symbolBytes thread), B fpPolicy]

step02Cases :: [Case]
step02Cases =
  let name = BS.pack cat4 <> hash28 0x52
      priorRoot = bytes 32 0xaa
      accSub = acceptedSubject txBase.tfTxId
      forRejSub sk idx = forcedSubject txBase.tfTxId forcedKeyBytes (Just (roncReason sk idx))
      boundD sub sk idx = Constr 0 [sub, I sk, I idx, B priorRoot]
      authOutD sub tid oidx = Constr 0 [sub, B priorRoot, Constr 0 [B tid, I oidx]]
      verdictFalse sub = Constr 0 [sub, boolD False]
      op0 = bodyOpening txBase.tfCompactNormal (inlineC (txBase.tfFields !! 0))
      op1 = bodyOpening txBase.tfCompactNormal (inlineC (txBase.tfFields !! 1))
      opFor0 = bodyOpening txBase.tfCompactForced (inlineC (txBase.tfFields !! 0))
      mkTx inS target outS =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inS))]
          , outputs = [nextOut target name (stepDatum (some outS))]
          , signatories = [prover]
          }
      mkRed opOpt i o = Constr 1 [Constr 0 [I i, I o, opOpt]]
      txSpend = mkTx (boundD accSub 0 1) step03Hash (authOutD accSub inpTx1 2)
      txRef = mkTx (boundD accSub 1 0) step03Hash (authOutD accSub inpTx1 1)
      txAbsentRange = mkTx (boundD (forRejSub 0 5) 0 5) step05Hash (verdictFalse (forRejSub 0 5))
      txOutsideSk = mkTx (boundD (forRejSub 2 0) 2 0) step05Hash (verdictFalse (forRejSub 2 0))
      txOutsideNeg = mkTx (boundD (forRejSub 0 (-1)) 0 (-1)) step05Hash (verdictFalse (forRejSub 0 (-1)))
      txBadNone = mkTx (boundD accSub 0 0) step05Hash (verdictFalse accSub)
   in [ spend (step02Params threadCs) "Some(opening) spend input 1 -> AuthenticatedOutRefV1" Accept txSpend (mkRed (some op0) (inputAt txSpend) 0)
      , spend (step02Params threadCs) "Some(opening) reference input 0 -> AuthenticatedOutRefV1" Accept txRef (mkRed (some op1) (inputAt txRef) 0)
      , spend (step02Params threadCs) "Some(opening) out-of-range index 5 -> step_05 False" Accept txAbsentRange (mkRed (some opFor0) (inputAt txAbsentRange) 0)
      , spend (step02Params threadCs) "None: source_kind 2 (outside_input_fields) -> step_05 False" Accept txOutsideSk (mkRed none (inputAt txOutsideSk) 0)
      , spend (step02Params threadCs) "None: negative input_index -1 -> step_05 False" Accept txOutsideNeg (mkRed none (inputAt txOutsideNeg) 0)
      , spend (step02Params threadCs) "None on in-domain (0, 0) refused" Reject txBadNone (mkRed none (inputAt txBadNone) 0)
      ]
        <> cancelCases step02Params name (some (boundD accSub 0 1))
        <> continueCases "step_02" (step02Params threadCs) threadCs name txSpend (contEdit step03Hash (mkRed (some op0)))

-- 4. step_03.main -------------------------------------------------------------

step03Params :: CurrencySymbol -> [Data]
step03Params thread = [B step04Hash, B (symbolBytes thread)]

step03Cases :: [Case]
step03Cases =
  let name = BS.pack cat4 <> hash28 0x53
      accSub = acceptedSubject txBase.tfTxId
      (desc0, _, _) = descriptorFor 0 canonOutNoDatum
      (desc1, _, _) = descriptorFor 1 canonOutNoDatum
      inKey = inputItem inpTx0 0
      priorRoot = singleLeafRoot inKey desc0
      inSt = Constr 0 [accSub, B priorRoot, Constr 0 [B inpTx0, I 0]]
      outSt d = Constr 0 [accSub, B d, initCtrlD]
      phasCred = ScriptCredential (ScriptHash (toBuiltin preprodTesting.phasValidatorHash))
      phasPurp = Rewarding phasCred
      mkTx d root =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , outputs = [nextOut step04Hash name (stepDatum (some (outSt d)))]
          , signatories = [prover]
          , withdrawals = [(phasCred, 0)]
          , redeemers = [(phasPurp, List [B root, B inKey, B d, List []])]
          }
      memCarriage = Constr 0 [List []]
      mkRed d i o = Constr 1 [Constr 0 [I i, I o, B d, memCarriage]]
      goodTx = mkTx desc0 priorRoot
      -- >= 2^64 bignum total_length and > 16_384 total_length descriptors must both be rejected in step_03
      bigTotalDesc cborTotal =
        let (comm, _) = boundedChunksOf 0 canonOutNoDatum
            summary = "\x83" <> h32 (bytes 32 0x00) <> "\x01\x01"
         in "\x90\x01\x00"
              <> cborTotal
              <> h32 comm
              <> cborBytes canonicalAddr
              <> cborUint 5_000_000
              <> cborUint 0
              <> h32 (blake "MidgardValidationMerkleFrontierV1\x00\x80")
              <> cborUint 5
              <> "\x20\x40\x00\x40"
              <> summary
              <> summary
              <> summary
      descBignum = bigTotalDesc "\xc2\x49\x01\x00\x00\x00\x00\x00\x00\x00\x00"
      descOver16k = bigTotalDesc (cborUint 16_385)
      mkCustomTx d =
        let r = singleLeafRoot inKey d
         in emptyTx
              { inputs = [threadIn name (stepDatum (some (Constr 0 [accSub, B r, Constr 0 [B inpTx0, I 0]])))]
              , outputs = [nextOut step04Hash name (stepDatum (some (outSt d)))]
              , signatories = [prover]
              , withdrawals = [(phasCred, 0)]
              , redeemers = [(phasPurp, List [B r, B inKey, B d, List []])]
              }
      wrongIdxTx = mkCustomTx desc1
      bignumTx = mkCustomTx descBignum
      over16kTx = mkCustomTx descOver16k
   in [ spend (step03Params threadCs) "authenticates descriptor via phas -> ReconstructionV1" Accept goodTx (mkRed desc0 (inputAt goodTx) 0)
      , spend (step03Params threadCs) "descriptor output_index mismatch refused" Reject wrongIdxTx (mkRed desc1 (inputAt wrongIdxTx) 0)
      , spend (step03Params threadCs) "descriptor total_length >= 2^64 bignum refused" Reject bignumTx (mkRed descBignum (inputAt bignumTx) 0)
      , spend (step03Params threadCs) "descriptor total_length > 16,384 refused" Reject over16kTx (mkRed descOver16k (inputAt over16kTx) 0)
      ]
        <> cancelCases step03Params name (some inSt)
        <> continueCases "step_03" (step03Params threadCs) threadCs name goodTx (contEdit step04Hash (mkRed desc0))

-- 5. step_04.main -------------------------------------------------------------

step04Params :: CurrencySymbol -> [Data]
step04Params thread = [B step04DatumHash, B step05Hash, B (symbolBytes thread)]

step04Cases :: [Case]
step04Cases =
  let name = BS.pack cat4 <> hash28 0x54
      accSub = acceptedSubject txBase.tfTxId
      (descCan, _, proofCan) = case descriptorFor 0 canonOutNoDatum of (d, c, [p]) -> (d, c, p); _ -> error "1 chunk"
      (descBad, _, proofBad) = case descriptorFor 0 nonCanonOut of (d, c, [p]) -> (d, c, p); _ -> error "1 chunk"
      datumBytes = serialise (I 42)
      outDat = canonOutWithDatum datumBytes
      (descDat, commDat, _) = descriptorFor 0 outDat
      dOff = 43 -- 41 + 1 (key 02) + 1 (short bstr head 0x42 for 2-byte I 42 = 0x18 0x2a)
      dLen = toInteger (BS.length datumBytes)
      recSt d ctrl = Constr 0 [accSub, B d, ctrl]
      mkTx inS target outS =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inS))]
          , outputs = [nextOut target name (stepDatum (some outS))]
          , signatories = [prover]
          }
      advRed p mNext i o = Constr 1 [Constr 0 [I i, I o, Constr 0 [p, mNext]]]
      finRed i o = Constr 1 [Constr 0 [I i, I o, Constr 1 []]]
      txAdvCan = mkTx (recSt descCan initCtrlD) ownScript (recSt descCan afterReqCtrlD)
      txAdvBad = mkTx (recSt descBad initCtrlD) step05Hash (Constr 0 [accSub, boolD True])
      txFinNoDat = mkTx (recSt descCan afterValNoDatumCtrlD) step05Hash (Constr 0 [accSub, boolD False])
      txFinDat =
        mkTx
          (recSt descDat (afterValWithDatumReadyCtrlD dOff dLen))
          step04DatumHash
          (Constr 0 [accSub, B commDat, I dOff, I (dOff + dLen), I dOff, B emptyStackRoot])
      txAdvDoneRefused = mkTx (recSt descCan afterValNoDatumCtrlD) step05Hash (Constr 0 [accSub, boolD True])
   in [ spend (step04Params threadCs) "Advance: canonical header step self-loops" Accept txAdvCan (advRed proofCan none (inputAt txAdvCan) 0)
      , spend (step04Params threadCs) "Advance: non-canonical output -> step_05 True" Accept txAdvBad (advRed proofBad none (inputAt txAdvBad) 0)
      , spend (step04Params threadCs) "Advance: already finishable control refused" Reject txAdvDoneRefused (advRed proofCan none (inputAt txAdvDoneRefused) 0)
      , spend (step04Params threadCs) "FinalizeCanonical: no inline datum -> step_05 False" Accept txFinNoDat (finRed (inputAt txFinNoDat) 0)
      , spend (step04Params threadCs) "FinalizeCanonical: inline datum -> step_04_datum" Accept txFinDat (finRed (inputAt txFinDat) 0)
      , spend (step04Params threadCs) "FinalizeCanonical: non-terminal control refused" Reject txAdvCan (finRed (inputAt txAdvCan) 0)
      ]
        <> cancelCases step04Params name (some (recSt descCan initCtrlD))
        <> continueCases "step_04" (step04Params threadCs) threadCs name txFinNoDat (contEdit step05Hash finRed)

-- 6. step_04_datum.main -------------------------------------------------------

step04DatumParams :: CurrencySymbol -> [Data]
step04DatumParams thread = [B step05Hash, B (symbolBytes thread)]

step04DatumCases :: [Case]
step04DatumCases =
  let name = BS.pack cat4 <> hash28 0x55
      accSub = acceptedSubject txBase.tfTxId
      -- Canonical list datum [1, 2]: \x9f\x01\x02\xff (4 bytes)
      canonDat = serialise (List [I 1, I 2])
      -- Non-canonical datum: definite-length array \x82\x01\x02 (not serialiseData's \x9f..\xff)
      nonCanonDat = "\x82\x01\x02"
      outCanon = canonOutWithDatum canonDat
      outNonCanon = canonOutWithDatum nonCanonDat
      (_, commC, proofC) = case descriptorFor 0 outCanon of (d, c, [p]) -> (d, c, p); _ -> error "1 chunk"
      (_, commNC, proofNC) = case descriptorFor 0 outNonCanon of (d, c, [p]) -> (d, c, p); _ -> error "1 chunk"
      dOffC = 43
      dEndC = dOffC + toInteger (BS.length canonDat)
      dOffNC = 43
      dEndNC = dOffNC + toInteger (BS.length nonCanonDat)
      -- 2-chunk datum output (> 4095 bytes): definite bstr of 4080 bytes wrapped in a list
      bigDat = serialise (B (bytes 4080 0x42))
      outBig = canonOutWithDatum bigDat
      (_, commBig, proofBig0, proofBig1) = case descriptorFor 0 outBig of (d, c, [p0, p1]) -> (d, c, p0, p1); _ -> error "2 chunks"
      dOffBig = 45 -- 41 + 1 (key 2) + 3 (\x59 len2)
      dEndBig = dOffBig + toInteger (BS.length bigDat)
      dState comm ds de cur sr = Constr 0 [accSub, B comm, I ds, I de, I cur, B sr]
      mkTx inS target outS =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inS))]
          , outputs = [nextOut target name (stepDatum (some outS))]
          , signatories = [prover]
          }
      mkRed p mNext rev tr bud i o = Constr 1 [Constr 0 [I i, I o, p, mNext, List rev, B tr, I bud]]
      txCan = mkTx (dState commC dOffC dEndC dOffC emptyStackRoot) step05Hash (Constr 0 [accSub, boolD False])
      txNonCan = mkTx (dState commNC dOffNC dEndNC dOffNC emptyStackRoot) step05Hash (Constr 0 [accSub, boolD True])
      txTwoChunk = mkTx (dState commBig dOffBig dEndBig dOffBig emptyStackRoot) step05Hash (Constr 0 [accSub, boolD False])
      -- Bad stack_root check (PORT-STATE.md:851-853): well-typed revealed frames that do not hash to stored stack_root
      badFrame = Constr 0 [I 0]
   in [ spend (step04DatumParams threadCs) "canonical datum -> step_05 False" Accept txCan (mkRed proofC none [] emptyStackRoot 16 (inputAt txCan) 0)
      , spend (step04DatumParams threadCs) "non-canonical datum -> step_05 True" Accept txNonCan (mkRed proofNC none [] emptyStackRoot 16 (inputAt txNonCan) 0)
      , spend (step04DatumParams threadCs) "2-chunk boundary-crossing canonical datum -> step_05 False" Accept txTwoChunk (mkRed proofBig0 (some proofBig1) [] emptyStackRoot 128 (inputAt txTwoChunk) 0)
      , spend (step04DatumParams threadCs) "missing next_chunk_proof on 2-chunk datum refused" Reject txTwoChunk (mkRed proofBig0 none [] emptyStackRoot 128 (inputAt txTwoChunk) 0)
      , spend (step04DatumParams threadCs) "mismatched revealed stack_root refused (PORT-STATE:853)" Reject txCan (mkRed proofC none [badFrame] emptyStackRoot 16 (inputAt txCan) 0)
      ]
        <> cancelCases step04DatumParams name (some (dState commC dOffC dEndC dOffC emptyStackRoot))
        <> continueCases "step_04_datum" (step04DatumParams threadCs) threadCs name txCan (contEdit step05Hash (mkRed proofC none [] emptyStackRoot 16))

-- 7. step_05.main -------------------------------------------------------------

step05Params :: Roles -> [Data]
step05Params r = [B (symbolBytes r.proofPolicy), toData r.proofAddress, B (symbolBytes r.threadPolicy)]

step05Cases :: [Case]
step05Cases =
  let name = BS.pack cat4 <> hash28 0x56
      params = step05Params roles
      accSub = acceptedSubject txBase.tfTxId
      forRejSub = forcedSubject txBase.tfTxId forcedKeyBytes (Just (roncReason 0 0))
      forP12Sub = forcedSubject txBase.tfTxId forcedKeyBytes (Just (Constr 46 []))
      forSub2Sub = forcedSubject txBase.tfTxId forcedKeyBytes (Just (Constr 20 [I 0, I 0]))
      forInputNotFoundSub = forcedSubject txBase.tfTxId forcedKeyBytes (Just wrongReason)
      forPhase6Sub = forcedSubject txBase.tfTxId forcedKeyBytes (Just (Constr 16 [I 0]))
      mkRed tx = Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr roles.proofAddress tx), I (redeemerAt tx (Minting roles.proofPolicy))]]
      run label expect sub isNC =
        let tx = finalizeBaseTx name (some (Constr 0 [sub, boolD isNC])) []
         in spend params label expect tx (mkRed tx)
   in [ run "accepted + non-canonical -> convicts and finalizes" Accept accSub True
      , run "accepted + canonical -> refused" Reject accSub False
      , run "forced rejection + canonical -> contradicts and finalizes" Accept forRejSub False
      , run "forced rejection + non-canonical -> refused" Reject forRejSub True
      , run "compound: Phase 12 + non-canonical -> convicts" Accept forP12Sub True
      , run "compound: Phase 12 + canonical/absent (False) -> refused" Reject forP12Sub False
      , run "compound: Phase 7 subcheck 2 (tag 20) + non-canonical -> convicts" Accept forSub2Sub True
      , run "compound: Phase 7 subcheck 2 (tag 20) + canonical/absent (False) -> refused" Reject forSub2Sub False
      , run "compound: Phase 7 InputNotFound (tag 18) + non-canonical -> refused" Reject forInputNotFoundSub True
      , run "compound: Phase 6 + non-canonical -> refused" Reject forPhase6Sub True
      ]
        <> finalizeChecks params name (some (Constr 0 [accSub, boolD True])) [] (\i o p -> Constr 1 [Constr 0 [I i, I o, I p]])
        <> cancelCases (\t -> step05Params roles {threadPolicy = t}) name (some (Constr 0 [accSub, boolD True]))

-- Test tree -------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "resolved_output_non_canonical (P064)"
    [ diff "fraud_proofs/resolved_output_non_canonical/step_01.main" step01Cases (purposeCases (step1Params threadCs))
    , diff "fraud_proofs/resolved_output_non_canonical/step_01_pre_state.main" step01PreStateCases (purposeCases (preStateParams threadCs))
    , diff "fraud_proofs/resolved_output_non_canonical/step_02.main" step02Cases (purposeCases (step02Params threadCs))
    , diff "fraud_proofs/resolved_output_non_canonical/step_03.main" step03Cases (purposeCases (step03Params threadCs))
    , diff "fraud_proofs/resolved_output_non_canonical/step_04.main" step04Cases (purposeCases (step04Params threadCs))
    , diff "fraud_proofs/resolved_output_non_canonical/step_04_datum.main" step04DatumCases (purposeCases (step04DatumParams threadCs))
    , diff "fraud_proofs/resolved_output_non_canonical/step_05.main" step05Cases (purposeCases (step05Params roles))
    ]
  where
    diff title spCases elCases =
      testGroup
        (show title)
        [ differentialPort ledger (title <> ".spend") spCases
        , differentialPort ledger (title <> ".else") elCases
        ]
