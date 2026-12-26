{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Test suite for @native_script_invalid@ (all 5 validators, @.spend@ + @.else@):

* @fraud_proofs/native_script_invalid/step_01.main@: differential against Aiken
  (unchanged).
* @fraud_proofs/native_script_invalid/step_02..05.main@: direct Plutarch suite
  covering the 7b upgrade to @BoundedItem@ commitments + shared
  "Midgard.FaultProof.NativeScriptEval" paged evaluation (32,768 B scripts,
  16,384 nodes, 16,384 depth), including 32-key multisigs, depth-20 nested
  scripts, and >16 KB multi-chunk scripts authenticated via @ChunkProofV1@.
-}
module Validators.FaultProofs.NativeScriptInvalid (tests) where

import Control.Exception (evaluate)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (elemIndex, isInfixOf, sortOn)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word8)
import Kernels.LoProof1Model (boundedItemCommitmentM, hashChunkM)
import Kernels.NativeTxSupport (be, blake, certifiedC, encItem, inlineC, split)
import Midgard.FaultProof.NativeScriptInvalid (witnessNativeScriptFalseTag)
import Plutarch.Script (serialiseScript)
import PlutusCore qualified as PLC
import PlutusCore.Evaluation.Machine.ExBudget (ExBudget (ExBudget))
import PlutusLedgerApi.Common (MajorProtocolVersion (MajorProtocolVersion), PlutusLedgerLanguage (PlutusV3), deserialiseScript)
import PlutusLedgerApi.V3 (Data (..), ScriptPurpose (..), TxInInfo (..), TxOut (..), toData)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort, evaluated, preprodScripts, units)
import Testing.Tx (Tx (..), adaValue, emptyTx, value)
import Validators.FaultProofs.ScriptDecodingModel (
  FrameM (..),
  cborBytesM,
  cborUintM,
  frameDataExtraM,
  frameDataM,
  hashFrameM,
  plutusV3Item,
 )
import Validators.FaultProofs.StepCases (
  Roles (..),
  bytes,
  cancelCases,
  continueCases,
  inline,
  none,
  prover,
  purposeCases,
  refAt,
  roles,
  some,
  stepDatum,
 )
import Validators.FaultProofs.SubjectFixture (
  BodySpec (..),
  TxFixture (..),
  acceptedBlockTx,
  acceptedContinueRed,
  acceptedSourceArg,
  acceptedSubject,
  badSig,
  baseBody,
  blake224,
  boolD,
  cs,
  emptyRoot,
  finalizeBaseTx,
  finalizeChecks,
  forcedContinueTx,
  forcedLeaf,
  forcedMembership,
  forcedSubject,
  hash28,
  headerDataFor,
  inputAt,
  mkTxFixture,
  nextOut,
  otherVkey,
  otherVkeyHash,
  outputAtAddr,
  ownScript,
  redeemerAt,
  scanHash,
  scriptAddress,
  serialise,
  singleLeafRoot,
  spend,
  step1Params,
  symbolBytes,
  terminalHash,
  threadCs,
  threadIn,
  threadNameFor,
  threadOut,
  tn,
  validSig,
  validVkey,
  validVkeyHash,
  witnessItem,
  witnessOpening,
 )

cat4 :: [Word8]
cat4 = [0x00, 0x00, 0x00, 0x16]

certPolicy :: ByteString
certPolicy = hash28 0x7c

d1Trailing :: Expect
d1Trailing =
  ShapeOnly
    "D1: unread trailing field on spend redeemer action changes no decision and reaches no output"

d2Sibling :: Expect
d2Sibling =
  AikenDefect
    "D2: threads of one name spent together are all satisfied by one continued output (lib/midgard/fraud-proofs/common.ak:979; PORT-STATE, Aiken defects)"

-- Direct Plutarch test runner -------------------------------------------------

-- | Evaluate upgraded validators directly against the compiled Plutarch script.
plutarchPort :: Text -> [Case] -> TestTree
plutarchPort title cases =
  case Map.lookup title preprodScripts of
    Nothing -> error ("no ported script is titled " <> Text.unpack title)
    Just script ->
      testGroup (Text.unpack title <> " (Plutarch)") $
        testCase "decodes as Plutus V3 at protocol version 11" decodes
          : fmap one cases
      where
        decodes =
          case deserialiseScript PlutusV3 (MajorProtocolVersion 11) (serialiseScript script) of
            Left err -> assertFailure ("script does not decode: " <> show err)
            Right _ -> pure ()
        one c = testCase c.name $ do
          _ <- evaluate (length (show (c.params, toData c.scriptContext)))
          let (res, _) = evaluated script (c.params <> [toData c.scriptContext])
              accepted = case res of
                Just (PLC.Some (PLC.ValueOf PLC.DefaultUniUnit ())) -> True
                _ -> False
              wantAccept = case c.expect of
                Accept -> True
                ShapeOnly _ -> True
                ProvenRedundant _ -> True
                Reject -> False
                AikenDefect _ -> False
          assertBool
            (if wantAccept then "expected Plutarch script to accept, but it rejected" else "expected Plutarch script to reject, but it accepted")
            (accepted == wantAccept)

-- | Assert an accepting Plutarch case runs well inside Cardano L1 ExUnits limits.
assertFitsL1 :: Text -> Case -> TestTree
assertFitsL1 title c = testCase (c.name <> " [within L1 10B CPU / 14M MEM]") $ do
  let script = case Map.lookup title preprodScripts of
        Just s -> s
        Nothing -> error ("no ported script is titled " <> Text.unpack title)
  _ <- evaluate (length (show (c.params, toData c.scriptContext)))
  let (res, ExBudget cpu mem) = evaluated script (c.params <> [toData c.scriptContext])
      cpuN = units cpu
      memN = units mem
  case res of
    Just (PLC.Some (PLC.ValueOf PLC.DefaultUniUnit ())) -> do
      assertBool ("CPU exceeds 10B L1 cap: " <> show cpuN) (cpuN < 10_000_000_000)
      assertBool ("MEM exceeds 14M L1 cap: " <> show memN) (memN < 14_000_000)
    _ -> assertFailure "expected Plutarch script to accept"

-- Script, checkpoint, MMR & ChunkProofV1 models -------------------------------

sigPayload :: ByteString -> ByteString
sigPayload kh = "\x82\x00\x58\x1c" <> kh

afterPayload :: Integer -> ByteString
afterPayload slot = "\x82\x04" <> cborUintM slot

beforePayload :: Integer -> ByteString
beforePayload slot = "\x82\x05" <> cborUintM slot

allPayload :: [ByteString] -> ByteString
allPayload xs =
  let n = toInteger (length xs)
      arrHd
        | n < 24 = BS.singleton (fromInteger (0x80 + n))
        | n < 256 = BS.pack [0x98, fromInteger n]
        | otherwise = "\x99" <> be 2 n
   in "\x82\x01" <> arrHd <> mconcat xs

nestedAllPayload :: Int -> ByteString -> ByteString
nestedAllPayload 0 leaf = leaf
nestedAllPayload n leaf = allPayload [nestedAllPayload (n - 1) leaf]

wrapNative :: ByteString -> ByteString
wrapNative pay = "\x82\x00" <> cborBytesM pay

walkCheckpointBytes :: ByteString -> Integer -> Integer -> Integer -> Integer -> Integer -> ByteString
walkCheckpointBytes txId fIdx total cnt next off =
  "\x86\x58\x20"
    <> txId
    <> BS.pack [0x41, fromInteger fIdx]
    <> "\x43\x00"
    <> be 2 total
    <> "\x43\x00"
    <> be 2 cnt
    <> "\x43\x00"
    <> be 2 next
    <> "\x43\x00"
    <> be 2 off

walkCheckpointHash :: ByteString -> ByteString
walkCheckpointHash bs = blake ("MidgardFieldWalkCheckpointV1" <> bs)

gramCheckpointBytes :: ByteString -> Integer -> ByteString -> Integer -> Integer -> Integer -> Integer -> ByteString
gramCheckpointBytes txId fIdx comm total decl next off =
  "\x87\x58\x20"
    <> txId
    <> BS.pack [0x41, fromInteger fIdx]
    <> "\x58\x20"
    <> comm
    <> "\x43\x00"
    <> be 2 total
    <> "\x43\x00"
    <> be 2 decl
    <> "\x43\x00"
    <> be 2 next
    <> "\x43\x00"
    <> be 2 off

gramCheckpointHash :: ByteString -> ByteString
gramCheckpointHash bs = blake ("MidgardFieldGrammarCheckpointV1" <> bs)

signerLeafM :: ByteString -> ByteString
signerLeafM kh = blake ("MidgardSignerLeafV1\x58\x1c" <> kh)

branchM :: ByteString -> ByteString -> ByteString
branchM l r = blake ("MidgardValidationMerkleBranchV1" <> l <> r)

buildSignerPeaksM :: [ByteString] -> [(Integer, ByteString)]
buildSignerPeaksM = foldl add []
  where
    add ps kh = merge (0, signerLeafM kh) ps
    merge (h, r) ((h', l) : rest) | h == h' = merge (h + 1, branchM l r) rest
    merge p ps = p : ps

peaksDataM :: [(Integer, ByteString)] -> Data
peaksDataM ps = List [Constr 0 [I h, B r] | (h, r) <- ps]

-- | Independent MMR sibling path for arbitrary leaf count and index.
mmrSiblingsM :: [ByteString] -> Int -> [ByteString]
mmrSiblingsM leaves = go leaves
  where
    go level ix
      | odd (length level) && ix == length level - 1 = []
      | otherwise =
          let sibIx = if even ix then ix + 1 else ix - 1
              sib = level !! sibIx
           in sib : go (pairUp level) (ix `div` 2)
    pairUp (l : r : rest) = branchM l r : pairUp rest
    pairUp _ = []

-- | Arbitrary-size @ChunkProofV1@ matching @Midgard.Lib.Cbor.BoundedItem.pverifyChunk@.
chunkProofAny :: Integer -> Integer -> ByteString -> Int -> Data
chunkProofAny fieldIdx itemIdx item chunkIdx =
  let (_, peaks, chunks) = boundedItemCommitmentM fieldIdx itemIdx item
      leaves = [hashChunkM fieldIdx itemIdx (toInteger i) c | (i, c) <- zip [0 :: Int ..] chunks]
      sibs = mmrSiblingsM leaves chunkIdx
   in Constr
        0
        [ I 1
        , I fieldIdx
        , I itemIdx
        , I (toInteger (BS.length item))
        , I (toInteger chunkIdx)
        , B (chunks !! chunkIdx)
        , peaksDataM peaks
        , List (B <$> sibs)
        ]

itemCommM :: Integer -> ByteString -> ByteString
itemCommM itemIdx item = let (comm, _, _) = boundedItemCommitmentM 6 itemIdx item in comm

-- | Build @SignerSetProofV1@ (tags 1..5) for any sorted signer key list and target key.
signerProofM :: [ByteString] -> ByteString -> Data
signerProofM signers kh =
  let leaves = signerLeafM <$> signers
      peaks = peaksDataM (buildSignerPeaksM signers)
   in case elemIndex kh signers of
        Just ix ->
          Constr 1 [peaks, I (toInteger ix), List (B <$> mmrSiblingsM leaves ix)]
        Nothing -> case signers of
          [] -> Constr 2 [peaks]
          (s0 : _)
            | kh < s0 ->
                Constr 3 [peaks, B s0, List (B <$> mmrSiblingsM leaves 0)]
          _ ->
            let lastIx = length signers - 1
                sLast = signers !! lastIx
             in if sLast < kh
                  then Constr 4 [peaks, B sLast, List (B <$> mmrSiblingsM leaves lastIx)]
                  else
                    let loIx = length (takeWhile (< kh) signers) - 1
                        hiIx = loIx + 1
                     in Constr
                          5
                          [ peaks
                          , I (toInteger loIx)
                          , B (signers !! loIx)
                          , List (B <$> mmrSiblingsM leaves loIx)
                          , B (signers !! hiIx)
                          , List (B <$> mmrSiblingsM leaves hiIx)
                          ]

-- | Tier 3 @FieldPreimageCertificate@ reference inputs & carriage for a >15,148 B field.
tier3RefsFor :: ByteString -> ByteString -> Integer -> ByteString -> ([TxInInfo], Data)
tier3RefsFor pol txId fieldIdx preimage =
  let parts = split preimage
      chunkRefs =
        [ TxInInfo (refAt 0x41 n) (TxOut (scriptAddress (hash28 0x66)) (adaValue 2_000_000) (inline (B c)) Nothing)
        | (n, c) <- zip [0 ..] parts
        ]
      certDat =
        Constr
          0
          [ B (hash28 0x66)
          , B txId
          , I fieldIdx
          , B (blake preimage)
          , I (toInteger (BS.length preimage))
          , List (B . blake <$> parts)
          ]
      certRef =
        TxInInfo
          (refAt 0x40 0)
          ( TxOut
              (scriptAddress pol)
              (value 2_000_000 [(cs pol, tn "MIDGARD_FIELD_PREIMAGE_CERT", 1)])
              (inline certDat)
              Nothing
          )
   in (certRef : chunkRefs, certifiedC 0 [1 .. toInteger (length chunkRefs)])

-- Independent NativeScriptEval hop simulator ----------------------------------

data EvalSnap = EvalSnap
  { esTotLen :: Integer
  , esCur :: Integer
  , esStack :: [FrameM]
  , esPend :: Maybe Bool
  }

data HopPlan = HopPlan
  { hpIn :: EvalSnap
  , hpOut :: EvalSnap
  , hpChunks :: [Data]
  , hpFrames :: [Data]
  , hpSigners :: [Data]
  , hpBudget :: Integer
  }

snapRoot :: EvalSnap -> ByteString
snapRoot s = case s.esStack of
  [] -> ""
  (f : _) -> hashFrameM f

snapDepth :: EvalSnap -> Integer
snapDepth s = toInteger (length s.esStack)

relinkFrames :: [FrameM] -> [FrameM] -> [FrameM]
relinkFrames [] carried = carried
relinkFrames (f : rest) carried =
  let below = relinkFrames rest carried
      belowRoot = case below of
        [] -> ""
        (b : _) -> hashFrameM b
   in f {fmTail = belowRoot} : below

readCborArg :: ByteString -> Int -> (Integer, Int)
readCborArg bs off =
  let ai = BS.index bs off `mod` 32
   in case ai of
        _ | ai < 24 -> (toInteger ai, off + 1)
        24 -> (toInteger (BS.index bs (off + 1)), off + 2)
        25 -> (toInteger (BS.index bs (off + 1)) * 256 + toInteger (BS.index bs (off + 2)), off + 3)
        26 -> (foldl (\acc i -> acc * 256 + toInteger (BS.index bs (off + 1 + i))) 0 [0 .. 3], off + 5)
        _ -> error ("readCborArg: unsupported ai " <> show ai)

headerPayOff :: ByteString -> Integer
headerPayOff item =
  let (_, payOff) = readCborArg item 2
   in toInteger payOff

evalContainer :: Integer -> Integer -> Integer -> Integer -> Bool
evalContainer kind cnt valid req = case kind of
  1 -> valid == cnt
  2 -> valid > 0
  3 -> valid >= req
  _ -> error ("evalContainer: bad kind " <> show kind)

-- | Simulate one @step_05@ hop, producing exact chunks, carried frames, and signer proofs.
simHop :: Integer -> ByteString -> Integer -> Integer -> [ByteString] -> EvalSnap -> Integer -> HopPlan
simHop itemIdx item vStart vEnd signers snap0 budget =
  let totLen = if snap0.esCur == 0 then toInteger (BS.length item) else snap0.esTotLen
      startCur = if snap0.esCur == 0 then headerPayOff item else snap0.esCur
      (endCur, endPend, endStack, usedCarried, usedKeys, mLo, mHi) =
        go budget startCur snap0.esPend [] snap0.esStack [] [] Nothing Nothing
      chunkIdxs =
        if snap0.esCur == 0
          then
            let hi = maybe 1 id mHi
             in [0 .. fromInteger ((hi - 1) `div` 4095)]
          else case (mLo, mHi) of
            (Just lo, Just hi) -> [fromInteger (lo `div` 4095) .. fromInteger ((hi - 1) `div` 4095)]
            _ -> []
   in HopPlan
        { hpIn = snap0
        , hpOut = EvalSnap totLen endCur endStack endPend
        , hpChunks = chunkProofAny 6 itemIdx item <$> chunkIdxs
        , hpFrames = frameDataM <$> usedCarried
        , hpSigners = signerProofM signers <$> usedKeys
        , hpBudget = budget
        }
  where
    go 0 cur pend local carried usedF usedK mLo mHi =
      (cur, pend, relinkFrames local carried, reverse usedF, reverse usedK, mLo, mHi)
    go remB cur (Just v) local carried usedF usedK mLo mHi =
      case (local, carried) of
        ([], []) -> (cur, Just v, [], reverse usedF, reverse usedK, mLo, mHi)
        (fr : restL, _) ->
          let valid' = if v then fr.fmValid + 1 else fr.fmValid
           in if fr.fmRemaining == 1
                then go (remB - 1) cur (Just (evalContainer fr.fmKind fr.fmCount valid' fr.fmRequired)) restL carried usedF usedK mLo mHi
                else go (remB - 1) cur Nothing (fr {fmRemaining = fr.fmRemaining - 1, fmValid = valid'} : restL) carried usedF usedK mLo mHi
        ([], fr : restC) ->
          let valid' = if v then fr.fmValid + 1 else fr.fmValid
           in if fr.fmRemaining == 1
                then go (remB - 1) cur (Just (evalContainer fr.fmKind fr.fmCount valid' fr.fmRequired)) [] restC (fr : usedF) usedK mLo mHi
                else go (remB - 1) cur Nothing [fr {fmRemaining = fr.fmRemaining - 1, fmValid = valid'}] restC (fr : usedF) usedK mLo mHi
    go remB cur Nothing local carried usedF usedK mLo mHi =
      let off = fromInteger cur
          tag = BS.index item (off + 1)
          p = off + 2
          upd nextOff =
            ( Just (maybe cur (min cur) mLo)
            , Just (maybe nextOff (max nextOff) mHi)
            )
       in case tag of
            0 ->
              let kh = BS.take 28 (BS.drop (p + 2) item)
                  nextOff = toInteger (p + 30)
                  (lo', hi') = upd nextOff
               in go (remB - 1) nextOff (Just (kh `elem` signers)) local carried usedF (kh : usedK) lo' hi'
            4 ->
              let (slot, nOff) = readCborArg item p
                  nextOff = toInteger nOff
                  (lo', hi') = upd nextOff
               in go (remB - 1) nextOff (Just (vStart >= 0 && slot <= vStart)) local carried usedF usedK lo' hi'
            5 ->
              let (slot, nOff) = readCborArg item p
                  nextOff = toInteger nOff
                  (lo', hi') = upd nextOff
               in go (remB - 1) nextOff (Just (vEnd >= 0 && vEnd <= slot)) local carried usedF usedK lo' hi'
            1 -> stepCont 1 0 p remB cur local carried usedF usedK mLo mHi
            2 -> stepCont 2 0 p remB cur local carried usedF usedK mLo mHi
            3 ->
              let (req, afterReq) = readCborArg item p
               in stepCont 3 req afterReq remB cur local carried usedF usedK mLo mHi
            _ -> error ("simHop: unknown tag " <> show tag)
    stepCont kind req p remB cur local carried usedF usedK mLo mHi =
      let (cnt, nOff) = readCborArg item p
          nextOff = toInteger nOff
          lo' = Just (maybe cur (min cur) mLo)
          hi' = Just (maybe nextOff (max nextOff) mHi)
       in if cnt == 0
            then
              let res = case kind of
                    1 -> True
                    2 -> False
                    3 -> req == 0
                    _ -> False
               in go (remB - 1) nextOff (Just res) local carried usedF usedK lo' hi'
            else
              let fr = FrameM "" kind cnt cnt 0 req
               in go (remB - 1) nextOff Nothing (fr : local) carried usedF usedK lo' hi'

-- State builders --------------------------------------------------------------

step02StateD :: Data -> ByteString -> ByteString -> Integer -> Integer -> ByteString -> Bool -> ByteString -> Data
step02StateD subj tid wsHash vs ve gHash gComp sChk =
  Constr 0 [subj, B tid, B wsHash, I vs, I ve, B gHash, boolD gComp, B sChk]

step03StateD :: Data -> ByteString -> ByteString -> ByteString -> Integer -> Integer -> Integer -> Integer -> Data
step03StateD subj tid wsHash itemComm idx payLen vs ve =
  Constr 0 [subj, B tid, B wsHash, B itemComm, I idx, I payLen, I vs, I ve]

step04StateD :: Data -> ByteString -> ByteString -> ByteString -> Integer -> Integer -> ByteString -> ByteString -> Integer -> Data -> Data
step04StateD subj tid wsHash itemComm vs ve sigChk prevSig cnt peaks =
  Constr 0 [subj, B tid, B wsHash, B itemComm, I vs, I ve, B sigChk, B prevSig, I cnt, peaks]

step05StateD :: Data -> ByteString -> ByteString -> Integer -> Integer -> Integer -> Data -> EvalSnap -> Data
step05StateD subj tid itemComm vs ve cnt peaks snap =
  Constr
    0
    [ subj
    , B tid
    , B itemComm
    , I vs
    , I ve
    , I cnt
    , peaks
    , I snap.esTotLen
    , I snap.esCur
    , B (snapRoot snap)
    , I (snapDepth snap)
    , case snap.esPend of
        Nothing -> none
        Just p -> some (boolD p)
    ]

initialSnap :: EvalSnap
initialSnap = EvalSnap 0 0 [] Nothing

mkContTx :: ByteString -> ByteString -> Data -> Data -> Tx
mkContTx dest name inSt outSt =
  emptyTx
    { inputs = [threadIn name (stepDatum (some inSt))]
    , outputs = [nextOut dest name (stepDatum (some outSt))]
    , signatories = [prover]
    }

-- Step 01 (differential against Aiken, unchanged) -----------------------------

step01Tests :: Ledger -> TestTree
step01Tests ledger =
  let title :: Text
      title = "fraud_proofs/native_script_invalid/step_01.main"
      psFor = step1Params
      ps = psFor threadCs

      tf = mkTxFixture baseBody {bStart = 100, bEnd = 500}
      txPhasRoot = singleLeafRoot tf.tfTxId tf.tfNormalSource
      accHdr = headerDataFor txPhasRoot 1 emptyRoot 0 1_500 0 0
      accName = threadNameFor cat4 accHdr
      accOut = step02StateD (acceptedSubject tf.tfTxId) tf.tfTxId tf.tfWitnessSetHash 100 500 "" False ""
      (accTx, accIncl) = acceptedBlockTx cat4 accHdr tf txPhasRoot none accOut
      accRed = Constr 1 [Constr 0 [acceptedSourceArg accIncl]]
      accRedTrail = Constr 1 [Constr 0 [acceptedSourceArg accIncl, I 99]]

      keyD = Constr 0 [B (bytes 32 0x19), I 0]
      srcKey = serialise keyD
      reason13 = Constr witnessNativeScriptFalseTag [I 0]
      leaf13 = forcedLeaf tf (Just reason13)
      (fPhas13, fMemb13) = forcedMembership keyD leaf13
      fHdr13 = headerDataFor emptyRoot 0 fPhas13 1 1_500 0 0
      fOut13 = step02StateD (forcedSubject tf.tfTxId srcKey (Just reason13)) tf.tfTxId tf.tfWitnessSetHash 100 500 "" False ""
      (fTx13, fSrc13) = forcedContinueTx cat4 fHdr13 fMemb13 none fOut13

      leafValid = forcedLeaf tf Nothing
      (fPhasV, fMembV) = forcedMembership keyD leafValid
      fHdrV = headerDataFor emptyRoot 0 fPhasV 1 1_500 0 0
      fOutV = step02StateD (forcedSubject tf.tfTxId srcKey Nothing) tf.tfTxId tf.tfWitnessSetHash 100 500 "" False ""
      (fTxV, fSrcV) = forcedContinueTx cat4 fHdrV fMembV none fOutV

      reason10 = Constr 10 [I 0]
      leaf10 = forcedLeaf tf (Just reason10)
      (fPhas10, fMemb10) = forcedMembership keyD leaf10
      fHdr10 = headerDataFor emptyRoot 0 fPhas10 1 1_500 0 0
      fOut10 = step02StateD (forcedSubject tf.tfTxId srcKey (Just reason10)) tf.tfTxId tf.tfWitnessSetHash 100 500 "" False ""
      (fTx10, fSrc10) = forcedContinueTx cat4 fHdr10 fMemb10 none fOut10

      (accPriorTx, accPriorIncl) = acceptedBlockTx cat4 accHdr tf txPhasRoot (some (I 0)) accOut
      (fPriorTx, fPriorSrc) = forcedContinueTx cat4 fHdr13 fMemb13 (some (I 0)) fOut13

      spCases =
        [ spend ps "AcceptedSource: binds tx and validity bounds -> step_02" Accept accTx accRed
        , spend ps "AcceptedSource: rejects non-None prior state" Reject accPriorTx (Constr 1 [Constr 0 [acceptedSourceArg accPriorIncl]])
        , spend ps "ForcedSource: WitnessNativeScriptFalse (tag 13) -> step_02" Accept fTx13 (Constr 1 [Constr 0 [fSrc13]])
        , spend ps "ForcedSource: accepts ForcedTxValid (Dir A) -> step_02" Accept fTxV (Constr 1 [Constr 0 [fSrcV]])
        , spend ps "ForcedSource: rejects wrong rejection reason (tag 10)" Reject fTx10 (Constr 1 [Constr 0 [fSrc10]])
        , spend ps "ForcedSource: rejects non-None prior state" Reject fPriorTx (Constr 1 [Constr 0 [fPriorSrc]])
        , spend ps "D1: trailing field on step_01 Args" d1Trailing accTx accRedTrail
        ]
          <> cancelCases psFor accName none
          <> continueCases "AcceptedSource" ps threadCs accName accTx (acceptedContinueRed tf txPhasRoot (\s -> Constr 1 [Constr 0 [s]]))
   in testGroup
        (Text.unpack title)
        [ differentialPort ledger (title <> ".spend") spCases
        , differentialPort ledger (title <> ".else") (purposeCases ps)
        ]

-- Step 02 (upgraded: writes BoundedItem commitment + idx + payLen) ------------

step02Tests :: TestTree
step02Tests =
  let title :: Text
      title = "fraud_proofs/native_script_invalid/step_02.main"
      psFor th = [B scanHash, B (symbolBytes th), B certPolicy]
      ps = psFor threadCs

      pay0 = sigPayload validVkeyHash
      pay1 = sigPayload otherVkeyHash
      s0 = wrapNative pay0
      s1 = wrapNative pay1
      wits = [s0, s1, plutusV3Item]
      tf = mkTxFixture baseBody {bScriptWits = wits, bStart = 100, bEnd = 500}
      hdr = headerDataFor emptyRoot 0 emptyRoot 0 1_500 0 0
      name = threadNameFor cat4 hdr
      f6 = tf.tfFields !! 6
      f6Comm = blake f6
      f6Len = toInteger (BS.length f6)
      openN = witnessOpening tf.tfCompactNormal tf.tfWitnessSetData (inlineC f6)
      openF = witnessOpening tf.tfCompactForced tf.tfWitnessSetData (inlineC f6)

      accSubj = acceptedSubject tf.tfTxId
      inInit = step02StateD accSubj tf.tfTxId tf.tfWitnessSetHash 100 500 "" False ""
      outSel0 = step03StateD accSubj tf.tfTxId tf.tfWitnessSetHash (itemCommM 0 s0) 0 (toInteger (BS.length pay0)) 100 500
      outSel1 = step03StateD accSubj tf.tfTxId tf.tfWitnessSetHash (itemCommM 1 s1) 1 (toInteger (BS.length pay1)) 100 500

      txSel0 = mkContTx scanHash name inInit outSel0
      redSel0 = Constr 1 [Constr 0 [I 0, I 0, I 0, openN]]

      -- Grammar certification: 3 items
      off0 = 1
      off1 = off0 + toInteger (BS.length (encItem s0))
      off3 = f6Len
      gChk1 = gramCheckpointBytes tf.tfTxId 6 f6Comm f6Len 3 1 off1
      gHash1 = gramCheckpointHash gChk1
      gChk3 = gramCheckpointBytes tf.tfTxId 6 f6Comm f6Len 3 3 off3
      gHash3 = gramCheckpointHash gChk3

      stGram1 = step02StateD accSubj tf.tfTxId tf.tfWitnessSetHash 100 500 gHash1 False ""
      stGramDone = step02StateD accSubj tf.tfTxId tf.tfWitnessSetHash 100 500 gHash3 True ""
      txCertStart = mkContTx ownScript name inInit stGram1
      txCertFinish = mkContTx ownScript name stGram1 stGramDone

      -- Certified script walk: skip 1 -> select idx=1
      wChk1 = walkCheckpointBytes tf.tfTxId 6 f6Len 3 1 off1
      wHash1 = walkCheckpointHash wChk1
      stWalk1 = step02StateD accSubj tf.tfTxId tf.tfWitnessSetHash 100 500 gHash3 True wHash1
      txWalkSkip = mkContTx ownScript name stGramDone stWalk1
      txWalkSel = mkContTx scanHash name stWalk1 outSel1

      -- Tier 3 (>16 KB) 19,210-byte native script certified & selected via FieldPreimageCertificate
      pay19k = allPayload (replicate 600 (sigPayload (hash28 0x10)))
      item19k = wrapNative pay19k
      tf19k = mkTxFixture baseBody {bScriptWits = [item19k], bStart = 100, bEnd = 500}
      f6Big = tf19k.tfFields !! 6
      f6BigLen = toInteger (BS.length f6Big)
      (refs19k, carr19k) = tier3RefsFor certPolicy tf19k.tfTxId 6 f6Big
      open19k = witnessOpening tf19k.tfCompactNormal tf19k.tfWitnessSetData carr19k
      subj19k = acceptedSubject tf19k.tfTxId
      gChkBig = gramCheckpointBytes tf19k.tfTxId 6 (blake f6Big) f6BigLen 1 1 f6BigLen
      gHashBig = gramCheckpointHash gChkBig
      in19kInit = step02StateD subj19k tf19k.tfTxId tf19k.tfWitnessSetHash 100 500 "" False ""
      st19kCert = step02StateD subj19k tf19k.tfTxId tf19k.tfWitnessSetHash 100 500 gHashBig True ""
      out19kSel = step03StateD subj19k tf19k.tfTxId tf19k.tfWitnessSetHash (itemCommM 0 item19k) 0 (toInteger (BS.length pay19k)) 100 500
      tx19kCert = (mkContTx ownScript name in19kInit st19kCert) {referenceInputs = refs19k}
      tx19kSel = (mkContTx scanHash name st19kCert out19kSel) {referenceInputs = refs19k}

      -- Tier 3 max-size 32,764 B (3 Tier-3 chunks, 32,760 B item = 8 full BoundedItem chunks)
      pay32k = allPayload (replicate 1023 (sigPayload (hash28 0x10)) <> [allPayload [afterPayload 1_000_000_000_000]])
      item32k = wrapNative pay32k
      tf32k = mkTxFixture baseBody {bScriptWits = [item32k], bStart = 100, bEnd = 500}
      f6Max = tf32k.tfFields !! 6
      f6MaxLen = toInteger (BS.length f6Max)
      (refs32k, carr32k) = tier3RefsFor certPolicy tf32k.tfTxId 6 f6Max
      open32k = witnessOpening tf32k.tfCompactNormal tf32k.tfWitnessSetData carr32k
      subj32k = acceptedSubject tf32k.tfTxId
      gChkMax = gramCheckpointBytes tf32k.tfTxId 6 (blake f6Max) f6MaxLen 1 1 f6MaxLen
      gHashMax = gramCheckpointHash gChkMax
      in32kInit = step02StateD subj32k tf32k.tfTxId tf32k.tfWitnessSetHash 100 500 "" False ""
      st32kCert = step02StateD subj32k tf32k.tfTxId tf32k.tfWitnessSetHash 100 500 gHashMax True ""
      out32kSel = step03StateD subj32k tf32k.tfTxId tf32k.tfWitnessSetHash (itemCommM 0 item32k) 0 (toInteger (BS.length pay32k)) 100 500
      tx32kCert = (mkContTx ownScript name in32kInit st32kCert) {referenceInputs = refs32k}
      tx32kSel = (mkContTx scanHash name st32kCert out32kSel) {referenceInputs = refs32k}

      -- Dir A ForcedTxValid (direction = 0, source_kind = 1, reason = None)
      fSubjValidA = forcedSubject tf.tfTxId "\x81" Nothing
      inValidA = step02StateD fSubjValidA tf.tfTxId tf.tfWitnessSetHash 100 500 "" False ""
      outValidASel0 = step03StateD fSubjValidA tf.tfTxId tf.tfWitnessSetHash (itemCommM 0 s0) 0 (toInteger (BS.length pay0)) 100 500
      txValidASel0 = mkContTx scanHash name inValidA outValidASel0
      txValidAPlutusAbs = mkContTx scanHash name inValidA (step03StateD fSubjValidA tf.tfTxId tf.tfWitnessSetHash "" 0 0 100 500)

      -- Dir B Plutus V3 script at idx=2 routes to absent state ("", 0, 0)
      fSubjPlutus = forcedSubject tf.tfTxId "\x81" (Just (Constr witnessNativeScriptFalseTag [I 2]))
      inPlutusB = step02StateD fSubjPlutus tf.tfTxId tf.tfWitnessSetHash 100 500 "" False ""
      outPlutusAbsB = step03StateD fSubjPlutus tf.tfTxId tf.tfWitnessSetHash "" 0 0 100 500
      txPlutusAbsB = mkContTx scanHash name inPlutusB outPlutusAbsB
      txPlutusNonEmptyB = mkContTx scanHash name inPlutusB (step03StateD fSubjPlutus tf.tfTxId tf.tfWitnessSetHash (itemCommM 2 plutusV3Item) 2 4 100 500)
      txPlutusAbsA = mkContTx scanHash name inInit (step03StateD accSubj tf.tfTxId tf.tfWitnessSetHash "" 0 0 100 500)

      -- SelectAbsentScript (Direction B) -> writes ("", 0, 0)
      fSubjNeg = forcedSubject tf.tfTxId "\x81" (Just (Constr witnessNativeScriptFalseTag [I (-1)]))
      inAbsNeg = step02StateD fSubjNeg tf.tfTxId tf.tfWitnessSetHash 100 500 "" False ""
      outAbsNeg = step03StateD fSubjNeg tf.tfTxId tf.tfWitnessSetHash "" 0 0 100 500
      txAbsNeg = mkContTx scanHash name inAbsNeg outAbsNeg

      fSubjOob = forcedSubject tf.tfTxId "\x81" (Just (Constr witnessNativeScriptFalseTag [I 3]))
      inAbsOob = step02StateD fSubjOob tf.tfTxId tf.tfWitnessSetHash 100 500 "" False ""
      outAbsOob = step03StateD fSubjOob tf.tfTxId tf.tfWitnessSetHash "" 0 0 100 500
      txAbsOob = mkContTx scanHash name inAbsOob outAbsOob

      inAbsOobCert = step02StateD fSubjOob tf.tfTxId tf.tfWitnessSetHash 100 500 gHash3 True ""
      txAbsOobCert = mkContTx scanHash name inAbsOobCert outAbsOob

      fSubjIn = forcedSubject tf.tfTxId "\x81" (Just (Constr witnessNativeScriptFalseTag [I 1]))
      inAbsBad = step02StateD fSubjIn tf.tfTxId tf.tfWitnessSetHash 100 500 "" False ""
      outAbsBad = step03StateD fSubjIn tf.tfTxId tf.tfWitnessSetHash "" 0 0 100 500
      txAbsBad = mkContTx scanHash name inAbsBad outAbsBad

      spCases =
        [ spend ps "Args: selects native script at idx=0 -> BoundedItem comm + idx + payLen" Accept txSel0 redSel0
        , spend ps "Args: rejects wrong payLen in step_03 output datum" Reject (mkContTx scanHash name inInit (step03StateD accSubj tf.tfTxId tf.tfWitnessSetHash (itemCommM 0 s0) 0 999 100 500)) redSel0
        , spend ps "Args: rejects Plutus V3 script at idx=2" Reject (mkContTx scanHash name inInit (step03StateD accSubj tf.tfTxId tf.tfWitnessSetHash (itemCommM 2 plutusV3Item) 2 4 100 500)) (Constr 1 [Constr 0 [I 0, I 0, I 2, openN]])
        , spend ps "Args: Dir A Plutus V3 script at idx=2 with absent state rejected" Reject txPlutusAbsA (Constr 1 [Constr 0 [I 0, I 0, I 2, openN]])
        , spend ps "Args: Dir A ForcedTxValid selects native script at idx=0 -> step_03" Accept txValidASel0 (Constr 1 [Constr 0 [I 0, I 0, I 0, openF]])
        , spend ps "Args: Dir A ForcedTxValid rejects normal compact opening" Reject txValidASel0 (Constr 1 [Constr 0 [I 0, I 0, I 0, openN]])
        , spend ps "Args: Dir A ForcedTxValid Plutus V3 script at idx=2 with absent state rejected" Reject txValidAPlutusAbs (Constr 1 [Constr 0 [I 0, I 0, I 2, openF]])
        , spend ps "Args: Dir B Plutus V3 script at idx=2 routes to absent state (\"\", 0, 0)" Accept txPlutusAbsB (Constr 1 [Constr 0 [I 0, I 0, I 2, openF]])
        , spend ps "Args: Dir B Plutus V3 script at idx=2 rejects non-empty itemComm" Reject txPlutusNonEmptyB (Constr 1 [Constr 0 [I 0, I 0, I 2, openF]])
        , spend ps "Args: rejects non-empty grammar_checkpoint_hash" Reject (mkContTx scanHash name stGram1 outSel0) redSel0
        , spend ps "CertifyScriptField: starts grammar certification (budget=1)" Accept txCertStart (Constr 1 [Constr 1 [I 0, I 0, openN, B "", I 1]])
        , spend ps "CertifyScriptField: resumes to grammar_complete=True (budget=2)" Accept txCertFinish (Constr 1 [Constr 1 [I 0, I 0, openN, B gChk1, I 2]])
        , spend ps "SelectCertifiedScript: skips 1 item and self-loops" Accept txWalkSkip (Constr 1 [Constr 2 [I 0, I 0, I 1, openN, B gChk3, B "", I 1]])
        , spend ps "SelectCertifiedScript: resumes walk and selects idx=1 -> step_03" Accept txWalkSel (Constr 1 [Constr 2 [I 0, I 0, I 1, openN, B gChk3, B wChk1, I 1]])
        , spend ps "Tier 3 (>16 KB): CertifyScriptField certifies 19,210 B native script" Accept tx19kCert (Constr 1 [Constr 1 [I 0, I 0, open19k, B "", I 1]])
        , spend ps "Tier 3 (>16 KB): SelectCertifiedScript emits BoundedItem comm + payLen=19,205" Accept tx19kSel (Constr 1 [Constr 2 [I 0, I 0, I 0, open19k, B gChkBig, B "", I 1]])
        , spend ps "Tier 3 (max 32,764 B / 3 chunks): CertifyScriptField certifies 32,760 B script" Accept tx32kCert (Constr 1 [Constr 1 [I 0, I 0, open32k, B "", I 1]])
        , spend ps "Tier 3 (max 32,764 B / 8 BoundedItem chunks): SelectCertifiedScript emits comm" Accept tx32kSel (Constr 1 [Constr 2 [I 0, I 0, I 0, open32k, B gChkMax, B "", I 1]])
        , spend ps "SelectAbsentScript: Dir B negative idx=-1 succeeds -> (\"\", 0, 0)" Accept txAbsNeg (Constr 1 [Constr 3 [I 0, I 0, I (-1), openF, B ""]])
        , spend ps "SelectAbsentScript: Dir B idx=3 uncertified -> absent state" Accept txAbsOob (Constr 1 [Constr 3 [I 0, I 0, I 3, openF, B ""]])
        , spend ps "SelectAbsentScript: Dir B idx=3 certified -> absent state" Accept txAbsOobCert (Constr 1 [Constr 3 [I 0, I 0, I 3, openF, B gChk3]])
        , spend ps "SelectAbsentScript: Dir B in-range idx=1 rejected" Reject txAbsBad (Constr 1 [Constr 3 [I 0, I 0, I 1, openF, B ""]])
        , spend ps "D1: trailing field on step_02 Args" d1Trailing txSel0 (Constr 1 [Constr 0 [I 0, I 0, I 0, openN, I 99]])
        ]
          <> cancelCases psFor name (some inInit)
          <> continueCases
            "Args"
            ps
            threadCs
            name
            txSel0
            (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress scanHash) tx) in Constr 1 [Constr 0 [I i, I o, I 0, openN]])
   in testGroup
        (Text.unpack title)
        [ plutarchPort (title <> ".spend") spCases
        , plutarchPort (title <> ".else") (purposeCases ps)
        , assertFitsL1 (title <> ".spend") (spend ps "Tier 3 (>16 KB) SelectCertifiedScript" Accept tx19kSel (Constr 1 [Constr 2 [I 0, I 0, I 0, open19k, B gChkBig, B "", I 1]]))
        , assertFitsL1 (title <> ".spend") (spend ps "Tier 3 (max 32,764 B / 3 chunks) CertifyScriptField" Accept tx32kCert (Constr 1 [Constr 1 [I 0, I 0, open32k, B "", I 1]]))
        , assertFitsL1 (title <> ".spend") (spend ps "Tier 3 (max 32,764 B / 8 BoundedItem chunks) SelectCertifiedScript" Accept tx32kSel (Constr 1 [Constr 2 [I 0, I 0, I 0, open32k, B gChkMax, B "", I 1]]))
        ]

-- Step 03 (upgraded: Direct checks BoundedItem; StartStaged drops scriptCbor) -

step03Tests :: TestTree
step03Tests =
  let title :: Text
      title = "fraud_proofs/native_script_invalid/step_03.main"
      psFor th = [B scanHash, B (symbolBytes th), B (symbolBytes roles.proofPolicy), toData roles.proofAddress, B certPolicy]
      ps = psFor roles.threadPolicy

      payUnsat = sigPayload otherVkeyHash
      paySat = sigPayload validVkeyHash
      payAfter = afterPayload 200
      payBefore = beforePayload 50
      payMalformed = "\x82\x09\x00"
      scrUnsat = wrapNative payUnsat
      scrSat = wrapNative paySat
      scrAfter = wrapNative payAfter
      scrBefore = wrapNative payBefore
      scrMalformed = wrapNative payMalformed

      -- Large script (> 1,024 B): 32-key multisig (1,027 B payload) and >16 KB (19,205 B payload)
      pay32 = allPayload [sigPayload (hash28 (fromIntegral i)) | i <- [1 :: Int .. 32]]
      scr32 = wrapNative pay32
      pay19k = allPayload (replicate 600 (sigPayload (hash28 0x10)))
      scr19k = wrapNative pay19k

      tfValid = mkTxFixture baseBody
      tfBadSig = mkTxFixture baseBody {bAddrWits = [witnessItem validVkey badSig]}
      tfTwoWits =
        mkTxFixture
          baseBody
            { bAddrWits =
                if validVkeyHash < otherVkeyHash
                  then [witnessItem validVkey validSig, witnessItem otherVkey badSig]
                  else [witnessItem otherVkey badSig, witnessItem validVkey validSig]
            }

      -- 29 distinct sorted address witnesses (> directSignerLimit = 28)
      vks29 = sortOn blake224 [BS.cons (fromIntegral i) (BS.replicate 31 0xab) | i <- [1 :: Int .. 29]]
      tf29Wits = mkTxFixture baseBody {bAddrWits = [witnessItem vk badSig | vk <- vks29]}
      f7_29 = tf29Wits.tfFields !! 7
      k0_29 = blake224 (head vks29)
      -- 29 items -> array header is 2 bytes (`98 1d`), then 103 bytes per item
      wc1_29 = walkCheckpointBytes tf29Wits.tfTxId 7 (toInteger (BS.length f7_29)) 29 1 (2 + 103)

      hdr = headerDataFor emptyRoot 0 emptyRoot 0 1_500 0 0
      name = threadNameFor cat4 hdr
      openN tf = witnessOpening tf.tfCompactNormal tf.tfWitnessSetData (inlineC (tf.tfFields !! 7))
      openF tf = witnessOpening tf.tfCompactForced tf.tfWitnessSetData (inlineC (tf.tfFields !! 7))

      accSubj tf = acceptedSubject tf.tfTxId
      fSubjValidA tf = forcedSubject tf.tfTxId "\x81" Nothing
      fSubj tf = forcedSubject tf.tfTxId "\x81" (Just (Constr witnessNativeScriptFalseTag [I 0]))

      mkDirFinRed i o pr scr openD = Constr 1 [Constr 0 [I i, I o, I pr, B scr, openD]]
      runDirFin label expect st scr openD =
        let tx = finalizeBaseTx name (some st) []
         in spend ps label expect tx (mkDirFinRed (inputAt tx) (outputAtAddr roles.proofAddress tx) (redeemerAt tx (Minting roles.proofPolicy)) scr openD)

      mkSt3 subj tf idx scr pay vs ve =
        step03StateD subj tf.tfTxId tf.tfWitnessSetHash (itemCommM idx scr) idx (toInteger (BS.length pay)) vs ve

      stDirAUnsat = mkSt3 (accSubj tfValid) tfValid 0 scrUnsat payUnsat 100 500
      stDirASat = mkSt3 (accSubj tfValid) tfValid 0 scrSat paySat 100 500
      stDirAAfter = mkSt3 (accSubj tfValid) tfValid 0 scrAfter payAfter 100 500
      stDirABefore = mkSt3 (accSubj tfValid) tfValid 0 scrBefore payBefore 100 500
      stDirAMalf = mkSt3 (accSubj tfValid) tfValid 0 scrMalformed payMalformed 100 500
      stDirABig = mkSt3 (accSubj tfValid) tfValid 0 scr32 pay32 100 500
      stDirAWrongIdx = step03StateD (accSubj tfValid) tfValid.tfTxId tfValid.tfWitnessSetHash (itemCommM 0 scrUnsat) 1 (toInteger (BS.length payUnsat)) 100 500

      stDirBSat = mkSt3 (fSubj tfValid) tfValid 0 scrSat paySat (-1) (-1)
      stDirBBadSig = mkSt3 (fSubj tfBadSig) tfBadSig 0 scrSat paySat (-1) (-1)
      stDirAForcedUnsat = mkSt3 (fSubjValidA tfValid) tfValid 0 scrUnsat payUnsat 100 500
      stDirAForcedSat = mkSt3 (fSubjValidA tfValid) tfValid 0 scrSat paySat 100 500

      -- AbsentFinalize
      stAbsB = step03StateD (fSubj tfValid) tfValid.tfTxId tfValid.tfWitnessSetHash "" 0 0 (-1) (-1)
      stAbsA = step03StateD (accSubj tfValid) tfValid.tfTxId tfValid.tfWitnessSetHash "" 0 0 (-1) (-1)
      runAbsFin label expect st =
        let tx = finalizeBaseTx name (some st) []
         in spend ps label expect tx (Constr 1 [Constr 2 [I (inputAt tx), I (outputAtAddr roles.proofAddress tx), I (redeemerAt tx (Minting roles.proofPolicy))]])

      -- StartStaged (NO scriptCbor in redeemer!):
      -- (a) payLen = 1,027 > 1,024 with 2 signers
      f7Two = tfTwoWits.tfFields !! 7
      firstKey = min validVkeyHash otherVkeyHash
      wc1 = walkCheckpointBytes tfTwoWits.tfTxId 7 (toInteger (BS.length f7Two)) 2 1 (1 + 103)
      comm32 = itemCommM 0 scr32
      stStart32In = mkSt3 (accSubj tfTwoWits) tfTwoWits 0 scr32 pay32 (-1) (-1)
      stStart32Out =
        step04StateD (accSubj tfTwoWits) tfTwoWits.tfTxId tfTwoWits.tfWitnessSetHash comm32 (-1) (-1) (walkCheckpointHash wc1) firstKey 1 (peaksDataM (buildSignerPeaksM [firstKey]))
      txStart32 = mkContTx scanHash name stStart32In stStart32Out
      redStart32 = Constr 1 [Constr 1 [I 0, I 0, openN tfTwoWits, I 1]]

      -- (b) payLen = 19,205 (>16 KB!) with 2 signers — NO scriptCbor needed!
      comm19k = itemCommM 0 scr19k
      stStart19kIn = mkSt3 (accSubj tfTwoWits) tfTwoWits 0 scr19k pay19k (-1) (-1)
      stStart19kOut =
        step04StateD (accSubj tfTwoWits) tfTwoWits.tfTxId tfTwoWits.tfWitnessSetHash comm19k (-1) (-1) (walkCheckpointHash wc1) firstKey 1 (peaksDataM (buildSignerPeaksM [firstKey]))
      txStart19k = mkContTx scanHash name stStart19kIn stStart19kOut

      -- (c) Small script (32 B) with 29 signers (> 28) -> StartStaged allowed!
      commUnsat = itemCommM 0 scrUnsat
      stStart29In = mkSt3 (accSubj tf29Wits) tf29Wits 0 scrUnsat payUnsat (-1) (-1)
      stStart29Out =
        step04StateD (accSubj tf29Wits) tf29Wits.tfTxId tf29Wits.tfWitnessSetHash commUnsat (-1) (-1) (walkCheckpointHash wc1_29) k0_29 1 (peaksDataM (buildSignerPeaksM [k0_29]))
      txStart29 = mkContTx scanHash name stStart29In stStart29Out
      redStart29 = Constr 1 [Constr 1 [I 0, I 0, openN tf29Wits, I 1]]

      -- (d) Allowed (no lockout): small script + <= 28 signers can enter staged evaluation
      stSmallStartIn = mkSt3 (accSubj tfTwoWits) tfTwoWits 0 scrUnsat payUnsat (-1) (-1)
      stSmallStartOut =
        step04StateD (accSubj tfTwoWits) tfTwoWits.tfTxId tfTwoWits.tfWitnessSetHash commUnsat (-1) (-1) (walkCheckpointHash wc1) firstKey 1 (peaksDataM (buildSignerPeaksM [firstKey]))
      txSmallStart = mkContTx scanHash name stSmallStartIn stSmallStartOut

      -- (d2) 330-deep nested all(...) (1,022 B <= 1,024 B) with 2 signers enters staged evaluation
      payDeep330 = nestedAllPayload 330 (sigPayload validVkeyHash)
      scrDeep330 = wrapNative payDeep330
      commDeep330 = itemCommM 0 scrDeep330
      stStartDeepIn = mkSt3 (accSubj tfTwoWits) tfTwoWits 0 scrDeep330 payDeep330 (-1) (-1)
      stStartDeepOut =
        step04StateD (accSubj tfTwoWits) tfTwoWits.tfTxId tfTwoWits.tfWitnessSetHash commDeep330 (-1) (-1) (walkCheckpointHash wc1) firstKey 1 (peaksDataM (buildSignerPeaksM [firstKey]))
      txStartDeep = mkContTx scanHash name stStartDeepIn stStartDeepOut

      -- (d3) Worst-case Dir B DirectFinalize: 28 witnesses (27 forged + 1 valid) + 31-sig all (996 B <= 1,024 B)
      vks27 = [BS.cons (fromIntegral i) (BS.replicate 31 0xcd) | i <- [1 :: Int .. 27]]
      tf28DirB = mkTxFixture baseBody {bAddrWits = [witnessItem vk badSig | vk <- vks27] <> [witnessItem validVkey validSig]}
      pay31Sat = allPayload (replicate 31 (sigPayload validVkeyHash))
      scr31Sat = wrapNative pay31Sat
      stDirBWorst = mkSt3 (fSubj tf28DirB) tf28DirB 0 scr31Sat pay31Sat (-1) (-1)
      dirBWorstCase = runDirFin "DirectFinalize (Dir B worst-case): 28 Ed25519 checks + 31-sig 996 B script" Accept stDirBWorst scr31Sat (openF tf28DirB)

      -- (e) Rejected: absent script (itemComm == "") even with 29 signers
      stAbs29In = step03StateD (accSubj tf29Wits) tf29Wits.tfTxId tf29Wits.tfWitnessSetHash "" 0 0 (-1) (-1)
      stAbs29Out =
        step04StateD (accSubj tf29Wits) tf29Wits.tfTxId tf29Wits.tfWitnessSetHash "" (-1) (-1) (walkCheckpointHash wc1_29) k0_29 1 (peaksDataM (buildSignerPeaksM [k0_29]))
      txAbs29 = mkContTx scanHash name stAbs29In stAbs29Out

      baseFinTx = finalizeBaseTx name (some stDirAUnsat) []
      baseFinRedTrail = Constr 1 [Constr 0 [I (inputAt baseFinTx), I (outputAtAddr roles.proofAddress baseFinTx), I (redeemerAt baseFinTx (Minting roles.proofPolicy)), B scrUnsat, openN tfValid, I 99]]
      sibFinTx = baseFinTx {inputs = baseFinTx.inputs <> [TxInInfo (refAt 0x44 2) (threadOut ownScript name (stepDatum (some stDirAUnsat)))]}
      sibFinRed = mkDirFinRed (inputAt sibFinTx) (outputAtAddr roles.proofAddress sibFinTx) (redeemerAt sibFinTx (Minting roles.proofPolicy)) scrUnsat (openN tfValid)

      spCases =
        [ runDirFin "DirectFinalize (Dir A): unsatisfied sig script convicts" Accept stDirAUnsat scrUnsat (openN tfValid)
        , runDirFin "DirectFinalize (Dir A ForcedTxValid): unsatisfied sig script convicts" Accept stDirAForcedUnsat scrUnsat (openF tfValid)
        , runDirFin "DirectFinalize (Dir A ForcedTxValid): satisfied sig script refused" Reject stDirAForcedSat scrSat (openF tfValid)
        , runDirFin "DirectFinalize (Dir A): satisfied sig script refused" Reject stDirASat scrSat (openN tfValid)
        , runDirFin "DirectFinalize (Dir A): unsatisfied After timelock convicts" Accept stDirAAfter scrAfter (openN tfValid)
        , runDirFin "DirectFinalize (Dir A): unsatisfied Before timelock convicts" Accept stDirABefore scrBefore (openN tfValid)
        , runDirFin "DirectFinalize (Dir A): malformed script refused" Reject stDirAMalf scrMalformed (openN tfValid)
        , runDirFin "DirectFinalize (Dir A): >1,024 B script refused" Reject stDirABig scr32 (openN tfValid)
        , runDirFin "DirectFinalize (Dir A): wrong scriptIdx in BoundedItem commitment refused" Reject stDirAWrongIdx scrUnsat (openN tfValid)
        , runDirFin "DirectFinalize (Dir B): valid Ed25519 sig satisfies script -> convicts" Accept stDirBSat scrSat (openF tfValid)
        , runDirFin "DirectFinalize (Dir B): invalid Ed25519 sig ignored -> refused" Reject stDirBBadSig scrSat (openF tfBadSig)
        , runAbsFin "AbsentFinalize (Dir B): empty itemComm convicts" Accept stAbsB
        , runAbsFin "AbsentFinalize (Dir A): empty itemComm refused" Reject stAbsA
        , runAbsFin "AbsentFinalize (Dir B): non-empty itemComm refused" Reject stDirBSat
        , spend ps "StartStaged (no scriptCbor): 1,027 B script advances to step_04" Accept txStart32 redStart32
        , spend ps "StartStaged (no scriptCbor): >16 KB (19,205 B) script advances to step_04" Accept txStart19k redStart32
        , spend ps "StartStaged (no scriptCbor): small script with 29 (>28) signers advances to step_04" Accept txStart29 redStart29
        , spend ps "StartStaged: allows small script with <=28 signers (no lockout)" Accept txSmallStart redStart32
        , spend ps "StartStaged: allows 330-deep all(...) (1,022 B <= 1,024 B) with <=28 signers" Accept txStartDeep redStart32
        , dirBWorstCase
        , spend ps "StartStaged: rejects empty itemComm (absent script) even with 29 signers" Reject txAbs29 redStart29
        , spend ps "StartStaged: rejects budget=0" Reject txStart32 (Constr 1 [Constr 1 [I 0, I 0, openN tfTwoWits, I 0]])
        , spend ps "StartStaged: rejects budget=17 (>16)" Reject txStart32 (Constr 1 [Constr 1 [I 0, I 0, openN tfTwoWits, I 17]])
        , spend ps "D1: trailing field on DirectFinalize" d1Trailing baseFinTx baseFinRedTrail
        , spend ps "D2: sibling thread input on DirectFinalize refused" d2Sibling sibFinTx sibFinRed
        ]
          <> cancelCases psFor name (some stDirAUnsat)
          <> finalizeChecks ps name (some stDirAUnsat) [] (\i o pr -> mkDirFinRed i o pr scrUnsat (openN tfValid))
          <> continueCases
            "StartStaged"
            ps
            roles.threadPolicy
            name
            txStart32
            (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress scanHash) tx) in Constr 1 [Constr 1 [I i, I o, openN tfTwoWits, I 1]])
   in testGroup
        (Text.unpack title)
        [ plutarchPort (title <> ".spend") spCases
        , plutarchPort (title <> ".else") (purposeCases ps)
        , testGroup
            "L1 ExUnits budget assertions"
            [ assertFitsL1 (title <> ".spend") (spend ps "StartStaged 330-deep all(...) (1,022 B)" Accept txStartDeep redStart32)
            , assertFitsL1 (title <> ".spend") dirBWorstCase
            ]
        ]

-- Step 04 (upgraded: emits 12-field NativeScriptEval initial state to step_05)

step04Tests :: TestTree
step04Tests =
  let title :: Text
      title = "fraud_proofs/native_script_invalid/step_04.main"
      psFor th = [B terminalHash, B (symbolBytes th), B certPolicy]
      ps = psFor threadCs

      (k1, w1, k2, w2) =
        if validVkeyHash < otherVkeyHash
          then (validVkeyHash, witnessItem validVkey validSig, otherVkeyHash, witnessItem otherVkey badSig)
          else (otherVkeyHash, witnessItem otherVkey badSig, validVkeyHash, witnessItem validVkey validSig)
      tf = mkTxFixture baseBody {bAddrWits = [w1, w2, w2]}
      hdr = headerDataFor emptyRoot 0 emptyRoot 0 1_500 0 0
      name = threadNameFor cat4 hdr
      f7 = tf.tfFields !! 7
      f7Len = toInteger (BS.length f7)
      openN = witnessOpening tf.tfCompactNormal tf.tfWitnessSetData (inlineC f7)
      accSubj = acceptedSubject tf.tfTxId
      itemComm = bytes 32 0x91

      wc1 = walkCheckpointBytes tf.tfTxId 7 f7Len 3 1 (1 + 103)
      wc2 = walkCheckpointBytes tf.tfTxId 7 f7Len 3 2 (1 + 206)
      wc3 = walkCheckpointBytes tf.tfTxId 7 f7Len 3 3 (1 + 309)

      peaks1 = peaksDataM (buildSignerPeaksM [k1])
      peaks12 = peaksDataM (buildSignerPeaksM [k1, k2])

      st1 = step04StateD accSubj tf.tfTxId tf.tfWitnessSetHash itemComm (-1) (-1) (walkCheckpointHash wc1) k1 1 peaks1
      st2 = step04StateD accSubj tf.tfTxId tf.tfWitnessSetHash itemComm (-1) (-1) (walkCheckpointHash wc2) k2 2 peaks12
      st3 = step04StateD accSubj tf.tfTxId tf.tfWitnessSetHash itemComm (-1) (-1) (walkCheckpointHash wc3) k2 2 peaks12
      st5 = step05StateD accSubj tf.tfTxId itemComm (-1) (-1) 2 peaks12 initialSnap

      txRes = mkContTx ownScript name st1 st2
      redRes = Constr 1 [Constr 0 [I 0, I 0, openN, B wc1, I 1]]

      txFinDup = mkContTx terminalHash name st2 st5
      redFinDup = Constr 1 [Constr 1 [I 0, I 0, openN, B wc2, I 1]]

      txFinZero = mkContTx terminalHash name st3 st5
      redFinZero = Constr 1 [Constr 1 [I 0, I 0, openN, B wc3, I 0]]

      tfDesc = mkTxFixture baseBody {bAddrWits = [w2, w1]}
      f7D = tfDesc.tfFields !! 7
      openD = witnessOpening tfDesc.tfCompactNormal tfDesc.tfWitnessSetData (inlineC f7D)
      wc1D = walkCheckpointBytes tfDesc.tfTxId 7 (toInteger (BS.length f7D)) 2 1 (1 + 103)
      st1D = step04StateD (acceptedSubject tfDesc.tfTxId) tfDesc.tfTxId tfDesc.tfWitnessSetHash itemComm (-1) (-1) (walkCheckpointHash wc1D) k2 1 (peaksDataM (buildSignerPeaksM [k2]))
      txDesc = mkContTx terminalHash name st1D st5

      spCases =
        [ spend ps "ResumeSignerScan: processes 1 signer and self-loops" Accept txRes redRes
        , spend ps "ResumeSignerScan: rejects budget=0" Reject txRes (Constr 1 [Constr 0 [I 0, I 0, openN, B wc1, I 0]])
        , spend ps "ResumeSignerScan: rejects when walk completes" Reject (mkContTx ownScript name st2 st3) (Constr 1 [Constr 0 [I 0, I 0, openN, B wc2, I 1]])
        , spend ps "FinalizeSignerScan: deduplicates signer and emits 12-field step_05 state" Accept txFinDup redFinDup
        , spend ps "FinalizeSignerScan: budget=0 when already complete advances to step_05" Accept txFinZero redFinZero
        , spend ps "FinalizeSignerScan: rejects incomplete walk" Reject (mkContTx terminalHash name st1 st5) (Constr 1 [Constr 1 [I 0, I 0, openN, B wc1, I 1]])
        , spend ps "rejects descending signer hash order" Reject txDesc (Constr 1 [Constr 1 [I 0, I 0, openD, B wc1D, I 1]])
        , spend ps "D1: trailing field on FinalizeSignerScan" d1Trailing txFinDup (Constr 1 [Constr 1 [I 0, I 0, openN, B wc2, I 1, I 99]])
        ]
          <> cancelCases psFor name (some st1)
          <> continueCases
            "FinalizeSignerScan"
            ps
            threadCs
            name
            txFinDup
            (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress terminalHash) tx) in Constr 1 [Constr 1 [I i, I o, openN, B wc2, I 1]])
   in testGroup
        (Text.unpack title)
        [ plutarchPort (title <> ".spend") spCases
        , plutarchPort (title <> ".else") (purposeCases ps)
        ]

-- Step 05 (upgraded: NativeScriptEval + ChunkProofV1, 32 KB / 16k nodes/depth)

step05Tests :: TestTree
step05Tests =
  let title :: Text
      title = "fraud_proofs/native_script_invalid/step_05.main"
      psFor th = [B (symbolBytes th), B (symbolBytes roles.proofPolicy), toData roles.proofAddress]
      ps = psFor roles.threadPolicy

      tf = mkTxFixture baseBody
      hdr = headerDataFor emptyRoot 0 emptyRoot 0 1_500 0 0
      name = threadNameFor cat4 hdr
      accSubj = acceptedSubject tf.tfTxId
      fSubj = forcedSubject tf.tfTxId "\x81" (Just (Constr witnessNativeScriptFalseTag [I 0]))
      subjOf :: Integer -> Data
      subjOf dir = if dir == 1 then fSubj else accSubj

      -- Helper to build Continue (arm 0) and Finalize (arm 1) transactions from a HopPlan
      mkStep05Cont dir itemComm vs ve signers hop =
        let cnt = toInteger (length signers)
            pks = peaksDataM (buildSignerPeaksM signers)
            inSt = step05StateD (subjOf dir) tf.tfTxId itemComm vs ve cnt pks hop.hpIn
            outSt = step05StateD (subjOf dir) tf.tfTxId itemComm vs ve cnt pks hop.hpOut
            tx = mkContTx ownScript name inSt outSt
            red = Constr 1 [Constr 0 [I 0, I 0, List hop.hpChunks, List hop.hpFrames, List hop.hpSigners, I hop.hpBudget]]
         in (tx, red)

      mkStep05Fin dir itemComm vs ve signers hop =
        let cnt = toInteger (length signers)
            pks = peaksDataM (buildSignerPeaksM signers)
            inSt = step05StateD (subjOf dir) tf.tfTxId itemComm vs ve cnt pks hop.hpIn
            tx = finalizeBaseTx name (some inSt) []
            red =
              Constr
                1
                [ Constr
                    1
                    [ I (inputAt tx)
                    , I (outputAtAddr roles.proofAddress tx)
                    , I (redeemerAt tx (Minting roles.proofPolicy))
                    , List hop.hpChunks
                    , List hop.hpFrames
                    , List hop.hpSigners
                    , I hop.hpBudget
                    ]
                ]
         in (tx, red)

      -- 1. Signer-proof matrix over {kB, kD}
      kA = hash28 0x10
      kB = hash28 0x20
      kC = hash28 0x30
      kD = hash28 0x40
      kE = hash28 0x50
      sigBD = [kB, kD]

      finSingle label expect dir signers scr =
        let comm = itemCommM 0 scr
            hop = simHop 0 scr (-1) (-1) signers initialSnap 4
            (tx, red) = mkStep05Fin dir comm (-1) (-1) signers hop
         in spend ps label expect tx red

      scrA = wrapNative (sigPayload kA)
      scrB = wrapNative (sigPayload kB)
      scrC = wrapNative (sigPayload kC)
      scrE = wrapNative (sigPayload kE)

      -- Negative signer proof checks
      commA = itemCommM 0 scrA
      hopA = simHop 0 scrA (-1) (-1) sigBD initialSnap 4
      (txABase, _) = mkStep05Fin 0 commA (-1) (-1) sigBD hopA
      redANoProof = Constr 1 [Constr 1 [I (inputAt txABase), I (outputAtAddr roles.proofAddress txABase), I (redeemerAt txABase (Minting roles.proofPolicy)), List hopA.hpChunks, List [], List [Constr 0 []], I 4]]
      redAMissingQ = Constr 1 [Constr 1 [I (inputAt txABase), I (outputAtAddr roles.proofAddress txABase), I (redeemerAt txABase (Minting roles.proofPolicy)), List hopA.hpChunks, List [], List [], I 4]]
      redABudget0 = Constr 1 [Constr 1 [I (inputAt txABase), I (outputAtAddr roles.proofAddress txABase), I (redeemerAt txABase (Minting roles.proofPolicy)), List hopA.hpChunks, List [], List hopA.hpSigners, I 0]]
      redATrail = Constr 1 [Constr 1 [I (inputAt txABase), I (outputAtAddr roles.proofAddress txABase), I (redeemerAt txABase (Minting roles.proofPolicy)), List hopA.hpChunks, List [], List hopA.hpSigners, I 4, I 99]]
      sibFinTx = txABase {inputs = txABase.inputs <> [TxInInfo (refAt 0x44 2) (threadOut ownScript name (stepDatum (some (step05StateD accSubj tf.tfTxId commA (-1) (-1) 2 (peaksDataM (buildSignerPeaksM sigBD)) initialSnap))))]}
      sibFinRed = Constr 1 [Constr 1 [I (inputAt sibFinTx), I (outputAtAddr roles.proofAddress sibFinTx), I (redeemerAt sibFinTx (Minting roles.proofPolicy)), List hopA.hpChunks, List [], List hopA.hpSigners, I 4]]

      -- 2. 32-key multisig: All [Sig k_1 .. Sig k_32] (33 nodes, 1,027 B — crashed Aiken at node 33!)
      ks32 = [hash28 (fromIntegral i) | i <- [1 :: Int .. 32]]
      ks31 = take 31 ks32
      item32 = wrapNative (allPayload (sigPayload <$> ks32))
      comm32 = itemCommM 0 item32
      -- Dir A (31 signers -> False convicts across 2 hops)
      hop32A1 = simHop 0 item32 (-1) (-1) ks31 initialSnap 35
      hop32A2 = simHop 0 item32 (-1) (-1) ks31 hop32A1.hpOut 35
      (tx32A1, red32A1) = mkStep05Cont 0 comm32 (-1) (-1) ks31 hop32A1
      (tx32A2, red32A2) = mkStep05Fin 0 comm32 (-1) (-1) ks31 hop32A2
      -- Dir B (32 signers -> True convicts across 2 hops)
      hop32B1 = simHop 0 item32 (-1) (-1) ks32 initialSnap 35
      hop32B2 = simHop 0 item32 (-1) (-1) ks32 hop32B1.hpOut 35
      (tx32B1, red32B1) = mkStep05Cont 1 comm32 (-1) (-1) ks32 hop32B1
      (tx32B2, red32B2) = mkStep05Fin 1 comm32 (-1) (-1) ks32 hop32B2
      -- Dir A with all 32 signers -> True refused
      (tx32ASat, red32ASat) = mkStep05Fin 0 comm32 (-1) (-1) ks32 hop32B2

      -- Tampered frame & D1 extra field on carried frame in hop32A2
      forgedFrame32 = case hop32A1.hpOut.esStack of
        (fr : _) -> frameDataM fr {fmValid = 99}
        [] -> error "expected carried frame on hop32A1"
      extraFrame32 = case hop32A1.hpOut.esStack of
        (fr : _) -> frameDataExtraM fr
        [] -> error "expected carried frame on hop32A1"
      red32ForgedFr = Constr 1 [Constr 1 [I (inputAt tx32A2), I (outputAtAddr roles.proofAddress tx32A2), I (redeemerAt tx32A2 (Minting roles.proofPolicy)), List hop32A2.hpChunks, List [forgedFrame32], List hop32A2.hpSigners, I hop32A2.hpBudget]]
      red32ExtraFr = Constr 1 [Constr 1 [I (inputAt tx32A2), I (outputAtAddr roles.proofAddress tx32A2), I (redeemerAt tx32A2 (Minting roles.proofPolicy)), List hop32A2.hpChunks, List [extraFrame32], List hop32A2.hpSigners, I hop32A2.hpBudget]]

      -- Premature Finalize on hop32A1 (still unfinished!) & redundant Continue on hop32A2 (already finished!)
      (tx32PremFin, red32PremFin) = mkStep05Fin 0 comm32 (-1) (-1) ks31 hop32A1
      (tx32DoneCont, red32DoneCont) = mkStep05Cont 0 comm32 (-1) (-1) ks31 hop32A2
      tx32WrongDest = mkContTx scanHash name (step05StateD accSubj tf.tfTxId comm32 (-1) (-1) 31 (peaksDataM (buildSignerPeaksM ks31)) hop32A1.hpIn) (step05StateD accSubj tf.tfTxId comm32 (-1) (-1) 31 (peaksDataM (buildSignerPeaksM ks31)) hop32A1.hpOut)

      -- 3. Depth-20 nested native script (exceeded Aiken depth-16 cap!) across 3 hops (hop 3 uses chunks = []!)
      itemD20A = wrapNative (nestedAllPayload 20 (sigPayload kA))
      commD20A = itemCommM 0 itemD20A
      hopD20A1 = simHop 0 itemD20A (-1) (-1) sigBD initialSnap 15
      hopD20A2 = simHop 0 itemD20A (-1) (-1) sigBD hopD20A1.hpOut 15
      hopD20A3 = simHop 0 itemD20A (-1) (-1) sigBD hopD20A2.hpOut 15
      (txD20A1, redD20A1) = mkStep05Cont 0 commD20A (-1) (-1) sigBD hopD20A1
      (txD20A2, redD20A2) = mkStep05Cont 0 commD20A (-1) (-1) sigBD hopD20A2
      (txD20A3, redD20A3) = mkStep05Fin 0 commD20A (-1) (-1) sigBD hopD20A3

      itemD20B = wrapNative (nestedAllPayload 20 (sigPayload kB))
      commD20B = itemCommM 0 itemD20B
      hopD20B1 = simHop 0 itemD20B (-1) (-1) sigBD initialSnap 15
      hopD20B2 = simHop 0 itemD20B (-1) (-1) sigBD hopD20B1.hpOut 15
      hopD20B3 = simHop 0 itemD20B (-1) (-1) sigBD hopD20B2.hpOut 15
      (txD20B1, redD20B1) = mkStep05Cont 1 commD20B (-1) (-1) sigBD hopD20B1
      (txD20B2, redD20B2) = mkStep05Cont 1 commD20B (-1) (-1) sigBD hopD20B2
      (txD20B3, redD20B3) = mkStep05Fin 1 commD20B (-1) (-1) sigBD hopD20B3

      -- 4. Multi-chunk >16,384 B native script (19,210 B, 600 sigs, 5× 4,095 B ChunkProofV1 chunks!)
      item19k = wrapNative (allPayload (replicate 600 (sigPayload kA)))
      comm19k = itemCommM 0 item19k
      -- (a) Chunk 0 open (cur=0 -> 650, 1 chunk)
      hop19kOpen = simHop 0 item19k (-1) (-1) [] initialSnap 41
      (tx19kOpen, red19kOpen) = mkStep05Cont 0 comm19k (-1) (-1) [] hop19kOpen
      -- (b) Chunk 0+1 boundary-straddling hop: child 127 spans [4074..4106) across 4,095!
      snapBeforeBoundary = EvalSnap 19210 4074 [FrameM "" 1 600 473 0 0] Nothing
      hop19kCross = simHop 0 item19k (-1) (-1) [] snapBeforeBoundary 6
      (tx19kCross, red19kCross) = mkStep05Cont 0 comm19k (-1) (-1) [] hop19kCross
      -- (c) Mid-script single-chunk hop wholly inside Chunk 2 (child 256 at offset 8,202)
      snapChunk2 = EvalSnap 19210 8202 [FrameM "" 1 600 344 0 0] Nothing
      hop19kMid = simHop 0 item19k (-1) (-1) [] snapChunk2 6
      (tx19kMid, red19kMid) = mkStep05Cont 0 comm19k (-1) (-1) [] hop19kMid
      -- (d) Final Chunk 4 hop (children 598..599 at 19,146..19,210 == totLen -> Finalize Dir A!)
      snapTail = EvalSnap 19210 19146 [FrameM "" 1 600 2 0 0] Nothing
      hop19kFin = simHop 0 item19k (-1) (-1) [] snapTail 6
      (tx19kFin, red19kFin) = mkStep05Fin 0 comm19k (-1) (-1) [] hop19kFin
      -- (e) Negative: non-contiguous chunks [cp 0, cp 2] rejected on cross-boundary hop
      red19kBadChunks =
        Constr
          1
          [ Constr
              0
              [ I 0
              , I 0
              , List [chunkProofAny 6 0 item19k 0, chunkProofAny 6 0 item19k 2]
              , List hop19kCross.hpFrames
              , List hop19kCross.hpSigners
              , I hop19kCross.hpBudget
              ]
          ]
      -- (f) Negative: trailing bytes after root script rejected on Finalize
      badTrailItem = wrapNative (sigPayload kA <> "\x00")
      badTrailComm = itemCommM 0 badTrailItem
      badTrailHop = simHop 0 badTrailItem (-1) (-1) [] initialSnap 4
      (txBadTrail, redBadTrail) = mkStep05Fin 0 badTrailComm (-1) (-1) [] badTrailHop

      spCases =
        [ finSingle "Finalize (Dir A): SignerBelowFirstProof -> False convicts" Accept 0 sigBD scrA
        , finSingle "Finalize (Dir A): SignerBetweenProof -> False convicts" Accept 0 sigBD scrC
        , finSingle "Finalize (Dir A): SignerAboveLastProof -> False convicts" Accept 0 sigBD scrE
        , finSingle "Finalize (Dir A): EmptySignerSetProof -> False convicts" Accept 0 [] scrA
        , finSingle "Finalize (Dir B): SignerMembershipProof -> True convicts" Accept 1 sigBD scrB
        , finSingle "Finalize (Dir A): SignerMembershipProof -> True refused" Reject 0 sigBD scrB
        , spend ps "Finalize: NoSignerSetProof (tag 0) refused" Reject txABase redANoProof
        , spend ps "Finalize: missing signer query refused" Reject txABase redAMissingQ
        , spend ps "Finalize: budget <= 0 refused" Reject txABase redABudget0
        , spend ps "Finalize: trailing bytes past root script refused" Reject txBadTrail redBadTrail
        , spend ps "32-key multisig (Dir A, 33 nodes, 1,027 B): hop 1 Continue" Accept tx32A1 red32A1
        , spend ps "32-key multisig (Dir A, 33 nodes, 1,027 B): hop 2 Finalize -> False convicts" Accept tx32A2 red32A2
        , spend ps "32-key multisig (Dir B, 33 nodes, 1,027 B): hop 1 Continue" Accept tx32B1 red32B1
        , spend ps "32-key multisig (Dir B, 33 nodes, 1,027 B): hop 2 Finalize -> True convicts" Accept tx32B2 red32B2
        , spend ps "32-key multisig (Dir A, all 32 present): Finalize -> True refused" Reject tx32ASat red32ASat
        , spend ps "32-key multisig: rejects forged carried NativeScriptFrameV1" Reject tx32A2 red32ForgedFr
        , spend ps "32-key multisig: D1 extra field on NativeScriptFrameV1 accepted" (ShapeOnly "D1: extra field on NativeScriptFrameV1 is unread; phashFrameV1 commits the six canonical fields") tx32A2 red32ExtraFr
        , spend ps "32-key multisig: rejects premature Finalize while depth > 0" Reject tx32PremFin red32PremFin
        , spend ps "32-key multisig: rejects Continue once evaluation completes" Reject tx32DoneCont red32DoneCont
        , spend ps "32-key multisig: Continue output at wrong script rejected" Reject tx32WrongDest red32A1
        , spend ps "Depth-20 nested (Dir A): hop 1 Continue (pushes 15 frames)" Accept txD20A1 redD20A1
        , spend ps "Depth-20 nested (Dir A): hop 2 Continue (reaches depth 20, evals leaf)" Accept txD20A2 redD20A2
        , spend ps "Depth-20 nested (Dir A): hop 3 Finalize (chunks=[], unwinds 11 carried frames) convicts" Accept txD20A3 redD20A3
        , spend ps "Depth-20 nested (Dir B): hop 1 Continue" Accept txD20B1 redD20B1
        , spend ps "Depth-20 nested (Dir B): hop 2 Continue" Accept txD20B2 redD20B2
        , spend ps "Depth-20 nested (Dir B): hop 3 Finalize (chunks=[]) convicts" Accept txD20B3 redD20B3
        , spend ps ">16 KB (19,210 B, 5 chunks): hop chunk 0 open + 20 sigs" Accept tx19kOpen red19kOpen
        , spend ps ">16 KB (19,210 B, 5 chunks): hop chunks [0,1] straddling byte 4,095 boundary" Accept tx19kCross red19kCross
        , spend ps ">16 KB (19,210 B, 5 chunks): hop single chunk [2] mid-script" Accept tx19kMid red19kMid
        , spend ps ">16 KB (19,210 B, 5 chunks): hop chunk [4] tail -> Finalize Dir A convicts" Accept tx19kFin red19kFin
        , spend ps ">16 KB (19,210 B, 5 chunks): rejects non-contiguous chunks [0,2]" Reject tx19kCross red19kBadChunks
        , spend ps "D1: trailing field on Finalize" d1Trailing txABase redATrail
        , spend ps "D2: sibling thread input on Finalize refused" d2Sibling sibFinTx sibFinRed
        ]
          <> cancelCases psFor name (some (step05StateD accSubj tf.tfTxId commA (-1) (-1) 2 (peaksDataM (buildSignerPeaksM sigBD)) initialSnap))
          <> finalizeChecks
            ps
            name
            (some (step05StateD accSubj tf.tfTxId commA (-1) (-1) 2 (peaksDataM (buildSignerPeaksM sigBD)) initialSnap))
            []
            (\i o pr -> Constr 1 [Constr 1 [I i, I o, I pr, List hopA.hpChunks, List [], List hopA.hpSigners, I 4]])
          <> filter
            (\c -> not ("this step's script" `isInfixOf` c.name))
            ( continueCases
                "Continue"
                ps
                roles.threadPolicy
                name
                tx32A1
                (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress ownScript) tx) in Constr 1 [Constr 0 [I i, I o, List hop32A1.hpChunks, List hop32A1.hpFrames, List hop32A1.hpSigners, I hop32A1.hpBudget]])
            )

      l1BudgetChecks =
        [ assertFitsL1 (title <> ".spend") (spend ps "32-key multisig Dir A hop 1" Accept tx32A1 red32A1)
        , assertFitsL1 (title <> ".spend") (spend ps "32-key multisig Dir A hop 2" Accept tx32A2 red32A2)
        , assertFitsL1 (title <> ".spend") (spend ps "Depth-20 Dir A hop 3 unwind" Accept txD20A3 redD20A3)
        , assertFitsL1 (title <> ".spend") (spend ps ">16 KB chunk 0 open" Accept tx19kOpen red19kOpen)
        , assertFitsL1 (title <> ".spend") (spend ps ">16 KB chunk [0,1] boundary straddle" Accept tx19kCross red19kCross)
        , assertFitsL1 (title <> ".spend") (spend ps ">16 KB chunk [4] Finalize" Accept tx19kFin red19kFin)
        ]
   in testGroup
        (Text.unpack title)
        [ plutarchPort (title <> ".spend") spCases
        , plutarchPort (title <> ".else") (purposeCases ps)
        , testGroup "L1 ExUnits budget assertions" l1BudgetChecks
        ]

-- Suite -----------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "native_script_invalid (P075+P076 + 7b upgrade)"
    [ step01Tests ledger
    , step02Tests
    , step03Tests
    , step04Tests
    , step05Tests
    ]
