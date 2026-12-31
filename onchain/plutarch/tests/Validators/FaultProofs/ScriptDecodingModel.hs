{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Pure Haskell reference model & shared fixtures for P071
(@witness_script_decoding@) and P072 (@output_reference_script_decoding@).
-}
module Validators.FaultProofs.ScriptDecodingModel (
  -- * Script-decode policy & refs
  decodePolicy,
  decodeRecRef,
  decodeRecordRefIn,

  -- * CBOR & hashing helpers
  cborUintM,
  cborIntM,
  cborBytesM,
  cborHeadM,
  mintItemM,
  boundedItemCommM,
  boundedItemChunkProofM,

  -- * MMR, signer proofs & NativeScriptEval snapshots
  peaksDataM,
  chunkProofAny,
  buildSignerPeaksM,
  signerProofM,
  sigPayload,
  allPayload,
  wrapNative,
  EvalSnap (..),
  HopPlan (..),
  snapRoot,
  relinkFrames,

  -- * Versioned script items & outputs
  sigNativePayload,
  sigNativeItem,
  allNestedPayload,
  allNestedNativeItem,
  malformedHeaderItem,
  emptyNativeItem,
  badNativePayloadItem,
  plutusV3Payload,
  plutusV3Item,
  plainOutputBytes,
  scriptedOutputBytes,

  -- * NativeScript structure control & frame models
  StructCtrlM (..),
  encodeStructCtrlM,
  initialStructCtrlM,
  FrameM (..),
  hashFrameM,
  frameDataM,

  -- * WitnessScriptDecoding state models
  wsBoundData,
  wsStateData,

  -- * OutputReferenceScriptDecoding state models
  orsdBoundData,
  orsdScanStateData,
  orsdInitialCtrlData,
  orsdCtrlData,
  orsdOutputStateData,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (elemIndex)
import Data.Word (Word8)
import Kernels.LoProof1Model (boundedItemCommitmentM, hashChunkM)
import Kernels.NativeTxSupport (be, blake)
import PlutusLedgerApi.V3 (
  Data (..),
  TxInInfo (..),
  TxOut (..),
  TxOutRef,
 )
import Testing.Tx (inline, value)
import Validators.FaultProofs.StepCases (bytes, refAt)
import Validators.FaultProofs.SubjectFixture (
  blake224,
  cs,
  hash28,
  outputItem,
  scriptAddress,
  serialise,
  tn,
 )

-- Script-decode policy & record reference input -------------------------------

decodePolicy :: ByteString
decodePolicy = hash28 0x7b

decodeRecRef :: TxOutRef
decodeRecRef = refAt 0x48 0

{- | Reference input carrying a @ScriptDecodeRecordV1@ under 'decodePolicy':
@Nothing@ builds @Decoded { script_hash, language, program_version = 1,
term_root = 32B, phase2_class = 0 }@ (tag 0); @Just cls@ builds
@Refused { script_hash, language, class = cls, bit_offset = 0 }@ (tag 1).
-}
decodeRecordRefIn :: Word8 -> ByteString -> Maybe Integer -> TxInInfo
decodeRecordRefIn langByte payload mRefusedClass =
  let sh = blake224 (BS.cons langByte payload)
      recData = case mRefusedClass of
        Nothing -> Constr 0 [B sh, I (fromIntegral langByte), I 1, B (bytes 32 0xaa), I 0]
        Just cls -> Constr 1 [B sh, I (fromIntegral langByte), I cls, I 0]
   in TxInInfo decodeRecRef $
        TxOut
          (scriptAddress decodePolicy)
          (value 2_000_000 [(cs decodePolicy, tn sh, 1)])
          (inline recData)
          Nothing

-- CBOR & hashing helpers ------------------------------------------------------

cborUintM :: Integer -> ByteString
cborUintM n
  | n < 0 = error "cborUintM negative"
  | n < 24 = BS.singleton (fromInteger n)
  | n < 256 = BS.pack [0x18, fromInteger n]
  | n < 65_536 = "\x19" <> be 2 n
  | n < 4_294_967_296 = "\x1a" <> be 4 n
  | n < 18_446_744_073_709_551_616 = "\x1b" <> be 8 n
  | otherwise = serialise (I n)

cborIntM :: Integer -> ByteString
cborIntM n
  | n >= 0 = cborUintM n
  | otherwise = serialise (I n)

cborBytesM :: ByteString -> ByteString
cborBytesM bs =
  let l = toInteger (BS.length bs)
      hd
        | l < 24 = BS.singleton (fromInteger (0x40 + l))
        | l < 256 = BS.pack [0x58, fromInteger l]
        | l < 65_536 = "\x59" <> be 2 l
        | otherwise = "\x5a" <> be 4 l
   in hd <> bs

cborHeadM :: Word8 -> Integer -> ByteString
cborHeadM major n
  | n < 24 = BS.singleton (major * 32 + fromInteger n)
  | n < 256 = BS.pack [major * 32 + 24, fromInteger n]
  | n < 65_536 = BS.singleton (major * 32 + 25) <> be 2 n
  | otherwise = BS.singleton (major * 32 + 26) <> be 4 n

mintItemM :: ByteString -> [(ByteString, Integer)] -> ByteString
mintItemM pol entries =
  "\x82\x58\x1c"
    <> pol
    <> cborHeadM 5 (toInteger (length entries))
    <> mconcat [cborBytesM nm <> cborIntM qty | (nm, qty) <- entries]

encodeVerdictSubjectM :: Data -> ByteString
encodeVerdictSubjectM (Constr 0 [I 1, I dir, I kind, B tid, B srcKey, reasonOpt]) =
  case (kind, dir, reasonOpt) of
    (0, 0, Constr 1 []) ->
      "\x86\x01\x00\x00\x58\x20" <> tid <> "\x40\x80"
    (1, 0, Constr 1 []) ->
      "\x86\x01\x00\x01\x58\x20" <> tid <> cborBytesM srcKey <> "\x80"
    (1, 1, Constr 0 [r]) ->
      "\x86\x01\x01\x01\x58\x20" <> tid <> cborBytesM srcKey <> "\x81" <> serialise r
    _ -> error "encodeVerdictSubjectM: non-canonical subject"
encodeVerdictSubjectM other = error ("encodeVerdictSubjectM: " <> show other)

-- Bounded-item commitment & chunk proof model ---------------------------------

chunkBytesM :: Int
chunkBytesM = 4_095

splitChunksM :: ByteString -> [ByteString]
splitChunksM bs
  | BS.null bs = [""]
  | otherwise = go bs
  where
    go s
      | BS.null s = []
      | otherwise = let (h, t) = BS.splitAt chunkBytesM s in h : go t

chunkHashM :: Integer -> Integer -> Integer -> ByteString -> ByteString
chunkHashM fieldIdx itemIdx chunkIdx chunk =
  blake ("MidgardBoundedItemChunkV1\x85\x01" <> cborUintM fieldIdx <> cborUintM itemIdx <> cborUintM chunkIdx <> cborBytesM chunk)

branchHashM :: ByteString -> ByteString -> ByteString
branchHashM l r = blake ("MidgardValidationMerkleBranchV1" <> l <> r)

buildPeaksM :: [ByteString] -> [(Integer, ByteString)]
buildPeaksM = foldl addLeaf []
  where
    addLeaf peaks h = merge (0, h) peaks
    merge (ht, r) ((ht', l) : rest) | ht == ht' = merge (ht + 1, branchHashM l r) rest
    merge p ps = p : ps

frontierCommitmentM :: Integer -> [(Integer, ByteString)] -> ByteString
frontierCommitmentM cnt peaks =
  let ordPeaks = reverse peaks
      encPeak (ht, r) = "\x82" <> cborUintM ht <> "\x58\x20" <> r
      arrHd = BS.singleton (fromIntegral (0x80 + length ordPeaks))
   in blake ("MidgardValidationMerkleFrontierV1" <> cborUintM cnt <> arrHd <> mconcat (encPeak <$> ordPeaks))

boundedItemCommM :: Integer -> Integer -> ByteString -> ByteString
boundedItemCommM fieldIdx itemIdx item =
  let chunks = splitChunksM item
      leaves = [chunkHashM fieldIdx itemIdx i c | (i, c) <- zip [0 ..] chunks]
      peaks = buildPeaksM leaves
      fRoot = frontierCommitmentM (toInteger (length chunks)) peaks
   in blake ("MidgardBoundedItemCommitmentV1\x85\x01" <> cborUintM fieldIdx <> cborUintM itemIdx <> cborUintM (toInteger (BS.length item)) <> "\x58\x20" <> fRoot)

-- | Build @ChunkProofV1@ for 1-chunk or 2-chunk items (sufficient for all tests here).
boundedItemChunkProofM :: Integer -> Integer -> ByteString -> Integer -> Data
boundedItemChunkProofM fieldIdx itemIdx item chunkIdx =
  let chunks = splitChunksM item
      leaves = [chunkHashM fieldIdx itemIdx i c | (i, c) <- zip [0 ..] chunks]
      peaks = buildPeaksM leaves
      ordPeaks = reverse peaks
      frontierD = List [Constr 0 [I ht, B r] | (ht, r) <- ordPeaks]
      siblings = case (length chunks, chunkIdx) of
        (1, 0) -> []
        (2, 0) -> [B (leaves !! 1)]
        (2, 1) -> [B (leaves !! 0)]
        _ -> error "boundedItemChunkProofM: only 1 or 2 chunks supported"
   in Constr
        0
        [ I 1
        , I fieldIdx
        , I itemIdx
        , I (toInteger (BS.length item))
        , I chunkIdx
        , B (chunks !! fromInteger chunkIdx)
        , frontierD
        , List siblings
        ]

outputChunkHashesM :: ByteString -> [ByteString]
outputChunkHashesM bs
  | BS.null bs = []
  | otherwise = blake <$> splitChunksM bs

-- Versioned script items & outputs --------------------------------------------

-- | Native signature script: @[0, 28B key]@ (32 bytes).
sigNativePayload :: ByteString
sigNativePayload = "\x82\x00\x58\x1c" <> hash28 0x51

-- | Versioned tag-0 item wrapping 'sigNativePayload' (36 bytes; payload at offset 4).
sigNativeItem :: ByteString
sigNativeItem = "\x82\x00" <> cborBytesM sigNativePayload

-- | Native @All@ script with two signature children (67 bytes).
allNestedPayload :: ByteString
allNestedPayload =
  "\x82\x01\x82"
    <> ("\x82\x00\x58\x1c" <> hash28 0x51)
    <> ("\x82\x00\x58\x1c" <> hash28 0x52)

-- | Versioned tag-0 item wrapping 'allNestedPayload' (71 bytes; payload at offset 4).
allNestedNativeItem :: ByteString
allNestedNativeItem = "\x82\x00" <> cborBytesM allNestedPayload

-- | Undecodable versioned-script header.
malformedHeaderItem :: ByteString
malformedHeaderItem = "\x81\x00"

-- | Valid tag-0 header with empty payload.
emptyNativeItem :: ByteString
emptyNativeItem = "\x82\x00\x40"

-- | Valid tag-0 header with malformed native-script payload (unknown tag 9).
badNativePayloadItem :: ByteString
badNativePayloadItem = "\x82\x00\x42\x82\x09"

-- | Valid PlutusV3 (tag 3) item with 4-byte payload.
plutusV3Payload :: ByteString
plutusV3Payload = "\x01\x02\x03\x04"

plutusV3Item :: ByteString
plutusV3Item = "\x82\x03" <> cborBytesM plutusV3Payload

-- | Canonical 41-byte output with no datum and no reference script.
plainOutputBytes :: ByteString
plainOutputBytes = outputItem False False 0 (hash28 0x21)

-- | Canonical output carrying a reference script item at key 3 (item offset 42).
scriptedOutputBytes :: ByteString -> ByteString
scriptedOutputBytes refScriptItem =
  "\xa3\x00\x58\x1d\x60" <> hash28 0x21 <> "\x01\x82\x1a\x00\x1e\x84\x80\xa0\x03" <> refScriptItem

-- NativeScript structure control & frame models -------------------------------

data StructCtrlM = StructCtrlM
  { scStage :: Integer
  , scStart :: Integer
  , scCursor :: Integer
  , scEnd :: Integer
  , scRoot :: ByteString
  , scDepth :: Integer
  , scNodes :: Integer
  }

encodeStructCtrlM :: StructCtrlM -> ByteString
encodeStructCtrlM c =
  "\x88\x01"
    <> cborUintM c.scStage
    <> cborUintM c.scStart
    <> cborUintM c.scCursor
    <> cborUintM c.scEnd
    <> cborBytesM c.scRoot
    <> cborUintM c.scDepth
    <> cborUintM c.scNodes

initialStructCtrlM :: Integer -> Integer -> StructCtrlM
initialStructCtrlM startOff payLen =
  StructCtrlM
    { scStage = 0
    , scStart = startOff
    , scCursor = startOff
    , scEnd = startOff + payLen
    , scRoot = ""
    , scDepth = 0
    , scNodes = 0
    }

data FrameM = FrameM
  { fmTail :: ByteString
  , fmKind :: Integer
  , fmCount :: Integer
  , fmRemaining :: Integer
  , fmValid :: Integer
  , fmRequired :: Integer
  }

hashFrameM :: FrameM -> ByteString
hashFrameM f =
  blake $
    "MidgardNativeScriptScanFrameV1\x86"
      <> cborBytesM f.fmTail
      <> cborUintM f.fmKind
      <> cborUintM f.fmCount
      <> cborUintM f.fmRemaining
      <> cborUintM f.fmValid
      <> cborUintM f.fmRequired

frameDataM :: FrameM -> Data
frameDataM f =
  Constr 0 [B f.fmTail, I f.fmKind, I f.fmCount, I f.fmRemaining, I f.fmValid, I f.fmRequired]

-- WitnessScriptDecoding state models ------------------------------------------

wsBoundData :: Data -> ByteString -> Integer -> Integer -> Data
wsBoundData subj wsh idx acc = Constr 0 [subj, B wsh, I idx, I acc]

wsCheckpointM :: Data -> Integer -> Integer -> ByteString -> ByteString -> ByteString -> ByteString
wsCheckpointM subj idx totLen comm ctrlCbor nextH =
  blake $
    "midgard/fraud-proofs/witness-script-decoding/checkpoint-v1"
      <> encodeVerdictSubjectM subj
      <> cborIntM idx
      <> cborIntM totLen
      <> cborBytesM comm
      <> cborBytesM ctrlCbor
      <> cborBytesM nextH

wsStateData :: Data -> ByteString -> Integer -> Integer -> Integer -> ByteString -> ByteString -> ByteString -> Integer -> Data
wsStateData subj wsh idx acc totLen comm ctrlCbor nextH resCls =
  let bnd = wsBoundData subj wsh idx acc
      chk = wsCheckpointM subj idx totLen comm ctrlCbor nextH
   in Constr 0 [bnd, I totLen, B comm, B ctrlCbor, B nextH, B chk, I resCls]

-- OutputReferenceScriptDecoding state models ----------------------------------

orsdBoundData :: Data -> Integer -> Integer -> Data
orsdBoundData subj idx acc = Constr 0 [subj, I idx, I acc]

orsdCheckpointM :: Data -> Integer -> Integer -> Integer -> ByteString -> ByteString -> ByteString -> ByteString
orsdCheckpointM subj idx acc totLen comm ctrlCbor nextH =
  blake $
    "midgard/fraud-proofs/output-reference-script-decoding/checkpoint-v1"
      <> encodeVerdictSubjectM subj
      <> cborIntM idx
      <> cborIntM acc
      <> cborIntM totLen
      <> cborBytesM comm
      <> cborBytesM ctrlCbor
      <> cborBytesM nextH

orsdScanStateData :: Data -> Integer -> Integer -> Integer -> ByteString -> ByteString -> ByteString -> Integer -> Data
orsdScanStateData subj idx acc totLen comm ctrlCbor nextH resCls =
  let bnd = orsdBoundData subj idx acc
      chk = orsdCheckpointM subj idx acc totLen comm ctrlCbor nextH
   in Constr 0 [bnd, I totLen, B comm, B ctrlCbor, B nextH, B chk, I resCls]

orsdInitialCtrlData :: Data
orsdInitialCtrlData = orsdCtrlData 0 0 0 0 "" 0 0 0 (-1) (-1) (-1) 0

orsdCtrlData ::
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  ByteString ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  Data
orsdCtrlData stage cursor entries optCnt addr lov valSz payRem refLang refItemOff refPayOff refLen =
  Constr
    0
    [ I 1 -- 0 version
    , I stage -- 1 stage
    , I cursor -- 2 cursor
    , I entries -- 3 map_entry_count
    , I optCnt -- 4 optional_field_count
    , B addr -- 5 address
    , I lov -- 6 lovelace
    , I valSz -- 7 cardano_value_size
    , I 0 -- 8 policy_remaining
    , I 0 -- 9 asset_remaining
    , I 0 -- 10 policy_asset_cursor
    , B "" -- 11 previous_policy
    , B "" -- 12 current_policy
    , B "" -- 13 previous_asset_name
    , I 0 -- 14 asset_count
    , List [] -- 15 asset_peaks
    , I (-1) -- 16 datum_offset
    , I 0 -- 17 datum_length
    , I payRem -- 18 payload_remaining
    , I refLang -- 19 reference_script_language
    , I refItemOff -- 20 reference_script_item_offset
    , I refPayOff -- 21 reference_script_offset
    , I refLen -- 22 reference_script_length
    ]

orsdOutputStateData :: Data -> ByteString -> Data -> Integer -> Data
orsdOutputStateData bnd item ctrlD outcome =
  Constr
    0
    [ bnd
    , I (toInteger (BS.length item))
    , B (blake item)
    , List (B <$> outputChunkHashesM item)
    , ctrlD
    , I outcome
    ]

-- MMR, signer proof & NativeScriptEval snapshot models -------------------------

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
    pairUp (l : r : rest) = branchHashM l r : pairUp rest
    pairUp _ = []

peaksDataM :: [(Integer, ByteString)] -> Data
peaksDataM ps = List [Constr 0 [I h, B r] | (h, r) <- ps]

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

signerLeafM :: ByteString -> ByteString
signerLeafM kh = blake ("MidgardSignerLeafV1\x58\x1c" <> kh)

buildSignerPeaksM :: [ByteString] -> [(Integer, ByteString)]
buildSignerPeaksM = foldl add []
  where
    add ps kh = merge (0, signerLeafM kh) ps
    merge (h, r) ((h', l) : rest) | h == h' = merge (h + 1, branchHashM l r) rest
    merge p ps = p : ps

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

sigPayload :: ByteString -> ByteString
sigPayload kh = "\x82\x00\x58\x1c" <> kh

allPayload :: [ByteString] -> ByteString
allPayload xs =
  let n = toInteger (length xs)
      arrHd
        | n < 24 = BS.singleton (fromInteger (0x80 + n))
        | n < 256 = BS.pack [0x98, fromInteger n]
        | otherwise = "\x99" <> be 2 n
   in "\x82\x01" <> arrHd <> mconcat xs

wrapNative :: ByteString -> ByteString
wrapNative pay = "\x82\x00" <> cborBytesM pay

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

relinkFrames :: [FrameM] -> [FrameM] -> [FrameM]
relinkFrames [] carried = carried
relinkFrames (f : rest) carried =
  let below = relinkFrames rest carried
      belowRoot = case below of
        [] -> ""
        (b : _) -> hashFrameM b
   in f {fmTail = belowRoot} : below
