{- | 'Midgard.Lib.ScriptContext' against @midgard/script_context_v1@, through
the 21 probes of @tests/fixtures/aiken-kernel-probes/validators/script_context_v1.ak@.

Expected values come from an independent Haskell model of PlutusV3 and MidgardV1
script-context encoding and CEK data summaries, checked against every golden
vector in @onchain/aiken/lib/midgard/script-context-v1.test.ak@.
-}
module Kernels.ScriptContext (tests) where

import Control.Monad (guard)
import Data.Bits (shiftR)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (group, sort)
import Data.Maybe (fromJust)
import Kernels.Cbor.Batch (probes)
import Kernels.Cbor.Model (decode, serialise)
import Kernels.LedgerOutput.Model (
  Addr (..),
  Desc (..),
  Output (..),
  Seq (..),
  Summary (..),
  blake,
  blake224,
  bytesC,
  decodeAddr,
  emptyPairs,
  encodeDesc,
  encodeOutput,
  frontierCommitment,
  frontierWf,
  hx,
  itemCommitment,
  mapSummary,
  outputD,
  pathOf,
  peaksOf,
  prependPair,
  seqD,
  summaryD,
  uintC,
  verifyMembership,
 )
import Midgard.Lib.Data (pat, pconstr, pconstrOf)
import Midgard.Lib.ScriptContext
import Midgard.Lib.ScriptDecode.Exec (pI)
import Plutarch.Prelude
import PlutusLedgerApi.V3 (Data (B, Constr, I, List, Map))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Testing.Differential (Ledger)
import Testing.Probe (ProbeCase (..), Want (..))

-- Helpers -------------------------------------------------------------------------

boolData :: Bool -> Data
boolData b = Constr (if b then 1 else 0) []

optionData :: Maybe Data -> Data
optionData = maybe (Constr 1 []) (\d -> Constr 0 [d])

tripleDataM :: Summary -> Summary -> Summary -> Data
tripleDataM a b c = List [summaryD a, summaryD b, summaryD c]

peaksData :: [(Integer, ByteString)] -> Data
peaksData ps = List [Constr 0 [I h, B r] | (h, r) <- ps]

expecting :: (a -> Data) -> Maybe a -> Want
expecting f = maybe Fails (Returns . f)

-- Independent CEK data summary model ----------------------------------------------

blobRootM :: ByteString -> Maybe ByteString
blobRootM b
  | BS.length b > 16_384 = Nothing
  | otherwise = Just (go b)
  where
    go bs
      | BS.length bs <= 4095 = blake ("MidgardCekBlobChunkV1" <> bytesC bs)
      | otherwise =
          let n = BS.length bs
              left = if n <= 8190 then 4095 else if n <= 16380 then 8190 else 16380
           in blake
                ( "MidgardCekBlobBranchV1\x83"
                    <> bytesC (go (BS.take left bs))
                    <> bytesC (go (BS.drop left bs))
                    <> uintC (toInteger n)
                )

intMemM :: Integer -> Integer
intMemM n
  | n == 0 = 1
  | otherwise =
      let mag = if n < 0 then negate n else n
          words64 x = if x == 0 then 0 else 1 + words64 (x `shiftR` 64)
       in words64 mag

bytesMemM :: Int -> Integer
bytesMemM n = if n == 0 then 1 else toInteger ((n - 1) `div` 8 + 1)

emptyListSeqM :: Seq
emptyListSeqM = Seq (blake "MidgardCekDataListNodeV1\x80") 0 0 0

prependListM :: Summary -> Seq -> Seq
prependListM (Summary hr hl hm) (Seq tr tl tp tm) =
  let n = tl + 1
      p = hl + tp
      m = hm + tm
      r =
        blake
          ( "MidgardCekDataListNodeV1\x87"
              <> bytesC hr
              <> uintC hl
              <> uintC hm
              <> bytesC tr
              <> uintC n
              <> uintC p
              <> uintC m
          )
   in Seq r n p m

fieldsSeqM :: [Summary] -> Seq
fieldsSeqM = foldr prependListM emptyListSeqM

listSummaryM :: Seq -> Summary
listSummaryM (Seq r n p m) =
  let c = if n == 0 then 1 else 2 + p
      mem = 4 + m
   in Summary (blake ("MidgardCekDataNodeV1\x85\x03" <> uintC n <> bytesC r <> uintC c <> uintC mem)) c mem

mapSummaryM :: Seq -> Summary
mapSummaryM s = fromJust (mapSummary s)

smallConstrM :: Integer -> [Summary] -> Summary
smallConstrM c fs =
  let Seq r n p m = fieldsSeqM fs
      fl = if n == 0 then 1 else 2 + p
      cl = (if c <= 6 then 2 else 3) + fl
      mem = 4 + m
   in Summary (blake ("MidgardCekDataNodeV1\x86\x00" <> uintC c <> uintC n <> bytesC r <> uintC cl <> uintC mem)) cl mem

semanticSummaryM :: Data -> Summary
semanticSummaryM = \case
  Constr c fs ->
    let Seq r n p m = fieldsSeqM (semanticSummaryM <$> fs)
        fl = if n == 0 then 1 else 2 + p
        mem = 4 + m
     in if c <= 127
          then
            let cl = (if c <= 6 then 2 else 3) + fl
             in Summary (blake ("MidgardCekDataNodeV1\x86\x00" <> uintC c <> uintC n <> bytesC r <> uintC cl <> uintC mem)) cl mem
          else
            let cc = serialise (I c)
                clen = toInteger (BS.length cc)
                cmem = 4 + intMemM c
                cl = 3 + clen + fl
             in Summary
                  ( blake
                      ( "MidgardCekDataNodeV1\x88\x01"
                          <> bytesC (fromJust (blobRootM cc))
                          <> uintC clen
                          <> uintC cmem
                          <> uintC n
                          <> bytesC r
                          <> uintC cl
                          <> uintC mem
                      )
                  )
                  cl
                  mem
  Map ps ->
    let s = foldr (\(k, v) acc -> fromJust (prependPair (semanticSummaryM k) (semanticSummaryM v) acc)) emptyPairs ps
     in mapSummaryM s
  List xs -> listSummaryM (fieldsSeqM (semanticSummaryM <$> xs))
  I n ->
    let enc = serialise (I n)
        cl = toInteger (BS.length enc)
        mem = 4 + intMemM n
     in Summary (blake ("MidgardCekDataNodeV1\x84\x04" <> bytesC (fromJust (blobRootM enc)) <> uintC cl <> uintC mem)) cl mem
  B b ->
    let cl = toInteger (BS.length (serialise (B b)))
        mem = 4 + bytesMemM (BS.length b)
     in Summary (blake ("MidgardCekDataNodeV1\x85\x05" <> bytesC (fromJust (blobRootM b)) <> uintC (toInteger (BS.length b)) <> uintC cl <> uintC mem)) cl mem

-- Independent script-context model ------------------------------------------------

data SlotConfig = SlotConfig {scZeroTime :: Integer, scZeroSlot :: Integer, scSlotLength :: Integer}
  deriving stock (Eq, Show)

slotConfigD :: SlotConfig -> Data
slotConfigD sc = Constr 0 [I sc.scZeroTime, I sc.scZeroSlot, I sc.scSlotLength]

slotToPosixM :: SlotConfig -> Integer -> Integer
slotToPosixM sc slot = sc.scZeroTime + (slot - sc.scZeroSlot) * sc.scSlotLength

decodeInputM :: ByteString -> Maybe (ByteString, Integer)
decodeInputM bs = do
  guard (BS.length bs == 38 && BS.take 3 bs == "\x82\x58\x20" && BS.index bs 35 == 0x19)
  let txId = BS.take 32 (BS.drop 3 bs)
      idx = toInteger (BS.index bs 36) * 256 + toInteger (BS.index bs 37)
  Just (txId, idx)

encodeInputM :: ByteString -> Integer -> ByteString
encodeInputM txId idx =
  "\x82\x58\x20" <> txId <> "\x19" <> BS.pack [fromInteger (idx `div` 256), fromInteger (idx `mod` 256)]

isCanonicalDatumM :: ByteString -> Maybe Data
isCanonicalDatumM bs = do
  d <- decode (Just 64) bs
  d <$ guard (serialise d == bs)

decodeCanonicalOutputM :: ByteString -> Maybe (Output, Data)
decodeCanonicalOutputM bs = do
  guard (BS.length bs <= 16_384)
  d <- decode Nothing bs
  Map entries <- Just d
  (addrD, valD, mDatum, mScript) <- case entries of
    [(I 0, a), (I 1, v)] -> Just (a, v, Nothing, Nothing)
    [(I 0, a), (I 1, v), (I 2, B dat)] -> Just (a, v, Just dat, Nothing)
    [(I 0, a), (I 1, v), (I 3, sc)] -> Just (a, v, Nothing, Just sc)
    [(I 0, a), (I 1, v), (I 2, B dat), (I 3, sc)] -> Just (a, v, Just dat, Just sc)
    _ -> Nothing
  B addrBytes <- Just addrD
  addr <- decodeAddr addrBytes
  List [I coin, Map policyEntries] <- Just valD
  guard (coin >= 0)
  assets <- parsePolicies Nothing policyEntries
  datum <- mapM (\db -> db <$ isCanonicalDatumM db) mDatum
  script <- mapM parseScript mScript
  let out = Output addr coin assets datum script
  guard (encodeOutput out == bs)
  Just (out, valD)
  where
    parsePolicies _ [] = Just []
    parsePolicies prev ((B pid, Map qs) : rest) = do
      guard (BS.length pid == 28 && not (null qs) && maybe True (< pid) prev)
      as <- parseNames pid Nothing qs
      more <- parsePolicies (Just pid) rest
      Just (as <> more)
    parsePolicies _ _ = Nothing

    parseNames _ _ [] = Just []
    parseNames pid prev ((B name, I qty) : rest) = do
      guard (BS.length name <= 32 && qty > 0 && maybe True (< name) prev)
      more <- parseNames pid (Just name) rest
      Just ((pid <> name, qty) : more)
    parseNames _ _ _ = Nothing

    parseScript (List [I tag, B sb]) = case tag of
      0 -> Just (0, sb)
      3 -> Just (1, sb)
      128 -> Just (2, sb)
      _ -> Nothing
    parseScript _ = Nothing

scriptHashM :: (Integer, ByteString) -> ByteString
scriptHashM (langIx, sb) =
  let tagByte = [0, 3, 128] !! fromInteger langIx
   in blake224 (BS.cons (fromInteger tagByte) sb)

addressDataM :: Addr -> Bool -> Data
addressDataM a midgardEnc =
  Constr
    (if midgardEnc && a.aProtected then 1 else 0)
    [ cred a.aPayment
    , case a.aStake of
        Nothing -> Constr 1 []
        Just s -> Constr 0 [Constr 0 [cred s]]
    ]
  where
    cred (isScript, h) = Constr (if isScript then 1 else 0) [B h]

scriptValueDataM :: Data -> Data
scriptValueDataM (List [I coin, Map ps])
  | coin == 0 = Map ps
  | otherwise = Map ((B "", Map [(B "", I coin)]) : ps)
scriptValueDataM _ = error "scriptValueDataM"

txOutDataM :: ByteString -> Bool -> Maybe Data
txOutDataM bs midgardEnc = do
  (out, valD) <- decodeCanonicalOutputM bs
  datumD <- case out.oDatum of
    Nothing -> Just (Constr 0 [])
    Just db -> Constr 2 . pure <$> isCanonicalDatumM db
  let refD = case out.oScript of
        Nothing -> Constr 1 []
        Just sc -> Constr 0 [B (scriptHashM sc)]
  Just (Constr 0 [addressDataM out.oAddress midgardEnc, scriptValueDataM valD, datumD, refD])

txOutSummaryM :: ByteString -> Bool -> Maybe Summary
txOutSummaryM bs midgardEnc = semanticSummaryM <$> txOutDataM bs midgardEnc

spendDatumSummaryM :: ByteString -> Maybe Summary
spendDatumSummaryM bs = do
  (out, _) <- decodeCanonicalOutputM bs
  case out.oDatum of
    Nothing -> Just (smallConstrM 1 [])
    Just db -> do
      d <- isCanonicalDatumM db
      Just (smallConstrM 0 [semanticSummaryM d])

ledgerOutputSummariesM :: ByteString -> Maybe (Summary, Summary, Summary)
ledgerOutputSummariesM bs = do
  c <- txOutSummaryM bs False
  m <- txOutSummaryM bs True
  s <- spendDatumSummaryM bs
  Just (c, m, s)

authPartsM :: Output -> Summary -> Maybe Summary -> (Summary, Summary, Summary)
authPartsM out valSum mDatum =
  let (datField, spendDat) = case mDatum of
        Nothing -> (smallConstrM 0 [], smallConstrM 1 [])
        Just ds -> (smallConstrM 2 [ds], smallConstrM 0 [ds])
      refSum = semanticSummaryM $ case out.oScript of
        Nothing -> Constr 1 []
        Just sc -> Constr 0 [B (scriptHashM sc)]
      mkTxOut aD = smallConstrM 0 [semanticSummaryM aD, valSum, datField, refSum]
   in (mkTxOut (addressDataM out.oAddress False), mkTxOut (addressDataM out.oAddress True), spendDat)

txInInfoDataM :: ByteString -> ByteString -> Bool -> Maybe (Maybe Data)
txInInfoDataM inpCbor outCbor midgardEnc = do
  (txId, idx) <- decodeInputM inpCbor
  Just $ do
    outD <- txOutDataM outCbor midgardEnc
    Just (Constr 0 [Constr 0 [B txId, I idx], outD])

resolvedLeafM :: Integer -> Integer -> ByteString -> ByteString -> ByteString
resolvedLeafM kind idx inpCbor descCbor =
  blake ("MidgardResolvedContextItemLeafV1" <> uintC kind <> uintC idx <> bytesC inpCbor <> bytesC descCbor)

outputDescLeafM :: Integer -> ByteString -> ByteString
outputDescLeafM idx descCbor =
  blake ("MidgardOutputDescriptorLeafV1" <> uintC idx <> bytesC descCbor)

signerLeafM :: ByteString -> ByteString
signerLeafM h = blake ("MidgardSignerLeafV1" <> bytesC h)

-- | Returns Nothing when script fails, Just Nothing for None, Just (Just seq) for Some.
prependResolvedM ::
  Integer ->
  [(Integer, ByteString)] ->
  Integer ->
  Integer ->
  Integer ->
  ByteString ->
  ByteString ->
  [ByteString] ->
  Bool ->
  Seq ->
  Maybe (Maybe Seq)
prependResolvedM rCount rPeaks sCount sKind itemIdx inpCbor descCbor siblings midgardEnc tailSeq = do
  (txId, outIdx) <- decodeInputM inpCbor
  desc <- decodeDescStrict descCbor
  let collCount = if sKind == 0 then sCount else rCount - sCount
      collOff = if sKind == 0 then 0 else sCount
      outSum = if midgardEnc then desc.dS2 else desc.dS1
      preOk =
        rCount >= 0
          && sCount >= 0
          && sCount <= rCount
          && (sKind == 0 || sKind == 1)
          && desc.dIndex == outIdx
          && frontierWf rCount rPeaks
          && itemIdx == collOff + collCount - tailSeq.qCount - 1
  if not preOk
    then Just Nothing
    else do
      memOk <- verifyMembership rCount rPeaks itemIdx (resolvedLeafM sKind itemIdx inpCbor descCbor) siblings
      if not memOk
        then Just Nothing
        else
          let itemSum = smallConstrM 0 [semanticSummaryM (Constr 0 [B txId, I outIdx]), outSum]
           in Just (Just (prependListM itemSum tailSeq))

decodeDescStrict :: ByteString -> Maybe Desc
decodeDescStrict bytes = do
  List [I v, I i, I t, B it, B a, I c, I n, B f, I vs, I l, B h, I st, B si, s1, s2, s3] <- decode (Just 64) bytes
  [x1, x2, x3] <- mapM (\case List [B r, I cl, I m] -> Just (Summary r cl m); _ -> Nothing) [s1, s2, s3]
  let d = Desc v i t it a c n f vs l h st si x1 x2 x3
  enc <- encodeDesc d
  d <$ guard (enc == bytes)

prependOutputDescM ::
  Integer ->
  [(Integer, ByteString)] ->
  Integer ->
  ByteString ->
  [ByteString] ->
  Bool ->
  Seq ->
  Maybe (Maybe Seq)
prependOutputDescM oCount oPeaks oIdx descCbor siblings midgardEnc tailSeq = do
  desc <- decodeDescStrict descCbor
  let outSum = if midgardEnc then desc.dS2 else desc.dS1
      preOk =
        oCount >= 0
          && desc.dIndex == oIdx
          && frontierWf oCount oPeaks
          && oIdx == oCount - tailSeq.qCount - 1
  if not preOk
    then Just Nothing
    else do
      memOk <- verifyMembership oCount oPeaks oIdx (outputDescLeafM oIdx descCbor) siblings
      if not memOk then Just Nothing else Just (Just (prependListM outSum tailSeq))

prependSignerM ::
  Integer ->
  ByteString ->
  [(Integer, ByteString)] ->
  Integer ->
  ByteString ->
  [ByteString] ->
  Seq ->
  Maybe (Maybe Seq)
prependSignerM sCount comm peaks sIdx sHash siblings tailSeq =
  let preOk =
        BS.length comm == 32
          && BS.length sHash == 28
          && frontierWf sCount peaks
          && frontierCommitment sCount peaks == Just comm
          && sIdx == sCount - tailSeq.qCount - 1
   in if not preOk
        then Just Nothing
        else do
          memOk <- verifyMembership sCount peaks sIdx (signerLeafM sHash) siblings
          if not memOk then Just Nothing else Just (Just (prependListM (semanticSummaryM (B sHash)) tailSeq))

observerCollectionM :: [ByteString] -> Bool -> Maybe Summary
observerCollectionM obs midgardEnc = do
  let canonical = head <$> group (sort obs)
  guard (length canonical <= 16_384 && all ((== 28) . BS.length) canonical)
  Just $
    if midgardEnc
      then semanticSummaryM (List (B <$> canonical))
      else semanticSummaryM (Map [(Constr 1 [B h], I 0) | h <- canonical])

validityIntervalM :: SlotConfig -> Integer -> Integer -> Summary
validityIntervalM sc start end =
  let lower =
        if start < 0
          then Constr 0 [Constr 0 [], boolData True]
          else Constr 0 [Constr 1 [I (slotToPosixM sc start)], boolData True]
      upper =
        if end < 0
          then Constr 0 [Constr 2 [], boolData True]
          else Constr 0 [Constr 1 [I (slotToPosixM sc end)], boolData False]
   in semanticSummaryM (Constr 0 [lower, upper])

scriptPurposeM :: Integer -> ByteString -> ByteString -> Bool -> Maybe (Maybe Summary)
scriptPurposeM kind sh subj midgardEnc
  | BS.length sh /= 28 = Just Nothing
  | kind == 0 = do
      (txId, idx) <- decodeInputM subj
      let refD = Constr 0 [B txId, I idx]
      Just (Just (semanticSummaryM (Constr 1 (if midgardEnc then [B sh, refD] else [refD]))))
  | kind == 1 = Just (Just (semanticSummaryM (Constr 0 [B sh])))
  | kind == 2 = Just (Just (semanticSummaryM (Constr 2 [if midgardEnc then B sh else Constr 1 [B sh]])))
  | kind == 3 && midgardEnc = Just (Just (semanticSummaryM (Constr 3 [B sh])))
  | otherwise = Just Nothing

txInfoTailM :: Bool -> Summary -> Seq -> Summary -> Seq -> ByteString -> Maybe Seq
txInfoTailM midgardEnc obs signers mint redeemers txId = do
  guard (BS.length txId == 32)
  let sList = listSummaryM signers
      rMap = mapSummaryM redeemers
      tSum = semanticSummaryM (B txId)
      eList = listSummaryM emptyListSeqM
      eMap = mapSummaryM emptyPairs
      noneS = smallConstrM 1 []
  Just $
    fieldsSeqM $
      if midgardEnc
        then [obs, sList, mint, rMap, tSum]
        else [sList, rMap, eMap, tSum, eMap, eList, noneS, noneS]

txInfoFromTailM :: SlotConfig -> Bool -> Seq -> Seq -> Seq -> Integer -> Integer -> Integer -> Summary -> Summary -> Seq -> Summary
txInfoFromTailM sc midgardEnc ins refs outs fee vs ve obs mint tailFs =
  let iL = listSummaryM ins
      rL = listSummaryM refs
      oL = listSummaryM outs
      fS = semanticSummaryM (I fee)
      vS = validityIntervalM sc vs ve
      eL = listSummaryM emptyListSeqM
      heads = if midgardEnc then [iL, rL, oL, fS, vS] else [iL, rL, oL, fS, mint, eL, obs, vS]
      allFs = foldr prependListM tailFs heads
      Seq r n p m = allFs
      fl = if n == 0 then 1 else 2 + p
      cl = 2 + fl
      mem = 4 + m
   in Summary (blake ("MidgardCekDataNodeV1\x86\x00\x00" <> uintC n <> bytesC r <> uintC cl <> uintC mem)) cl mem

cardanoScriptInfoM :: Integer -> ByteString -> ByteString -> Maybe ByteString -> Maybe (Maybe Summary)
cardanoScriptInfoM kind sh subj mOut
  | kind == 0 = do
      outCbor <- mOut
      (txId, idx) <- decodeInputM subj
      Just $ do
        dSum <- spendDatumSummaryM outCbor
        Just (smallConstrM 1 [semanticSummaryM (Constr 0 [B txId, I idx]), dSum])
  | mOut /= Nothing = Just Nothing
  | otherwise = scriptPurposeM kind sh subj False

cardanoSpendFromDescM :: ByteString -> ByteString -> Maybe (Maybe Summary)
cardanoSpendFromDescM subj descCbor = do
  (txId, idx) <- decodeInputM subj
  desc <- decodeDescStrict descCbor
  if desc.dIndex == idx
    then Just (Just (smallConstrM 1 [semanticSummaryM (Constr 0 [B txId, I idx]), desc.dS3]))
    else Just Nothing

-- Aiken golden fixtures (from script-context-v1.test.ak) --------------------------

goldenOutputCbor, goldenSimpleOutputCbor, goldenDatumOutputCbor, goldenRefOutputCbor, goldenInputCbor :: ByteString
goldenOutputCbor =
  hx "a400581d68aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa01821a0012d687a1581c11111111111111111111111111111111111111111111111111111111a1422233070246d87b9f182aff03820343010203"
goldenSimpleOutputCbor =
  hx "a200581d68aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa01821a0012d687a1581c11111111111111111111111111111111111111111111111111111111a142223307"
goldenDatumOutputCbor =
  hx "a300581d68aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa01821a0012d687a1581c11111111111111111111111111111111111111111111111111111111a1422233070246d87b9f182aff"
goldenRefOutputCbor =
  hx "a300581d68aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa01821a0012d687a1581c11111111111111111111111111111111111111111111111111111111a14222330703820343010203"
goldenInputCbor =
  hx "825820bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb190002"

preprodSlotConfig, devnetSlotConfig, goldenSlotConfig :: SlotConfig
preprodSlotConfig = SlotConfig 1_655_769_600_000 86_400 1_000
devnetSlotConfig = SlotConfig 1_760_000_000_000 0 1_000
goldenSlotConfig = SlotConfig 1_700_000_000_000 4_492_800 200

baseAddr :: Bool -> Bool -> Maybe (Bool, ByteString) -> Addr
baseAddr prot payScript stake =
  Addr prot 0 (payScript, BS.replicate 28 0xaa) stake

outputWithDatum :: ByteString -> ByteString
outputWithDatum d =
  encodeOutput (Output (baseAddr False False Nothing) 2_000_000 [] (Just d) Nothing)

zeroLovelaceOutput :: ByteString
zeroLovelaceOutput =
  let p1 = BS.replicate 28 0x11
      p2 = BS.replicate 28 0x22
   in encodeOutput (Output (baseAddr True True (Just (True, BS.replicate 28 0xbb))) 0 [(p1 <> "", 5), (p1 <> "a", 10), (p2 <> "bb", 1)] Nothing (Just (2, BS.replicate 100 0xab)))

bignumLovelaceOutput :: ByteString
bignumLovelaceOutput =
  encodeOutput (Output (baseAddr False False (Just (False, BS.replicate 28 0xcc))) (18_446_744_073_709_551_616 + 7) [] Nothing (Just (0, "\x01\x02")))

bignumAssetAndMaxNameOutput :: ByteString
bignumAssetAndMaxNameOutput =
  let p1 = BS.replicate 28 0x33
      name32 = BS.replicate 32 0x7a
   in encodeOutput (Output (baseAddr False False Nothing) 1 [(p1 <> name32, 18_446_744_073_709_551_616 + 99)] Nothing (Just (2, "")))

emptyNativeScriptOutput :: ByteString
emptyNativeScriptOutput =
  encodeOutput (Output (baseAddr False False Nothing) 1 [] Nothing (Just (0, "")))

validOutputs :: [(String, ByteString)]
validOutputs =
  [ ("full (protected, multiasset, datum, PlutusV3 ref)", goldenOutputCbor)
  , ("simple (addr + value only)", goldenSimpleOutputCbor)
  , ("datum only", goldenDatumOutputCbor)
  , ("script ref only", goldenRefOutputCbor)
  , ("zero lovelace + base stake + MidgardV1 100B script", zeroLovelaceOutput)
  , ("bignum lovelace (>= 2^64) + native script", bignumLovelaceOutput)
  , ("bignum asset qty + 32B asset name + empty MidgardV1 script", bignumAssetAndMaxNameOutput)
  , ("empty Native script ref", emptyNativeScriptOutput)
  , ("empty bytes datum 0x40", outputWithDatum "\x40")
  , ("tag-102 high constructor datum 128", outputWithDatum (hx "d86682188080"))
  , ("tag-102 constructor 65535", outputWithDatum (hx "d8668219ffff80"))
  , ("positive bignum datum 2^64", outputWithDatum (hx "c249010000000000000000"))
  , ("negative bignum datum -2^64-1", outputWithDatum (hx "c349010000000000000000"))
  , ("100B chunked bytes datum", outputWithDatum (serialise (B (BS.replicate 100 0xab))))
  , ("datum ending in empty bytes (map)", outputWithDatum (hx "a10040"))
  ]

badOutputs :: [(String, ByteString)]
badOutputs =
  let addrB = hx "68aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"
      p1 = BS.replicate 28 0x11
      p2 = BS.replicate 28 0x22
   in [ ("empty", "")
      , ("empty map a0", "\xa0")
      , ("wrong key count a1", "\xa1\x00\x58\x1d" <> addrB)
      , ("wrong key order (1 before 0)", "\xa2\x01\x82\x00\xa0\x00\x58\x1d" <> addrB)
      , ("indefinite outer map", "\xbf" <> BS.drop 1 goldenSimpleOutputCbor <> "\xff")
      , ("trailing byte on simple", goldenSimpleOutputCbor <> "\x00")
      , ("truncated simple -1B", BS.init goldenSimpleOutputCbor)
      , ("bad address header 0x80", "\xa2\x00\x58\x1d\x80" <> BS.replicate 28 0xaa <> "\x01\x82\x00\xa0")
      , ("short 28B address", "\xa2\x00\x58\x1c" <> BS.replicate 28 0xaa <> "\x01\x82\x00\xa0")
      , ("negative lovelace", "\xa2\x00\x58\x1d" <> addrB <> "\x01\x82\x20\xa0")
      , ("non-minimal lovelace 0x18 0x00", "\xa2\x00\x58\x1d" <> addrB <> "\x01\x82\x18\x00\xa0")
      , ("empty policy quantities map", "\xa2\x00\x58\x1d" <> addrB <> "\x01\x82\x00\xa1\x58\x1c" <> p1 <> "\xa0")
      , ("unsorted policies (p2 then p1)", "\xa2\x00\x58\x1d" <> addrB <> "\x01\x82\x00\xa2\x58\x1c" <> p2 <> "\xa1\x40\x01\x58\x1c" <> p1 <> "\xa1\x40\x01")
      , ("duplicate policy", "\xa2\x00\x58\x1d" <> addrB <> "\x01\x82\x00\xa2\x58\x1c" <> p1 <> "\xa1\x40\x01\x58\x1c" <> p1 <> "\xa1\x41\x61\x01")
      , ("unsorted asset names", "\xa2\x00\x58\x1d" <> addrB <> "\x01\x82\x00\xa1\x58\x1c" <> p1 <> "\xa2\x41\x62\x01\x41\x61\x01")
      , ("zero asset quantity", "\xa2\x00\x58\x1d" <> addrB <> "\x01\x82\x00\xa1\x58\x1c" <> p1 <> "\xa1\x40\x00")
      , ("33B asset name (> 32B)", "\xa2\x00\x58\x1d" <> addrB <> "\x01\x82\x00\xa1\x58\x1c" <> p1 <> "\xa1\x58\x21" <> BS.replicate 33 0x61 <> "\x01")
      , ("27B policy id", "\xa2\x00\x58\x1d" <> addrB <> "\x01\x82\x00\xa1\x58\x1b" <> BS.replicate 27 0x11 <> "\xa1\x40\x01")
      , ("unknown script tag 1", "\xa3\x00\x58\x1d" <> addrB <> "\x01\x82\x00\xa0\x03\x82\x01\x41\xaa")
      , ("non-minimal script tag 0x18 0x03", "\xa3\x00\x58\x1d" <> addrB <> "\x01\x82\x00\xa0\x03\x82\x18\x03\x41\xaa")
      , ("truncated MidgardV1 script 0x82 0x18 0x80", "\xa3\x00\x58\x1d" <> addrB <> "\x01\x82\x00\xa0\x03\x82\x18\x80")
      , ("a4 with key 3 before key 2", "\xa4\x00\x58\x1d" <> addrB <> "\x01\x82\x00\xa0\x03\x82\x03\x40\x02\x41\x00")
      , ("non-canonical leading-zero bignum lovelace", "\xa2\x00\x58\x1d" <> addrB <> "\x01\x82\xc2\x4a\x00\x01\x00\x00\x00\x00\x00\x00\x00\x00\xa0")
      , ("wrong extra key 4", "\xa3\x00\x58\x1d" <> addrB <> "\x01\x82\x00\xa0\x04\x00")
      , ("datum non-minimal int 1817", outputWithDatum (hx "1817"))
      , ("datum definite non-empty list 8100", outputWithDatum (hx "8100"))
      , ("datum indefinite empty list 9fff", outputWithDatum (hx "9fff"))
      , ("datum indefinite map bf0000ff", outputWithDatum (hx "bf0000ff"))
      , ("datum empty indefinite bytes 5fff", outputWithDatum (hx "5fff"))
      , ("datum unknown tag c1", outputWithDatum (hx "c11a514b67b0"))
      , ("datum unchunked 65B bytes", outputWithDatum ("\x58\x41" <> BS.replicate 65 0xab))
      , ("datum nested unchunked 65B", outputWithDatum ("\xd8\x79\x9f\x58\x41" <> BS.replicate 65 0xab <> "\xff"))
      , ("datum truncated 0x41", outputWithDatum "\x41")
      , ("datum tag-102 small alt 0", outputWithDatum (hx "d866820080"))
      , ("over 16384B output", outputWithDatum (serialise (B (BS.replicate 16_385 0xab))))
      ]

exactDescCbor :: Integer -> ByteString -> ByteString
exactDescCbor outIdx rawOut =
  let (cOut, mOut, sDat) = fromJust (ledgerOutputSummariesM rawOut)
      d =
        Desc
          { dVersion = 1
          , dIndex = outIdx
          , dTotal = toInteger (BS.length rawOut)
          , dItem = itemCommitment 2 outIdx rawOut
          , dAddress = hx "68aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"
          , dCoin = 1_234_567
          , dAssetCount = 0
          , dFrontier = fromJust (frontierCommitment 0 [])
          , dValueSize = 0
          , dLanguage = -1
          , dScriptHash = ""
          , dScriptTotal = 0
          , dScriptItem = ""
          , dS1 = cOut
          , dS2 = mOut
          , dS3 = sDat
          }
   in fromJust (encodeDesc d)

-- Port marshalling ----------------------------------------------------------------

intArg :: Integer -> Term s (PBuiltinList PData) -> Term s PInteger
intArg n xs = pasInt # pat n xs

strArg :: Integer -> Term s (PBuiltinList PData) -> Term s PByteString
strArg n xs = pasByteStr # pat n xs

boolArg :: Integer -> Term s (PBuiltinList PData) -> Term s PBool
boolArg n xs = pconstr (pat n xs) $ \tag _ -> tag #== 1

listArg :: Integer -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData)
listArg n xs = pasList # pat n xs

maybeD :: Term s (PMaybe PData) -> Term s PData
maybeD m = pmatch m $ \case
  PJust x -> pconstrOf 0 [x]
  PNothing -> pconstant (Constr 1 [])

-- Test tree -----------------------------------------------------------------------

tests :: Ledger -> TestTree
tests _ =
  testGroup
    "script_context_v1"
    [ goldenModelTests
    , outputProbes
    , descriptorAndSignerProbes
    , scalarAndPurposeProbes
    , txInfoAndContextProbes
    ]
  where
    goldenModelTests =
      testGroup
        "independent model against script-context-v1.test.ak goldens"
        [ testCase "offchain_tx_out_semantic_roots_match" $ do
            let c = fromJust (txOutSummaryM goldenOutputCbor False)
                m = fromJust (txOutSummaryM goldenOutputCbor True)
            c @?= Summary (hx "9a798cedaf0cebe75f5254e541a33d035eb24d281a387c878b60bdbc41c53c98") 133 94
            m @?= Summary (hx "83ec6cf75d0b365e4ffb51c25ee65faf7da53b7d6d21381c97aa651bba903085") 133 94
        , testCase "valid_range cross-language goldens (4 combinations)" $ do
            let chk s e gHex =
                  let g = hx gHex
                      d = fromJust (decode (Just 64) g)
                   in do
                        serialise d @?= g
                        validityIntervalM goldenSlotConfig s e @?= semanticSummaryM d
            chk 4_500_000 4_500_600 "d8799fd8799fd87a9f1b0000018bcffb6100ffd87a80ffd8799fd87a9f1b0000018bcffd35c0ffd87980ffff"
            chk (-1) 4_500_600 "d8799fd8799fd87980d87a80ffd8799fd87a9f1b0000018bcffd35c0ffd87980ffff"
            chk 4_500_000 (-1) "d8799fd8799fd87a9f1b0000018bcffb6100ffd87a80ffd8799fd87b80d87a80ffff"
            chk (-1) (-1) "d8799fd8799fd87980d87a80ffd8799fd87b80d87a80ffff"
        ]

    outputProbes =
      testGroup
        "output reconstruction and summaries"
        [ probes
            "script_context_v1.tx_out_data.mint"
            (plam $ \a -> maybeD (ptxOutData # strArg 0 a # boolArg 1 a))
            [ ( "cost & valid outputs"
              , [ ProbeCase "cost: full output (Cardano)" [B goldenOutputCbor, boolData False] (Returns (optionData (txOutDataM goldenOutputCbor False)))
                , ProbeCase "cost: full output (Midgard)" [B goldenOutputCbor, boolData True] (Returns (optionData (txOutDataM goldenOutputCbor True)))
                , ProbeCase "cost: simple output" [B goldenSimpleOutputCbor, boolData False] (Returns (optionData (txOutDataM goldenSimpleOutputCbor False)))
                ]
                  <> [ProbeCase (l <> if m then " (Midgard)" else " (Cardano)") [B bs, boolData m] (Returns (optionData (txOutDataM bs m))) | (l, bs) <- validOutputs, m <- [False, True]]
              )
            , ("rejected outputs", [ProbeCase l [B bs, boolData False] (Returns (optionData Nothing)) | (l, bs) <- badOutputs])
            ]
        , probes
            "script_context_v1.tx_out_summary.mint"
            (plam $ \a -> maybeD (ptxOutSummary # strArg 0 a # boolArg 1 a))
            [ ( "cost & valid"
              , [ ProbeCase "cost: full output (Cardano)" [B goldenOutputCbor, boolData False] (Returns (optionData (summaryD <$> txOutSummaryM goldenOutputCbor False)))
                , ProbeCase "cost: full output (Midgard)" [B goldenOutputCbor, boolData True] (Returns (optionData (summaryD <$> txOutSummaryM goldenOutputCbor True)))
                ]
                  <> [ProbeCase (l <> if m then " (M)" else " (C)") [B bs, boolData m] (Returns (optionData (summaryD <$> txOutSummaryM bs m))) | (l, bs) <- validOutputs, m <- [False, True]]
              )
            , ("rejected", [ProbeCase l [B bs, boolData False] (Returns (optionData Nothing)) | (l, bs) <- take 16 badOutputs])
            ]
        , probes
            "script_context_v1.ledger_output_summaries.mint"
            (plam $ \a -> maybeD (pledgerOutputSummaries # strArg 0 a))
            [ ( "cost & valid"
              , [ ProbeCase "cost: full protected output" [B goldenOutputCbor] (Returns (optionData ((\(c, m, s) -> tripleDataM c m s) <$> ledgerOutputSummariesM goldenOutputCbor)))
                , ProbeCase "cost: simple output" [B goldenSimpleOutputCbor] (Returns (optionData ((\(c, m, s) -> tripleDataM c m s) <$> ledgerOutputSummariesM goldenSimpleOutputCbor)))
                ]
                  <> [ProbeCase l [B bs] (Returns (optionData ((\(c, m, s) -> tripleDataM c m s) <$> ledgerOutputSummariesM bs))) | (l, bs) <- validOutputs]
              )
            , ("rejected", [ProbeCase l [B bs] (Returns (optionData Nothing)) | (l, bs) <- take 16 badOutputs])
            ]
        , probes
            "script_context_v1.ledger_output_summaries_of_authenticated_parts.mint"
            (plam $ \a -> pledgerOutputSummariesOfAuthenticatedParts # pat 0 a # pat 1 a # pat 2 a)
            [ ( "protected, unprotected, stake, script, datum"
              , let valSum = semanticSummaryM (Map [(B "", Map [(B "", I 2_000_000)])])
                    dSum = semanticSummaryM (I 42)
                    mkCase name out md =
                      let (c, m, s) = authPartsM out valSum md
                       in ProbeCase name [outputD out, summaryD valSum, optionData (summaryD <$> md)] (Returns (tripleDataM c m s))
                    outProt = Output (baseAddr True True (Just (False, BS.replicate 28 0xbb))) 0 [] Nothing (Just (1, "\x01\x02\x03"))
                    outUnprot = Output (baseAddr False False Nothing) 0 [] Nothing Nothing
                    outStakeScript = Output (baseAddr False True (Just (True, BS.replicate 28 0xcc))) 0 [] Nothing (Just (2, BS.replicate 65 0xdd))
                    outNative = Output (baseAddr True False Nothing) 0 [] Nothing (Just (0, "\x82\x00\x58\x1c" <> BS.replicate 28 0xee))
                 in [ mkCase "cost: protected with stake + PlutusV3 + datum" outProt (Just dSum)
                    , mkCase "cost: unprotected without datum or script" outUnprot Nothing
                    , mkCase "unprotected with datum" outUnprot (Just dSum)
                    , mkCase "base script+script stake + MidgardV1 script" outStakeScript (Just dSum)
                    , mkCase "protected + Native script + no datum" outNative Nothing
                    ]
              )
            ]
        , probes
            "script_context_v1.spend_datum_summary.mint"
            (plam $ \a -> maybeD (pspendDatumSummary # strArg 0 a))
            [ ( "cost & valid"
              , [ ProbeCase "cost: output with inline datum" [B goldenOutputCbor] (Returns (optionData (summaryD <$> spendDatumSummaryM goldenOutputCbor)))
                , ProbeCase "cost: simple output without datum" [B goldenSimpleOutputCbor] (Returns (optionData (summaryD <$> spendDatumSummaryM goldenSimpleOutputCbor)))
                ]
                  <> [ProbeCase l [B bs] (Returns (optionData (summaryD <$> spendDatumSummaryM bs))) | (l, bs) <- validOutputs]
              )
            , ("rejected", [ProbeCase l [B bs] (Returns (optionData Nothing)) | (l, bs) <- badOutputs])
            ]
        , probes
            "script_context_v1.tx_in_info_data.mint"
            (plam $ \a -> maybeD (ptxInInfoData # strArg 0 a # strArg 1 a # boolArg 2 a))
            [ ( "cost, valid, rejected, failing input"
              , [ ProbeCase "cost: full output (Cardano)" [B goldenInputCbor, B goldenOutputCbor, boolData False] (expecting (optionData) (txInInfoDataM goldenInputCbor goldenOutputCbor False))
                , ProbeCase "cost: full output (Midgard)" [B goldenInputCbor, B goldenOutputCbor, boolData True] (expecting (optionData) (txInInfoDataM goldenInputCbor goldenOutputCbor True))
                , ProbeCase "invalid output returns None" [B goldenInputCbor, B "\xa0", boolData False] (Returns (optionData Nothing))
                , ProbeCase "short input fails" [B "\x82\x58\x20", B goldenOutputCbor, boolData False] Fails
                , ProbeCase "wrong input tag byte fails" [B (BS.take 35 goldenInputCbor <> "\x18\x00\x02"), B goldenOutputCbor, boolData False] Fails
                ]
              )
            ]
        ]

    descriptorAndSignerProbes =
      let desc2 = exactDescCbor 2 goldenOutputCbor
          desc0 = exactDescCbor 0 goldenSimpleOutputCbor
          inp0 = encodeInputM (BS.replicate 32 0xaa) 0
          inp2 = goldenInputCbor
          leafS0 = resolvedLeafM 0 0 inp0 desc0
          leafS1 = resolvedLeafM 0 1 inp2 desc2
          leafR2 = resolvedLeafM 1 2 inp2 desc2
          resolvedLeaves3 = [leafS0, leafS1, leafR2]
          resolvedPeaks3 = peaksOf resolvedLeaves3
          sibR2 = pathOf resolvedLeaves3 2
          sibS1 = pathOf resolvedLeaves3 1
          sibS0 = pathOf resolvedLeaves3 0
          emptySeq = emptyListSeqM
          tailAfterS1 = fromJust (fromJust (prependResolvedM 3 resolvedPeaks3 2 0 1 inp2 desc2 sibS1 False emptySeq))
          outLeaves2 = [outputDescLeafM 0 desc0, outputDescLeafM 1 (exactDescCbor 1 goldenOutputCbor)]
          outPeaks2 = peaksOf outLeaves2
          desc1 = exactDescCbor 1 goldenOutputCbor
          signer0 = BS.replicate 28 0x11
          signer1 = BS.replicate 28 0x22
          signer2 = BS.replicate 28 0x33
          signerLeaves3 = signerLeafM <$> [signer0, signer1, signer2]
          signerPeaks3 = peaksOf signerLeaves3
          signerComm3 = fromJust (frontierCommitment 3 signerPeaks3)
       in testGroup
            "descriptor, signer and observer items"
            [ probes
                "script_context_v1.prepend_resolved_descriptor_tx_in_info.mint"
                ( plam $ \a ->
                    maybeD
                      ( pprependResolvedDescriptorTxInInfo
                          # intArg 0 a
                          # listArg 1 a
                          # intArg 2 a
                          # intArg 3 a
                          # intArg 4 a
                          # strArg 5 a
                          # strArg 6 a
                          # listArg 7 a
                          # boolArg 8 a
                          # pat 9 a
                      )
                )
                [ ( "cost, spend/ref, guards & failures"
                  , let mkCase name rc ps sc sk ix ic dc sibs me t =
                          ProbeCase
                            name
                            [I rc, peaksData ps, I sc, I sk, I ix, B ic, B dc, List (B <$> sibs), boolData me, seqD t]
                            (expecting (optionData . fmap seqD) (prependResolvedM rc ps sc sk ix ic dc sibs me t))
                     in [ mkCase "cost: spend item (3-leaf frontier, Cardano)" 3 resolvedPeaks3 2 0 1 inp2 desc2 sibS1 False emptySeq
                        , mkCase "cost: ref item (3-leaf frontier, Midgard)" 3 resolvedPeaks3 2 1 2 inp2 desc2 sibR2 True emptySeq
                        , mkCase "second spend prepend onto tail" 3 resolvedPeaks3 2 0 0 inp0 desc0 sibS0 False tailAfterS1
                        , mkCase "wrong output_index mismatch (valid Merkle leaf)" 1 [(0, resolvedLeafM 0 0 inp0 desc2)] 1 0 0 inp0 desc2 [] False emptySeq
                        , mkCase "wrong source_kind 2" 3 resolvedPeaks3 2 2 1 inp2 desc2 sibS1 False emptySeq
                        , mkCase "negative resolved_count" (-1) [] 0 0 0 inp0 desc0 [] False emptySeq
                        , mkCase "spend_count > resolved_count" 2 (peaksOf [leafS0, leafS1]) 3 0 1 inp2 desc2 [leafS0] False emptySeq
                        , mkCase "spend_count < 0" 3 resolvedPeaks3 (-1) 0 1 inp2 desc2 sibS1 False emptySeq
                        , mkCase "wrong item_index for tail" 3 resolvedPeaks3 2 0 0 inp0 desc0 sibS0 False emptySeq
                        , mkCase "wrong sibling hash" 3 resolvedPeaks3 2 0 1 inp2 desc2 [BS.replicate 32 0xff] False emptySeq
                        , mkCase "malformed frontier + bad sibling returns None" 3 [] 2 0 1 inp2 desc2 ["\x00"] False emptySeq
                        , mkCase "bad descriptor CBOR fails" 3 resolvedPeaks3 2 0 1 inp2 goldenOutputCbor sibS1 False emptySeq
                        , mkCase "bad input CBOR fails" 3 resolvedPeaks3 2 0 1 "\x00" desc2 sibS1 False emptySeq
                        ]
                  )
                ]
            , probes
                "script_context_v1.prepend_output_descriptor.mint"
                ( plam $ \a ->
                    maybeD
                      ( pprependOutputDescriptor
                          # intArg 0 a
                          # listArg 1 a
                          # intArg 2 a
                          # strArg 3 a
                          # listArg 4 a
                          # boolArg 5 a
                          # pat 6 a
                      )
                )
                [ ( "cost, valid & guards"
                  , let mkCase name oc ps oi dc sibs me t =
                          ProbeCase
                            name
                            [I oc, peaksData ps, I oi, B dc, List (B <$> sibs), boolData me, seqD t]
                            (expecting (optionData . fmap seqD) (prependOutputDescM oc ps oi dc sibs me t))
                     in [ mkCase "cost: output 1 (2-leaf frontier, Cardano)" 2 outPeaks2 1 desc1 (pathOf outLeaves2 1) False emptySeq
                        , mkCase "cost: output 1 (2-leaf frontier, Midgard)" 2 outPeaks2 1 desc1 (pathOf outLeaves2 1) True emptySeq
                        , mkCase "output_index mismatch with descriptor (valid Merkle leaf)" 1 [(0, outputDescLeafM 0 desc1)] 0 desc1 [] False emptySeq
                        , mkCase "wrong tail length" 2 outPeaks2 0 desc0 (pathOf outLeaves2 0) False emptySeq
                        , mkCase "negative output_count" (-1) [] 0 desc0 [] False emptySeq
                        , mkCase "bad frontier peaks" 2 [] 1 desc1 [] False emptySeq
                        , mkCase "bad descriptor CBOR fails" 2 outPeaks2 1 goldenOutputCbor (pathOf outLeaves2 1) False emptySeq
                        ]
                  )
                ]
            , probes
                "script_context_v1.prepend_signer.mint"
                ( plam $ \a ->
                    maybeD
                      ( pprependSigner
                          # intArg 0 a
                          # strArg 1 a
                          # listArg 2 a
                          # intArg 3 a
                          # strArg 4 a
                          # listArg 5 a
                          # pat 6 a
                      )
                )
                [ ( "cost, valid & guards"
                  , let mkCase name sc comm ps ix sh sibs t =
                          ProbeCase
                            name
                            [I sc, B comm, peaksData ps, I ix, B sh, List (B <$> sibs), seqD t]
                            (expecting (optionData . fmap seqD) (prependSignerM sc comm ps ix sh sibs t))
                        tail1 = fromJust (fromJust (prependSignerM 3 signerComm3 signerPeaks3 2 signer2 (pathOf signerLeaves3 2) emptySeq))
                     in [ mkCase "cost: signer 2 of 3" 3 signerComm3 signerPeaks3 2 signer2 (pathOf signerLeaves3 2) emptySeq
                        , mkCase "cost: signer 1 of 3 onto tail" 3 signerComm3 signerPeaks3 1 signer1 (pathOf signerLeaves3 1) tail1
                        , mkCase "wrong commitment 31B" 3 (BS.take 31 signerComm3) signerPeaks3 2 signer2 (pathOf signerLeaves3 2) emptySeq
                        , mkCase "wrong commitment value" 3 (BS.replicate 32 0xff) signerPeaks3 2 signer2 (pathOf signerLeaves3 2) emptySeq
                        , mkCase "wrong signer hash 27B" 3 signerComm3 signerPeaks3 2 (BS.take 27 signer2) (pathOf signerLeaves3 2) emptySeq
                        , mkCase "malformed frontier returns None" 3 signerComm3 [] 2 signer2 [] emptySeq
                        , mkCase "wrong signer_index" 3 signerComm3 signerPeaks3 1 signer1 (pathOf signerLeaves3 1) emptySeq
                        , mkCase "wrong sibling hash" 3 signerComm3 signerPeaks3 1 signer1 [BS.replicate 32 0xee] tail1
                        ]
                  )
                ]
            , probes
                "script_context_v1.observer_collection_summary.mint"
                (plam $ \a -> maybeD (pobserverCollectionSummary # listArg 0 a # boolArg 1 a))
                [ ( "cost, sorting, dedup, empty, >16, bad length"
                  , let h i = BS.replicate 27 0 <> BS.singleton i
                        unsortedDup = [h 5, h 1, h 3, h 1, h 2, h 5, h 4]
                        seventeen = [h i | i <- [17, 16 .. 1]]
                        mkCase name obs me =
                          ProbeCase name [List (B <$> obs), boolData me] (Returns (optionData (summaryD <$> observerCollectionM obs me)))
                     in [ mkCase "cost: 7 unsorted+dup observers (Cardano)" unsortedDup False
                        , mkCase "cost: 7 unsorted+dup observers (Midgard)" unsortedDup True
                        , mkCase "cost: 17 reversed observers (Cardano)" seventeen False
                        , mkCase "cost: 17 reversed observers (Midgard)" seventeen True
                        , mkCase "empty observers (Cardano)" [] False
                        , mkCase "empty observers (Midgard)" [] True
                        , mkCase "single observer (Cardano)" [h 9] False
                        , mkCase "5 identical duplicates collapse to 1 (Midgard)" [h 7, h 7, h 7, h 7, h 7] True
                        , mkCase "27B observer refused" [BS.replicate 27 1] False
                        , mkCase "29B observer refused (mixed)" [h 1, BS.replicate 29 2] True
                        ]
                  )
                ]
            ]

    scalarAndPurposeProbes =
      let sh = BS.replicate 28 0x11
       in testGroup
            "slot mapping, interval, scalars and script purposes"
            [ probes
                "script_context_v1.slot_to_posix_time.mint"
                (plam $ \a -> pI (pslotToPosixTime # pat 0 a # intArg 1 a))
                [ ( "cost & anchors"
                  , [ ProbeCase "cost: preprod anchor" [slotConfigD preprodSlotConfig, I 112_000_000] (Returns (I (slotToPosixM preprodSlotConfig 112_000_000)))
                    , ProbeCase "preprod zero_slot" [slotConfigD preprodSlotConfig, I 86_400] (Returns (I 1_655_769_600_000))
                    , ProbeCase "devnet 200ms" [slotConfigD goldenSlotConfig, I 4_500_000] (Returns (I (slotToPosixM goldenSlotConfig 4_500_000)))
                    , ProbeCase "slot before zero_slot" [slotConfigD (SlotConfig 1_596_059_091_000 4_492_800 1_000), I 0] (Returns (I 1_591_566_291_000))
                    ]
                  )
                ]
            , probes
                "script_context_v1.validity_interval_summary.mint"
                (plam $ \a -> pvalidityIntervalSummary # pat 0 a # intArg 1 a # intArg 2 a)
                [ ( "cost & all 4 bound shapes"
                  , let mkCase name sc s e = ProbeCase name [slotConfigD sc, I s, I e] (Returns (summaryD (validityIntervalM sc s e)))
                     in [ mkCase "cost: finite-finite (golden)" goldenSlotConfig 4_500_000 4_500_600
                        , mkCase "cost: absent-absent (always)" goldenSlotConfig (-1) (-1)
                        , mkCase "cost: finite-absent (from)" preprodSlotConfig 86_400 (-1)
                        , mkCase "cost: absent-finite (to)" preprodSlotConfig (-1) 86_460
                        , mkCase "bignum POSIX upper bound (int64 max slot)" devnetSlotConfig 0 9_223_372_036_854_775_807
                        ]
                  )
                ]
            , probes
                "script_context_v1.fee_summary.mint"
                (plam $ \a -> pfeeSummary # intArg 0 a)
                [ ( "cost & integer boundaries"
                  , [ProbeCase ((if n == 200_000 then "cost: " else "") <> "fee " <> show n) [I n] (Returns (summaryD (semanticSummaryM (I n)))) | n <- [-100, -1, 0, 23, 24, 200_000, 18_446_744_073_709_551_616]]
                  )
                ]
            , probes
                "script_context_v1.transaction_id_summary.mint"
                (plam $ \a -> ptransactionIdSummary # strArg 0 a)
                [ ( "valid 32B & invalid lengths"
                  , [ ProbeCase "cost: 32B tx id" [B (BS.replicate 32 0xaa)] (Returns (summaryD (semanticSummaryM (B (BS.replicate 32 0xaa)))))
                    , ProbeCase "31B fails" [B (BS.replicate 31 0xaa)] Fails
                    , ProbeCase "33B fails" [B (BS.replicate 33 0xaa)] Fails
                    , ProbeCase "empty fails" [B ""] Fails
                    ]
                  )
                ]
            , probes
                "script_context_v1.script_purpose_summary.mint"
                (plam $ \a -> maybeD (pscriptPurposeSummary # intArg 0 a # strArg 1 a # strArg 2 a # boolArg 3 a))
                [ ( "cost, all 4 kinds, both encodings, guards"
                  , let mkCase name k h subj me =
                          ProbeCase name [I k, B h, B subj, boolData me] (expecting (optionData . fmap summaryD) (scriptPurposeM k h subj me))
                     in [ mkCase "cost: spend (Cardano)" 0 sh goldenInputCbor False
                        , mkCase "cost: spend (Midgard)" 0 sh goldenInputCbor True
                        , mkCase "cost: mint (Cardano)" 1 sh "" False
                        , mkCase "cost: withdraw/observe (Cardano)" 2 sh "" False
                        , mkCase "cost: withdraw/observe (Midgard)" 2 sh "" True
                        , mkCase "cost: receive (Midgard)" 3 sh "" True
                        , mkCase "receive refused in Cardano" 3 sh "" False
                        , mkCase "unknown kind 4 refused" 4 sh "" True
                        , mkCase "negative kind -1 refused" (-1) sh "" False
                        , mkCase "short script_hash 27B refused (no subject decode)" 0 (BS.take 27 sh) "\x00" False
                        , mkCase "spend with bad input CBOR fails" 0 sh "\x00" False
                        ]
                  )
                ]
            ]

    txInfoAndContextProbes =
      let txId = BS.replicate 32 0xaa
          eItems = emptyListSeqM
          ePairs = emptyPairs
          eMapS = mapSummaryM ePairs
          eListS = listSummaryM eItems
          obsC = fromJust (observerCollectionM [BS.replicate 28 0x44] False)
          obsM = fromJust (observerCollectionM [BS.replicate 28 0x44] True)
          mintS = semanticSummaryM (Map [(B (BS.replicate 28 0x55), Map [(B "t", I 9)])])
          oneInput = prependListM (fromJust (txOutSummaryM goldenSimpleOutputCbor False)) eItems
          oneSigner = prependListM (semanticSummaryM (B (BS.replicate 28 0x11))) eItems
          oneRed = fromJust (prependPair (semanticSummaryM (I 0)) (semanticSummaryM (I 1)) ePairs)
          tailC = fromJust (txInfoTailM False obsC oneSigner mintS oneRed txId)
          tailM = fromJust (txInfoTailM True obsM oneSigner mintS oneRed txId)
          sh = BS.replicate 28 0x11
          desc2 = exactDescCbor 2 goldenOutputCbor
          desc0 = exactDescCbor 0 goldenSimpleOutputCbor
       in testGroup
            "tx_info, script_info and script_context assembly"
            [ probes
                "script_context_v1.tx_info_tail_fields_summary.mint"
                (plam $ \a -> ptxInfoTailFieldsSummary # boolArg 0 a # pat 1 a # pat 2 a # pat 3 a # pat 4 a # strArg 5 a)
                [ ( "cost, Cardano/Midgard & bad tx_id"
                  , [ ProbeCase "cost: Cardano tail" [boolData False, summaryD obsC, seqD oneSigner, summaryD mintS, seqD oneRed, B txId] (Returns (seqD tailC))
                    , ProbeCase "cost: Midgard tail" [boolData True, summaryD obsM, seqD oneSigner, summaryD mintS, seqD oneRed, B txId] (Returns (seqD tailM))
                    , ProbeCase "empty Cardano tail" [boolData False, summaryD eMapS, seqD eItems, summaryD eMapS, seqD ePairs, B txId] (Returns (seqD (fromJust (txInfoTailM False eMapS eItems eMapS ePairs txId))))
                    , ProbeCase "bad observers root ignored in Cardano tail" [boolData False, summaryD (Summary "\x00" 1 4), seqD oneSigner, summaryD mintS, seqD oneRed, B txId] (Returns (seqD tailC))
                    , ProbeCase "bad observers root fails in Midgard tail" [boolData True, summaryD (Summary "\x00" 1 4), seqD oneSigner, summaryD mintS, seqD oneRed, B txId] Fails
                    , ProbeCase "31B tx_id fails" [boolData False, summaryD obsC, seqD oneSigner, summaryD mintS, seqD oneRed, B (BS.take 31 txId)] Fails
                    ]
                  )
                ]
            , probes
                "script_context_v1.tx_info_from_tail_summary.mint"
                ( plam $ \a ->
                    ptxInfoFromTailSummary
                      # pat 0 a
                      # boolArg 1 a
                      # pat 2 a
                      # pat 3 a
                      # pat 4 a
                      # intArg 5 a
                      # intArg 6 a
                      # intArg 7 a
                      # pat 8 a
                      # pat 9 a
                      # pat 10 a
                )
                [ ( "cost, Cardano & Midgard"
                  , [ ProbeCase
                        "cost: Cardano tx_info from tail"
                        [slotConfigD goldenSlotConfig, boolData False, seqD oneInput, seqD eItems, seqD oneInput, I 170_000, I 4_500_000, I 4_500_600, summaryD obsC, summaryD mintS, seqD tailC]
                        (Returns (summaryD (txInfoFromTailM goldenSlotConfig False oneInput eItems oneInput 170_000 4_500_000 4_500_600 obsC mintS tailC)))
                    , ProbeCase
                        "cost: Midgard tx_info from tail"
                        [slotConfigD goldenSlotConfig, boolData True, seqD oneInput, seqD eItems, seqD oneInput, I 170_000, I (-1), I (-1), summaryD obsM, summaryD mintS, seqD tailM]
                        (Returns (summaryD (txInfoFromTailM goldenSlotConfig True oneInput eItems oneInput 170_000 (-1) (-1) obsM mintS tailM)))
                    ]
                  )
                ]
            , probes
                "script_context_v1.tx_info_summary.mint"
                ( plam $ \a ->
                    ptxInfoSummary
                      # pat 0 a
                      # boolArg 1 a
                      # pat 2 a
                      # pat 3 a
                      # pat 4 a
                      # intArg 5 a
                      # intArg 6 a
                      # intArg 7 a
                      # pat 8 a
                      # pat 9 a
                      # pat 10 a
                      # pat 11 a
                      # strArg 12 a
                )
                [ ( "cost & direct Plutus Data match"
                  , [ ProbeCase
                        "cost: full Cardano tx_info"
                        [slotConfigD goldenSlotConfig, boolData False, seqD oneInput, seqD eItems, seqD oneInput, I 170_000, I 4_500_000, I 4_500_600, summaryD obsC, seqD oneSigner, summaryD mintS, seqD oneRed, B txId]
                        (Returns (summaryD (txInfoFromTailM goldenSlotConfig False oneInput eItems oneInput 170_000 4_500_000 4_500_600 obsC mintS tailC)))
                    , ProbeCase
                        "cost: full Midgard tx_info"
                        [slotConfigD goldenSlotConfig, boolData True, seqD oneInput, seqD eItems, seqD oneInput, I 170_000, I 4_500_000, I 4_500_600, summaryD obsM, seqD oneSigner, summaryD mintS, seqD oneRed, B txId]
                        (Returns (summaryD (txInfoFromTailM goldenSlotConfig True oneInput eItems oneInput 170_000 4_500_000 4_500_600 obsM mintS tailM)))
                    , ProbeCase
                        "empty Cardano tx_info"
                        [slotConfigD preprodSlotConfig, boolData False, seqD eItems, seqD eItems, seqD eItems, I 0, I (-1), I (-1), summaryD eMapS, seqD eItems, summaryD eMapS, seqD ePairs, B txId]
                        (Returns (summaryD (txInfoFromTailM preprodSlotConfig False eItems eItems eItems 0 (-1) (-1) eMapS eMapS (fromJust (txInfoTailM False eMapS eItems eMapS ePairs txId)))))
                    , ProbeCase
                        "empty Midgard tx_info"
                        [slotConfigD preprodSlotConfig, boolData True, seqD eItems, seqD eItems, seqD eItems, I 0, I (-1), I (-1), summaryD eListS, seqD eItems, summaryD eMapS, seqD ePairs, B txId]
                        (Returns (summaryD (txInfoFromTailM preprodSlotConfig True eItems eItems eItems 0 (-1) (-1) eListS eMapS (fromJust (txInfoTailM True eListS eItems eMapS ePairs txId)))))
                    ]
                  )
                ]
            , probes
                "script_context_v1.cardano_script_info_summary.mint"
                (plam $ \a -> maybeD (pcardanoScriptInfoSummary # intArg 0 a # strArg 1 a # strArg 2 a # pat 3 a))
                [ ( "cost, spend/mint/withdraw, guards & failures"
                  , let mkCase name k h subj mo =
                          ProbeCase name [I k, B h, B subj, optionData (B <$> mo)] (expecting (optionData . fmap summaryD) (cardanoScriptInfoM k h subj mo))
                     in [ mkCase "cost: spend with inline datum" 0 sh goldenInputCbor (Just goldenOutputCbor)
                        , mkCase "cost: spend without datum" 0 sh goldenInputCbor (Just goldenSimpleOutputCbor)
                        , mkCase "cost: mint" 1 sh "" Nothing
                        , mkCase "cost: withdraw" 2 sh "" Nothing
                        , mkCase "spend with non-28B script_hash still accepted" 0 "" goldenInputCbor (Just goldenSimpleOutputCbor)
                        , mkCase "spend with bad output returns None" 0 sh goldenInputCbor (Just "\xa0")
                        , mkCase "spend with None output fails" 0 sh goldenInputCbor Nothing
                        , mkCase "spend with bad input CBOR fails" 0 sh "\x00" (Just goldenSimpleOutputCbor)
                        , mkCase "mint with Some output returns None" 1 sh "" (Just goldenSimpleOutputCbor)
                        , mkCase "receive refused in Cardano" 3 sh "" Nothing
                        , mkCase "mint with 27B hash returns None" 1 (BS.take 27 sh) "" Nothing
                        ]
                  )
                ]
            , probes
                "script_context_v1.cardano_spend_script_info_from_descriptor.mint"
                (plam $ \a -> maybeD (pcardanoSpendScriptInfoFromDescriptor # strArg 0 a # strArg 1 a))
                [ ( "cost, matching, mismatching & failing"
                  , let mkCase name subj dc =
                          ProbeCase name [B subj, B dc] (expecting (optionData . fmap summaryD) (cardanoSpendFromDescM subj dc))
                     in [ mkCase "cost: matching descriptor (with datum)" goldenInputCbor desc2
                        , mkCase "cost: matching descriptor (no datum)" (encodeInputM (BS.replicate 32 0xaa) 0) desc0
                        , mkCase "output_index mismatch returns None" goldenInputCbor desc0
                        , mkCase "bad descriptor CBOR fails" goldenInputCbor goldenOutputCbor
                        , mkCase "bad subject CBOR fails" "\x00" desc2
                        ]
                  )
                ]
            , probes
                "script_context_v1.script_context_summary.mint"
                (plam $ \a -> pscriptContextSummary # pat 0 a # pat 1 a # pat 2 a)
                [ ( "cost & context assembly"
                  , let txInfoS = txInfoFromTailM goldenSlotConfig False oneInput eItems oneInput 170_000 4_500_000 4_500_600 obsC mintS tailC
                        redS = semanticSummaryM (I 0)
                        infoS = fromJust (fromJust (scriptPurposeM 1 sh "" False))
                     in [ ProbeCase "cost: full script context" [summaryD txInfoS, summaryD redS, summaryD infoS] (Returns (summaryD (smallConstrM 0 [txInfoS, redS, infoS])))
                        , ProbeCase "empty summaries" [summaryD eMapS, summaryD eListS, summaryD (smallConstrM 1 [])] (Returns (summaryD (smallConstrM 0 [eMapS, eListS, smallConstrM 1 []])))
                        ]
                  )
                ]
            ]
