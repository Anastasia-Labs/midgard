{- | The fifth and final slice of the CEK builtin kernel
("Midgard.Lib.Cek.Builtin.Semantic") against its Aiken functions in
@cek_builtin_v1@, through all 10 probes of @cek_builtin_semantic_v1.ak@, and
against independent Haskell models and the goldens of @cek-builtin-v1.test.ak@.

Every fixed 'Returns' value comes from the independent Haskell model in
"Kernels.Cek1.Model" / this module or from the Aiken unit-test goldens — never
from the port.
-}
module Kernels.Cek5 (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Kernels.Cek1.Model
import Midgard.Lib.Cek.Builtin.Semantic
import Midgard.Lib.Data (pat)
import Plutarch.Prelude
import PlutusLedgerApi.V3 (Data (B, Constr, I, List, Map))
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Ledger)
import Testing.Probe (ProbeCase (..), Want (..), probe)

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "cek kernel, fifth slice"
    [ testGroup "cek_builtin_semantic_v1" (semanticProbes ledger)
    ]

-- Port wrappers -----------------------------------------------------------------

intAt :: Integer -> Term s (PBuiltinList PData) -> Term s PInteger
intAt i xs = pasInt # pat i xs

pbool :: Term s PBool -> Term s PData
pbool b = pif b (pconstant (Constr 1 [])) (pconstant (Constr 0 []))

c :: String -> [Data] -> Want -> ProbeCase
c name args want = ProbeCase {name, args, want}

-- Independent witness & Data-summary models -------------------------------------

uint64Max :: Integer
uint64Max = 18446744073709551615

witnessD :: Ty -> Data -> Data
witnessD t p = Constr 0 [B (tyCbor t), B (serialiseD p)]

constV :: Ty -> Data -> Data
constV t p = Constr 0 [witnessD t p]

semV :: ByteString -> Data -> Integer -> Data
semV tc s m = Constr 1 [B tc, s, I m]

opaqueV :: ByteString -> Data
opaqueV r = Constr 2 [B r]

intV :: Integer -> Data
intV = constV TInt . I

strV :: ByteString -> Data
strV = constV TStr . B

boolV :: Bool -> Data
boolV = constV TBool . boolD

unitV :: Data
unitV = constV TUnit (Constr 0 [])

dataV :: Data -> Data
dataV = constV TData

listV :: Ty -> [Data] -> Data
listV e xs = constV (TList e) (List xs)

pairV :: Ty -> Ty -> Data -> Data -> Data
pairV a b x y = constV (TPair a b) (Constr 0 [x, y])

summaryD :: ByteString -> Integer -> Integer -> Data
summaryD r cl m = Constr 0 [B r, I cl, I m]

h :: Int -> ByteString
h n = BS.replicate 32 (fromIntegral n)

noMaterialD :: Data
noMaterialD = Constr 0 [List [], List [], List [], List []]

materialD :: [Data] -> [Data] -> [Data] -> [Data] -> Data
materialD dn ln pn sp = Constr 0 [List dn, List ln, List pn, List sp]

branchHash :: ByteString -> ByteString -> Integer -> ByteString
branchHash l r len = blake ("MidgardCekBlobBranchV1\x83" <> item l <> item r <> uint len)

blobRoot :: ByteString -> ByteString
blobRoot bs
  | len <= 4095 = chunkHash bs
  | len <= 8190 = branchHash (chunkHash (BS.take 4095 bs)) (chunkHash (BS.drop 4095 bs)) len
  | otherwise =
      let left = branchHash (chunkHash (BS.take 4095 bs)) (chunkHash (BS.take 4095 (BS.drop 4095 bs))) 8190
       in branchHash left (chunkHash (BS.drop 8190 bs)) len
  where
    len = toInteger (BS.length bs)

emptyDataListHash, emptyDataPairHash :: ByteString
emptyDataListHash = blake "MidgardCekDataListNodeV1\x80"
emptyDataPairHash = blake "MidgardCekDataPairNodeV1\x80"

data Sum = Sum {sumRoot :: ByteString, sumCbor :: Integer, sumMem :: Integer}
  deriving stock (Eq, Show)

sumToData :: Sum -> Data
sumToData s = summaryD (sumRoot s) (sumCbor s) (sumMem s)

data SeqSum = SeqSum {seqRoot :: ByteString, seqLen :: Integer, seqCbor :: Integer, seqMem :: Integer}
  deriving stock (Eq, Show)

emptyDataSeq :: SeqSum
emptyDataSeq = SeqSum emptyDataListHash 0 0 0

prependSeq :: Sum -> SeqSum -> SeqSum
prependSeq hd tl =
  let len = seqLen tl + 1
      pcl = sumCbor hd + seqCbor tl
      mem = sumMem hd + seqMem tl
      r =
        blake $
          "MidgardCekDataListNodeV1\x87"
            <> item (sumRoot hd)
            <> uint (sumCbor hd)
            <> uint (sumMem hd)
            <> item (seqRoot tl)
            <> uint len
            <> uint pcl
            <> uint mem
   in SeqSum r len pcl mem

listLinkD :: Sum -> SeqSum -> Data
listLinkD hd tl =
  Constr
    0
    [ B (sumRoot hd)
    , I (sumCbor hd)
    , I (sumMem hd)
    , B (seqRoot tl)
    , I (seqLen tl + 1)
    , I (sumCbor hd + seqCbor tl)
    , I (sumMem hd + seqMem tl)
    ]

cborHeaderLen :: Integer -> Integer
cborHeaderLen n
  | n < 24 = 1
  | n < 256 = 2
  | n < 65536 = 3
  | otherwise = 5

bytesCborLen :: Integer -> Integer
bytesCborLen n
  | n <= 64 = (if n < 24 then 1 else 2) + n
  | otherwise =
      let r = n `mod` 64
       in 2 + (n `div` 64) * 66 + (if r == 0 then 0 else (if r < 24 then 1 else 2) + r)

bytesSum :: Integer -> ByteString -> Sum
bytesSum len br =
  let cl = bytesCborLen len
      m = 4 + bytesMemory len
      r = blake ("MidgardCekDataNodeV1\x85\x05" <> item br <> uint len <> uint cl <> uint m)
   in Sum r cl m

bytesNodeD :: ByteString -> Data
bytesNodeD bs =
  let len = toInteger (BS.length bs)
      br = blobRoot bs
      s = bytesSum len br
   in Constr 5 [B br, I len, I (sumCbor s), I (sumMem s)]

intSum :: Integer -> Sum
intSum n =
  let enc = serialiseD (I n)
      br = blobRoot enc
      cl = toInteger (BS.length enc)
      m = 4 + integerMemory n
      r = blake ("MidgardCekDataNodeV1\x84\x04" <> item br <> uint cl <> uint m)
   in Sum r cl m

intNodeD :: Integer -> Data
intNodeD n =
  let enc = serialiseD (I n)
      br = blobRoot enc
      s = intSum n
   in Constr 4 [B br, I (sumCbor s), I (sumMem s)]

listSum :: SeqSum -> Sum
listSum sq =
  let cl = if seqLen sq == 0 then 1 else 2 + seqCbor sq
      m = 4 + seqMem sq
      r = blake ("MidgardCekDataNodeV1\x85\x03" <> uint (seqLen sq) <> item (seqRoot sq) <> uint cl <> uint m)
   in Sum r cl m

listNodeD :: SeqSum -> Data
listNodeD sq =
  let s = listSum sq
   in Constr 3 [I (seqLen sq), B (seqRoot sq), I (sumCbor s), I (sumMem s)]

smallConstrSum :: Integer -> SeqSum -> Sum
smallConstrSum tag sq =
  let cl = (if tag <= 6 then 2 else 3) + (if seqLen sq == 0 then 1 else 2 + seqCbor sq)
      m = 4 + seqMem sq
      r = blake ("MidgardCekDataNodeV1\x86\x00" <> uint tag <> uint (seqLen sq) <> item (seqRoot sq) <> uint cl <> uint m)
   in Sum r cl m

smallConstrNodeD :: Integer -> SeqSum -> Data
smallConstrNodeD tag sq =
  let s = smallConstrSum tag sq
   in Constr 0 [I tag, I (seqLen sq), B (seqRoot sq), I (sumCbor s), I (sumMem s)]

largeConstrSum :: Integer -> SeqSum -> Sum
largeConstrSum tag sq =
  let raw = serialiseD (I tag)
      cr = blobRoot raw
      ccl = toInteger (BS.length raw)
      cm = 4 + integerMemory tag
      fcl = if seqLen sq == 0 then 1 else 2 + seqCbor sq
      cl = 3 + ccl + fcl
      m = 4 + seqMem sq
      r = blake ("MidgardCekDataNodeV1\x88\x01" <> item cr <> uint ccl <> uint cm <> uint (seqLen sq) <> item (seqRoot sq) <> uint cl <> uint m)
   in Sum r cl m

largeConstrNodeD :: Integer -> SeqSum -> Data
largeConstrNodeD tag sq =
  let raw = serialiseD (I tag)
      cr = blobRoot raw
      ccl = toInteger (BS.length raw)
      cm = 4 + integerMemory tag
      s = largeConstrSum tag sq
   in Constr 1 [B cr, I ccl, I cm, I (seqLen sq), B (seqRoot sq), I (sumCbor s), I (sumMem s)]

pairNodeD :: Sum -> Sum -> ByteString -> Integer -> Integer -> Integer -> Data
pairNodeD ks vs tr len pcl m =
  Constr 0 [B (sumRoot ks), I (sumCbor ks), I (sumMem ks), B (sumRoot vs), I (sumCbor vs), I (sumMem vs), B tr, I len, I pcl, I m]

mapSumAndNode :: [(Sum, Sum)] -> (Sum, Data, [Data])
mapSumAndNode [] =
  let r = blake ("MidgardCekDataNodeV1\x85\x02\x00" <> item emptyDataPairHash <> uint 1 <> uint 4)
      s = Sum r 1 4
   in (s, Constr 2 [I 0, B emptyDataPairHash, I 1, I 4], [])
mapSumAndNode ps =
  let go [] = (emptyDataPairHash, 0 :: Integer, 0 :: Integer, 0 :: Integer, [])
      go ((ks, vs) : rest) =
        let (tr, tlen, tcl, tm, _) = go rest
            len = tlen + 1
            pcl = sumCbor ks + sumCbor vs + tcl
            m = sumMem ks + sumMem vs + tm
            r =
              blake $
                "MidgardCekDataPairNodeV1\x8a"
                  <> item (sumRoot ks)
                  <> uint (sumCbor ks)
                  <> uint (sumMem ks)
                  <> item (sumRoot vs)
                  <> uint (sumCbor vs)
                  <> uint (sumMem vs)
                  <> item tr
                  <> uint len
                  <> uint pcl
                  <> uint m
         in (r, len, pcl, m, [pairNodeD ks vs tr len pcl m])
      (pr, plen, ppcl, pm, firstPair) = go ps
      cl = cborHeaderLen plen + ppcl
      m = 4 + pm
      r = blake ("MidgardCekDataNodeV1\x85\x02" <> uint plen <> item pr <> uint cl <> uint m)
   in (Sum r cl m, Constr 2 [I plen, B pr, I cl, I m], firstPair)

dataSumModel :: Data -> Sum
dataSumModel = \case
  I n -> intSum n
  B bs -> bytesSum (toInteger (BS.length bs)) (blobRoot bs)
  List xs -> listSum (foldr (prependSeq . dataSumModel) emptyDataSeq xs)
  Constr tag fs
    | tag >= 0 && tag <= 127 -> smallConstrSum tag (foldr (prependSeq . dataSumModel) emptyDataSeq fs)
    | tag > 127 -> largeConstrSum tag (foldr (prependSeq . dataSumModel) emptyDataSeq fs)
    | otherwise -> error "negative constr tag"
  Map ps ->
    let (s, _, _) = mapSumAndNode [(dataSumModel k, dataSumModel v) | (k, v) <- ps]
     in s

semDataV :: Sum -> Data
semDataV s = semV (tyCbor TData) (sumToData s) (sumMem s)

semIntV :: Integer -> Data
semIntV n =
  let s = intSum n
   in semV (tyCbor TInt) (sumToData s) (sumMem s - 4)

semBytesV :: ByteString -> Data
semBytesV bs =
  let s = bytesSum (toInteger (BS.length bs)) (blobRoot bs)
   in semV (tyCbor TBytes) (sumToData s) (sumMem s - 4)

-- Fixtures for wide Data/List/Pair semantic operations --------------------------

wideBs :: ByteString
wideBs = BS.replicate 9000 0x2a

wideBsSum :: Sum
wideBsSum = bytesSum 9000 (blobRoot wideBs)

wideBsNode :: Data
wideBsNode = bytesNodeD wideBs

-- [B <9000B>] as semantic List<Data>
wideDataListSeq :: SeqSum
wideDataListSeq = prependSeq wideBsSum emptyDataSeq

wideDataListSum :: Sum
wideDataListSum = listSum wideDataListSeq

wideDataListV :: Data
wideDataListV = semV (tyCbor (TList TData)) (sumToData wideDataListSum) (seqMem wideDataListSeq)

wideDataListNode :: Data
wideDataListNode = listNodeD wideDataListSeq

wideDataListLink :: Data
wideDataListLink = listLinkD wideBsSum emptyDataSeq

-- (B <9000B>, I 0) as semantic Pair<Data, Data>
widePairData :: (Data, Data, Data, Data)
widePairData =
  let s2 = intSum 0
      n2 = intNodeD 0
      sq2 = prependSeq s2 emptyDataSeq
      l2 = listLinkD s2 emptyDataSeq
      sq1 = prependSeq wideBsSum sq2
      l1 = listLinkD wideBsSum sq2
      pSum = smallConstrSum 0 sq1
      topNode = smallConstrNodeD 0 sq1
      src = semV (tyCbor (TPair TData TData)) (sumToData pSum) (sumMem wideBsSum + sumMem s2)
      mat = materialD [topNode, wideBsNode, n2] [l1, l2] [] []
   in (src, mat, semDataV wideBsSum, semDataV s2)

-- Empty List<Data> semantic & node
emptyDataListV :: Data
emptyDataListV = listV TData []

emptyDataListNode :: Data
emptyDataListNode = listNodeD emptyDataSeq

-- All 10 probes of cek_builtin_semantic_v1.ak -----------------------------------

semanticProbes :: Ledger -> [TestTree]
semanticProbes ledger =
  let (wpSrc, wpMat, wpFirst, wpSecond) = widePairData
      (mapSum, mapNode, mapPairNodes) = mapSumAndNode [(intSum 1, wideBsSum)]
      smallConstrSq = prependSeq wideBsSum emptyDataSeq
      smallConstrS = smallConstrSum 3 smallConstrSq
      largeConstrS = largeConstrSum 200 smallConstrSq
      largeConstrMaxS = largeConstrSum uint64Max emptyDataSeq
      -- Pair (Integer, List<Data>) expected output of unConstrData
      unconstrPairS tag sq =
        let cs = intSum tag
            fs = listSum sq
            ps = smallConstrSum 0 (prependSeq cs (prependSeq fs emptyDataSeq))
         in semV (tyCbor (TPair TInt (TList TData))) (sumToData ps) (sumMem cs - 4 + seqMem sq)
   in [ probe
          ledger
          "cek_builtin_semantic_v1.verify_semantic_choose_data.mint"
          (plam $ \r -> pbool (pverifySemanticChooseData # (pasList # pat 0 r) # pat 1 r # pat 2 r))
          [ let branches = [intV 10, intV 20, intV 30, intV 40, intV 50]
                mat = materialD [smallConstrNodeD 3 smallConstrSq] [listLinkD wideBsSum emptyDataSeq] [] []
             in c "cost: ConstrSmallData selects branch 0" [List (semDataV smallConstrS : branches), intV 10, mat] (Returns (boolD True))
          , let branches = [intV 10, intV 20, intV 30, intV 40, intV 50]
                mat = materialD [largeConstrNodeD 200 smallConstrSq] [listLinkD wideBsSum emptyDataSeq] [] []
             in c "ConstrLargeData selects branch 0" [List (semDataV largeConstrS : branches), intV 10, mat] (Returns (boolD True))
          , let branches = [intV 10, intV 20, intV 30, intV 40, intV 50]
                mat = materialD [mapNode] [] mapPairNodes []
             in c "cost: MapData selects branch 1" [List (semDataV mapSum : branches), intV 20, mat] (Returns (boolD True))
          , let branches = [intV 10, intV 20, intV 30, intV 40, intV 50]
                mat = materialD [wideDataListNode] [wideDataListLink] [] []
             in c "ListData selects branch 2" [List (semDataV wideDataListSum : branches), intV 30, mat] (Returns (boolD True))
          , let branches = [intV 10, intV 20, intV 30, intV 40, intV 50]
                mat = materialD [intNodeD 7] [] [] []
             in c "IntegerData selects branch 3" [List (semDataV (intSum 7) : branches), intV 40, mat] (Returns (boolD True))
          , let branches = [intV 10, intV 20, intV 30, intV 40, intV 50]
                mat = materialD [wideBsNode] [] [] []
             in c "BytesData selects branch 4" [List (semDataV wideBsSum : branches), intV 50, mat] (Returns (boolD True))
          , let branches = [intV 10, intV 20, intV 30, intV 40, intV 50]
                mat = materialD [wideBsNode] [] [] []
             in c "wrong branch returns False" [List (semDataV wideBsSum : branches), intV 40, mat] (Returns (boolD False))
          , let branches = [intV 10, intV 20, intV 30, intV 40, intV 50]
                mat = materialD [intNodeD 99] [] [] []
             in c "mismatched node fails" [List (semDataV (intSum 7) : branches), intV 40, mat] Fails
          ]
      , probe
          ledger
          "cek_builtin_semantic_v1.verify_semantic_pair.mint"
          (plam $ \r -> pbool (pverifySemanticPair # intAt 0 r # (pasList # pat 1 r) # pat 2 r # pat 3 r))
          [ c "cost: fstPair wide semantic pair" [I 29, List [wpSrc], wpFirst, wpMat] (Returns (boolD True))
          , c "cost: sndPair wide semantic pair" [I 30, List [wpSrc], wpSecond, wpMat] (Returns (boolD True))
          , c "fstPair wrong result returns False" [I 29, List [wpSrc], wpSecond, wpMat] (Returns (boolD False))
          , let ip1 = intSum 5
                ip2 = dataSumModel (boolD True)
                ipSq2 = prependSeq ip2 emptyDataSeq
                ipSq1 = prependSeq ip1 ipSq2
                ipMat = materialD [smallConstrNodeD 0 ipSq1, intNodeD 5, Constr 0 [I 1, I 0, B emptyDataListHash, I 3, I 4]] [listLinkD ip1 ipSq2, listLinkD ip2 emptyDataSeq] [] []
             in c "sndPair inline (Int, Bool) pair" [I 30, List [pairV TInt TBool (I 5) (boolD True)], boolV True, ipMat] (Returns (boolD True))
          , c "invalid tag 31 fails" [I 31, List [wpSrc], wpFirst, wpMat] Fails
          ]
      , probe
          ledger
          "cek_builtin_semantic_v1.verify_semantic_data_construct.mint"
          (plam $ \r -> pbool (pverifySemanticDataConstruct # intAt 0 r # (pasList # pat 1 r) # pat 2 r # pat 3 r))
          [ let mat = materialD [wideDataListNode] [wideDataListLink] [] []
             in c "cost: constrData small tag (inline int)" [I 37, List [intV 3, wideDataListV], semDataV smallConstrS, mat] (Returns (boolD True))
          , let mat = materialD [emptyDataListNode] [] [] []
             in c "constrData largest uint64 (inline int)" [I 37, List [intV uint64Max, emptyDataListV], semDataV largeConstrMaxS, mat] (Returns (boolD True))
          , let mat = materialD [intNodeD uint64Max, emptyDataListNode] [] [] [B (serialiseD (I uint64Max))]
             in c "cost: constrData largest uint64 (semantic int)" [I 37, List [semIntV uint64Max, emptyDataListV], semDataV largeConstrMaxS, mat] (Returns (boolD True))
          , let mat = materialD [intNodeD (-1), emptyDataListNode] [] [] [B (serialiseD (I (-1)))]
             in c "constrData -1 fails" [I 37, List [semIntV (-1), emptyDataListV], semDataV largeConstrMaxS, mat] Fails
          , let mat = materialD [intNodeD (uint64Max + 1), emptyDataListNode] [] [] [B (serialiseD (I (uint64Max + 1)))]
             in c "constrData 2^64 fails" [I 37, List [semIntV (uint64Max + 1), emptyDataListV], semDataV largeConstrMaxS, mat] Fails
          , let mat = materialD [smallConstrNodeD 3 smallConstrSq] [listLinkD wideBsSum emptyDataSeq] [] []
             in c "cost: unConstrData ConstrSmallData" [I 42, List [semDataV smallConstrS], unconstrPairS 3 smallConstrSq, mat] (Returns (boolD True))
          , let mat = materialD [largeConstrNodeD 200 smallConstrSq] [listLinkD wideBsSum emptyDataSeq] [] [B (serialiseD (I 200))]
             in c "cost: unConstrData ConstrLargeData" [I 42, List [semDataV largeConstrS], unconstrPairS 200 smallConstrSq, mat] (Returns (boolD True))
          , let mat = materialD [largeConstrNodeD 200 smallConstrSq] [listLinkD wideBsSum emptyDataSeq] [] [B (serialiseD (I 127))]
             in c "unConstrData ConstrLargeData with small preimage fails" [I 42, List [semDataV largeConstrS], unconstrPairS 200 smallConstrSq, mat] Fails
          , let raw = serialiseD (I 200)
                cr = blobRoot raw
                ccl = toInteger (BS.length raw)
                fcl = 2 + seqCbor smallConstrSq
                cl = 3 + ccl + fcl
                m = 4 + seqMem smallConstrSq
                badCm = 6 -- exact is 5 (4 + integerMemory 200)
                r = blake ("MidgardCekDataNodeV1\x88\x01" <> item cr <> uint ccl <> uint badCm <> uint 1 <> item (seqRoot smallConstrSq) <> uint cl <> uint m)
                badNode = Constr 1 [B cr, I ccl, I badCm, I 1, B (seqRoot smallConstrSq), I cl, I m]
                badSrc = semDataV (Sum r cl m)
                mat = materialD [badNode] [listLinkD wideBsSum emptyDataSeq] [] [B raw]
             in c "unConstrData ConstrLargeData with wrong constructor_memory fails" [I 42, List [badSrc], unconstrPairS 200 smallConstrSq, mat] Fails
          , let mat = materialD [smallConstrNodeD 3 smallConstrSq] [listLinkD wideBsSum emptyDataSeq] [] [B (serialiseD (I 3))]
             in c "unConstrData ConstrSmallData with extra scalar_preimage fails" [I 42, List [semDataV smallConstrS], unconstrPairS 3 smallConstrSq, mat] Fails
          , let mat = materialD [intNodeD 1] [] [] []
             in c "unConstrData on IntegerData fails" [I 42, List [semDataV (intSum 1)], unconstrPairS 0 emptyDataSeq, mat] Fails
          , c "other tag 38 returns False" [I 38, List [], unitV, noMaterialD] (Returns (boolD False))
          ]
      , probe
          ledger
          "cek_builtin_semantic_v1.verify_semantic_data_scalar.mint"
          (plam $ \r -> pbool (pverifySemanticDataScalar # intAt 0 r # (pasList # pat 1 r) # pat 2 r # pat 3 r))
          [ let mat = materialD [wideDataListNode] [wideDataListLink] [] []
             in c "cost: listData wide semantic list" [I 39, List [wideDataListV], semDataV wideDataListSum, mat] (Returns (boolD True))
          , let mat = materialD [intNodeD (uint64Max + 1)] [] [] []
             in c "cost: iData bignum (2^64)" [I 40, List [semIntV (uint64Max + 1)], semDataV (intSum (uint64Max + 1)), mat] (Returns (boolD True))
          , let mat = materialD [wideBsNode] [] [] []
             in c "cost: bData 9000B bytes" [I 41, List [semBytesV wideBs], semDataV wideBsSum, mat] (Returns (boolD True))
          , let mat = materialD [wideDataListNode] [wideDataListLink] [] []
             in c "cost: unListData wide semantic list" [I 44, List [semDataV wideDataListSum], wideDataListV, mat] (Returns (boolD True))
          , let mat = materialD [intNodeD (-uint64Max - 2)] [] [] []
             in c "unIData neg bignum (-2^64-1)" [I 45, List [semDataV (intSum (-uint64Max - 2))], semIntV (-uint64Max - 2), mat] (Returns (boolD True))
          , let mat = materialD [wideBsNode] [] [] []
             in c "unBData 9000B bytes" [I 46, List [semDataV wideBsSum], semBytesV wideBs, mat] (Returns (boolD True))
          , let mat = materialD [wideBsNode] [] [] []
             in c "iData on BytesData node fails" [I 40, List [semBytesV wideBs], semDataV wideBsSum, mat] Fails
          , let mat = materialD [wideBsNode] [] [] []
             in c "bData wrong memory on input returns False" [I 41, List [semV (tyCbor TBytes) (sumToData wideBsSum) (sumMem wideBsSum - 3)], semDataV wideBsSum, mat] (Returns (boolD False))
          , let mat = materialD [intNodeD 42] [] [] []
             in c "iData inline integer constant" [I 40, List [intV 42], semDataV (intSum 42), mat] (Returns (boolD True))
          , c "other tag 43 returns False" [I 43, List [], unitV, noMaterialD] (Returns (boolD False))
          ]
      , probe
          ledger
          "cek_builtin_semantic_v1.verify_semantic_data_misc.mint"
          (plam $ \r -> pbool (pverifySemanticDataMisc # intAt 0 r # (pasList # pat 1 r) # pat 2 r # pat 3 r))
          [ c "cost: equalsData equal wide semantic" [I 47, List [semDataV wideBsSum, semDataV wideBsSum], boolV True, noMaterialD] (Returns (boolD True))
          , c "equalsData unequal (-6 vs -5)" [I 47, List [dataV (I (-6)), dataV (I (-5))], boolV False, noMaterialD] (Returns (boolD True))
          , c "equalsData wrong verdict returns False" [I 47, List [semDataV wideBsSum, semDataV wideBsSum], boolV False, noMaterialD] (Returns (boolD False))
          , c "cost: mkPairData wide semantic" [I 48, List [semDataV wideBsSum, semDataV (intSum 0)], wpSrc, noMaterialD] (Returns (boolD True))
          , c "cost: mkNilData" [I 49, List [unitV], listV TData [], noMaterialD] (Returns (boolD True))
          , c "cost: mkNilPairData" [I 50, List [unitV], listV (TPair TData TData) [], noMaterialD] (Returns (boolD True))
          , c "mkNilData non-empty witness fails" [I 49, List [unitV], listV TData [], materialD [intNodeD 0] [] [] []] Fails
          , c "other tag 51 returns False" [I 51, List [], unitV, noMaterialD] (Returns (boolD False))
          ]
      , probe
          ledger
          "cek_builtin_semantic_v1.verify_semantic_list_construct.mint"
          (plam $ \r -> pbool (pverifySemanticListConstruct # intAt 0 r # (pasList # pat 1 r) # pat 2 r # pat 3 r))
          [ let mat = materialD [emptyDataListNode] [] [] []
             in c "chooseList empty selects when_empty" [I 31, List [emptyDataListV, intV 1, intV 2], intV 1, mat] (Returns (boolD True))
          , let mat = materialD [wideDataListNode] [wideDataListLink] [] []
             in c "cost: chooseList non-empty selects when_nonempty" [I 31, List [wideDataListV, intV 1, intV 2], intV 2, mat] (Returns (boolD True))
          , let mat = materialD [emptyDataListNode] [] [] []
             in c "nullList empty -> True" [I 35, List [emptyDataListV], boolV True, mat] (Returns (boolD True))
          , let mat = materialD [wideDataListNode] [wideDataListLink] [] []
             in c "nullList non-empty -> False" [I 35, List [wideDataListV], boolV False, mat] (Returns (boolD True))
          , let newSeq = prependSeq (intSum 7) wideDataListSeq
                res = semV (tyCbor (TList TData)) (sumToData (listSum newSeq)) (sumMem (intSum 7) + seqMem wideDataListSeq)
                mat = materialD [wideDataListNode] [wideDataListLink] [] []
             in c "cost: mkCons semantic Data onto wide list" [I 32, List [semDataV (intSum 7), wideDataListV], res, mat] (Returns (boolD True))
          , let badItem = semV (tyCbor TData) (sumToData (intSum 7)) (sumMem (intSum 7) + 1)
                newSeq = prependSeq (intSum 7) wideDataListSeq
                res = semV (tyCbor (TList TData)) (sumToData (listSum newSeq)) (sumMem (intSum 7) + 1 + seqMem wideDataListSeq)
                mat = materialD [wideDataListNode] [wideDataListLink] [] []
             in c "mkCons unbound semantic item memory returns False" [I 32, List [badItem, wideDataListV], res, mat] (Returns (boolD False))
          , let mat = materialD [emptyDataListNode] [] [] []
             in c "mkCons inline string onto empty list<string>" [I 32, List [strV "hello", listV TStr []], listV TStr [B "hello"], mat] (Returns (boolD True))
          , let mat = materialD [wideDataListNode] [wideDataListLink] [] []
             in c "mkCons element type mismatch fails" [I 32, List [intV 7, wideDataListV], wideDataListV, mat] Fails
          , c "other tag 33 returns False" [I 33, List [], unitV, noMaterialD] (Returns (boolD False))
          ]
      , probe
          ledger
          "cek_builtin_semantic_v1.verify_semantic_list_select.mint"
          (plam $ \r -> pbool (pverifySemanticListSelect # intAt 0 r # (pasList # pat 1 r) # pat 2 r # pat 3 r))
          [ let mat = materialD [wideDataListNode, wideBsNode] [wideDataListLink] [] []
             in c "cost: headList wide semantic list" [I 33, List [wideDataListV], semDataV wideBsSum, mat] (Returns (boolD True))
          , let mat = materialD [wideDataListNode, wideBsNode] [wideDataListLink] [] []
             in c "cost: tailList wide semantic list" [I 34, List [wideDataListV], emptyDataListV, mat] (Returns (boolD True))
          , let i1 = intSum 1
                i2 = intSum 2
                tSeq = prependSeq i2 emptyDataSeq
                aSeq = prependSeq i1 tSeq
                mat = materialD [listNodeD aSeq, intNodeD 1] [listLinkD i1 tSeq, listLinkD i2 emptyDataSeq] [] []
             in c "tailList inline 2-int list" [I 34, List [listV TInt [I 1, I 2]], listV TInt [I 2], mat] (Returns (boolD True))
          , let mat = materialD [wideDataListNode, wideBsNode] [wideDataListLink] [] []
             in c "headList wrong result returns False" [I 33, List [wideDataListV], semDataV (intSum 0), mat] (Returns (boolD False))
          , c "other tag 31 returns False" [I 31, List [], unitV, noMaterialD] (Returns (boolD False))
          ]
      , probe
          ledger
          "cek_builtin_semantic_v1.verify_semantic_builtin.mint"
          (plam $ \r -> pbool (pverifySemanticBuiltin # intAt 0 r # (pasList # pat 1 r) # pat 2 r # pat 3 r))
          [ c "cost: tag 29 fstPair" [I 29, List [wpSrc], wpFirst, wpMat] (Returns (boolD True))
          , let mat = materialD [wideDataListNode, wideBsNode] [wideDataListLink] [] []
             in c "cost: tag 33 headList" [I 33, List [wideDataListV], semDataV wideBsSum, mat] (Returns (boolD True))
          , let branches = [intV 10, intV 20, intV 30, intV 40, intV 50]
                mat = materialD [wideBsNode] [] [] []
             in c "tag 36 chooseData" [I 36, List (semDataV wideBsSum : branches), intV 50, mat] (Returns (boolD True))
          , let mat = materialD [largeConstrNodeD 200 smallConstrSq] [listLinkD wideBsSum emptyDataSeq] [] [B (serialiseD (I 200))]
             in c "cost: tag 42 unConstrData large" [I 42, List [semDataV largeConstrS], unconstrPairS 200 smallConstrSq, mat] (Returns (boolD True))
          , c "tag 47 equalsData" [I 47, List [semDataV wideBsSum, semDataV wideBsSum], boolV True, noMaterialD] (Returns (boolD True))
          , c "tag 38 mapData returns False" [I 38, List [], unitV, noMaterialD] (Returns (boolD False))
          , c "tag 0 addInteger returns False" [I 0, List [], unitV, noMaterialD] (Returns (boolD False))
          , c "tag 52 returns False" [I 52, List [], unitV, noMaterialD] (Returns (boolD False))
          ]
      , probe
          ledger
          "cek_builtin_semantic_v1.verify_semantic_builtin_failure.mint"
          (plam $ \r -> pbool (pverifySemanticBuiltinFailure # intAt 0 r # (pasList # pat 1 r) # pat 2 r))
          [ let mat = materialD [intNodeD (uint64Max + 1)] [] [] []
             in c "cost: tag 37 constrData oversized by node memory (>= 6)" [I 37, List [semIntV (uint64Max + 1), emptyDataListV], mat] (Returns (boolD True))
          , let mat = materialD [intNodeD uint64Max] [] [] []
             in c "tag 37 constrData one-word int (mem 5) returns False" [I 37, List [semIntV uint64Max, emptyDataListV], mat] (Returns (boolD False))
          , let mat = materialD [intNodeD (-1)] [] [] [B (serialiseD (I (-1)))]
             in c "cost: tag 37 constrData negative via scalar_preimage" [I 37, List [semIntV (-1), emptyDataListV], mat] (Returns (boolD True))
          , let mat = materialD [intNodeD 0] [] [] [B (serialiseD (I 0))]
             in c "tag 37 constrData valid 0 via scalar_preimage returns False" [I 37, List [semIntV 0, emptyDataListV], mat] (Returns (boolD False))
          , let mat = materialD [intNodeD (-1)] [] [] [B (serialiseD (I (-1))), B (serialiseD (I (-1)))]
             in c "tag 37 two scalar_preimages returns False" [I 37, List [semIntV (-1), emptyDataListV], mat] (Returns (boolD False))
          , let mat = materialD [emptyDataListNode] [] [] []
             in c "tag 33 headList empty" [I 33, List [emptyDataListV], mat] (Returns (boolD True))
          , let mat = materialD [wideDataListNode] [wideDataListLink] [] []
             in c "tag 34 tailList non-empty returns False" [I 34, List [wideDataListV], mat] (Returns (boolD False))
          , let mat = materialD [wideBsNode] [] [] []
             in c "cost: tag 42 unConstrData on BytesData" [I 42, List [semDataV wideBsSum], mat] (Returns (boolD True))
          , let mat = materialD [largeConstrNodeD 200 smallConstrSq] [listLinkD wideBsSum emptyDataSeq] [] []
             in c "tag 42 unConstrData on ConstrLargeData returns False" [I 42, List [semDataV largeConstrS], mat] (Returns (boolD False))
          , let mat = materialD [wideBsNode] [] [] []
             in c "tag 43 unMapData on BytesData" [I 43, List [semDataV wideBsSum], mat] (Returns (boolD True))
          , let mat = materialD [mapNode] [] mapPairNodes []
             in c "tag 43 unMapData on MapData returns False" [I 43, List [semDataV mapSum], mat] (Returns (boolD False))
          , let mat = materialD [intNodeD 1] [] [] []
             in c "tag 44 unListData on IntegerData" [I 44, List [semDataV (intSum 1)], mat] (Returns (boolD True))
          , let mat = materialD [wideBsNode] [] [] []
             in c "tag 45 unIData on BytesData" [I 45, List [semDataV wideBsSum], mat] (Returns (boolD True))
          , let mat = materialD [intNodeD 1] [] [] []
             in c "tag 46 unBData on IntegerData" [I 46, List [semDataV (intSum 1)], mat] (Returns (boolD True))
          , let mat = materialD [wideBsNode] [] [] []
             in c "tag 46 unBData on BytesData returns False" [I 46, List [semDataV wideBsSum], mat] (Returns (boolD False))
          , let mat = materialD [wideBsNode] [] [] []
             in c "tag 37 BytesData node with empty preimages fails" [I 37, List [semIntV (uint64Max + 1), emptyDataListV], mat] Fails
          , let mat = materialD [wideBsNode] [] [] []
             in c "tag 37 opaque index fails" [I 37, List [opaqueV (h 1), emptyDataListV], mat] Fails
          ]
      , probe
          ledger
          "cek_builtin_semantic_v1.verify_semantic_failure_material.mint"
          (plam $ \r -> pbool (pverifySemanticFailureMaterial # intAt 0 r # (pasList # pat 1 r) # pat 2 r))
          [ let mat = materialD [emptyDataListNode] [] [] []
             in c "cost: tag 33 headList empty" [I 33, List [emptyDataListV], mat] (Returns (boolD True))
          , let mat = materialD [wideBsNode] [] [] []
             in c "cost: tag 42 unConstrData on BytesData" [I 42, List [semDataV wideBsSum], mat] (Returns (boolD True))
          , let mat = materialD [wideDataListNode] [wideDataListLink] [] []
             in c "tag 45 unIData on ListData" [I 45, List [semDataV wideDataListSum], mat] (Returns (boolD True))
          , let mat = materialD [wideBsNode] [] [] []
             in c "tag 46 unBData on BytesData returns False" [I 46, List [semDataV wideBsSum], mat] (Returns (boolD False))
          , let mat = materialD [wideBsNode] [] [] []
             in c "unknown tag 0 returns False" [I 0, List [semDataV wideBsSum], mat] (Returns (boolD False))
          , c "unknown tag 0 with bad witness fails" [I 0, List [semDataV wideBsSum], noMaterialD] Fails
          ]
      ]
