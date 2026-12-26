{- | The fourth slice of the CEK builtin kernel ("Midgard.Lib.Cek.Builtin.Failure"
and "Midgard.Lib.Cek.Builtin.Semantic.Core") against its Aiken functions in
@cek_builtin_v1@, through the probes of @cek_builtin_failure_v1.ak@ and
@cek_builtin_case_constant_v1.ak@, and against independent Haskell models and
the goldens of @cek-case-constant-v1.test.ak@ and @cek-builtin-pv11-v1.test.ak@.

Every fixed 'Returns' value comes from the independent Haskell model in
"Kernels.Cek1.Model" / this module or from the Aiken unit-test goldens — never
from the port.
-}
module Kernels.Cek4 (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import Kernels.Cek1.Model
import Midgard.Lib.Cek.Builtin.Failure
import Midgard.Lib.Cek.Builtin.Semantic.Core
import Midgard.Lib.Data (pat, pconstrOf)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Scripts (compiled)
import Plutarch.Prelude
import Plutarch.Script (Script)
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3 (Data (B, Constr, I, List, Map))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Testing.Differential (Ledger, evaluated)
import Testing.Probe (ProbeCase (..), Want (..), probe)

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "cek kernel, fourth slice"
    [ testGroup "model and private helpers" helperChecks
    , testGroup "cek_builtin_failure_v1" (failureProbes ledger)
    , testGroup "cek_builtin_case_constant_v1" (caseConstantProbes ledger)
    ]

-- Port wrappers -----------------------------------------------------------------

bytesAt :: Integer -> Term s (PBuiltinList PData) -> Term s PByteString
bytesAt i xs = pasByteStr # pat i xs

intAt :: Integer -> Term s (PBuiltinList PData) -> Term s PInteger
intAt i xs = pasInt # pat i xs

pbool :: Term s PBool -> Term s PData
pbool b = pif b (pconstant (Constr 1 [])) (pconstant (Constr 0 []))

c :: String -> [Data] -> Want -> ProbeCase
c name args want = ProbeCase {name, args, want}

evalScript :: Script -> [Data] -> Maybe Data
evalScript s args = case evaluated s args of
  (Just (PLC.Some (PLC.ValueOf PLC.DefaultUniData d)), _) -> Just d
  _ -> Nothing

-- Witness builders & independent models -----------------------------------------

int64Min, int64Max, uint64Max :: Integer
int64Min = -9223372036854775808
int64Max = 9223372036854775807
uint64Max = 18446744073709551615

minValQty, maxValQty :: Integer
minValQty = -170141183460469231731687303715884105728
maxValQty = 170141183460469231731687303715884105727

witnessD :: Ty -> Data -> Data
witnessD t p = Constr 0 [B (tyCbor t), B (serialiseD p)]

constV :: Ty -> Data -> Data
constV t p = Constr 0 [witnessD t p]

rawConstV :: ByteString -> ByteString -> Data
rawConstV tc pc = Constr 0 [Constr 0 [B tc, B pc]]

semV :: ByteString -> Data -> Integer -> Data
semV tc s m = Constr 1 [B tc, s, I m]

opaqueV :: ByteString -> Data
opaqueV r = Constr 2 [B r]

mlV :: ByteString -> Data
mlV r = Constr 3 [B r]

rtConstV :: Ty -> Data -> Data
rtConstV t p = Constr 0 [witnessD t p]

rtLambdaV :: ByteString -> ByteString -> Data
rtLambdaV b e = Constr 2 [B b, B e]

rtDelayV :: ByteString -> ByteString -> Data
rtDelayV b e = Constr 3 [B b, B e]

intV :: Integer -> Data
intV = constV TInt . I

bytesV :: ByteString -> Data
bytesV = constV TBytes . B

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

arrayV :: Ty -> [Data] -> Data
arrayV e xs = constV (TArray e) (List xs)

pairV :: Ty -> Ty -> Data -> Data -> Data
pairV a b x y = constV (TPair a b) (Constr 0 [x, y])

valV :: Data -> Data
valV = constV TValue

g1V :: ByteString -> Data
g1V = constV TG1 . B

g2V :: ByteString -> Data
g2V = constV TG2 . B

summaryD :: ByteString -> Integer -> Integer -> Data
summaryD r cl m = Constr 0 [B r, I cl, I m]

h :: Int -> ByteString
h n = BS.replicate 32 (fromIntegral n)

noneD :: Data
noneD = Constr 1 []

someD :: Data -> Data
someD x = Constr 0 [x]

noMaterialD :: Data
noMaterialD = Constr 0 [List [], List [], List [], List []]

materialD :: [Data] -> [Data] -> [Data] -> [Data] -> Data
materialD dn ln pn sp = Constr 0 [List dn, List ln, List pn, List sp]

-- Independent Data summary & node model (matches cek-data-v1.ak) ----------------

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

seqToData :: SeqSum -> Data
seqToData s = Constr 0 [B (seqRoot s), I (seqLen s), I (seqCbor s), I (seqMem s)]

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

bytesMem :: Integer -> Integer
bytesMem 0 = 1
bytesMem n = ((n - 1) `div` 8) + 1

intMem :: Integer -> Integer
intMem 0 = 1
intMem n = go (abs n) 0
  where
    go 0 acc = acc
    go m acc = go (m `div` 18446744073709551616) (acc + 1)

bytesSum :: Integer -> ByteString -> Sum
bytesSum len br =
  let cl = bytesCborLen len
      m = 4 + bytesMem len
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
      m = 4 + intMem n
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

listNodeD :: SeqSum -> Integer -> Data
listNodeD sq cborSkew =
  let s = listSum sq
   in Constr 3 [I (seqLen sq), B (seqRoot sq), I (sumCbor s + cborSkew), I (sumMem s)]

smallConstrSum :: Integer -> SeqSum -> Sum
smallConstrSum tag sq =
  let cl = (if tag <= 6 then 2 else 3) + (if seqLen sq == 0 then 1 else 2 + seqCbor sq)
      m = 4 + seqMem sq
      r = blake ("MidgardCekDataNodeV1\x86\x00" <> uint tag <> uint (seqLen sq) <> item (seqRoot sq) <> uint cl <> uint m)
   in Sum r cl m

smallConstrNodeD :: Integer -> SeqSum -> Integer -> Data
smallConstrNodeD tag sq cborSkew =
  let s = smallConstrSum tag sq
   in Constr 0 [I tag, I (seqLen sq), B (seqRoot sq), I (sumCbor s + cborSkew), I (sumMem s)]

hashDataNodeModel :: Data -> ByteString
hashDataNodeModel = \case
  Constr 0 [I tag, I fc, B fr, I cl, I m] ->
    blake ("MidgardCekDataNodeV1\x86\x00" <> uint tag <> uint fc <> item fr <> uint cl <> uint m)
  Constr 3 [I cnt, B ir, I cl, I m] ->
    blake ("MidgardCekDataNodeV1\x85\x03" <> uint cnt <> item ir <> uint cl <> uint m)
  Constr 4 [B cr, I cl, I m] ->
    blake ("MidgardCekDataNodeV1\x84\x04" <> item cr <> uint cl <> uint m)
  Constr 5 [B br, I bl, I cl, I m] ->
    blake ("MidgardCekDataNodeV1\x85\x05" <> item br <> uint bl <> uint cl <> uint m)
  _ -> error "hashDataNodeModel: unsupported node"

nodeSummaryModel :: Data -> Sum
nodeSummaryModel n = case n of
  Constr 0 [_, _, _, I cl, I m] -> Sum (hashDataNodeModel n) cl m
  Constr 3 [_, _, I cl, I m] -> Sum (hashDataNodeModel n) cl m
  Constr 4 [_, I cl, I m] -> Sum (hashDataNodeModel n) cl m
  Constr 5 [_, _, I cl, I m] -> Sum (hashDataNodeModel n) cl m
  _ -> error "nodeSummaryModel: unsupported node"

dataSumModel :: Data -> Sum
dataSumModel = \case
  I n -> intSum n
  B bs -> bytesSum (toInteger (BS.length bs)) (blobRoot bs)
  List xs -> listSum (foldr (prependSeq . dataSumModel) emptyDataSeq xs)
  Constr tag fs
    | tag >= 0 && tag <= 127 ->
        smallConstrSum tag (foldr (prependSeq . dataSumModel) emptyDataSeq fs)
    | otherwise -> error "dataSumModel: large constr not used"
  Map ps ->
    let go [] = (emptyDataPairHash, 0 :: Integer, 0 :: Integer, 0 :: Integer)
        go ((k, v) : rest) =
          let ks = dataSumModel k
              vs = dataSumModel v
              (tr, tlen, tcl, tm) = go rest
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
           in (r, len, pcl, m)
        (pr, plen, ppcl, pm) = go ps
        cl = cborHeaderLen plen + ppcl
        m = 4 + pm
        r = blake ("MidgardCekDataNodeV1\x85\x02" <> uint plen <> item pr <> uint cl <> uint m)
     in Sum r cl m

semConstRoot :: ByteString -> Sum -> Integer -> ByteString
semConstRoot tc s m =
  constantHash (chunkHash tc) (sumRoot s) (sumCbor s) (sumRoot s) m

inlineConstRoot :: Ty -> Data -> ByteString
inlineConstRoot t d =
  let s = dataSumModel d
   in semConstRoot (tyCbor t) s (semMemory t d)

lambdaHash, delayHash :: ByteString -> ByteString -> ByteString
lambdaHash b e = valueHash ("\x83\x01" <> item b <> item e)
delayHash b e = valueHash ("\x83\x02" <> item b <> item e)

builtinHash :: Integer -> Integer -> Integer -> ByteString -> ByteString
builtinHash tag f ac ar = valueHash ("\x85\x04" <> uint tag <> uint f <> uint ac <> item ar)

argRootModel :: [ByteString] -> (ByteString, Integer)
argRootModel = foldl step (emptySeq, 0)
  where
    step (acc, n) r =
      let next = n + 1
       in (seqHash r acc next, next)

builtinValueRootModel :: Integer -> [ByteString] -> ByteString
builtinValueRootModel tag rs =
  let (ar, ac) = argRootModel rs
   in builtinHash tag 0 ac ar

caseValuesRoot :: ByteString -> ByteString -> ByteString
caseValuesRoot first second =
  seqHash second (seqHash first emptySeq 1) 2

caseBranchD :: Integer -> Integer -> ByteString -> Data
caseBranchD tag cnt vr = Constr 0 [I tag, I cnt, B vr]

caseTagD :: Integer -> Data
caseTagD tag = caseBranchD tag 0 emptySeq

caseMissingD, caseUnsupportedD :: Data
caseMissingD = Constr 1 []
caseUnsupportedD = Constr 2 []

selectionD :: ByteString -> Data -> Data
selectionD r sel = Constr 0 [B r, sel]

-- secp256k1, BLS, Value and wide-value test vectors -----------------------------

-- secp256k1 generator G (compressed 33B with 0x02 and 0x03, x-only 32B)
secpG02, secpG03, secpGx, secpBip340Key, secpOffCurveX, secpOffCurve02, secpFieldPrimeBs, secpGroupOrderBs, secpGroupOrderMinus1Bs :: ByteString
secpGx = hex "79be667ef9dcbbac55a06295ce870b07029bfcdb2dce28d959f2815b16f81798"
secpG02 = BS.cons 0x02 secpGx
secpG03 = BS.cons 0x03 secpGx
secpBip340Key = hex "f9308a019258c31049344f85f89d5229b531c845836f99b08601f113bce036f9"
-- x = 5: 5^3 + 7 = 132; 132^((p-1)/2) mod p == p - 1 (non-residue, off curve)
secpOffCurveX = BS.replicate 31 0 <> BS.singleton 5
secpOffCurve02 = BS.cons 0x02 secpOffCurveX
-- p = 0xfffffffffffffffffffffffffffffffffffffffffffffffffffffffefffffc2f
secpFieldPrimeBs = hex "fffffffffffffffffffffffffffffffffffffffffffffffffffffffefffffc2f"
-- n = 0xfffffffffffffffffffffffffffffffebaaedce6af48a03bbfd25e8cd0364141
secpGroupOrderBs = hex "fffffffffffffffffffffffffffffffebaaedce6af48a03bbfd25e8cd0364141"
secpGroupOrderMinus1Bs = hex "fffffffffffffffffffffffffffffffebaaedce6af48a03bbfd25e8cd0364140"

g1Gen, g2Gen, g2Inf :: ByteString
g1Gen = hex "97f1d3a73197d7942695638c4fa9ac0fc3688c4f9774b905a14e3a3f171bac586c55e83ff97a1aeffb3af00adb22c6bb"
g2Gen = hex "93e02b6052719f607dacd3a088274f65596bd0d09920b61ab5da61bbdc7f5049334cf11213945d57e5ac7d055d042b7e024aa2b2f08f0a91260805272dc51051c6e47ad4fa403b02b4510b647ae3d1770bac0326a805bbefd48056c8c121bdb8"
g2Inf = BS.cons 0xc0 (BS.replicate 95 0)

policy28, tokenA :: ByteString
policy28 = BS.replicate 28 0xaa
tokenA = BS.replicate 4 0xbb

oneToken :: ByteString -> Integer -> Data
oneToken tok qty = Map [(B policy28, Map [(B tok, I qty)])]

emptyVal :: Data
emptyVal = Map []

-- Wide list and wide pair fixtures matching cek-case-constant-v1.test.ak --------

wideFill :: Word8 -> ByteString
wideFill b = BS.replicate 9000 b

wideListFixture :: Word8 -> Integer -> Integer -> (Data, ByteString, Data, ByteString)
wideListFixture fill cborSkew memSkew =
  let bs = wideFill fill
      br = blobRoot bs
      hd = bytesSum 9000 br
      hdNode = Constr 5 [B br, I 9000, I (sumCbor hd), I (sumMem hd)]
      link = listLinkD hd emptyDataSeq
      sq = prependSeq hd emptyDataSeq
      topNode = listNodeD sq cborSkew
      topSum = nodeSummaryModel topNode
      tc = tyCbor (TList TData)
      mem = seqMem sq + memSkew
      scrut = semV tc (sumToData topSum) mem
      root = semConstRoot tc topSum mem
      headRoot = semConstRoot (tyCbor TData) hd (sumMem hd)
      mat = materialD [topNode, hdNode] [link] [] []
   in (scrut, root, mat, headRoot)

widePairFixture :: Word8 -> Integer -> Integer -> Integer -> (Data, ByteString, Data, ByteString)
widePairFixture fill ctor cborSkew memSkew =
  let bs = wideFill fill
      br = blobRoot bs
      firstS = bytesSum 9000 br
      firstNode = Constr 5 [B br, I 9000, I (sumCbor firstS), I (sumMem firstS)]
      secondS = intSum 0
      secondNode = intNodeD 0
      secondLink = listLinkD secondS emptyDataSeq
      sq2 = prependSeq secondS emptyDataSeq
      firstLink = listLinkD firstS sq2
      sq1 = prependSeq firstS sq2
      topNode = smallConstrNodeD ctor sq1 cborSkew
      topSum = nodeSummaryModel topNode
      tc = tyCbor (TPair TData TData)
      mem = sumMem firstS + sumMem secondS + memSkew
      scrut = semV tc (sumToData topSum) mem
      root = semConstRoot tc topSum mem
      firstRoot = semConstRoot (tyCbor TData) firstS (sumMem firstS)
      mat = materialD [topNode, firstNode, secondNode] [firstLink, secondLink] [] []
   in (scrut, root, mat, firstRoot)

committedListFixture :: Ty -> [Data] -> Data -> (Data, ByteString, Data, ByteString, ByteString)
committedListFixture elemTy items headNode = case items of
  (hd : second : rest) ->
    let restSeq = foldr (prependSeq . dataSumModel) emptyDataSeq rest
        secSum = dataSumModel second
        tailSeq = prependSeq secSum restSeq
        hdSum = dataSumModel hd
        allSeq = prependSeq hdSum tailSeq
        payloadSum = listSum allSeq
        listTy = TList elemTy
        tc = tyCbor listTy
        mem = semMemory listTy (List items)
        scrut = semV tc (sumToData payloadSum) mem
        root = semConstRoot tc payloadSum mem
        topNode = listNodeD allSeq 0
        mat = materialD [topNode, headNode] [listLinkD hdSum tailSeq, listLinkD secSum restSeq] [] []
        headRoot = inlineConstRoot elemTy hd
        tailRoot = inlineConstRoot listTy (List (second : rest))
     in (scrut, root, mat, headRoot, tailRoot)
  _ -> error "committedListFixture requires at least 2 items"

tagNodeD :: Integer -> Data
tagNodeD ctor = Constr 0 [I ctor, I 0, B emptyDataListHash, I 3, I 4]

-- Helper unit checks (all exported private helpers) -----------------------------

helperChecks :: [TestTree]
helperChecks =
  [ testCase "punsignedIntegerByteSize boundaries" $ do
      let s = compiled $ plam $ \x -> pI (punsignedIntegerByteSize # (pasInt # x))
      evalScript s [I 0] @?= Just (I 0)
      evalScript s [I 1] @?= Just (I 1)
      evalScript s [I 255] @?= Just (I 1)
      evalScript s [I 256] @?= Just (I 2)
      evalScript s [I uint64Max] @?= Just (I 8)
      evalScript s [I (uint64Max + 1)] @?= Just (I 9)
      evalScript s [I (2 ^ (128 :: Int) - 1)] @?= Just (I 16)
      evalScript s [I (2 ^ (128 :: Int))] @?= Just (I 17)
      evalScript s [I (2 ^ (640 :: Int) - 1)] @?= Just (I 80)
      evalScript s [I (2 ^ (640 :: Int))] @?= Just (I 81)
  , testCase "pgreatestCommonDivisor and pquantityOutOfBound" $ do
      let sgcd = compiled $ plam $ \a b -> pI (pgreatestCommonDivisor # (pasInt # a) # (pasInt # b))
      evalScript sgcd [I 4, I 2] @?= Just (I 2)
      evalScript sgcd [I 1000003, I 3] @?= Just (I 1)
      evalScript sgcd [I 5, I 0] @?= Just (I 5)
      let sq = compiled $ plam $ \q -> pbool (pquantityOutOfBound # (pasInt # q))
      evalScript sq [I minValQty] @?= Just (boolD False)
      evalScript sq [I (minValQty - 1)] @?= Just (boolD True)
      evalScript sq [I maxValQty] @?= Just (boolD False)
      evalScript sq [I (maxValQty + 1)] @?= Just (boolD True)
  , testCase "pisInlineBytes and pecdsaSignatureScalarOverflows" $ do
      let sib = compiled $ plam $ \v -> pbool (pisInlineBytes # v)
      evalScript sib [bytesV "hi"] @?= Just (boolD True)
      evalScript sib [intV 1] @?= Just (boolD False)
      evalScript sib [semV (tyCbor TBytes) (sumToData (dataSumModel (B "hi"))) 1] @?= Just (boolD False)
      evalScript sib [opaqueV (h 1)] @?= Just (boolD False)
      evalScript sib [mlV (h 1)] @?= Just (boolD False)
      evalScript sib [rawConstV "\x9f\xff" "\x00"] @?= Nothing
      let sov = compiled $ plam $ \sig -> pbool (pecdsaSignatureScalarOverflows # (pasByteStr # sig))
      evalScript sov [B (secpGroupOrderMinus1Bs <> secpGroupOrderMinus1Bs)] @?= Just (boolD False)
      evalScript sov [B (secpGroupOrderBs <> secpGroupOrderMinus1Bs)] @?= Just (boolD True)
      evalScript sov [B (secpGroupOrderMinus1Bs <> secpGroupOrderBs)] @?= Just (boolD True)
      evalScript sov [B (BS.replicate 63 0)] @?= Nothing
  , testCase "poutsideConstrIndex boundaries" $ do
      let s = compiled $ plam $ \x -> pbool (poutsideConstrIndex # (pasInt # x))
      evalScript s [I (-1)] @?= Just (boolD True)
      evalScript s [I 0] @?= Just (boolD False)
      evalScript s [I uint64Max] @?= Just (boolD False)
      evalScript s [I (uint64Max + 1)] @?= Just (boolD True)
  , testCase "pemptySemanticMaterial, pexactListSummaryForNode, pexactPairSummaryForNode" $ do
      let sempty = compiled $ plam $ \w -> pbool (pemptySemanticMaterial # w)
      evalScript sempty [noMaterialD] @?= Just (boolD True)
      evalScript sempty [materialD [intNodeD 0] [] [] []] @?= Just (boolD False)
      evalScript sempty [materialD [] [listLinkD (intSum 0) emptyDataSeq] [] []] @?= Just (boolD False)
      evalScript sempty [materialD [] [] [Constr 0 []] []] @?= Just (boolD False)
      evalScript sempty [materialD [] [] [] [B "\x00"]] @?= Just (boolD False)
      let slist = compiled $ plam $ \n cs -> pexactListSummaryForNode # n # (pasList # cs)
          link = listLinkD (intSum 1) emptyDataSeq
          nonEmptyListNode = listNodeD (prependSeq (intSum 1) emptyDataSeq) 0
          emptyListNode = listNodeD emptyDataSeq 0
      evalScript slist [emptyListNode, List []] @?= Just noneD
      evalScript slist [emptyListNode, List [link]] @?= Nothing
      evalScript slist [nonEmptyListNode, List [link]] @?= Just (someD link)
      evalScript slist [nonEmptyListNode, List []] @?= Nothing
      evalScript slist [intNodeD 5, List []] @?= Just noneD
      let spair = compiled $ plam $ \n cs -> pexactPairSummaryForNode # n # (pasList # cs)
          mapNode0 = Constr 2 [I 0, B emptyDataPairHash, I 1, I 4]
          mapNode1 = Constr 2 [I 1, B (h 1), I 5, I 14]
          pnode = Constr 0 [B (h 1)]
      evalScript spair [mapNode0, List []] @?= Just noneD
      evalScript spair [mapNode1, List [pnode]] @?= Just (someD pnode)
      evalScript spair [mapNode1, List []] @?= Nothing
      evalScript spair [nonEmptyListNode, List []] @?= Just noneD
  , testCase "pconstantMemoryFromPayloadNode all 13 ConstantTypeV1 variants" $ do
      let smem = compiled $ plam $ \t n -> pI (pconstantMemoryFromPayloadNode # t # n)
          dataListSq = prependSeq (intSum 7) emptyDataSeq
          dataListNode = listNodeD dataListSq 0
          pairNode = smallConstrNodeD 0 (prependSeq (intSum 1) (prependSeq (intSum 2) emptyDataSeq)) 0
          constrListPairNode = smallConstrNodeD 0 (prependSeq (intSum 0) (prependSeq (listSum dataListSq) emptyDataSeq)) 0
      evalScript smem [tyD TInt, intNodeD 7] @?= Just (I 1)
      evalScript smem [tyD TBytes, bytesNodeD (BS.replicate 17 1)] @?= Just (I 3)
      evalScript smem [tyD TStr, bytesNodeD (BS.replicate 11 0x61)] @?= Just (I 2)
      evalScript smem [tyD TStr, intNodeD 1] @?= Nothing
      evalScript smem [tyD TUnit, tagNodeD 0] @?= Just (I 1)
      evalScript smem [tyD TBool, tagNodeD 1] @?= Just (I 1)
      evalScript smem [tyD TData, intNodeD 7] @?= Just (I 5)
      evalScript smem [tyD (TList TData), dataListNode] @?= Just (I 5)
      evalScript smem [tyD (TList TInt), dataListNode] @?= Just (I 1)
      evalScript smem [tyD (TList TBytes), listNodeD (prependSeq (bytesSum 9 (blobRoot (BS.replicate 9 1))) emptyDataSeq) 0] @?= Just (I 2)
      evalScript smem [tyD (TList (TPair TData TData)), listNodeD (prependSeq (nodeSummaryModel pairNode) emptyDataSeq) 0] @?= Just (I 10)
      evalScript smem [tyD (TList TUnit), listNodeD (prependSeq (nodeSummaryModel (tagNodeD 0)) emptyDataSeq) 0] @?= Just (I 1)
      evalScript smem [tyD (TList TBool), listNodeD (prependSeq (nodeSummaryModel (tagNodeD 1)) emptyDataSeq) 0] @?= Just (I 1)
      evalScript smem [tyD (TList TStr), dataListNode] @?= Nothing
      evalScript smem [tyD (TList (TList TInt)), dataListNode] @?= Nothing
      evalScript smem [tyD (TPair TData TData), pairNode] @?= Just (I 10)
      evalScript smem [tyD (TPair TInt (TList TData)), constrListPairNode] @?= Just (I 6)
      evalScript smem [tyD (TPair TInt TBool), pairNode] @?= Nothing
      evalScript smem [tyD TG1, bytesNodeD g1Gen] @?= Just (I 18)
      evalScript smem [tyD TG2, bytesNodeD g2Gen] @?= Just (I 36)
      evalScript smem [tyD TML, bytesNodeD ""] @?= Just (I 72)
      evalScript smem [tyD (TArray TInt), dataListNode] @?= Just (I 1)
      evalScript smem [tyD TValue, intNodeD 0] @?= Nothing
  , testCase "plistItemSummaryMemoryIsBound inline and semantic" $ do
      let sb = compiled $ plam $ \it el sp sm -> pbool (plistItemSummaryMemoryIsBound # it # el # sp # (pasInt # sm))
          sumOf m = summaryD (h 1) 5 m
          semItem = semV (tyCbor TInt) (sumOf 5) 1
      evalScript sb [intV 1, tyD TStr, sumOf 99, I 1] @?= Just (boolD True) -- ConstantValue always True
      evalScript sb [semItem, tyD TData, sumOf 5, I 5] @?= Just (boolD True)
      evalScript sb [semItem, tyD TData, sumOf 6, I 5] @?= Just (boolD False)
      evalScript sb [semItem, tyD TInt, sumOf 5, I 1] @?= Just (boolD True)
      evalScript sb [semItem, tyD TBytes, sumOf 7, I 3] @?= Just (boolD True)
      evalScript sb [semItem, tyD (TPair TData TData), sumOf 14, I 10] @?= Just (boolD True)
      evalScript sb [semItem, tyD (TPair TData TInt), sumOf 14, I 10] @?= Just (boolD False)
      evalScript sb [semItem, tyD TUnit, sumOf 4, I 1] @?= Just (boolD True)
      evalScript sb [semItem, tyD TBool, sumOf 4, I 1] @?= Just (boolD True)
      evalScript sb [semItem, tyD TBool, sumOf 5, I 1] @?= Just (boolD False)
      evalScript sb [semItem, tyD TStr, sumOf 4, I 1] @?= Just (boolD False)
      evalScript sb [semItem, tyD (TList TInt), sumOf 4, I 1] @?= Just (boolD False)
  , testCase "presultIsSemanticConstant, pdataConstantSummary, plistConstantSequence" $ do
      let sres = compiled $ plam $ \r t p m -> pbool (presultIsSemanticConstant # r # t # p # (pasInt # m))
          dSum = dataSumModel (I 42)
      evalScript sres [intV 42, tyD TInt, sumToData dSum, I 1] @?= Just (boolD True)
      evalScript sres [semV (tyCbor TInt) (sumToData dSum) 1, tyD TInt, sumToData dSum, I 1] @?= Just (boolD True)
      evalScript sres [semV (tyCbor TInt) (sumToData dSum) 2, tyD TInt, sumToData dSum, I 1] @?= Just (boolD False)
      evalScript sres [dataV (I 42), tyD TInt, sumToData dSum, I 1] @?= Just (boolD False)
      let sdcs = compiled $ plam $ \v -> pdataConstantSummary # v
      evalScript sdcs [dataV (I 42)] @?= Just (sumToData dSum)
      evalScript sdcs [semV (tyCbor TData) (sumToData dSum) (sumMem dSum)] @?= Just (sumToData dSum)
      evalScript sdcs [semV (tyCbor TData) (sumToData dSum) (sumMem dSum + 1)] @?= Nothing
      evalScript sdcs [intV 42] @?= Nothing
      let slcs = compiled $ plam $ \v e n f -> plistConstantSequence # v # e # n # f
          sq = prependSeq dSum emptyDataSeq
          ln = listNodeD sq 0
          lk = listLinkD dSum emptyDataSeq
      evalScript slcs [listV TData [I 42], tyD TData, ln, someD lk] @?= Just (seqToData sq)
      evalScript slcs [listV TData [], tyD TData, listNodeD emptyDataSeq 0, noneD] @?= Just (seqToData emptyDataSeq)
      evalScript slcs [listV TInt [I 42], tyD TData, ln, someD lk] @?= Nothing
  , testCase "psemanticPairComponents and psemanticListHeadAndTail (inline and semantic)" $ do
      let spair = compiled $ plam $ \src w ->
            psemanticPairComponents # src # w # plam (\ft st fs fm ss sm -> pconstrOf 0 [ft, st, fs, pI fm, ss, pI sm])
          (pScrut, _, pMat, _) = widePairFixture 42 0 0 0
          firstS = bytesSum 9000 (blobRoot (wideFill 42))
          secondS = intSum 0
      evalScript spair [pScrut, pMat]
        @?= Just (Constr 0 [tyD TData, tyD TData, sumToData firstS, I (sumMem firstS), sumToData secondS, I (sumMem secondS)])
      -- Inline pair of (Int, Bool) — note constant_memory_from_payload_node wouldn't work on (Int, Bool), proving inline path works!
      let ip1 = intSum 5
          ip2 = dataSumModel (boolD True)
          ipSq2 = prependSeq ip2 emptyDataSeq
          ipSq1 = prependSeq ip1 ipSq2
          ipMat = materialD [smallConstrNodeD 0 ipSq1 0, intNodeD 5, tagNodeD 1] [listLinkD ip1 ipSq2, listLinkD ip2 emptyDataSeq] [] []
      evalScript spair [pairV TInt TBool (I 5) (boolD True), ipMat]
        @?= Just (Constr 0 [tyD TInt, tyD TBool, sumToData ip1, I 1, sumToData ip2, I 1])
      let slist = compiled $ plam $ \src w ->
            psemanticListHeadAndTail # src # w # plam (\el hs hm ts tm -> pconstrOf 0 [el, hs, pI hm, ts, pI tm])
          (lScrut, _, lMat, _) = wideListFixture 42 0 0
      evalScript slist [lScrut, lMat]
        @?= Just (Constr 0 [tyD TData, sumToData firstS, I (sumMem firstS), seqToData emptyDataSeq, I 0])
      -- Inline list of 2 ints [1, 2]
      let i1 = intSum 1
          i2 = intSum 2
          tSeq = prependSeq i2 emptyDataSeq
          aSeq = prependSeq i1 tSeq
          ilMat = materialD [listNodeD aSeq 0, intNodeD 1] [listLinkD i1 tSeq, listLinkD i2 emptyDataSeq] [] []
      evalScript slist [listV TInt [I 1, I 2], ilMat]
        @?= Just (Constr 0 [tyD TInt, sumToData i1, I 1, seqToData tSeq, I 1])
      -- Verify psemanticListSource directly
      let slsrc = compiled $ plam $ \src n f ->
            psemanticListSource # src # n # f # plam (\el sq m -> pconstrOf 0 [el, sq, pI m])
      evalScript slsrc [listV TInt [I 1, I 2], listNodeD aSeq 0, someD (listLinkD i1 tSeq)]
        @?= Just (Constr 0 [tyD TInt, seqToData aSeq, I 2])
      assertBool "wideListFixture head memory > 4" (sumMem firstS > 4)
  ]

-- cek_builtin_failure_v1 probes -------------------------------------------------

failureProbes :: Ledger -> [TestTree]
failureProbes ledger =
  [ probe
      ledger
      "cek_builtin_failure_v1.verify_builtin_type_failure.mint"
      (plam $ \r -> pbool (pverifyBuiltinTypeFailure # intAt 0 r # bytesAt 1 r # (pasList # pat 2 r)))
      [ let args = [rtConstV TInt (I 1), rtConstV TBytes (B "x")]
            root = builtinValueRootModel 0 [inlineConstRoot TInt (I 1), inlineConstRoot TBytes (B "x")]
         in c "cost: addInteger (int, bytes) ill-typed" [I 0, B root, List args] (Returns (boolD True))
      , let args = [rtConstV TInt (I 1), rtConstV TInt (I 2)]
            root = builtinValueRootModel 0 [inlineConstRoot TInt (I 1), inlineConstRoot TInt (I 2)]
         in c "addInteger well-typed returns False" [I 0, B root, List args] (Returns (boolD False))
      , let args = [rtLambdaV (h 1) (h 2), rtConstV TInt (I 1)]
            root = builtinValueRootModel 0 [lambdaHash (h 1) (h 2), inlineConstRoot TInt (I 1)]
         in c "addInteger (lambda, int) ill-typed" [I 0, B root, List args] (Returns (boolD True))
      , let args = [rtConstV TInt (I 1), rtConstV (TList TBytes) (List [B "a"])]
            root = builtinValueRootModel 32 [inlineConstRoot TInt (I 1), inlineConstRoot (TList TBytes) (List [B "a"])]
         in c "mkCons element mismatch ill-typed" [I 32, B root, List args] (Returns (boolD True))
      , let args = [rtConstV TBytes (B policy28), rtConstV TBytes (B tokenA), rtConstV TInt (I 1), rtConstV TData (oneToken tokenA 1)]
            root =
              builtinValueRootModel
                94
                [ inlineConstRoot TBytes (B policy28)
                , inlineConstRoot TBytes (B tokenA)
                , inlineConstRoot TInt (I 1)
                , inlineConstRoot TData (oneToken tokenA 1)
                ]
         in c "cost: PV11 insertCoin with Data instead of Value" [I 94, B root, List args] (Returns (boolD True))
      , let args = [rtConstV TInt (I 1), rtConstV TBytes (B "x")]
         in c "wrong builtin root returns False" [I 0, B (h 99), List args] (Returns (boolD False))
      , let args = [rtConstV TInt (I 1)]
            root = builtinValueRootModel 0 [inlineConstRoot TInt (I 1)]
         in c "wrong arity returns False" [I 0, B root, List args] (Returns (boolD False))
      , let args = [rtDelayV (h 1) (h 2)]
            root = builtinValueRootModel 101 [delayHash (h 1) (h 2)]
         in c "tag 101 fails" [I 101, B root, List args] Fails
      , let big = BS.replicate 4600 0x41
            args = [rtConstV TBytes (B big), rtConstV TBytes (B big)]
         in c "revealed payload > 9215 fails" [I 0, B (h 1), List args] Fails
      ]
  , probe
      ledger
      "cek_builtin_failure_v1.is_valid_utf8.mint"
      (plam $ \r -> pbool (pisValidUtf8 # bytesAt 0 r))
      [ c "empty" [B ""] (Returns (boolD True))
      , c "ASCII" [B "hello, cardano!"] (Returns (boolD True))
      , c "2-byte min/max (c2 80, df bf)" [B "\xc2\x80\xdf\xbf"] (Returns (boolD True))
      , c "2-byte overlong (c0 80)" [B "\xc0\x80"] (Returns (boolD False))
      , c "2-byte overlong (c1 bf)" [B "\xc1\xbf"] (Returns (boolD False))
      , c "2-byte bad continuation (c2 7f)" [B "\xc2\x7f"] (Returns (boolD False))
      , c "2-byte bad continuation (c2 c0)" [B "\xc2\xc0"] (Returns (boolD False))
      , c "2-byte truncated (c2)" [B "\xc2"] (Returns (boolD False))
      , c "3-byte e0 min (e0 a0 80)" [B "\xe0\xa0\x80"] (Returns (boolD True))
      , c "3-byte e0 overlong (e0 9f bf)" [B "\xe0\x9f\xbf"] (Returns (boolD False))
      , c "3-byte ed max before surrogate (ed 9f bf)" [B "\xed\x9f\xbf"] (Returns (boolD True))
      , c "3-byte ed surrogate (ed a0 80)" [B "\xed\xa0\x80"] (Returns (boolD False))
      , c "3-byte e1..ec and ee..ef" [B "\xe1\x80\x80\xec\xbf\xbf\xee\x80\x80\xef\xbf\xbf"] (Returns (boolD True))
      , c "3-byte truncated (e1 80)" [B "\xe1\x80"] (Returns (boolD False))
      , c "3-byte bad third byte (e1 80 7f)" [B "\xe1\x80\x7f"] (Returns (boolD False))
      , c "4-byte f0 min (f0 90 80 80)" [B "\xf0\x90\x80\x80"] (Returns (boolD True))
      , c "4-byte f0 overlong (f0 8f bf bf)" [B "\xf0\x8f\xbf\xbf"] (Returns (boolD False))
      , c "4-byte f1..f3" [B "\xf1\x80\x80\x80\xf3\xbf\xbf\xbf"] (Returns (boolD True))
      , c "4-byte f4 max U+10FFFF (f4 8f bf bf)" [B "\xf4\x8f\xbf\xbf"] (Returns (boolD True))
      , c "4-byte f4 above U+10FFFF (f4 90 80 80)" [B "\xf4\x90\x80\x80"] (Returns (boolD False))
      , c "4-byte truncated (f0 90 80)" [B "\xf0\x90\x80"] (Returns (boolD False))
      , c "invalid lead f5" [B "\xf5\x80\x80\x80"] (Returns (boolD False))
      , c "lone continuation 80" [B "\x80"] (Returns (boolD False))
      , c "cost: 64-byte mixed UTF-8" [B (mconcat (replicate 8 "a\xc2\xa2\xe2\x82\xac\xf0\x90\x8d\x88"))] (Returns (boolD True))
      ]
  , probe
      ledger
      "cek_builtin_failure_v1.secp256k1_public_key_is_valid.mint"
      (plam $ \r -> pbool (psecp256k1PublicKeyIsValid # intAt 0 r # bytesAt 1 r))
      [ c "cost: ECDSA valid 02 generator" [I 52, B secpG02] (Returns (boolD True))
      , c "ECDSA valid 03 generator" [I 52, B secpG03] (Returns (boolD True))
      , c "ECDSA bad prefix 04" [I 52, B (BS.cons 0x04 secpGx)] (Returns (boolD False))
      , c "ECDSA wrong length 32" [I 52, B secpGx] (Returns (boolD False))
      , c "ECDSA x >= p" [I 52, B (BS.cons 0x02 secpFieldPrimeBs)] (Returns (boolD False))
      , c "ECDSA x off curve (x=5)" [I 52, B secpOffCurve02] (Returns (boolD False))
      , c "cost: Schnorr valid BIP-340 key" [I 53, B secpBip340Key] (Returns (boolD True))
      , c "Schnorr wrong length 33" [I 53, B secpG02] (Returns (boolD False))
      , c "Schnorr x >= p" [I 53, B secpFieldPrimeBs] (Returns (boolD False))
      , c "Schnorr x off curve (x=5)" [I 53, B secpOffCurveX] (Returns (boolD False))
      , c "invalid tag 21 fails" [I 21, B secpGx] Fails
      ]
  , probe
      ledger
      "cek_builtin_failure_v1.known_builtin_failure.mint"
      (plam $ \r -> pbool (pknownBuiltinFailure # intAt 0 r # (pasList # pat 1 r)))
      [ -- Tags 3..6: division by zero + semantic dividend memory < 4096 boundary
        c "div by zero (inline)" [I 3, List [intV 7, intV 0]] (Returns (boolD True))
      , c "quot by zero (semantic mem 4095)" [I 4, List [semV (tyCbor TInt) (summaryD (h 1) 9300 4099) 4095, intV 0]] (Returns (boolD True))
      , c "rem by zero (semantic mem 4096 -> staged, False)" [I 5, List [semV (tyCbor TInt) (summaryD (h 1) 9300 4100) 4096, intV 0]] (Returns (boolD False))
      , c "mod nonzero divisor" [I 6, List [intV 7, intV 2]] (Returns (boolD False))
      , c "div wrong dividend type" [I 3, List [bytesV "a", intV 0]] (Returns (boolD False))
      , c "div opaque dividend fails" [I 3, List [opaqueV (h 1), intV 0]] Fails
      , -- Tag 11: consByteString
        c "consByteString -1" [I 11, List [intV (-1), bytesV "a"]] (Returns (boolD True))
      , c "consByteString 256" [I 11, List [intV 256, bytesV "a"]] (Returns (boolD True))
      , c "consByteString 0/255 ok" [I 11, List [intV 255, bytesV "a"]] (Returns (boolD False))
      , c "consByteString wrong source type" [I 11, List [intV 256, intV 1]] (Returns (boolD False))
      , -- Tag 12: sliceByteString
        c "sliceByteString start < int64Min" [I 12, List [intV (int64Min - 1), intV 1, bytesV "ab"]] (Returns (boolD True))
      , c "sliceByteString len > int64Max" [I 12, List [intV 0, intV (int64Max + 1), bytesV "ab"]] (Returns (boolD True))
      , c "sliceByteString int64 bounds ok" [I 12, List [intV int64Min, intV int64Max, bytesV "ab"]] (Returns (boolD False))
      , -- Tag 14: indexByteString
        c "indexByteString -1" [I 14, List [bytesV "ab", intV (-1)]] (Returns (boolD True))
      , c "indexByteString == len" [I 14, List [bytesV "ab", intV 2]] (Returns (boolD True))
      , c "indexByteString in range" [I 14, List [bytesV "ab", intV 1]] (Returns (boolD False))
      , c "indexByteString bad source on -1 fails" [I 14, List [intV 0, intV (-1)]] Fails
      , -- Tag 21: Ed25519
        c "ed25519 bad key len" [I 21, List [bytesV (BS.replicate 31 0), bytesV "m", bytesV (BS.replicate 64 0)]] (Returns (boolD True))
      , c "ed25519 valid lengths" [I 21, List [bytesV (BS.replicate 32 0), bytesV "m", bytesV (BS.replicate 64 0)]] (Returns (boolD False))
      , c "ed25519 non-inline-bytes message" [I 21, List [bytesV (BS.replicate 31 0), intV 1, bytesV (BS.replicate 64 0)]] (Returns (boolD False))
      , -- Tag 25: decodeUtf8
        c "decodeUtf8 surrogate" [I 25, List [bytesV "\xed\xa0\x80"]] (Returns (boolD True))
      , c "decodeUtf8 valid" [I 25, List [bytesV "ok"]] (Returns (boolD False))
      , -- Tags 33, 34: headList / tailList
        c "headList empty" [I 33, List [listV TInt []]] (Returns (boolD True))
      , c "tailList non-empty" [I 34, List [listV TInt [I 1]]] (Returns (boolD False))
      , -- Tags 42..46: wrong data variant
        c "unConstrData on I" [I 42, List [dataV (I 1)]] (Returns (boolD True))
      , c "unConstrData on Constr" [I 42, List [dataV (Constr 0 [])]] (Returns (boolD False))
      , c "unMapData on List" [I 43, List [dataV (List [])]] (Returns (boolD True))
      , c "unListData on Map" [I 44, List [dataV (Map [])]] (Returns (boolD True))
      , c "unIData on B" [I 45, List [dataV (B "")]] (Returns (boolD True))
      , c "unBData on B" [I 46, List [dataV (B "")]] (Returns (boolD False))
      , -- Tags 52, 53: ECDSA and Schnorr
        c "cost: ecdsa scalar overflow (r == n)" [I 52, List [bytesV secpG02, bytesV (h 1), bytesV (secpGroupOrderBs <> secpGroupOrderMinus1Bs)]] (Returns (boolD True))
      , c "ecdsa off-curve key" [I 52, List [bytesV secpOffCurve02, bytesV (h 1), bytesV (secpGroupOrderMinus1Bs <> secpGroupOrderMinus1Bs)]] (Returns (boolD True))
      , c "ecdsa valid lengths + key + scalars" [I 52, List [bytesV secpG02, bytesV (h 1), bytesV (secpGroupOrderMinus1Bs <> secpGroupOrderMinus1Bs)]] (Returns (boolD False))
      , c "ecdsa bad msg len 31" [I 52, List [bytesV secpG02, bytesV (BS.replicate 31 0), bytesV (secpGroupOrderMinus1Bs <> secpGroupOrderMinus1Bs)]] (Returns (boolD True))
      , c "schnorr off-curve key" [I 53, List [bytesV secpOffCurveX, bytesV "any", bytesV (BS.replicate 64 0)]] (Returns (boolD True))
      , c "schnorr valid key + 64B sig" [I 53, List [bytesV secpBip340Key, bytesV "any", bytesV (BS.replicate 64 0)]] (Returns (boolD False))
      , -- Tags 56, 63: BLS scalarMul bounds
        c "g1 scalarMul 2^4095 out of bound" [I 56, List [intV (2 ^ (4095 :: Int)), g1V g1Gen]] (Returns (boolD True))
      , c "g1 scalarMul 2^4095 - 1 in bound" [I 56, List [intV (2 ^ (4095 :: Int) - 1), g1V g1Gen]] (Returns (boolD False))
      , c "g2 scalarMul -2^4095 - 1 out of bound" [I 63, List [intV (-(2 ^ (4095 :: Int)) - 1), g2V g2Gen]] (Returns (boolD True))
      , c "g2 scalarMul -2^4095 in bound" [I 63, List [intV (-(2 ^ (4095 :: Int))), g2V g2Gen]] (Returns (boolD False))
      , -- Tags 59, 66: BLS uncompress
        c "g1 uncompress wrong len" [I 59, List [bytesV "short"]] (Returns (boolD True))
      , c "g1 uncompress valid gen" [I 59, List [bytesV g1Gen]] (Returns (boolD False))
      , c "g2 uncompress valid inf" [I 66, List [bytesV g2Inf]] (Returns (boolD False))
      , -- Tags 60, 67: BLS hashToGroup
        c "g1 hashToGroup 256B dst" [I 60, List [bytesV "m", bytesV (BS.replicate 256 1)]] (Returns (boolD True))
      , c "g2 hashToGroup 255B dst" [I 67, List [bytesV "m", bytesV (BS.replicate 255 1)]] (Returns (boolD False))
      , -- Tag 73: integerToByteString
        c "integerToByteString negative" [I 73, List [boolV True, intV 0, intV (-1)]] (Returns (boolD True))
      , c "integerToByteString size 8193" [I 73, List [boolV True, intV 8193, intV 0]] (Returns (boolD True))
      , c "integerToByteString 256 in 1B" [I 73, List [boolV True, intV 1, intV 256]] (Returns (boolD True))
      , c "integerToByteString 255 in 1B ok" [I 73, List [boolV True, intV 1, intV 255]] (Returns (boolD False))
      , c "integerToByteString bad endian fails" [I 73, List [intV 1, intV (-1), intV 0]] Fails
      , -- Tags 79, 80, 81, 82, 83: V3 bytes
        c "readBit == len*8" [I 79, List [bytesV "a", intV 8]] (Returns (boolD True))
      , c "readBit in range" [I 79, List [bytesV "a", intV 7]] (Returns (boolD False))
      , c "writeBits OOB index" [I 80, List [bytesV "a", listV TInt [I 0, I 8], boolV True]] (Returns (boolD True))
      , c "writeBits > 4096 bytes" [I 80, List [bytesV (BS.replicate 4097 0), listV TInt [], boolV False]] (Returns (boolD True))
      , c "writeBits valid" [I 80, List [bytesV "a", listV TInt [I 0, I 7], boolV True]] (Returns (boolD False))
      , c "replicateByte 8193" [I 81, List [intV 8193, intV 0]] (Returns (boolD True))
      , c "replicateByte 8192 ok" [I 81, List [intV 8192, intV 255]] (Returns (boolD False))
      , c "shiftByteString outside int64" [I 82, List [bytesV "a", intV (int64Max + 1)]] (Returns (boolD True))
      , c "rotateByteString in int64" [I 83, List [bytesV "a", intV int64Min]] (Returns (boolD False))
      , -- PV11 tags 87..100
        c "cost: expModInteger missing inverse (2, -1, 4)" [I 87, List [intV 2, intV (-1), intV 4]] (Returns (boolD True))
      , c "expModInteger zero modulus" [I 87, List [intV 3, intV 5, intV 0]] (Returns (boolD True))
      , c "expModInteger modulus 1 never fails" [I 87, List [intV 2, intV (-1), intV 1]] (Returns (boolD False))
      , c "expModInteger valid inverse (3, -5, 1000003)" [I 87, List [intV 3, intV (-5), intV 1000003]] (Returns (boolD False))
      , c "expModInteger base 0 neg exp" [I 87, List [intV 0, intV (-1), intV 5]] (Returns (boolD True))
      , c "expModInteger wrong base fails even on mod 0" [I 87, List [bytesV "x", intV 1, intV 0]] Fails
      , c "dropList never fails" [I 88, List [intV 9, listV TInt [I 5]]] (Returns (boolD False))
      , c "indexArray past end" [I 91, List [arrayV TInt [I 5, I 6, I 7], intV 3]] (Returns (boolD True))
      , c "indexArray outside 64 bits" [I 91, List [arrayV TInt [I 5, I 6, I 7], intV (uint64Max + 1)]] (Returns (boolD True))
      , c "indexArray last item ok" [I 91, List [arrayV TInt [I 5, I 6, I 7], intV 2]] (Returns (boolD False))
      , c "g1MultiScalarMul scalar past points OOB" [I 92, List [listV TInt [I 1, I (2 ^ (4095 :: Int))], listV TG1 [B g1Gen]]] (Returns (boolD True))
      , c "g2MultiScalarMul in bound" [I 93, List [listV TInt [I 1], listV TG2 [B g2Gen]]] (Returns (boolD False))
      , c "insertCoin 33B currency qty 1" [I 94, List [bytesV (BS.replicate 33 1), bytesV tokenA, intV 1, valV emptyVal]] (Returns (boolD True))
      , c "insertCoin 33B currency qty 0 ok" [I 94, List [bytesV (BS.replicate 33 1), bytesV tokenA, intV 0, valV emptyVal]] (Returns (boolD False))
      , c "insertCoin bad token fails even when qty 0" [I 94, List [bytesV policy28, intV 1, intV 0, valV emptyVal]] Fails
      , c "insertCoin bad value fails" [I 94, List [bytesV (BS.replicate 33 1), bytesV tokenA, intV 1, intV 0]] Fails
      , c "unionValue overflow" [I 96, List [valV (oneToken tokenA maxValQty), valV (oneToken tokenA 1)]] (Returns (boolD True))
      , c "unionValue cancel ok" [I 96, List [valV (oneToken tokenA maxValQty), valV (oneToken tokenA (-1))]] (Returns (boolD False))
      , c "valueContains negative in right" [I 97, List [valV (oneToken tokenA 1), valV (oneToken tokenA (-1))]] (Returns (boolD True))
      , c "valueContains invalid right fails even with neg left" [I 97, List [valV (oneToken tokenA (-1)), intV 0]] Fails
      , c "unValueData zero qty" [I 99, List [dataV (oneToken tokenA 0)]] (Returns (boolD True))
      , c "unValueData canonical ok" [I 99, List [dataV (oneToken tokenA 1)]] (Returns (boolD False))
      , c "scaleValue overflow" [I 100, List [intV 2, valV (oneToken tokenA maxValQty)]] (Returns (boolD True))
      , c "scaleValue zero ok" [I 100, List [intV 0, valV (oneToken tokenA maxValQty)]] (Returns (boolD False))
      , c "never-fail PV10 tag 0" [I 0, List [intV 1, intV 2]] (Returns (boolD False))
      ]
  , probe
      ledger
      "cek_builtin_failure_v1.verify_direct_builtin_failure.mint"
      (plam $ \r -> pbool (pverifyDirectBuiltinFailure # intAt 0 r # bytesAt 1 r # (pasList # pat 2 r)))
      [ let args = [intV 7, intV 0]
            root = builtinValueRootModel 3 [inlineConstRoot TInt (I 7), inlineConstRoot TInt (I 0)]
         in c "cost: div by zero verified" [I 3, B root, List args] (Returns (boolD True))
      , let args = [bytesV secpG02, bytesV (h 1), bytesV (secpGroupOrderBs <> secpGroupOrderMinus1Bs)]
            root = builtinValueRootModel 52 [inlineConstRoot TBytes (B secpG02), inlineConstRoot TBytes (B (h 1)), inlineConstRoot TBytes (B (secpGroupOrderBs <> secpGroupOrderMinus1Bs))]
         in c "cost: ecdsa scalar overflow verified" [I 52, B root, List args] (Returns (boolD True))
      , let args = [intV 7, intV 0]
         in c "wrong root returns False" [I 3, B (h 9), List args] (Returns (boolD False))
      , let args = [intV 7]
            root = builtinValueRootModel 3 [inlineConstRoot TInt (I 7)]
         in c "wrong arity returns False" [I 3, B root, List args] (Returns (boolD False))
      , let args = [intV 7, intV 2]
            root = builtinValueRootModel 3 [inlineConstRoot TInt (I 7), inlineConstRoot TInt (I 2)]
         in c "non-failure returns False" [I 3, B root, List args] (Returns (boolD False))
      , let args = [intV 2, intV (-1), intV 4]
            root = builtinValueRootModel 87 [inlineConstRoot TInt (I 2), inlineConstRoot TInt (I (-1)), inlineConstRoot TInt (I 4)]
         in c "PV11 tag 87 rejected by ppv10ArgumentCount" [I 87, B root, List args] Fails
      ]
  , probe
      ledger
      "cek_builtin_failure_v1.verify_pv11_builtin_failure.mint"
      (plam $ \r -> pbool (pverifyPv11BuiltinFailure # intAt 0 r # bytesAt 1 r # (pasList # pat 2 r)))
      [ let args = [intV 2, intV (-1), intV 4]
            root = builtinValueRootModel 87 [inlineConstRoot TInt (I 2), inlineConstRoot TInt (I (-1)), inlineConstRoot TInt (I 4)]
         in c "cost: expModInteger missing inverse verified" [I 87, B root, List args] (Returns (boolD True))
      , let args = [arrayV TInt [I 5, I 6, I 7], intV 3]
            root = builtinValueRootModel 91 [inlineConstRoot (TArray TInt) (List [I 5, I 6, I 7]), inlineConstRoot TInt (I 3)]
         in c "cost: indexArray OOB verified" [I 91, B root, List args] (Returns (boolD True))
      , let args = [valV (oneToken tokenA maxValQty), valV (oneToken tokenA 1)]
            root = builtinValueRootModel 96 [inlineConstRoot TValue (oneToken tokenA maxValQty), inlineConstRoot TValue (oneToken tokenA 1)]
         in c "cost: unionValue overflow verified" [I 96, B root, List args] (Returns (boolD True))
      , let args = [intV 2, intV (-1), intV 4]
         in c "wrong root returns False" [I 87, B (h 8), List args] (Returns (boolD False))
      , let args = [intV 3, intV (-5), intV 1000003]
            root = builtinValueRootModel 87 [inlineConstRoot TInt (I 3), inlineConstRoot TInt (I (-5)), inlineConstRoot TInt (I 1000003)]
         in c "valid inverse returns False" [I 87, B root, List args] (Returns (boolD False))
      , let args = [intV 7, intV 0]
            root = builtinValueRootModel 3 [inlineConstRoot TInt (I 7), inlineConstRoot TInt (I 0)]
         in c "PV10 tag 3 rejected by ppv11ArgumentCount" [I 3, B root, List args] Fails
      ]
  , probe
      ledger
      "cek_builtin_failure_v1.verify_bls_uncompress_failure.mint"
      (plam $ \r -> pbool (pverifyBlsUncompressFailure # intAt 0 r # bytesAt 1 r # (pasList # pat 2 r)))
      [ let args = [bytesV "short"]
            root = builtinValueRootModel 59 [inlineConstRoot TBytes (B "short")]
         in c "g1 wrong length verified" [I 59, B root, List args] (Returns (boolD True))
      , let badG1 = BS.cons 0x80 (BS.replicate 47 0x01)
            args = [bytesV badG1]
            root = builtinValueRootModel 59 [inlineConstRoot TBytes (B badG1)]
         in c "cost: g1 invalid point verified" [I 59, B root, List args] (Returns (boolD True))
      , let args = [bytesV g1Gen]
            root = builtinValueRootModel 59 [inlineConstRoot TBytes (B g1Gen)]
         in c "g1 valid generator returns False" [I 59, B root, List args] (Returns (boolD False))
      , let badG2 = BS.cons 0x00 (BS.replicate 95 0)
            args = [bytesV badG2]
            root = builtinValueRootModel 66 [inlineConstRoot TBytes (B badG2)]
         in c "cost: g2 uncompressed flag verified" [I 66, B root, List args] (Returns (boolD True))
      , let args = [bytesV "short"]
         in c "wrong root returns False" [I 59, B (h 7), List args] (Returns (boolD False))
      , let args = [bytesV "a", bytesV "b"]
            root = builtinValueRootModel 59 [inlineConstRoot TBytes (B "a"), inlineConstRoot TBytes (B "b")]
         in c "2 arguments fails inside bls_uncompress_failure" [I 59, B root, List args] Fails
      ]
  ]

-- cek_builtin_case_constant_v1 probes -------------------------------------------

caseConstantProbes :: Ledger -> [TestTree]
caseConstantProbes ledger =
  [ probe
      ledger
      "cek_builtin_case_constant_v1.semantic_constant_type.mint"
      (plam $ \r -> psemanticConstantType # pat 0 r)
      [ c "cost: inline list<int>" [listV TInt [I 1, I 2]] (Returns (tyD (TList TInt)))
      , c "cost: semantic pair<data,data>" [semV (tyCbor (TPair TData TData)) (summaryD (h 1) 12 10) 6] (Returns (tyD (TPair TData TData)))
      , c "semantic bad root len fails" [semV (tyCbor TInt) (summaryD (BS.replicate 31 1) 1 5) 1] Fails
      , c "semantic negative cbor_length fails" [semV (tyCbor TInt) (summaryD (h 1) (-1) 5) 1] Fails
      , c "semantic negative summary memory fails" [semV (tyCbor TInt) (summaryD (h 1) 1 (-1)) 1] Fails
      , c "semantic negative memory fails" [semV (tyCbor TInt) (summaryD (h 1) 1 5) (-1)] Fails
      , c "semantic invalid type_cbor fails" [semV "\x9f\xff" (summaryD (h 1) 1 5) 1] Fails
      , c "opaque fails" [opaqueV (h 1)] Fails
      , c "Miller loop fails" [mlV (h 1)] Fails
      ]
  , probe
      ledger
      "cek_builtin_case_constant_v1.semantic_constant_payload.mint"
      (plam $ \r -> psemanticConstantPayload # pat 0 r)
      [ c "cost: inline list<int>" [listV TInt [I 1, I 2]] (Returns (sumToData (dataSumModel (List [I 1, I 2]))))
      , c "cost: semantic summary passthrough" [semV (tyCbor TBytes) (summaryD (h 2) 9000 1129) 1125] (Returns (summaryD (h 2) 9000 1129))
      , c "semantic bad type_cbor fails" [semV "\x00" (summaryD (h 2) 1 5) 1] Fails
      , c "semantic negative memory fails" [semV (tyCbor TInt) (summaryD (h 2) 1 5) (-1)] Fails
      , c "opaque fails" [opaqueV (h 1)] Fails
      ]
  , probe
      ledger
      "cek_builtin_case_constant_v1.semantic_constant_memory.mint"
      (plam $ \r -> pI (psemanticConstantMemory # pat 0 r))
      [ c "cost: inline list<int>" [listV TInt [I 1, I 2, I 3]] (Returns (I 3))
      , c "inline pair<int, bool>" [pairV TInt TBool (I 5) (boolD True)] (Returns (I 2))
      , c "cost: semantic memory" [semV (tyCbor TInt) (summaryD (h 1) 9300 4100) 4096] (Returns (I 4096))
      , c "semantic bad type_cbor fails" [semV "\x9f\x7f\xff" (summaryD (h 1) 1 5) 1] Fails
      , c "semantic bad root len fails" [semV (tyCbor TInt) (summaryD "" 1 5) 1] Fails
      , c "opaque fails" [opaqueV (h 1)] Fails
      ]
  , probe
      ledger
      "cek_builtin_case_constant_v1.compact_semantic_value.mint"
      (plam $ \r -> pcompactSemanticValue # pat 0 r)
      [ let payload = List [I 1, I 2]
            expected = semV (tyCbor (TList TInt)) (sumToData (dataSumModel payload)) 2
         in c "cost: compact inline list<int>" [listV TInt [I 1, I 2]] (Returns expected)
      , let sv = semV (tyCbor TBytes) (summaryD (h 3) 9000 1129) 1125
         in c "cost: semantic unchanged" [sv] (Returns sv)
      , c "opaque unchanged" [opaqueV (h 4)] (Returns (opaqueV (h 4)))
      , c "Miller loop unchanged" [mlV (h 5)] (Returns (mlV (h 5)))
      , c "invalid inline witness fails" [rawConstV "\x9f\x00\xff" "\x40"] Fails
      ]
  , probe
      ledger
      "cek_builtin_case_constant_v1.case_constant_selection.mint"
      (plam $ \r -> pcaseConstantSelection # pat 0 r # pat 1 r # intAt 2 r # plam (\root sel -> pconstrOf 0 [pB root, sel]))
      [ -- Inline Unit
        c "inline unit 1 branch -> tag 0" [unitV, noMaterialD, I 1] (Returns (selectionD (inlineConstRoot TUnit (Constr 0 [])) (caseTagD 0)))
      , c "inline unit 2 branches -> missing" [unitV, noMaterialD, I 2] (Returns (selectionD (inlineConstRoot TUnit (Constr 0 [])) caseMissingD))
      , -- Inline Bool
        c "inline False 1 branch -> tag 0" [boolV False, noMaterialD, I 1] (Returns (selectionD (inlineConstRoot TBool (boolD False)) (caseTagD 0)))
      , c "inline False 2 branches -> tag 0" [boolV False, noMaterialD, I 2] (Returns (selectionD (inlineConstRoot TBool (boolD False)) (caseTagD 0)))
      , c "inline True 2 branches -> tag 1" [boolV True, noMaterialD, I 2] (Returns (selectionD (inlineConstRoot TBool (boolD True)) (caseTagD 1)))
      , c "inline True 1 branch -> missing" [boolV True, noMaterialD, I 1] (Returns (selectionD (inlineConstRoot TBool (boolD True)) caseMissingD))
      , c "inline False 3 branches -> missing" [boolV False, noMaterialD, I 3] (Returns (selectionD (inlineConstRoot TBool (boolD False)) caseMissingD))
      , -- Inline Integer
        c "inline int 2 of 3 -> tag 2" [intV 2, noMaterialD, I 3] (Returns (selectionD (inlineConstRoot TInt (I 2)) (caseTagD 2)))
      , c "inline int 3 of 3 -> missing" [intV 3, noMaterialD, I 3] (Returns (selectionD (inlineConstRoot TInt (I 3)) caseMissingD))
      , c "inline int -1 of 3 -> missing" [intV (-1), noMaterialD, I 3] (Returns (selectionD (inlineConstRoot TInt (I (-1))) caseMissingD))
      , c "inline int 0 of 0 -> missing" [intV 0, noMaterialD, I 0] (Returns (selectionD (inlineConstRoot TInt (I 0)) caseMissingD))
      , c "inline int 2^64-1 of 3 -> missing" [intV uint64Max, noMaterialD, I 3] (Returns (selectionD (inlineConstRoot TInt (I uint64Max)) caseMissingD))
      , -- Inline List
        c "inline empty list 2 branches -> tag 1" [listV TInt [], noMaterialD, I 2] (Returns (selectionD (inlineConstRoot (TList TInt) (List [])) (caseTagD 1)))
      , c "inline empty list 1 branch -> missing" [listV TInt [], noMaterialD, I 1] (Returns (selectionD (inlineConstRoot (TList TInt) (List [])) caseMissingD))
      , let vr = caseValuesRoot (inlineConstRoot TInt (I 1)) (inlineConstRoot (TList TInt) (List [I 2]))
         in c "cost: inline list [1,2] 2 branches" [listV TInt [I 1, I 2], noMaterialD, I 2] (Returns (selectionD (inlineConstRoot (TList TInt) (List [I 1, I 2])) (caseBranchD 0 2 vr)))
      , let vr = caseValuesRoot (inlineConstRoot TInt (I 1)) (inlineConstRoot (TList TInt) (List [I 2]))
         in c "inline list [1,2] 1 branch" [listV TInt [I 1, I 2], noMaterialD, I 1] (Returns (selectionD (inlineConstRoot (TList TInt) (List [I 1, I 2])) (caseBranchD 0 2 vr)))
      , c "inline list [1,2] 3 branches -> missing" [listV TInt [I 1, I 2], noMaterialD, I 3] (Returns (selectionD (inlineConstRoot (TList TInt) (List [I 1, I 2])) caseMissingD))
      , -- Inline Pair
        let vr = caseValuesRoot (inlineConstRoot TInt (I 5)) (inlineConstRoot TBool (boolD True))
         in c "cost: inline pair (5, True) 1 branch" [pairV TInt TBool (I 5) (boolD True), noMaterialD, I 1] (Returns (selectionD (inlineConstRoot (TPair TInt TBool) (Constr 0 [I 5, boolD True])) (caseBranchD 0 2 vr)))
      , c "inline pair 2 branches -> missing" [pairV TInt TBool (I 5) (boolD True), noMaterialD, I 2] (Returns (selectionD (inlineConstRoot (TPair TInt TBool) (Constr 0 [I 5, boolD True])) caseMissingD))
      , -- Inline Unsupported
        c "inline bytestring -> unsupported" [bytesV "\x00", noMaterialD, I 1] (Returns (selectionD (inlineConstRoot TBytes (B "\x00")) caseUnsupportedD))
      , c "inline string -> unsupported" [strV "a", noMaterialD, I 1] (Returns (selectionD (inlineConstRoot TStr (B "a")) caseUnsupportedD))
      , c "inline data -> unsupported" [dataV (I 0), noMaterialD, I 2] (Returns (selectionD (inlineConstRoot TData (I 0)) caseUnsupportedD))
      , -- Semantic Integer, ByteString, Data, Unit/Bool rejections
        let s = Sum (h 2) 9300 6
         in c "semantic wide int (mem 2) -> missing" [semV (tyCbor TInt) (sumToData s) 2, noMaterialD, I 3] (Returns (selectionD (semConstRoot (tyCbor TInt) s 2) caseMissingD))
      , let s = Sum (h 2) 9300 5
         in c "semantic one-word int (mem 1) fails" [semV (tyCbor TInt) (sumToData s) 1, noMaterialD, I 3] Fails
      , let s = bytesSum 9000 (blobRoot (wideFill 42))
         in c "semantic wide bytes -> unsupported" [semV (tyCbor TBytes) (sumToData s) (sumMem s - 4), noMaterialD, I 1] (Returns (selectionD (semConstRoot (tyCbor TBytes) s (sumMem s - 4)) caseUnsupportedD))
      , let s = bytesSum 9000 (blobRoot (wideFill 42))
         in c "semantic wide data -> unsupported" [semV (tyCbor TData) (sumToData s) (sumMem s), noMaterialD, I 2] (Returns (selectionD (semConstRoot (tyCbor TData) s (sumMem s)) caseUnsupportedD))
      , c "semantic unit fails" [semV (tyCbor TUnit) (summaryD (h 1) 3 4) 1, noMaterialD, I 1] Fails
      , c "semantic boolean fails" [semV (tyCbor TBool) (summaryD (h 1) 3 4) 1, noMaterialD, I 2] Fails
      , -- Semantic wide list & committed scalar lists
        let (scrut, root, mat, headRoot) = wideListFixture 42 0 0
            vr = caseValuesRoot headRoot (inlineConstRoot (TList TData) (List []))
         in c "cost: semantic wide list 2 branches" [scrut, mat, I 2] (Returns (selectionD root (caseBranchD 0 2 vr)))
      , let (scrut, root, _, _) = wideListFixture 42 0 0
         in c "semantic wide list 3 branches (no material) -> missing" [scrut, noMaterialD, I 3] (Returns (selectionD root caseMissingD))
      , let (scrut, _, _, _) = wideListFixture 42 0 0
         in c "semantic wide list without material fails" [scrut, noMaterialD, I 2] Fails
      , let (scrut, _, mat, _) = wideListFixture 42 1 0
         in c "semantic wide list cbor_skew=1 fails" [scrut, mat, I 2] Fails
      , let (scrut, _, mat, _) = wideListFixture 42 0 1
         in c "semantic wide list mem_skew=1 fails" [scrut, mat, I 2] Fails
      , let (scrut, root, mat, headRoot, tailRoot) =
              committedListFixture
                TBytes
                [B "\x00", B (BS.replicate 9 1), B (BS.replicate 17 2)]
                (bytesNodeD "\x00")
            vr = caseValuesRoot headRoot tailRoot
         in c "cost: committed bytestring list 2 branches" [scrut, mat, I 2] (Returns (selectionD root (caseBranchD 0 2 vr)))
      , let (scrut, root, mat, headRoot, tailRoot) =
              committedListFixture TBool [boolD True, boolD False, boolD True] (tagNodeD 1)
            vr = caseValuesRoot headRoot tailRoot
         in c "committed boolean list 2 branches" [scrut, mat, I 2] (Returns (selectionD root (caseBranchD 0 2 vr)))
      , let (scrut, root, mat, headRoot, tailRoot) =
              committedListFixture TInt [I 3, I 2, I 1] (intNodeD 3)
            vr = caseValuesRoot headRoot tailRoot
         in c "committed int list 1 branch" [scrut, mat, I 1] (Returns (selectionD root (caseBranchD 0 2 vr)))
      , -- Semantic wide pair & skewed rejections
        let (scrut, root, mat, firstRoot) = widePairFixture 42 0 0 0
            vr = caseValuesRoot firstRoot (inlineConstRoot TData (I 0))
         in c "cost: semantic wide pair 1 branch" [scrut, mat, I 1] (Returns (selectionD root (caseBranchD 0 2 vr)))
      , let (scrut, root, _, _) = widePairFixture 42 0 0 0
         in c "semantic wide pair 2 branches (no material) -> missing" [scrut, noMaterialD, I 2] (Returns (selectionD root caseMissingD))
      , let (scrut, _, mat, _) = widePairFixture 42 0 1 0
         in c "semantic wide pair cbor_skew=1 fails" [scrut, mat, I 1] Fails
      , let (scrut, _, mat, _) = widePairFixture 42 1 0 0
         in c "semantic wide pair constructor=1 fails" [scrut, mat, I 1] Fails
      , let (scrut, _, mat, _) = widePairFixture 42 0 0 1
         in c "semantic wide pair mem_skew=1 fails" [scrut, mat, I 1] Fails
      , -- Opaque & Miller loop fail
        c "opaque scrutinee fails" [opaqueV (h 1), noMaterialD, I 1] Fails
      , c "Miller loop scrutinee fails" [mlV (h 1), noMaterialD, I 1] Fails
      ]
  ]
