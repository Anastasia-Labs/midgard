{- | Second and final slice of the CEK machine kernel (K147 — completes 100% of
@onchain/aiken/lib/midgard/cek-machine-v1.ak@):

* "Midgard.Lib.Cek.Machine.Return" and "Midgard.Lib.Cek.Machine" against all 7
  remaining @pub fn@ probes in @cek_machine_steps_v1.ak@;
* cross-language TypeScript CBOR goldens from @cek-machine-v1.test.ak@
  (@empty_unmap_step_cbor@, @empty_map_step_cbor@, @narrow_unmap_step_cbor@,
  @narrow_map_step_cbor@), semantic map conversion, constructor/case streaming,
  BLS final verification, direct/semantic/PV11/type/known builtin failures, and
  all 15 return arms.

Every fixed 'Returns' value comes from the independent Haskell model in
"Kernels.Cek1.Model" / this module or from the Aiken unit-test goldens — never
from the port.
-}
module Kernels.CekMachine2 (tests) where

import Codec.Serialise qualified as Serialise
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Kernels.Cek1.Model
import Midgard.Lib.Cek.Machine
import Midgard.Lib.Cek.Machine.Core (unitTypeRoot)
import Midgard.Lib.Cek.Machine.Return
import Midgard.Lib.Data (pat, pats)
import Plutarch.Prelude
import PlutusLedgerApi.V3 (Data (B, Constr, I, List, Map))
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Ledger)
import Testing.Probe (ProbeCase (..), Want (..), probe)

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "cek machine kernel, final slice (K147)"
    [ testGroup "cek_machine_steps_v1" (machineStepProbes ledger)
    ]

-- Port wrappers -----------------------------------------------------------------

bsAt :: Integer -> Term s (PBuiltinList PData) -> Term s PByteString
bsAt i xs = pasByteStr # pat i xs

intAt :: Integer -> Term s (PBuiltinList PData) -> Term s PInteger
intAt i xs = pasInt # pat i xs

listAt :: Integer -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData)
listAt i xs = pasList # pat i xs

pbool :: Term s PBool -> Term s PData
pbool b = pif b (pconstant (Constr 1 [])) (pconstant (Constr 0 []))

c :: String -> [Data] -> Want -> ProbeCase
c name args want = ProbeCase {name, args, want}

-- Independent Haskell models ----------------------------------------------------

h :: Int -> ByteString
h n = BS.replicate 32 (fromIntegral n)

h01, h02, h03 :: ByteString
h01 = h 1
h02 = h 2
h03 = h 3

emptyEnv, emptyCont, errTerm :: ByteString
emptyEnv = blake "MidgardCekEnvironmentNodeV1\x81\x00"
emptyCont = blake "MidgardCekContinuationNodeV1\x81\x00"
errTerm = blake "MidgardCekTermNodeV1\x81\x06"

emptyDataListHash, emptyDataPairHash :: ByteString
emptyDataListHash = blake "MidgardCekDataListNodeV1\x80"
emptyDataPairHash = blake "MidgardCekDataPairNodeV1\x80"

termHash, contHash :: ByteString -> ByteString
termHash pre = blake ("MidgardCekTermNodeV1" <> pre)
contHash pre = blake ("MidgardCekContinuationNodeV1" <> pre)

lambdaTermH, constTermH :: ByteString -> ByteString
lambdaTermH b = termHash ("\x82\x02" <> item b)
constTermH v = termHash ("\x82\x04" <> item v)

appTermH :: ByteString -> ByteString -> ByteString
appTermH f a = termHash ("\x83\x03" <> item f <> item a)

envNodeH :: ByteString -> ByteString -> Integer -> ByteString
envNodeH v t len = blake ("MidgardCekEnvironmentNodeV1\x84\x01" <> item v <> item t <> uint len)

forceContH :: ByteString -> ByteString
forceContH t = contHash ("\x83\x01\x00" <> item t)

applyArgContH :: ByteString -> ByteString -> ByteString -> ByteString
applyArgContH a e t = contHash ("\x85\x01\x01" <> item a <> item e <> item t)

applyFnContH :: ByteString -> ByteString -> ByteString
applyFnContH f t = contHash ("\x84\x01\x02" <> item f <> item t)

constrContH :: Integer -> Integer -> ByteString -> Integer -> ByteString -> ByteString -> ByteString -> ByteString
constrContH tag rc rr vc vr e t =
  contHash ("\x89\x01\x03" <> uint tag <> uint rc <> item rr <> uint vc <> item vr <> item e <> item t)

caseContH :: Integer -> ByteString -> ByteString -> ByteString -> ByteString
caseContH bc br e t = contHash ("\x86\x01\x04" <> uint bc <> item br <> item e <> item t)

applyValContH :: ByteString -> ByteString -> ByteString
applyValContH v t = contHash ("\x84\x01\x05" <> item v <> item t)

caseSelectContH :: ByteString -> ByteString -> Integer -> ByteString
caseSelectContH e t vc = contHash ("\x85\x01\x06" <> item e <> item t <> uint vc)

caseApplyContH :: ByteString -> ByteString -> ByteString
caseApplyContH e bc = contHash ("\x84\x01\x07" <> item e <> item bc)

lambdaValH, delayValH :: ByteString -> ByteString -> ByteString
lambdaValH b e = valueHash ("\x83\x01" <> item b <> item e)
delayValH b e = valueHash ("\x83\x02" <> item b <> item e)

constrValH :: Integer -> Integer -> ByteString -> ByteString
constrValH t cnt r = valueHash ("\x84\x03" <> uint t <> uint cnt <> item r)

builtinValH :: Integer -> Integer -> Integer -> ByteString -> ByteString
builtinValH t fc ac ar = valueHash ("\x85\x04" <> uint t <> uint fc <> uint ac <> item ar)

blsMlValH :: ByteString -> ByteString
blsMlValH e = valueHash ("\x82\x05" <> item e)

-- Data builders -----------------------------------------------------------------

stateD :: Integer -> Integer -> ByteString -> ByteString -> ByteString -> Integer -> Integer -> Integer -> Data
stateD m idx f e ct a cp mm = Constr 0 [I m, I idx, B f, B e, B ct, I a, I cp, I mm]

st0 :: Integer -> ByteString -> ByteString -> ByteString -> Integer -> Integer -> Integer -> Data
st0 m = stateD m 0

noMaterialD :: Data
noMaterialD = Constr 0 [List [], List [], List [], List []]

budgetD :: Integer -> Integer -> Data
budgetD cp mm = Constr 0 [I cp, I mm]

witnessD :: Ty -> Data -> Data
witnessD t p = Constr 0 [B (tyCbor t), B (serialiseD p)]

constV :: Ty -> Data -> Data
constV t p = Constr 0 [witnessD t p]

semV :: ByteString -> Data -> Integer -> Data
semV tc s m = Constr 1 [B tc, s, I m]

intV :: Integer -> Data
intV = constV TInt . I

bytesV :: ByteString -> Data
bytesV = constV TBytes . B

boolV :: Bool -> Data
boolV = constV TBool . boolD

-- Constant root model (matches cek_constant_v1.constant_root_v1: both payload_root and semantic_root are the semantic Data summary root)
inlineConstRoot :: Ty -> Data -> ByteString
inlineConstRoot t d =
  let tc = tyCbor t
      (semRoot, cl, _) = dataSummary d
   in constantHash (chunkHash tc) semRoot cl semRoot (semMemory t d)

dataSummary :: Data -> (ByteString, Integer, Integer)
dataSummary d = case d of
  I n ->
    let raw = serialiseD (I n)
        cl = toInteger (BS.length raw)
        m = 4 + integerMemory n
     in (blake ("MidgardCekDataNodeV1\x84\x04" <> item (chunkHash raw) <> uint cl <> uint m), cl, m)
  B b ->
    let bl = toInteger (BS.length b)
        cl = toInteger (BS.length (serialiseD (B b)))
        m = 4 + bytesMemory bl
     in (blake ("MidgardCekDataNodeV1\x85\x05" <> item (chunkHash b) <> uint bl <> uint cl <> uint m), cl, m)
  List xs ->
    let (r, cnt, pcl, sm) = dataListSummary xs
        cl = (if cnt == 0 then 1 else 2) + pcl
        m = 4 + sm
     in (blake ("MidgardCekDataNodeV1\x85\x03" <> uint cnt <> item r <> uint cl <> uint m), cl, m)
  Map ps ->
    let (r, cnt, pcl, sm) = dataPairSummary ps
        hdr = if cnt < 24 then 1 else if cnt <= 255 then 2 else if cnt <= 65535 then 3 else 5
        cl = hdr + pcl
        m = 4 + sm
     in (blake ("MidgardCekDataNodeV1\x85\x02" <> uint cnt <> item r <> uint cl <> uint m), cl, m)
  Constr tag fs ->
    let (r, cnt, pcl, sm) = dataListSummary fs
        hdr
          | tag < 7 = if cnt == 0 then 3 else 4
          | tag < 128 = if cnt == 0 then 4 else 5
          | otherwise = error "large constr not needed in model"
        cl = hdr + pcl
        m = 4 + sm
     in (blake ("MidgardCekDataNodeV1\x86\x00" <> uint tag <> uint cnt <> item r <> uint cl <> uint m), cl, m)

dataListSummary :: [Data] -> (ByteString, Integer, Integer, Integer)
dataListSummary [] = (emptyDataListHash, 0, 0, 0)
dataListSummary (x : xs) =
  let (hr, hcl, hm) = dataSummary x
      (tr, tlen, tpcl, tm) = dataListSummary xs
      len = tlen + 1
      pcl = hcl + tpcl
      m = hm + tm
      r = blake ("MidgardCekDataListNodeV1\x87" <> item hr <> uint hcl <> uint hm <> item tr <> uint len <> uint pcl <> uint m)
   in (r, len, pcl, m)

dataPairSummary :: [(Data, Data)] -> (ByteString, Integer, Integer, Integer)
dataPairSummary [] = (emptyDataPairHash, 0, 0, 0)
dataPairSummary ((k, v) : xs) =
  let (kr, kcl, km) = dataSummary k
      (vr, vcl, vm) = dataSummary v
      (tr, tlen, tpcl, tm) = dataPairSummary xs
      len = tlen + 1
      pcl = kcl + vcl + tpcl
      m = km + vm + tm
      r = blake ("MidgardCekDataPairNodeV1\x8a" <> item kr <> uint kcl <> uint km <> item vr <> uint vcl <> uint vm <> item tr <> uint len <> uint pcl <> uint m)
   in (r, len, pcl, m)

argsRoot :: [ByteString] -> (ByteString, Integer)
argsRoot = go emptySeq 0
  where
    go acc cnt [] = (acc, cnt)
    go acc cnt (r : rs) = go (seqHash r acc (cnt + 1)) (cnt + 1) rs

controlD ::
  Integer ->
  ByteString ->
  ByteString ->
  Integer ->
  Integer ->
  Integer ->
  ByteString ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  Data
controlD tag res src srem slen smem dst drem dlen dmem cp mm =
  Constr 0 [I tag, B res, B src, I srem, I slen, I smem, B dst, I drem, I dlen, I dmem, I cp, I mm]

hashControlModel ::
  Integer ->
  ByteString ->
  ByteString ->
  Integer ->
  Integer ->
  Integer ->
  ByteString ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  ByteString
hashControlModel tag res src srem slen smem dst drem dlen dmem cp mm =
  blake $
    "MidgardCekMapConversionControlV1\x8c"
      <> serialiseD (I tag)
      <> item res
      <> item src
      <> serialiseD (I srem)
      <> serialiseD (I slen)
      <> serialiseD (I smem)
      <> item dst
      <> serialiseD (I drem)
      <> serialiseD (I dlen)
      <> serialiseD (I dmem)
      <> serialiseD (I cp)
      <> serialiseD (I mm)

-- Decode a TypeScript CoreStepEvidenceV1 golden hex from cek-machine-v1.test.ak
decodeEvidence :: String -> (Data, Data, Data)
decodeEvidence hexStr =
  case Serialise.deserialise (LBS.fromStrict (hex hexStr)) of
    Constr 0 [pre, post, witness] -> (pre, post, witness)
    other -> error ("unexpected CoreStepEvidenceV1: " <> show other)

-- TypeScript CoreStepEvidenceV1 goldens from cek-machine-v1.test.ak:1624-1646
emptyUnmapStepHex, emptyMapStepHex, narrowUnmapStepHex, narrowMapStepHex :: String
emptyUnmapStepHex =
  "d8799fd8799f03005820db8d5a689fe906712a09ba0941da41a7cbcef8c12ad9e7ac3d9099b6dbc2cdff58200b986961db44e461e897c3b03109b7f23a5270e9de71c608e518a153d57a24a758206ea68031c2800dfd45b3732e9fd615f19c97b062659999d3ad6ba181af284ddb001a0001f400190320ffd8799f080058208fce9cebbf56200bd4ab72bc735b970257695a871e2c7bbd0bf582aa27dc23db58200b986961db44e461e897c3b03109b7f23a5270e9de71c608e518a153d57a24a758206ea68031c2800dfd45b3732e9fd615f19c97b062659999d3ad6ba181af284ddb001a0001f400190320ffd905199f182b9fd87a9f439f08ffd8799f5820ee74a59f1ed4e11ab8a5035f44d49fdb4b7a77e51fc7f9bb4013d73037afb0e00104ff04ffffd8799fd8799f469f05060808ff4180ffffd8799fd87b9f005820bbcb3bff6f87a2005a336b6cb5fe5fbea093815716945279140f31aec8cbaba20104ffd87a80d87a80d87c9f0058208c446a903f125939fd6e036b313c52340c9ac0539e6730f08e95eaec9052fa560104ffd87a80d87a80ffffff"
emptyMapStepHex =
  "d8799fd8799f030058203dbaddfafb4c4475e45ba4c3f53a37be05bf4f4f4c06aa1f4f2ed6928f03467d58200b986961db44e461e897c3b03109b7f23a5270e9de71c608e518a153d57a24a7582053163c160dcec15695dabe0bccf6afc7f0e12db206392865db2feb0497ac838b001a0002542f190340ffd8799f080058206fffa27ed4081de72e24c0168dcc4da3b9c33c07e33bb8aefd704b16d8d939c958200b986961db44e461e897c3b03109b7f23a5270e9de71c608e518a153d57a24a7582053163c160dcec15695dabe0bccf6afc7f0e12db206392865db2feb0497ac838b001a0002542f190340ffd905199f18269fd8799fd8799f469f05060808ff4180ffffffd8799fd8799f439f08ff41a0ffffd8799fd87c9f0058208c446a903f125939fd6e036b313c52340c9ac0539e6730f08e95eaec9052fa560104ffd87a80d87a80d87b9f005820bbcb3bff6f87a2005a336b6cb5fe5fbea093815716945279140f31aec8cbaba20104ffd87a80d87a80ffffff"
narrowUnmapStepHex =
  "d8799fd8799f0300582016504e44a288afd8002a5b8b44b9191097d237e03b10de09b14ebe8e9d228e8058200b986961db44e461e897c3b03109b7f23a5270e9de71c608e518a153d57a24a758206ea68031c2800dfd45b3732e9fd615f19c97b062659999d3ad6ba181af284ddb001a0001f400190320ffd8799f080058204a8ab8ae31836f4239f5d018d81125cfb214e857b1e6ee0326b99460105acabf58200b986961db44e461e897c3b03109b7f23a5270e9de71c608e518a153d57a24a758206ea68031c2800dfd45b3732e9fd615f19c97b062659999d3ad6ba181af284ddb001a0001f400190320ffd905199f182b9fd8799fd8799f439f08ff4fa2014a2a2a2a2a2a2a2a2a2a2a0203ffffffd8799fd8799f469f05060808ff58189fd8799f014a2a2a2a2a2a2a2a2a2a2affd8799f0203ffffffffd8799fd87b9f025820ac1cd89458558012f90892d3d43b92fbd3f610974a3108e081934f831f4c425a0f1819ffd87a80d8799fd8799f58206102804ee42d85218a31c7dda323bccc1ad4b31a9f3f3880449bdfca06a307dc01055820e0bba82d0b2ad96a5efad29ab9763fbf0a3276fcb73c8b288c5270dd2fa96af10b0658205770570155d35aedd507d7c4daa9303465bbbf69b8e9a0b604a9c0ee6dcdab61020e15ffffd87c9f025820f47d771f1eb7ab91761289df5560ab8bb7ebefe249f5c15c5d27e1aaf919a13d18181821ffd8799fd8799f5820e7cb0281b7ad475f49d3ee60f57e4abca072907fd0a93158d085e8c5bd59f130100f58208d0163902197d2399d06cd3a2ec5b0a22f6b5b3c67cff731eaa39663f9cc48780216181dffffd87a80ffffff"
narrowMapStepHex =
  "d8799fd8799f03005820fcd7490abda56e39d50d02d8250e8da7af469a6eef1d847733bd1278a17e67a058200b986961db44e461e897c3b03109b7f23a5270e9de71c608e518a153d57a24a7582053163c160dcec15695dabe0bccf6afc7f0e12db206392865db2feb0497ac838b001a0002542f190340ffd8799f08005820ead2bc9eba8700b988b17be81d4e26443fcf2a95b5ec5d3f75af3449e95fb74b58200b986961db44e461e897c3b03109b7f23a5270e9de71c608e518a153d57a24a7582053163c160dcec15695dabe0bccf6afc7f0e12db206392865db2feb0497ac838b001a0002542f190340ffd905199f18269fd8799fd8799f469f05060808ff58189fd8799f014a2a2a2a2a2a2a2a2a2a2affd8799f0203ffffffffffd8799fd8799f439f08ff4fa2014a2a2a2a2a2a2a2a2a2a2a0203ffffd8799fd87c9f025820f47d771f1eb7ab91761289df5560ab8bb7ebefe249f5c15c5d27e1aaf919a13d18181821ffd8799fd8799f5820e7cb0281b7ad475f49d3ee60f57e4abca072907fd0a93158d085e8c5bd59f130100f58208d0163902197d2399d06cd3a2ec5b0a22f6b5b3c67cff731eaa39663f9cc48780216181dffffd87a80d87b9f025820ac1cd89458558012f90892d3d43b92fbd3f610974a3108e081934f831f4c425a0f1819ffd87a80d8799fd8799f58206102804ee42d85218a31c7dda323bccc1ad4b31a9f3f3880449bdfca06a307dc01055820e0bba82d0b2ad96a5efad29ab9763fbf0a3276fcb73c8b288c5270dd2fa96af10b0658205770570155d35aedd507d7c4daa9303465bbbf69b8e9a0b604a9c0ee6dcdab61020e15ffffffffff"

-- Probes (all 7 remaining pub fns of cek-machine-v1.ak) -------------------------

machineStepProbes :: Ledger -> [TestTree]
machineStepProbes ledger =
  let -- Halting constant fixtures
      unitConstW = Constr 0 [B unitTypeRoot, B h02, I 1, B h03, I 1]
      unitConstR = constantHash unitTypeRoot h02 1 h03 1
      intTypeR = chunkHash (tyCbor TInt)
      intConstW = Constr 0 [B intTypeR, B h02, I 1, B h03, I 1]
      intConstR = constantHash intTypeR h02 1 h03 1
      lamW = Constr 1 [B h01, B emptyEnv]
      lamR = lambdaValH h01 emptyEnv
      delW = Constr 2 [B h01, B emptyEnv]
      delR = delayValH h01 emptyEnv
      builtin0W = Constr 4 [I 0, I 0, I 0, B emptySeq]
      builtin0R = builtinValH 0 0 0 emptySeq
      builtin26W = Constr 4 [I 26, I 1, I 0, B emptySeq]
      builtin26R = builtinValH 26 1 0 emptySeq

      -- Env summaries
      env1 = envNodeH h01 emptyEnv 1
      emptyEnvSum = Constr 0 []
      envSum1 = Constr 1 [B h01, B emptyEnv, I 1]
      badEnvSum = Constr 1 [B h01, B h03, I 1]

      -- Constructor streaming fixtures (cek-machine-v1.test.ak:1295)
      term02 = constTermH h02
      firstFrame = constrContH 7 1 (seqHash term02 emptySeq 1) 0 emptySeq emptyEnv emptyCont
      firstVals = seqHash h01 emptySeq 1
      finalFrame = constrContH 7 0 emptySeq 1 firstVals emptyEnv emptyCont
      finalVals = seqHash h02 firstVals 2

      -- Case selection & application fixtures (cek-machine-v1.test.ak:1414)
      brTail = seqHash h02 emptySeq 1
      brRoot = seqHash h01 brTail 2
      valTail = seqHash h01 emptySeq 1
      valRoot = seqHash h02 valTail 2
      caseFrame2 = caseContH 2 brRoot emptyEnv emptyCont
      selectWork2 = caseSelectContH emptyEnv emptyCont 2
      selectWork0 = caseSelectContH emptyEnv emptyCont 0
      caseApplyWork0 = caseApplyContH emptyEnv emptyCont
      appliedLast = applyValContH h02 emptyCont
      caseApplyWork1 = caseApplyContH emptyEnv appliedLast
      finalCaseCont = applyValContH h01 appliedLast

      -- Case constant fixtures
      boolTrueScrut = boolV True
      boolTrueRoot = inlineConstRoot TBool (boolD True)
      int5Scrut = intV 5
      int5Root = inlineConstRoot TInt (I 5)
      bytesScrut = bytesV "\xaa"
      bytesRoot = inlineConstRoot TBytes (B "\xaa")

      -- Semantic map conversion 1-pair scan fixtures (cek-machine-v1.test.ak:98)
      (keyR, keyCl, keyM) = dataSummary (I 1)
      keyNode = Constr 4 [B (chunkHash (serialiseD (I 1))), I keyCl, I keyM]
      (valR, valCl, valM) = dataSummary (B "\xaa")
      valNode = Constr 5 [B (chunkHash "\xaa"), I 1, I valCl, I valM]
      secondNode = Constr 0 [B valR, I valCl, I valM, B emptyDataListHash, I 1, I valCl, I valM]
      secondHash = blake ("MidgardCekDataListNodeV1\x87" <> item valR <> uint valCl <> uint valM <> item emptyDataListHash <> uint 1 <> uint valCl <> uint valM)
      firstNode = Constr 0 [B keyR, I keyCl, I keyM, B secondHash, I 2, I (keyCl + valCl), I (keyM + valM)]
      (pairSeqR, _, _, _) = dataListSummary [I 1, B "\xaa"]
      (pairR, pairCl, pairM) = dataSummary (Constr 0 [I 1, B "\xaa"])
      pairNode = Constr 0 [I 0, I 2, B pairSeqR, I pairCl, I pairM]
      (badPairR, _, _) = dataSummary (Constr 1 [I 1, B "\xaa"])
      badPairNode = Constr 0 [I 1, I 2, B pairSeqR, I pairCl, I pairM]
      badListSrcNode = Constr 0 [B badPairR, I pairCl, I pairM, B emptyDataListHash, I 1, I pairCl, I pairM]
      badListSrcHash = blake ("MidgardCekDataListNodeV1\x87" <> item badPairR <> uint pairCl <> uint pairM <> item emptyDataListHash <> uint 1 <> uint pairCl <> uint pairM)
      badCtrl38 = controlD 38 h03 badListSrcHash 1 pairCl pairM pairDstHash 1 (keyCl + valCl) (keyM + valM) 111 222
      badCtrl38H = hashControlModel 38 h03 badListSrcHash 1 pairCl pairM pairDstHash 1 (keyCl + valCl) (keyM + valM) 111 222
      listSrcNode = Constr 0 [B pairR, I pairCl, I pairM, B emptyDataListHash, I 1, I pairCl, I pairM]
      listSrcHash = blake ("MidgardCekDataListNodeV1\x87" <> item pairR <> uint pairCl <> uint pairM <> item emptyDataListHash <> uint 1 <> uint pairCl <> uint pairM)
      pairDstNode = Constr 0 [B keyR, I keyCl, I keyM, B valR, I valCl, I valM, B emptyDataPairHash, I 1, I (keyCl + valCl), I (keyM + valM)]
      pairDstHash = blake ("MidgardCekDataPairNodeV1\x8a" <> item keyR <> uint keyCl <> uint keyM <> item valR <> uint valCl <> uint valM <> item emptyDataPairHash <> uint 1 <> uint (keyCl + valCl) <> uint (keyM + valM))

      ctrl38 = controlD 38 h03 listSrcHash 1 pairCl pairM pairDstHash 1 (keyCl + valCl) (keyM + valM) 111 222
      ctrl38H = hashControlModel 38 h03 listSrcHash 1 pairCl pairM pairDstHash 1 (keyCl + valCl) (keyM + valM) 111 222
      ctrl38Done = controlD 38 h03 emptyDataListHash 0 0 0 emptyDataPairHash 0 0 0 111 222
      ctrl38DoneH = hashControlModel 38 h03 emptyDataListHash 0 0 0 emptyDataPairHash 0 0 0 111 222

      ctrl43 = controlD 43 h03 pairDstHash 1 (keyCl + valCl) (keyM + valM) listSrcHash 1 pairCl pairM 111 222
      ctrl43H = hashControlModel 43 h03 pairDstHash 1 (keyCl + valCl) (keyM + valM) listSrcHash 1 pairCl pairM 111 222
      ctrl43Done = controlD 43 h03 emptyDataPairHash 0 0 0 emptyDataListHash 0 0 0 111 222
      ctrl43DoneH = hashControlModel 43 h03 emptyDataPairHash 0 0 0 emptyDataListHash 0 0 0 111 222

      -- Decoded TypeScript map-conversion start goldens
      (eUnmapPre, eUnmapPost, eUnmapWit) = decodeEvidence emptyUnmapStepHex
      (eMapPre, eMapPost, eMapWit) = decodeEvidence emptyMapStepHex
      (nUnmapPre, nUnmapPost, nUnmapWit) = decodeEvidence narrowUnmapStepHex
      (nMapPre, nMapPost, nMapWit) = decodeEvidence narrowMapStepHex
      unpackStart (Constr 32 [t, a, r, m]) = (t, a, r, m)
      unpackStart other = error ("expected StartBuiltinMapConversion: " <> show other)
      (eUnmapT, eUnmapA, eUnmapR, eUnmapM) = unpackStart eUnmapWit
      (eMapT, eMapA, eMapR, eMapM) = unpackStart eMapWit
      (nUnmapT, nUnmapA, nUnmapR, nUnmapM) = unpackStart nUnmapWit
      (nMapT, nMapA, nMapR, nMapM) = unpackStart nMapWit

      -- Builtin direct, BLS final, semantic, failure & type-failure fixtures for verify_core_step
      addArgs = [intV 1, intV 128]
      (addArgsR, addArgsC) = argsRoot [inlineConstRoot TInt (I 1), inlineConstRoot TInt (I 128)]
      addPre = st0 3 (builtinValH 0 0 addArgsC addArgsR) emptyEnv emptyCont 0 100 100
      addRes = intV 129
      addPost = st0 1 (inlineConstRoot TInt (I 129)) emptyEnv emptyCont 0 101308 102

      -- PV11 direct: dropList (tag 88)
      dropArgs = [intV 1, constV (TList TInt) (List [I 10, I 20])]
      (dropArgsR, dropArgsC) = argsRoot [inlineConstRoot TInt (I 1), inlineConstRoot (TList TInt) (List [I 10, I 20])]
      dropPre = st0 3 (builtinValH 88 0 dropArgsC dropArgsR) emptyEnv emptyCont 0 100 100
      dropRes = constV (TList TInt) (List [I 20])
      -- dropList cpu = 116711 + 1 * 1957 = 118668, mem = 4
      dropPost = st0 1 (inlineConstRoot (TList TInt) (List [I 20])) emptyEnv emptyCont 0 (100 + 118668) 104

      -- BLS finalVerify (tag 70) generator golden (cek-machine-v1.test.ak:962)
      g1Gen = Constr 0 [B (hex "9f09ff"), B (hex "583097f1d3a73197d7942695638c4fa9ac0fc3688c4f9774b905a14e3a3f171bac586c55e83ff97a1aeffb3af00adb22c6bb")]
      g2Gen = Constr 0 [B (hex "9f0aff"), B (hex "5f584093e02b6052719f607dacd3a088274f65596bd0d09920b61ab5da61bbdc7f5049334cf11213945d57e5ac7d055d042b7e024aa2b2f08f0a91260805272dc510515820c6e47ad4fa403b02b4510b647ae3d1770bac0326a805bbefd48056c8c121bdb8ff")]
      g1GenR = inlineConstRoot TG1 (B (hex "97f1d3a73197d7942695638c4fa9ac0fc3688c4f9774b905a14e3a3f171bac586c55e83ff97a1aeffb3af00adb22c6bb"))
      g2GenR = inlineConstRoot TG2 (B (hex "93e02b6052719f607dacd3a088274f65596bd0d09920b61ab5da61bbdc7f5049334cf11213945d57e5ac7d055d042b7e024aa2b2f08f0a91260805272dc51051c6e47ad4fa403b02b4510b647ae3d1770bac0326a805bbefd48056c8c121bdb8"))
      mlExpr = Constr 0 [g1Gen, g2Gen]
      mlExprR = expressionHash 0 g1GenR g2GenR
      (blsArgsR, blsArgsC) = argsRoot [blsMlValH mlExprR, blsMlValH mlExprR]
      blsPre = st0 3 (builtinValH 70 0 blsArgsC blsArgsR) emptyEnv emptyCont 0 100 100
      blsPost = st0 1 (inlineConstRoot TBool (boolD True)) emptyEnv emptyCont 0 333849814 101

      -- Builtin failure: divideInteger by 0 (tag 3, cek-machine-v1.test.ak:797)
      div0Args = [intV 1, intV 0]
      (div0ArgsR, div0ArgsC) = argsRoot [inlineConstRoot TInt (I 1), inlineConstRoot TInt (I 0)]
      div0Pre = st0 3 (builtinValH 3 0 div0ArgsC div0ArgsR) emptyEnv h01 0 100 100
      div0Post = st0 5 errTerm emptyEnv emptyCont 7 (100 + 132341) 101

      -- Builtin semantic failure: unConstrData on empty MapData (tag 42, cek-machine-v1.test.ak:827)
      (emptyMapR, emptyMapCl, emptyMapM) = dataSummary (Map [])
      emptyMapSumD = Constr 0 [B emptyMapR, I emptyMapCl, I emptyMapM]
      emptyMapNode = Constr 2 [I 0, B emptyDataPairHash, I emptyMapCl, I emptyMapM]
      semFailArg = semV (tyCbor TData) emptyMapSumD emptyMapM
      semFailArgR = constantHash (chunkHash (tyCbor TData)) emptyMapR emptyMapCl emptyMapR emptyMapM
      (semFailArgsR, semFailArgsC) = argsRoot [semFailArgR]
      semFailPre = st0 3 (builtinValH 42 0 semFailArgsC semFailArgsR) emptyEnv h01 0 100 100
      semFailPost = st0 5 errTerm emptyEnv emptyCont 7 100 100

      -- Builtin semantic success: unIData on semantic IntegerData (tag 45)
      semIntArg = semV (tyCbor TData) (Constr 0 [B keyR, I keyCl, I keyM]) keyM
      semIntArgR = constantHash (chunkHash (tyCbor TData)) keyR keyCl keyR keyM
      (semIntArgsR, semIntArgsC) = argsRoot [semIntArgR]
      semIntPre = st0 3 (builtinValH 45 0 semIntArgsC semIntArgsR) emptyEnv h01 0 100 100
      -- unIData (tag 45): cpu = 20744, mem = 32
      semIntPost = st0 1 (inlineConstRoot TInt (I 1)) emptyEnv h01 0 (100 + 20744) (100 + 32)
      semIntMat = Constr 0 [List [keyNode], List [], List [], List []]

      -- Builtin type failure: Lambda passed to addInteger (tag 0, cek-machine-v1.test.ak:880)
      rtLam = Constr 2 [B h02, B emptyEnv]
      rtInt1 = Constr 0 [witnessD TInt (I 1)]
      (tfArgsR, tfArgsC) = argsRoot [lambdaValH h02 emptyEnv, inlineConstRoot TInt (I 1)]
      tfPre = st0 3 (builtinValH 0 0 tfArgsC tfArgsR) emptyEnv h01 0 100 100
      tfPost = st0 5 errTerm emptyEnv emptyCont 7 100 100

      -- Builtin failure: BLS uncompress invalid length (tag 59 -> zero charge)
      uncompArgs = [bytesV "\x01\x02"]
      (uncompArgsR, uncompArgsC) = argsRoot [inlineConstRoot TBytes (B "\x01\x02")]
      uncompPre = st0 3 (builtinValH 59 0 uncompArgsC uncompArgsR) emptyEnv h01 0 100 100
      uncompPost = st0 5 errTerm emptyEnv emptyCont 7 100 100

      -- Builtin failure: PV11 expModInteger with modulus 0 (tag 87 -> paid)
      expModArgs = [intV 2, intV 3, intV 0]
      (expModArgsR, expModArgsC) = argsRoot [inlineConstRoot TInt (I 2), inlineConstRoot TInt (I 3), inlineConstRoot TInt (I 0)]
      expModPre = st0 3 (builtinValH 87 0 expModArgsC expModArgsR) emptyEnv h01 0 100 100
      -- expModInteger sizes [1, 1, 1]: 607153 + 231697 + 53144 = 891994, mem = 1
      expModPost = st0 5 errTerm emptyEnv emptyCont 7 (100 + 891994) 101
   in [ probe
          ledger
          "cek_machine_steps_v1.verify_return_case_constant.mint"
          (plam $ \xs -> pbool (pverifyReturnCaseConstant # pat 0 xs # pat 1 xs # pat 2 xs # pat 3 xs # intAt 4 xs # bsAt 5 xs # bsAt 6 xs # bsAt 7 xs))
          [ c "bool True selects branch 1"
              [st0 1 boolTrueRoot emptyEnv caseFrame2 0 100 100, st0 6 brRoot emptySeq selectWork0 1 100 100, boolTrueScrut, noMaterialD, I 2, B brRoot, B emptyEnv, B emptyCont]
              (Returns (boolD True))
          , c "int 5 missing in 2 branches -> error_case_branch_missing"
              [st0 1 int5Root emptyEnv caseFrame2 0 100 100, st0 5 errTerm emptyEnv emptyCont 6 100 100, int5Scrut, noMaterialD, I 2, B brRoot, B emptyEnv, B emptyCont]
              (Returns (boolD True))
          , c "bytes unsupported -> error_invalid_case_scrutinee"
              [st0 1 bytesRoot emptyEnv caseFrame2 0 100 100, st0 5 errTerm emptyEnv emptyCont 5 100 100, bytesScrut, noMaterialD, I 2, B brRoot, B emptyEnv, B emptyCont]
              (Returns (boolD True))
          , c "focus mismatch returns false"
              [st0 1 h01 emptyEnv caseFrame2 0 100 100, st0 6 brRoot emptySeq selectWork0 1 100 100, boolTrueScrut, noMaterialD, I 2, B brRoot, B emptyEnv, B emptyCont]
              (Returns (boolD False))
          , c "continuation mismatch returns false"
              [st0 1 boolTrueRoot emptyEnv emptyCont 0 100 100, st0 6 brRoot emptySeq selectWork0 1 100 100, boolTrueScrut, noMaterialD, I 2, B brRoot, B emptyEnv, B emptyCont]
              (Returns (boolD False))
          , c "wrong post tag returns false"
              [st0 1 boolTrueRoot emptyEnv caseFrame2 0 100 100, st0 6 brRoot emptySeq selectWork0 0 100 100, boolTrueScrut, noMaterialD, I 2, B brRoot, B emptyEnv, B emptyCont]
              (Returns (boolD False))
          , c "cost: bool branch selection"
              [st0 1 boolTrueRoot emptyEnv caseFrame2 0 100 100, st0 6 brRoot emptySeq selectWork0 1 100 100, boolTrueScrut, noMaterialD, I 2, B brRoot, B emptyEnv, B emptyCont]
              (Returns (boolD True))
          ]
      , probe
          ledger
          "cek_machine_steps_v1.verify_return_step.mint"
          (plam $ \xs -> pbool (pverifyReturnStep # pat 0 xs # pat 1 xs # pat 2 xs))
          [ -- 13: ReturnEmptyContinuation
            c "ReturnEmptyContinuation unit constant -> mode_halt_success"
              [st0 1 unitConstR emptyEnv emptyCont 0 16100 200, st0 4 unitConstR emptyEnv emptyCont 0 16100 200, Constr 13 [unitConstW]]
              (Returns (boolD True))
          , c "ReturnEmptyContinuation non-unit constant -> error_non_unit_halt"
              [st0 1 intConstR emptyEnv emptyCont 0 16100 200, st0 5 errTerm emptyEnv emptyCont 8 16100 200, Constr 13 [intConstW]]
              (Returns (boolD True))
          , c "ReturnEmptyContinuation non-unit cannot claim success"
              [st0 1 intConstR emptyEnv emptyCont 0 16100 200, st0 4 intConstR emptyEnv emptyCont 0 16100 200, Constr 13 [intConstW]]
              (Returns (boolD False))
          , c "ReturnEmptyContinuation unit cannot claim error"
              [st0 1 unitConstR emptyEnv emptyCont 0 16100 200, st0 5 errTerm emptyEnv emptyCont 8 16100 200, Constr 13 [unitConstW]]
              (Returns (boolD False))
          , c "ReturnEmptyContinuation lambda -> error_nonconstant_halt"
              [st0 1 lamR emptyEnv emptyCont 0 16100 200, st0 5 errTerm emptyEnv emptyCont 4 16100 200, Constr 13 [lamW]]
              (Returns (boolD True))
          , c "ReturnEmptyContinuation non-empty continuation false"
              [st0 1 unitConstR emptyEnv h01 0 16100 200, st0 4 unitConstR emptyEnv emptyCont 0 16100 200, Constr 13 [unitConstW]]
              (Returns (boolD False))
          , -- 14: ReturnApplyArgument
            c "ReturnApplyArgument valid"
              [st0 1 lamR emptyEnv (applyArgContH term02 emptyEnv emptyCont) 0 32100 300, st0 0 term02 emptyEnv (applyFnContH lamR emptyCont) 0 32100 300, Constr 14 [B term02, B emptyEnv, B emptyCont]]
              (Returns (boolD True))
          , -- 15: ReturnApplyLambda
            c "ReturnApplyLambda empty closure env"
              [st0 1 h03 emptyEnv (applyFnContH lamR emptyCont) 0 100 100, st0 0 h01 (envNodeH h03 emptyEnv 1) emptyCont 0 100 100, Constr 15 [B h01, B emptyEnv, emptyEnvSum, B emptyCont]]
              (Returns (boolD True))
          , c "ReturnApplyLambda 1-node closure env"
              [st0 1 h03 emptyEnv (applyFnContH (lambdaValH h02 env1) emptyCont) 0 100 100, st0 0 h02 (envNodeH h03 env1 2) emptyCont 0 100 100, Constr 15 [B h02, B env1, envSum1, B emptyCont]]
              (Returns (boolD True))
          , c "ReturnApplyLambda bad closure summary false"
              [st0 1 h03 emptyEnv (applyFnContH (lambdaValH h02 env1) emptyCont) 0 100 100, st0 0 h02 (envNodeH h03 env1 2) emptyCont 0 100 100, Constr 15 [B h02, B env1, badEnvSum, B emptyCont]]
              (Returns (boolD False))
          , -- 16: ReturnApplyBuiltin
            c "ReturnApplyBuiltin partial (tag 0: 0 -> 1 stays mode_return)"
              [st0 1 h03 emptyEnv (applyFnContH builtin0R emptyCont) 0 100 100, st0 1 (builtinValH 0 0 1 (seqHash h03 emptySeq 1)) emptyEnv emptyCont 0 100 100, Constr 16 [I 0, I 0, I 0, B emptySeq, B emptyCont]]
              (Returns (boolD True))
          , c "ReturnApplyBuiltin saturated (tag 18: 0 -> 1 enters mode_builtin)"
              [st0 1 h03 emptyEnv (applyFnContH (builtinValH 18 0 0 emptySeq) emptyCont) 0 16100 200, st0 3 (builtinValH 18 0 1 (seqHash h03 emptySeq 1)) emptyEnv emptyCont 0 16100 200, Constr 16 [I 18, I 0, I 0, B emptySeq, B emptyCont]]
              (Returns (boolD True))
          , c "ReturnApplyBuiltin forces_remaining /= 0 false"
              [st0 1 h03 emptyEnv (applyFnContH builtin26R emptyCont) 0 100 100, st0 1 h01 emptyEnv emptyCont 0 100 100, Constr 16 [I 26, I 1, I 0, B emptySeq, B emptyCont]]
              (Returns (boolD False))
          , c "ReturnApplyBuiltin tag 101 fails"
              [st0 1 h03 emptyEnv emptyCont 0 100 100, st0 1 h01 emptyEnv emptyCont 0 100 100, Constr 16 [I 101, I 0, I 0, B emptySeq, B emptyCont]]
              Fails
          , -- 17: ReturnApplyInvalid
            c "ReturnApplyInvalid constant -> error_invalid_application"
              [st0 1 h03 emptyEnv (applyFnContH intConstR emptyCont) 0 100 100, st0 5 errTerm emptyEnv emptyCont 2 100 100, Constr 17 [intConstW, B emptyCont]]
              (Returns (boolD True))
          , c "ReturnApplyInvalid rejects lambda"
              [st0 1 h03 emptyEnv (applyFnContH lamR emptyCont) 0 100 100, st0 5 errTerm emptyEnv emptyCont 2 100 100, Constr 17 [lamW, B emptyCont]]
              (Returns (boolD False))
          , -- 18: ReturnApplyValueLambda
            c "ReturnApplyValueLambda valid"
              [st0 1 lamR emptyEnv (applyValContH h03 emptyCont) 0 100 100, st0 0 h01 (envNodeH h03 emptyEnv 1) emptyCont 0 100 100, Constr 18 [B h03, B h01, B emptyEnv, emptyEnvSum, B emptyCont]]
              (Returns (boolD True))
          , -- 19: ReturnApplyValueBuiltin
            c "ReturnApplyValueBuiltin saturated (tag 18)"
              [st0 1 (builtinValH 18 0 0 emptySeq) emptyEnv (applyValContH h03 emptyCont) 0 100 100, st0 3 (builtinValH 18 0 1 (seqHash h03 emptySeq 1)) emptyEnv emptyCont 0 100 100, Constr 19 [B h03, I 18, I 0, I 0, B emptySeq, B emptyCont]]
              (Returns (boolD True))
          , c "ReturnApplyValueBuiltin partial (tag 0)"
              [st0 1 builtin0R emptyEnv (applyValContH h03 emptyCont) 0 100 100, st0 1 (builtinValH 0 0 1 (seqHash h03 emptySeq 1)) emptyEnv emptyCont 0 100 100, Constr 19 [B h03, I 0, I 0, I 0, B emptySeq, B emptyCont]]
              (Returns (boolD True))
          , -- 20: ReturnApplyValueInvalid
            c "ReturnApplyValueInvalid delay -> error_invalid_application"
              [st0 1 delR emptyEnv (applyValContH h03 emptyCont) 0 100 100, st0 5 errTerm emptyEnv emptyCont 2 100 100, Constr 20 [B h03, delW, B emptyCont]]
              (Returns (boolD True))
          , c "ReturnApplyValueInvalid rejects builtin"
              [st0 1 builtin0R emptyEnv (applyValContH h03 emptyCont) 0 100 100, st0 5 errTerm emptyEnv emptyCont 2 100 100, Constr 20 [B h03, builtin0W, B emptyCont]]
              (Returns (boolD False))
          , -- 21: ReturnForceDelay
            c "ReturnForceDelay valid"
              [st0 1 delR emptyEnv (forceContH emptyCont) 0 100 100, st0 0 h01 emptyEnv emptyCont 0 100 100, Constr 21 [B h01, B emptyEnv, B emptyCont]]
              (Returns (boolD True))
          , -- 22: ReturnForceBuiltin
            c "ReturnForceBuiltin tag 26 forces 1 -> 0"
              [st0 1 builtin26R emptyEnv (forceContH emptyCont) 0 16100 200, st0 1 (builtinValH 26 0 0 emptySeq) emptyEnv emptyCont 0 16100 200, Constr 22 [I 26, I 1, I 0, B emptySeq, B emptyCont]]
              (Returns (boolD True))
          , c "ReturnForceBuiltin forces 0 false"
              [st0 1 builtin0R emptyEnv (forceContH emptyCont) 0 100 100, st0 1 builtin0R emptyEnv emptyCont 0 100 100, Constr 22 [I 0, I 0, I 0, B emptySeq, B emptyCont]]
              (Returns (boolD False))
          , c "ReturnForceBuiltin forces > force_count false"
              [st0 1 (builtinValH 26 2 0 emptySeq) emptyEnv (forceContH emptyCont) 0 100 100, st0 1 builtin26R emptyEnv emptyCont 0 100 100, Constr 22 [I 26, I 2, I 0, B emptySeq, B emptyCont]]
              (Returns (boolD False))
          , -- 23: ReturnForceInvalid
            c "ReturnForceInvalid builtin with 0 forces -> error_invalid_force"
              [st0 1 builtin0R emptyEnv (forceContH emptyCont) 0 100 100, st0 5 errTerm emptyEnv emptyCont 3 100 100, Constr 23 [builtin0W, B emptyCont]]
              (Returns (boolD True))
          , c "ReturnForceInvalid rejects delay"
              [st0 1 delR emptyEnv (forceContH emptyCont) 0 100 100, st0 5 errTerm emptyEnv emptyCont 3 100 100, Constr 23 [delW, B emptyCont]]
              (Returns (boolD False))
          , c "ReturnForceInvalid rejects forceable builtin"
              [st0 1 builtin26R emptyEnv (forceContH emptyCont) 0 100 100, st0 5 errTerm emptyEnv emptyCont 3 100 100, Constr 23 [builtin26W, B emptyCont]]
              (Returns (boolD False))
          , -- 24: ReturnConstrNext
            c "ReturnConstrNext golden"
              [st0 1 h01 emptyEnv firstFrame 0 16100 200, st0 0 term02 emptyEnv finalFrame 0 16100 200, Constr 24 [I 7, I 1, B term02, B emptySeq, I 0, B emptySeq, B emptyEnv, B emptyCont]]
              (Returns (boolD True))
          , c "ReturnConstrNext remCount 0 false"
              [st0 1 h01 emptyEnv firstFrame 0 16100 200, st0 0 term02 emptyEnv finalFrame 0 16100 200, Constr 24 [I 7, I 0, B term02, B emptySeq, I 0, B emptySeq, B emptyEnv, B emptyCont]]
              (Returns (boolD False))
          , -- 25: ReturnConstrDone
            c "ReturnConstrDone golden"
              [st0 1 h02 emptyEnv finalFrame 0 16100 200, st0 1 (constrValH 7 2 finalVals) emptyEnv emptyCont 0 16100 200, Constr 25 [I 7, I 1, B firstVals, B emptyEnv, B emptyCont]]
              (Returns (boolD True))
          , c "ReturnConstrDone valCount -1 false"
              [st0 1 h02 emptyEnv finalFrame 0 16100 200, st0 1 (constrValH 7 2 finalVals) emptyEnv emptyCont 0 16100 200, Constr 25 [I 7, I (-1), B firstVals, B emptyEnv, B emptyCont]]
              (Returns (boolD False))
          , -- 26: ReturnCaseConstr
            c "ReturnCaseConstr golden -> mode_case_select"
              [st0 1 (constrValH 1 2 valRoot) emptyEnv caseFrame2 0 16100 200, st0 6 brRoot valRoot selectWork2 1 16100 200, Constr 26 [I 1, I 2, B valRoot, I 2, B brRoot, B emptyEnv, B emptyCont]]
              (Returns (boolD True))
          , c "ReturnCaseConstr missing branch -> error_case_branch_missing"
              [st0 1 (constrValH 2 2 valRoot) emptyEnv caseFrame2 0 16100 200, st0 5 errTerm emptyEnv emptyCont 6 16100 200, Constr 26 [I 2, I 2, B valRoot, I 2, B brRoot, B emptyEnv, B emptyCont]]
              (Returns (boolD True))
          , -- 27: ReturnCaseInvalid
            c "ReturnCaseInvalid lambda -> error_invalid_case_scrutinee"
              [st0 1 lamR emptyEnv caseFrame2 0 100 100, st0 5 errTerm emptyEnv emptyCont 5 100 100, Constr 27 [lamW, I 2, B brRoot, B emptyEnv, B emptyCont]]
              (Returns (boolD True))
          , c "ReturnCaseInvalid rejects constant scrutinee"
              [st0 1 intConstR emptyEnv caseFrame2 0 100 100, st0 5 errTerm emptyEnv emptyCont 5 100 100, Constr 27 [intConstW, I 2, B brRoot, B emptyEnv, B emptyCont]]
              (Returns (boolD False))
          , -- Non-return witness tag
            c "ComputeError returns false"
              [st0 1 errTerm emptyEnv emptyCont 0 100 100, st0 5 errTerm emptyEnv emptyCont 0 100 100, Constr 6 []]
              (Returns (boolD False))
          , -- Cost rows
            c "cost: ReturnEmptyContinuation"
              [st0 1 unitConstR emptyEnv emptyCont 0 16100 200, st0 4 unitConstR emptyEnv emptyCont 0 16100 200, Constr 13 [unitConstW]]
              (Returns (boolD True))
          , c "cost: ReturnApplyBuiltin"
              [st0 1 h03 emptyEnv (applyFnContH (builtinValH 18 0 0 emptySeq) emptyCont) 0 16100 200, st0 3 (builtinValH 18 0 1 (seqHash h03 emptySeq 1)) emptyEnv emptyCont 0 16100 200, Constr 16 [I 18, I 0, I 0, B emptySeq, B emptyCont]]
              (Returns (boolD True))
          , c "cost: ReturnConstrNext"
              [st0 1 h01 emptyEnv firstFrame 0 16100 200, st0 0 term02 emptyEnv finalFrame 0 16100 200, Constr 24 [I 7, I 1, B term02, B emptySeq, I 0, B emptySeq, B emptyEnv, B emptyCont]]
              (Returns (boolD True))
          , c "cost: ReturnCaseConstr"
              [st0 1 (constrValH 1 2 valRoot) emptyEnv caseFrame2 0 16100 200, st0 6 brRoot valRoot selectWork2 1 16100 200, Constr 26 [I 1, I 2, B valRoot, I 2, B brRoot, B emptyEnv, B emptyCont]]
              (Returns (boolD True))
          ]
      , probe
          ledger
          "cek_machine_steps_v1.verify_case_select_step.mint"
          (plam $ \xs -> pbool (pverifyCaseSelectStep # pat 0 xs # pat 1 xs # pat 2 xs))
          [ c "SelectCaseBranch aux 1 -> advance branch"
              [st0 6 brRoot valRoot selectWork2 1 16100 200, st0 6 brTail valRoot selectWork2 0 16100 200, Constr 28 [B h01, B brTail, I 2, B emptyEnv, B emptyCont, I 2]]
              (Returns (boolD True))
          , c "SelectCaseBranch aux 0 values_count 2 -> mode_case_apply"
              [st0 6 brTail valRoot selectWork2 0 16100 200, st0 7 valRoot h02 caseApplyWork0 2 16100 200, Constr 28 [B h02, B emptySeq, I 1, B emptyEnv, B emptyCont, I 2]]
              (Returns (boolD True))
          , c "SelectCaseBranch aux 0 values_count 0 -> mode_compute"
              [st0 6 brTail emptySeq selectWork0 0 16100 200, st0 0 h02 emptyEnv emptyCont 0 16100 200, Constr 28 [B h02, B emptySeq, I 1, B emptyEnv, B emptyCont, I 0]]
              (Returns (boolD True))
          , c "SelectCaseBranch length 0 false"
              [st0 6 brTail emptySeq selectWork0 0 16100 200, st0 0 h02 emptyEnv emptyCont 0 16100 200, Constr 28 [B h02, B emptySeq, I 0, B emptyEnv, B emptyCont, I 0]]
              (Returns (boolD False))
          , c "SelectCaseBranch aux >= length false"
              [st0 6 brTail emptySeq selectWork0 1 16100 200, st0 6 emptySeq emptySeq selectWork0 0 16100 200, Constr 28 [B h02, B emptySeq, I 1, B emptyEnv, B emptyCont, I 0]]
              (Returns (boolD False))
          , c "SelectCaseBranch negative values_count fails in work_root"
              [st0 6 brTail emptySeq selectWork0 0 16100 200, st0 0 h02 emptyEnv emptyCont 0 16100 200, Constr 28 [B h02, B emptySeq, I 1, B emptyEnv, B emptyCont, I (-1)]]
              Fails
          , c "non-select witness returns false"
              [st0 6 brTail emptySeq selectWork0 0 16100 200, st0 0 h02 emptyEnv emptyCont 0 16100 200, Constr 6 []]
              (Returns (boolD False))
          , c "cost: SelectCaseBranch advance"
              [st0 6 brRoot valRoot selectWork2 1 16100 200, st0 6 brTail valRoot selectWork2 0 16100 200, Constr 28 [B h01, B brTail, I 2, B emptyEnv, B emptyCont, I 2]]
              (Returns (boolD True))
          , c "cost: SelectCaseBranch -> mode_case_apply"
              [st0 6 brTail valRoot selectWork2 0 16100 200, st0 7 valRoot h02 caseApplyWork0 2 16100 200, Constr 28 [B h02, B emptySeq, I 1, B emptyEnv, B emptyCont, I 2]]
              (Returns (boolD True))
          ]
      , probe
          ledger
          "cek_machine_steps_v1.verify_case_apply_step.mint"
          (plam $ \xs -> pbool (pverifyCaseApplyStep # pat 0 xs # pat 1 xs # pat 2 xs))
          [ c "ApplyCaseValue len 2 -> advance"
              [st0 7 valRoot h02 caseApplyWork0 2 16100 200, st0 7 valTail h02 caseApplyWork1 1 16100 200, Constr 29 [B h02, B valTail, I 2, B emptyEnv, B emptyCont]]
              (Returns (boolD True))
          , c "ApplyCaseValue len 1 -> mode_compute"
              [st0 7 valTail h02 caseApplyWork1 1 16100 200, st0 0 h02 emptyEnv finalCaseCont 0 16100 200, Constr 29 [B h01, B emptySeq, I 1, B emptyEnv, B appliedLast]]
              (Returns (boolD True))
          , c "ApplyCaseValue aux /= len false"
              [st0 7 valRoot h02 caseApplyWork0 1 16100 200, st0 7 valTail h02 caseApplyWork1 1 16100 200, Constr 29 [B h02, B valTail, I 2, B emptyEnv, B emptyCont]]
              (Returns (boolD False))
          , c "ApplyCaseValue len 1 non-empty tail false"
              [st0 7 valTail h02 caseApplyWork1 1 16100 200, st0 0 h02 emptyEnv finalCaseCont 0 16100 200, Constr 29 [B h01, B h03, I 1, B emptyEnv, B appliedLast]]
              (Returns (boolD False))
          , c "non-apply witness returns false"
              [st0 7 valTail h02 caseApplyWork1 1 16100 200, st0 0 h02 emptyEnv finalCaseCont 0 16100 200, Constr 6 []]
              (Returns (boolD False))
          , c "cost: ApplyCaseValue advance"
              [st0 7 valRoot h02 caseApplyWork0 2 16100 200, st0 7 valTail h02 caseApplyWork1 1 16100 200, Constr 29 [B h02, B valTail, I 2, B emptyEnv, B emptyCont]]
              (Returns (boolD True))
          , c "cost: ApplyCaseValue final"
              [st0 7 valTail h02 caseApplyWork1 1 16100 200, st0 0 h02 emptyEnv finalCaseCont 0 16100 200, Constr 29 [B h01, B emptySeq, I 1, B emptyEnv, B appliedLast]]
              (Returns (boolD True))
          ]
      , probe
          ledger
          "cek_machine_steps_v1.verify_semantic_builtin_control_step.mint"
          (plam $ \xs -> pbool (pverifySemanticBuiltinControlStep # pat 0 xs # pat 1 xs # pat 2 xs))
          [ c "StepBuiltinListToMap golden 1-pair scan"
              [st0 8 ctrl38H emptyEnv h02 0 10 20, st0 8 ctrl38DoneH emptyEnv h02 0 10 20, Constr 33 [ctrl38, listSrcNode, pairNode, firstNode, secondNode, keyNode, valNode, pairDstNode]]
              (Returns (boolD True))
          , c "StepBuiltinListToMap bad pair constructor tag 1 false"
              [st0 8 badCtrl38H emptyEnv h02 0 10 20, st0 8 ctrl38DoneH emptyEnv h02 0 10 20, Constr 33 [badCtrl38, badListSrcNode, badPairNode, firstNode, secondNode, keyNode, valNode, pairDstNode]]
              (Returns (boolD False))
          , c "StepBuiltinListToMap wrong control tag 43 fails"
              [st0 8 ctrl43H emptyEnv h02 0 10 20, st0 8 ctrl43DoneH emptyEnv h02 0 10 20, Constr 33 [ctrl43, listSrcNode, pairNode, firstNode, secondNode, keyNode, valNode, pairDstNode]]
              Fails
          , c "StepBuiltinListToMap source_remaining 0 fails"
              [st0 8 ctrl38DoneH emptyEnv h02 0 10 20, st0 8 ctrl38DoneH emptyEnv h02 0 10 20, Constr 33 [ctrl38Done, listSrcNode, pairNode, firstNode, secondNode, keyNode, valNode, pairDstNode]]
              Fails
          , c "StepBuiltinMapToList symmetric 1-pair scan"
              [st0 8 ctrl43H emptyEnv h02 0 10 20, st0 8 ctrl43DoneH emptyEnv h02 0 10 20, Constr 34 [ctrl43, pairDstNode, listSrcNode, pairNode, firstNode, secondNode, keyNode, valNode]]
              (Returns (boolD True))
          , c "StepBuiltinMapToList wrong control tag 38 fails"
              [st0 8 ctrl38H emptyEnv h02 0 10 20, st0 8 ctrl38DoneH emptyEnv h02 0 10 20, Constr 34 [ctrl38, pairDstNode, listSrcNode, pairNode, firstNode, secondNode, keyNode, valNode]]
              Fails
          , c "FinishBuiltinMapConversion tag 38 golden"
              [st0 8 ctrl38DoneH emptyEnv h02 0 10 20, st0 1 h03 emptyEnv h02 0 121 242, Constr 35 [ctrl38Done]]
              (Returns (boolD True))
          , c "FinishBuiltinMapConversion tag 43"
              [st0 8 ctrl43DoneH emptyEnv h02 0 10 20, st0 1 h03 emptyEnv h02 0 121 242, Constr 35 [ctrl43Done]]
              (Returns (boolD True))
          , c "FinishBuiltinMapConversion nonzero remaining false"
              [st0 8 ctrl38H emptyEnv h02 0 10 20, st0 1 h03 emptyEnv h02 0 121 242, Constr 35 [ctrl38]]
              (Returns (boolD False))
          , c "FinishBuiltinMapConversion malformed control returns false (not error)"
              [st0 8 ctrl38DoneH emptyEnv h02 0 10 20, st0 1 h03 emptyEnv h02 0 121 242, Constr 35 [controlD 39 h03 emptyDataListHash 0 0 0 emptyDataPairHash 0 0 0 111 222]]
              (Returns (boolD False))
          , c "non-control witness returns false"
              [st0 8 ctrl38DoneH emptyEnv h02 0 10 20, st0 1 h03 emptyEnv h02 0 121 242, Constr 6 []]
              (Returns (boolD False))
          , c "cost: StepBuiltinListToMap"
              [st0 8 ctrl38H emptyEnv h02 0 10 20, st0 8 ctrl38DoneH emptyEnv h02 0 10 20, Constr 33 [ctrl38, listSrcNode, pairNode, firstNode, secondNode, keyNode, valNode, pairDstNode]]
              (Returns (boolD True))
          , c "cost: StepBuiltinMapToList"
              [st0 8 ctrl43H emptyEnv h02 0 10 20, st0 8 ctrl43DoneH emptyEnv h02 0 10 20, Constr 34 [ctrl43, pairDstNode, listSrcNode, pairNode, firstNode, secondNode, keyNode, valNode]]
              (Returns (boolD True))
          , c "cost: FinishBuiltinMapConversion"
              [st0 8 ctrl38DoneH emptyEnv h02 0 10 20, st0 1 h03 emptyEnv h02 0 121 242, Constr 35 [ctrl38Done]]
              (Returns (boolD True))
          ]
      , probe
          ledger
          "cek_machine_steps_v1.verify_authenticated_map_conversion_nodes.mint"
          (plam $ \xs -> pbool (pverifyAuthenticatedMapConversionNodes # pat 0 xs # pat 1 xs # intAt 2 xs # listAt 3 xs # pat 4 xs # pat 5 xs # pat 6 xs))
          [ c "golden empty_unmap (tag 43)"
              [eUnmapPre, eUnmapPost, eUnmapT, eUnmapA, eUnmapR, eUnmapM, budgetD 24623 32]
              (Returns (boolD True))
          , c "golden empty_map (tag 38)"
              [eMapPre, eMapPost, eMapT, eMapA, eMapR, eMapM, budgetD 68246 32]
              (Returns (boolD True))
          , c "golden narrow_unmap (tag 43)"
              [nUnmapPre, nUnmapPost, nUnmapT, nUnmapA, nUnmapR, nUnmapM, budgetD 24623 32]
              (Returns (boolD True))
          , c "golden narrow_map (tag 38)"
              [nMapPre, nMapPost, nMapT, nMapA, nMapR, nMapM, budgetD 68246 32]
              (Returns (boolD True))
          , c "wrong post returns false"
              [eMapPre, eUnmapPost, eMapT, eMapA, eMapR, eMapM, budgetD 68246 32]
              (Returns (boolD False))
          , c "invalid tag 39 fails"
              [eMapPre, eMapPost, I 39, eMapA, eMapR, eMapM, budgetD 68246 32]
              Fails
          , c "empty arguments fails"
              [eMapPre, eMapPost, eMapT, List [], eMapR, eMapM, budgetD 68246 32]
              Fails
          , c "cost: narrow_map (tag 38)"
              [nMapPre, nMapPost, nMapT, nMapA, nMapR, nMapM, budgetD 68246 32]
              (Returns (boolD True))
          , c "cost: narrow_unmap (tag 43)"
              [nUnmapPre, nUnmapPost, nUnmapT, nUnmapA, nUnmapR, nUnmapM, budgetD 24623 32]
              (Returns (boolD True))
          ]
      , probe
          ledger
          "cek_machine_steps_v1.verify_core_step.mint"
          (plam $ \xs -> pats [0, 1, 2] xs $ \case [a, b, w] -> pbool (pverifyCoreStep # a # b # w); _ -> perror)
          [ -- Mode 0: compute
            c "mode 0 ComputeApplication"
              [st0 0 (appTermH (lambdaTermH h01) (constTermH h02)) emptyEnv emptyCont 0 100 100, st0 0 (lambdaTermH h01) emptyEnv (applyArgContH (constTermH h02) emptyEnv emptyCont) 0 16100 200, Constr 4 [B (lambdaTermH h01), B (constTermH h02)]]
              (Returns (boolD True))
          , -- Mode 1: return & ReturnCaseConstant (tag 41)
            c "mode 1 ReturnCaseConstr"
              [st0 1 (constrValH 1 2 valRoot) emptyEnv caseFrame2 0 16100 200, st0 6 brRoot valRoot selectWork2 1 16100 200, Constr 26 [I 1, I 2, B valRoot, I 2, B brRoot, B emptyEnv, B emptyCont]]
              (Returns (boolD True))
          , c "mode 1 ReturnCaseConstant (tag 41)"
              [st0 1 boolTrueRoot emptyEnv caseFrame2 0 100 100, st0 6 brRoot emptySeq selectWork0 1 100 100, Constr 41 [boolTrueScrut, noMaterialD, I 2, B brRoot, B emptyEnv, B emptyCont]]
              (Returns (boolD True))
          , -- Mode 2: lookup
            c "mode 2 LookupEmptyEnvironment"
              [st0 2 emptyEnv emptyEnv emptyCont 0 16100 200, st0 5 errTerm emptyEnv emptyCont 1 16100 200, Constr 12 []]
              (Returns (boolD True))
          , -- Mode 3: all 7 builtin arms
            c "mode 3 ExecuteBuiltinDirect PV10 addInteger"
              [addPre, addPost, Constr 30 [I 0, List addArgs, addRes]]
              (Returns (boolD True))
          , c "mode 3 ExecuteBuiltinDirect PV11 dropList"
              [dropPre, dropPost, Constr 30 [I 88, List dropArgs, dropRes]]
              (Returns (boolD True))
          , c "mode 3 ExecuteBuiltinSemantic unIData"
              [semIntPre, semIntPost, Constr 31 [I 45, List [semIntArg], intV 1, semIntMat]]
              (Returns (boolD True))
          , c "mode 3 StartBuiltinMapConversion golden empty_unmap"
              [eUnmapPre, eUnmapPost, eUnmapWit]
              (Returns (boolD True))
          , c "mode 3 StartBuiltinMapConversion golden narrow_map"
              [nMapPre, nMapPost, nMapWit]
              (Returns (boolD True))
          , c "mode 3 ExecuteBuiltinSemanticFailure unConstrData on Map"
              [semFailPre, semFailPost, Constr 36 [I 42, List [semFailArg], Constr 0 [List [emptyMapNode], List [], List [], List []]]]
              (Returns (boolD True))
          , c "mode 3 ExecuteBuiltinBlsFinal generator golden"
              [blsPre, blsPost, Constr 37 [B mlExprR, B mlExprR, mlExpr, mlExpr, boolV True]]
              (Returns (boolD True))
          , c "mode 3 ExecuteBuiltinFailure divideInteger by 0"
              [div0Pre, div0Post, Constr 38 [I 3, List div0Args]]
              (Returns (boolD True))
          , c "mode 3 ExecuteBuiltinFailure BLS uncompress short bytes"
              [uncompPre, uncompPost, Constr 38 [I 59, List uncompArgs]]
              (Returns (boolD True))
          , c "mode 3 ExecuteBuiltinFailure PV11 expModInteger mod 0"
              [expModPre, expModPost, Constr 38 [I 87, List expModArgs]]
              (Returns (boolD True))
          , c "mode 3 ExecuteBuiltinTypeFailure lambda to addInteger"
              [tfPre, tfPost, Constr 39 [I 0, List [rtLam, rtInt1]]]
              (Returns (boolD True))
          , c "mode 3 wrong witness tag returns false"
              [addPre, addPost, Constr 35 [ctrl38Done]]
              (Returns (boolD False))
          , -- Mode 6, 7, 8
            c "mode 6 SelectCaseBranch"
              [st0 6 brRoot valRoot selectWork2 1 16100 200, st0 6 brTail valRoot selectWork2 0 16100 200, Constr 28 [B h01, B brTail, I 2, B emptyEnv, B emptyCont, I 2]]
              (Returns (boolD True))
          , c "mode 7 ApplyCaseValue"
              [st0 7 valTail h02 caseApplyWork1 1 16100 200, st0 0 h02 emptyEnv finalCaseCont 0 16100 200, Constr 29 [B h01, B emptySeq, I 1, B emptyEnv, B appliedLast]]
              (Returns (boolD True))
          , c "mode 8 FinishBuiltinMapConversion"
              [st0 8 ctrl38DoneH emptyEnv h02 0 10 20, st0 1 h03 emptyEnv h02 0 121 242, Constr 35 [ctrl38Done]]
              (Returns (boolD True))
          , -- Halted & malformed rejections
            c "mode 4 (halt_success) returns false"
              [st0 4 unitConstR emptyEnv emptyCont 0 100 100, st0 4 unitConstR emptyEnv emptyCont 0 100 100, Constr 6 []]
              (Returns (boolD False))
          , c "mode 5 (halt_error) returns false"
              [st0 5 errTerm emptyEnv emptyCont 0 100 100, st0 5 errTerm emptyEnv emptyCont 0 100 100, Constr 6 []]
              (Returns (boolD False))
          , c "malformed pre (mode 9) returns false"
              [st0 9 errTerm emptyEnv emptyCont 0 100 100, st0 5 errTerm emptyEnv emptyCont 0 100 100, Constr 6 []]
              (Returns (boolD False))
          , c "malformed post (cpu -1) returns false"
              [st0 0 errTerm emptyEnv emptyCont 0 100 100, st0 5 errTerm emptyEnv emptyCont 0 (-1) 100, Constr 6 []]
              (Returns (boolD False))
          , c "mismatched execution_index returns false"
              [stateD 0 1 errTerm emptyEnv emptyCont 0 100 100, stateD 5 2 errTerm emptyEnv emptyCont 0 100 100, Constr 6 []]
              (Returns (boolD False))
          , -- Cost rows across major arms
            c "cost: ExecuteBuiltinDirect addInteger"
              [addPre, addPost, Constr 30 [I 0, List addArgs, addRes]]
              (Returns (boolD True))
          , c "cost: ExecuteBuiltinBlsFinal"
              [blsPre, blsPost, Constr 37 [B mlExprR, B mlExprR, mlExpr, mlExpr, boolV True]]
              (Returns (boolD True))
          , c "cost: ExecuteBuiltinFailure div0"
              [div0Pre, div0Post, Constr 38 [I 3, List div0Args]]
              (Returns (boolD True))
          , c "cost: ExecuteBuiltinTypeFailure"
              [tfPre, tfPost, Constr 39 [I 0, List [rtLam, rtInt1]]]
              (Returns (boolD True))
          , c "cost: StartBuiltinMapConversion"
              [nMapPre, nMapPost, nMapWit]
              (Returns (boolD True))
          , c "cost: ReturnCaseConstant"
              [st0 1 boolTrueRoot emptyEnv caseFrame2 0 100 100, st0 6 brRoot emptySeq selectWork0 1 100 100, Constr 41 [boolTrueScrut, noMaterialD, I 2, B brRoot, B emptyEnv, B emptyCont]]
              (Returns (boolD True))
          ]
      ]
