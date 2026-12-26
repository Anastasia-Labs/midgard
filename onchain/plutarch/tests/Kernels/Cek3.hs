{- | The third slice of the CEK builtin kernel ("Midgard.Lib.Cek.Builtin.Bls" and
"Midgard.Lib.Cek.Builtin.Direct") against its Aiken functions in
@cek_builtin_v1@, through the probes of @cek_builtin_bls_v1.ak@ and
@cek_builtin_direct_v1.ak@, and against independent Haskell models and Plutus
Core runtime builtins.

Every fixed 'Returns' value comes from the independent Haskell model in
"Kernels.Cek1.Model" / this module, from the Aiken unit-test goldens, or from
Plutus Core builtins — never from the port.
-}
module Kernels.Cek3 (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Kernels.Cek1.Model
import Midgard.Lib.Cek.Builtin (pconstantWitnessOf)
import Midgard.Lib.Cek.Builtin.Bls
import Midgard.Lib.Cek.Builtin.Direct
import Midgard.Lib.Cek.Builtin.Scalar (pboolData, presultIsConstant)
import Midgard.Lib.Cek.Constant (pconstantRoot)
import Midgard.Lib.Data (pat, pcaseList, pconstr)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Scripts (compiled)
import Plutarch.Prelude
import Plutarch.Script (Script)
import PlutusCore qualified as PLC
import PlutusCore.Evaluation.Machine.ExBudget (ExBudget (ExBudget))
import PlutusLedgerApi.V3 (Data (B, Constr, I, List, Map))
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Testing.Differential (Ledger, evaluated, units)
import Testing.Probe (ProbeCase (..), Want (..), probe)

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "cek kernel, third slice"
    [ testGroup "model and private helpers" helperChecks
    , testGroup "cek_builtin_bls_v1" (blsProbes ledger)
    , testGroup "cek_builtin_direct_v1" (directProbes ledger)
    ]

-- Port wrappers -----------------------------------------------------------------

bytesAt :: Integer -> Term s (PBuiltinList PData) -> Term s PByteString
bytesAt i xs = pasByteStr # pat i xs

intAt :: Integer -> Term s (PBuiltinList PData) -> Term s PInteger
intAt i xs = pasInt # pat i xs

pbool :: Term s PBool -> Term s PData
pbool b = pif b (pconstant (Constr 1 [])) (pconstant (Constr 0 []))

pconstrD :: [Term s PData] -> Term s PData
pconstrD fs = pforgetData (pconstrBuiltin # 0 # foldr (\x xs -> pconsBuiltin # x # xs) (pcon PNil) fs)

c :: String -> [Data] -> Want -> ProbeCase
c name args want = ProbeCase {name, args, want}

evalScript :: Script -> [Data] -> Maybe Data
evalScript s args = case evaluated s args of
  (Just (PLC.Some (PLC.ValueOf PLC.DefaultUniData d)), _) -> Just d
  _ -> Nothing

-- Witness builders & independent hash/summary models ----------------------------

int64Min, int64Max :: Integer
int64Min = -9223372036854775808
int64Max = 9223372036854775807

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

-- Independent Data summary model (matches cek-data-v1.ak on all direct Data)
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

dataSummaryModel :: Data -> (ByteString, Integer, Integer)
dataSummaryModel = \case
  I n ->
    let enc = serialiseD (I n)
        cl = toInteger (BS.length enc)
        m = 4 + integerMemory n
        r = blake ("MidgardCekDataNodeV1\x84\x04" <> item (blobRoot enc) <> uint cl <> uint m)
     in (r, cl, m)
  B bs ->
    let len = toInteger (BS.length bs)
        cl = toInteger (BS.length (serialiseD (B bs)))
        m = 4 + bytesMemory len
        r = blake ("MidgardCekDataNodeV1\x85\x05" <> item (blobRoot bs) <> uint len <> uint cl <> uint m)
     in (r, cl, m)
  List xs ->
    let (lr, lcl, lm) = listSummaryModel xs
        cl = toInteger (BS.length (serialiseD (List xs)))
        m = 4 + lm
        r = blake ("MidgardCekDataNodeV1\x85\x03" <> uint (toInteger (length xs)) <> item lr <> uint cl <> uint m)
     in (r, cl + lcl - lcl, m)
  Map ps ->
    let (pr, _, pm) = pairSummaryModel ps
        cl = toInteger (BS.length (serialiseD (Map ps)))
        m = 4 + pm
        r = blake ("MidgardCekDataNodeV1\x85\x02" <> uint (toInteger (length ps)) <> item pr <> uint cl <> uint m)
     in (r, cl, m)
  Constr tag fs ->
    let (lr, _, lm) = listSummaryModel fs
        cl = toInteger (BS.length (serialiseD (Constr tag fs)))
        m = 4 + lm
        r = blake ("MidgardCekDataNodeV1\x86\x00" <> uint tag <> uint (toInteger (length fs)) <> item lr <> uint cl <> uint m)
     in (r, cl, m)

listSummaryModel :: [Data] -> (ByteString, Integer, Integer)
listSummaryModel [] = (emptyDataListHash, 0, 0)
listSummaryModel (x : xs) =
  let (hr, hcl, hm) = dataSummaryModel x
      (tr, tcl, tm) = listSummaryModel xs
      cl = hcl + tcl
      m = hm + tm
      r = blake ("MidgardCekDataListNodeV1\x87" <> item hr <> uint hcl <> uint hm <> item tr <> uint (toInteger (1 + length xs)) <> uint cl <> uint m)
   in (r, cl, m)

pairSummaryModel :: [(Data, Data)] -> (ByteString, Integer, Integer)
pairSummaryModel [] = (emptyDataPairHash, 0, 0)
pairSummaryModel ((k, v) : rest) =
  let (kr, kcl, km) = dataSummaryModel k
      (vr, vcl, vm) = dataSummaryModel v
      (tr, tcl, tm) = pairSummaryModel rest
      cl = kcl + vcl + tcl
      m = km + vm + tm
      r = blake ("MidgardCekDataPairNodeV1\x8a" <> item kr <> uint kcl <> uint km <> item vr <> uint vcl <> uint vm <> item tr <> uint (toInteger (1 + length rest)) <> uint cl <> uint m)
   in (r, cl, m)

semFromConst :: Ty -> Data -> Data
semFromConst t p =
  let (r, cl, sm) = dataSummaryModel p
   in semV (tyCbor t) (summaryD r cl sm) (semMemory t p)

-- Cryptographic & BLS12-381 test vectors ----------------------------------------

g1GenBytes, g2GenBytes :: ByteString
g1GenBytes = hex "97f1d3a73197d7942695638c4fa9ac0fc3688c4f9774b905a14e3a3f171bac586c55e83ff97a1aeffb3af00adb22c6bb"
g2GenBytes = hex "93e02b6052719f607dacd3a088274f65596bd0d09920b61ab5da61bbdc7f5049334cf11213945d57e5ac7d055d042b7e024aa2b2f08f0a91260805272dc51051c6e47ad4fa403b02b4510b647ae3d1770bac0326a805bbefd48056c8c121bdb8"

g1InfBytes, g2InfBytes :: ByteString
g1InfBytes = BS.cons 0xc0 (BS.replicate 47 0)
g2InfBytes = BS.cons 0xc0 (BS.replicate 95 0)

g1Gen :: Builtins.BuiltinBLS12_381_G1_Element
g1Gen = Builtins.bls12_381_G1_uncompress (Builtins.toBuiltin g1GenBytes)

g2Gen :: Builtins.BuiltinBLS12_381_G2_Element
g2Gen = Builtins.bls12_381_G2_uncompress (Builtins.toBuiltin g2GenBytes)

g1CompressB :: Builtins.BuiltinBLS12_381_G1_Element -> ByteString
g1CompressB = Builtins.fromBuiltin . Builtins.bls12_381_G1_compress

g2CompressB :: Builtins.BuiltinBLS12_381_G2_Element -> ByteString
g2CompressB = Builtins.fromBuiltin . Builtins.bls12_381_G2_compress

g1NegBytes, g1TwoBytes, g1HashBytes :: ByteString
g1NegBytes = g1CompressB (Builtins.bls12_381_G1_neg g1Gen)
g1TwoBytes = g1CompressB (Builtins.bls12_381_G1_add g1Gen g1Gen)
g1HashBytes = g1CompressB (Builtins.bls12_381_G1_hashToGroup (Builtins.toBuiltin ("midgard" :: ByteString)) (Builtins.toBuiltin ("dst" :: ByteString)))

g2NegBytes, g2TwoBytes, g2HashBytes :: ByteString
g2NegBytes = g2CompressB (Builtins.bls12_381_G2_neg g2Gen)
g2TwoBytes = g2CompressB (Builtins.bls12_381_G2_add g2Gen g2Gen)
g2HashBytes = g2CompressB (Builtins.bls12_381_G2_hashToGroup (Builtins.toBuiltin ("midgard" :: ByteString)) (Builtins.toBuiltin ("dst" :: ByteString)))

g1GenWitness, g1NegWitness, g2GenWitness :: Data
g1GenWitness = witnessD TG1 (B g1GenBytes)
g1NegWitness = witnessD TG1 (B g1NegBytes)
g2GenWitness = witnessD TG2 (B g2GenBytes)

mlLeafD :: Data -> Data -> Data
mlLeafD g1w g2w = Constr 0 [g1w, g2w]

mlMulD :: Data -> Data -> Data
mlMulD l r = Constr 1 [l, r]

expr1, expr1Neg, expr2, expr3, expr5, expr6 :: Data
expr1 = mlLeafD g1GenWitness g2GenWitness
expr1Neg = mlLeafD g1NegWitness g2GenWitness
expr2 = mlMulD expr1 expr1
expr3 = mlMulD expr2 expr1
expr5 = mlMulD expr3 expr2
expr6 = mlMulD expr3 expr3

constRootModel :: Ty -> Data -> ByteString
constRootModel t p =
  let (r, cl, _) = dataSummaryModel p
   in constantHash (chunkHash (tyCbor t)) r cl r (semMemory t p)

-- Independent BLS expression & builtin value root model
mlLeafRoot, mlLeafNegRoot, mlDoubleRoot, mlTripleRoot, mlFiveRoot, mlSixRoot :: ByteString
mlLeafRoot = expressionHash 0 (constRootModel TG1 (B g1GenBytes)) (constRootModel TG2 (B g2GenBytes))
mlLeafNegRoot = expressionHash 0 (constRootModel TG1 (B g1NegBytes)) (constRootModel TG2 (B g2GenBytes))
mlDoubleRoot = expressionHash 1 mlLeafRoot mlLeafRoot
mlTripleRoot = expressionHash 1 mlDoubleRoot mlLeafRoot
mlFiveRoot = expressionHash 1 mlTripleRoot mlDoubleRoot
mlSixRoot = expressionHash 1 mlTripleRoot mlTripleRoot

finalBuiltinRoot :: ByteString -> ByteString -> ByteString
finalBuiltinRoot lr rr =
  let lVal = valueHash ("\x82\x05" <> item lr)
      rVal = valueHash ("\x82\x05" <> item rr)
      s1 = seqHash lVal emptySeq 1
      s2 = seqHash rVal s1 2
   in valueHash ("\x85\x04" <> uint 70 <> uint 0 <> uint 2 <> item s2)

-- RFC 8032 Ed25519 Test Vector 1 (empty message)
ed25519Pub, ed25519Msg, ed25519Sig :: ByteString
ed25519Pub = hex "d75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a"
ed25519Msg = ""
ed25519Sig = hex "e5564300c360ac729086e2cc806e828a84877f1eb8e5d974d873e065224901555fb8821590a33bacc61e39701cf9b46bd25bf5f0595bbe24655141438e7a100b"

-- Standard Plutus secp256k1 ECDSA & BIP-340 Schnorr vectors (valid + invalid)
ecdsaPub, ecdsaMsg, ecdsaSig :: ByteString
ecdsaPub = hex "0392d7b94bc6a11c335a043ee1ff326b6eacee6230d3685861cd62bce350a172e0"
ecdsaMsg = hex "16e0bf1f85594a11e75030981c0b670370b3ad83a43f49ae58a2fd6f6513cde9"
ecdsaSig = hex "5fb12954b28be6456feb080cfb8467b6f5677f62eb9ad231de7a575f4b6857512754fb5ef7e0e60e270832e7bb0e2f0dc271012fa9c46c02504aa0e798be6295"

-- BIP-340 Test Vector 0
schnorrPub, schnorrMsg, schnorrSig :: ByteString
schnorrPub = hex "f9308a019258c31049344f85f89d5229b531c845836f99b08601f113bce036f9"
schnorrMsg = hex "0000000000000000000000000000000000000000000000000000000000000000"
schnorrSig = hex "e907831f80848d1069a5371b402410364bdf1c5f8307b0084c55f1ce2dca821525f66a4a85ea8b71e482a74f382d2ce5ebeee8fdb2172f477df4900d310536c0"

-- PV11 Value fixtures
policyA, policyB, tok1, tok2 :: ByteString
policyA = hex "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"
policyB = hex "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"
tok1 = hex "11111111"
tok2 = hex "22222222"

oneCoinD :: ByteString -> ByteString -> Integer -> Data
oneCoinD p t q = Map [(B p, Map [(B t, I q)])]

twoCoinsD :: Data
twoCoinsD = Map [(B policyA, Map [(B tok1, I 1), (B tok2, I 3)])]

emptyValD :: Data
emptyValD = Map []

-- Model and private helper checks -----------------------------------------------

helperChecks :: [TestTree]
helperChecks =
  [ testCase "signature test vectors verify under Plutus Core builtins" $ do
      assertBool "Ed25519 valid" $
        Builtins.verifyEd25519Signature (Builtins.toBuiltin ed25519Pub) (Builtins.toBuiltin ed25519Msg) (Builtins.toBuiltin ed25519Sig)
      assertBool "ECDSA valid" $
        Builtins.verifyEcdsaSecp256k1Signature (Builtins.toBuiltin ecdsaPub) (Builtins.toBuiltin ecdsaMsg) (Builtins.toBuiltin ecdsaSig)
      assertBool "Schnorr valid" $
        Builtins.verifySchnorrSecp256k1Signature (Builtins.toBuiltin schnorrPub) (Builtins.toBuiltin schnorrMsg) (Builtins.toBuiltin schnorrSig)
  , testCase "pg1ConstantRoot and pg2ConstantRoot match pconstantRoot and Model.constantHash" $ do
      let g1Fast = compiled (plam $ \bs -> pB (pg1ConstantRoot # (pasByteStr # bs)))
          g2Fast = compiled (plam $ \bs -> pB (pg2ConstantRoot # (pasByteStr # bs)))
          k141Root = compiled (plam $ \w -> pB (pconstantRoot # w))
      forM_ [g1GenBytes, g1NegBytes, g1InfBytes, g1HashBytes] $ \bs -> do
        let expected = constRootModel TG1 (B bs)
        evalScript g1Fast [B bs] @?= Just (B expected)
        evalScript k141Root [witnessD TG1 (B bs)] @?= Just (B expected)
      forM_ [g2GenBytes, g2NegBytes, g2InfBytes, g2HashBytes] $ \bs -> do
        let expected = constRootModel TG2 (B bs)
        evalScript g2Fast [B bs] @?= Just (B expected)
        evalScript k141Root [witnessD TG2 (B bs)] @?= Just (B expected)
  , testCase "fast result matchers agree with presultIsConstant across all ValueWitnessV1 variants" $ do
      let ref = compiled (plam $ \r t p -> pbool (presultIsConstant # r # t # p))
          rBool = compiled (plam $ \r b -> pbool (presultIsBool # r # (pconstr b (\tag _ -> tag #== 1))))
          rInt = compiled (plam $ \r n -> pbool (presultIsInt # r # (pasInt # n)))
          rBytes = compiled (plam $ \r b -> pbool (presultIsBytes # r # (pasByteStr # b)))
          rStr = compiled (plam $ \r b -> pbool (presultIsString # r # (pasByteStr # b)))
          rG1 = compiled (plam $ \r b -> pbool (presultIsBlsG1 # r # (pasByteStr # b)))
          rG2 = compiled (plam $ \r b -> pbool (presultIsBlsG2 # r # (pasByteStr # b)))
          rData = compiled (plam $ \r d -> pbool (presultIsData # r # d))
          rVal = compiled (plam $ \r d -> pbool (presultIsValue # r # (punValueData # d)))
          checkMatch s arg ty payload candidates =
            forM_ candidates $ \cand ->
              evalScript s [cand, arg] @?= evalScript ref [cand, tyD ty, payload]
          sampleD = Constr 2 [I 7, B "hi"]
          badBool = rawConstV (tyCbor TBool) (serialiseD (I 0))
          badStr = rawConstV (tyCbor TStr) (serialiseD (B "\xff"))
          badG1 = rawConstV (tyCbor TG1) (serialiseD (B (BS.replicate 47 0)))
          badG2 = rawConstV (tyCbor TG2) (serialiseD (B (BS.replicate 95 0)))
          badVal = rawConstV (tyCbor TValue) (serialiseD (oneCoinD policyA tok1 0))
          badOther = rawConstV (tyCbor TInt) (serialiseD (B "x"))
          badSem = semV "" (summaryD (h 1) 1 1) 1
      checkMatch rBool (boolD True) TBool (boolD True) [boolV True, boolV False, intV 1, semFromConst TBool (boolD True), semFromConst TBool (boolD False), semFromConst TInt (I 1), opaqueV (h 1), mlV (h 2), badBool, badOther, badSem]
      checkMatch rInt (I 42) TInt (I 42) [intV 42, intV 43, boolV True, semFromConst TInt (I 42), semFromConst TInt (I 43), opaqueV (h 1), mlV (h 2), badOther, badSem]
      checkMatch rBytes (B "abc") TBytes (B "abc") [bytesV "abc", bytesV "abd", intV 1, semFromConst TBytes (B "abc"), semFromConst TBytes (B "abd"), opaqueV (h 1), badOther, badSem]
      checkMatch rStr (B "hi") TStr (B "hi") [strV "hi", strV "ho", bytesV "hi", semFromConst TStr (B "hi"), semFromConst TStr (B "ho"), opaqueV (h 1), badStr, badOther, badSem]
      checkMatch rG1 (B g1GenBytes) TG1 (B g1GenBytes) [g1V g1GenBytes, g1V g1NegBytes, bytesV g1GenBytes, semFromConst TG1 (B g1GenBytes), semFromConst TG1 (B g1NegBytes), opaqueV (h 1), badG1, badOther, badSem]
      checkMatch rG2 (B g2GenBytes) TG2 (B g2GenBytes) [g2V g2GenBytes, g2V g2NegBytes, bytesV g2GenBytes, semFromConst TG2 (B g2GenBytes), semFromConst TG2 (B g2NegBytes), opaqueV (h 1), badG2, badOther, badSem]
      checkMatch rData sampleD TData sampleD [dataV sampleD, dataV (I 0), intV 0, semFromConst TData sampleD, semFromConst TData (I 0), opaqueV (h 1), badOther, badSem]
      checkMatch rVal twoCoinsD TValue twoCoinsD [valV twoCoinsD, valV emptyValD, dataV twoCoinsD, semFromConst TValue twoCoinsD, semFromConst TValue emptyValD, opaqueV (h 1), badVal, badOther, badSem]
  , testCase "leaf helpers and readers: punitData, ppairData, pdataIs*, readers, revealed bytes, metrics" $ do
      let uS = compiled (plam $ \_ -> punitData)
          pS = compiled (plam $ \a b -> ppairData # a # b)
          isS = compiled (plam $ \d -> pconstrD [pbool (pdataIsConstr # d), pbool (pdataIsMap # d), pbool (pdataIsList # d), pbool (pdataIsInteger # d), pbool (pdataIsBytes # d)])
          g1S = compiled (plam $ \v -> pB (pg1Bytes # v))
          g2S = compiled (plam $ \v -> pB (pg2Bytes # v))
          pairS = compiled (plam $ \v -> ppairPayload # v # plam (\ft st fp sp -> pconstrD [ft, st, fp, sp]))
          dataS = compiled (plam $ \v -> pdataPayload # v)
          valS = compiled (plam $ \v -> pcaseList (pvaluePayload # v) (pI 0) (\_ _ -> pI 1))
          valLenS = compiled (plam $ \v -> pbool (pdataIsMap # (pvalueData # (pledgerValue # v))))
          semIntS = compiled (plam $ \xs -> pforgetData (pconstrBuiltin # 0 # ((pfix $ \self -> plam $ \ys -> pcaseList ys (pcon PNil) (\y r -> pconsBuiltin # pI y # (self # r))) # (psemanticIntegers # (pasList # xs)))))
          revS = compiled (plam $ \xs -> pI (prevealedArgumentPayloadBytes # (pasList # xs)))
          metS = compiled (plam $ \e -> pblsExpressionMetrics # e # plam (\l d -> pconstrD [pI l, pI d]))
      evalScript uS [I 0] @?= Just (Constr 0 [])
      evalScript pS [I 1, B "x"] @?= Just (Constr 0 [I 1, B "x"])
      evalScript isS [Constr 0 []] @?= Just (Constr 0 (boolD <$> [True, False, False, False, False]))
      evalScript isS [Map []] @?= Just (Constr 0 (boolD <$> [False, True, False, False, False]))
      evalScript isS [List []] @?= Just (Constr 0 (boolD <$> [False, False, True, False, False]))
      evalScript isS [I 0] @?= Just (Constr 0 (boolD <$> [False, False, False, True, False]))
      evalScript isS [B ""] @?= Just (Constr 0 (boolD <$> [False, False, False, False, True]))
      evalScript g1S [g1V g1GenBytes] @?= Just (B g1GenBytes)
      evalScript g1S [bytesV g1GenBytes] @?= Nothing
      evalScript g1S [rawConstV (tyCbor TG1) ("\x5f\x58\x30" <> g1GenBytes <> "\xff")] @?= Nothing
      evalScript g2S [g2V g2GenBytes] @?= Just (B g2GenBytes)
      evalScript g2S [rawConstV (tyCbor TG2) ("\x58\x60" <> g2GenBytes)] @?= Nothing
      evalScript pairS [pairV TInt TBytes (I 7) (B "a")] @?= Just (Constr 0 [tyD TInt, tyD TBytes, I 7, B "a"])
      evalScript pairS [intV 7] @?= Nothing
      evalScript dataS [dataV (Constr 1 [I 2])] @?= Just (Constr 1 [I 2])
      evalScript dataS [intV 2] @?= Nothing
      evalScript valS [valV twoCoinsD] @?= Just (I 1)
      evalScript valS [rawConstV (tyCbor TValue) (serialiseD (oneCoinD policyA tok1 0))] @?= Nothing
      evalScript valLenS [valV twoCoinsD] @?= Just (boolD True)
      evalScript semIntS [List [I 1, I (-2), I 3]] @?= Just (Constr 0 [I 1, I (-2), I 3])
      evalScript semIntS [List [I 1, B "bad"]] @?= Nothing
      evalScript revS [List [intV 1, semFromConst TInt (I 1), opaqueV (h 1), mlV (h 2), bytesV "abcd"]]
        @?= Just (I (toInteger (BS.length (serialiseD (I 1)) + BS.length (serialiseD (B "abcd")))))
      evalScript metS [expr1] @?= Just (Constr 0 [I 1, I 1])
      evalScript metS [expr5] @?= Just (Constr 0 [I 5, I 4])
      evalScript metS [expr6] @?= Just (Constr 0 [I 6, I 4])
      -- Also exercise pboolData and pconstantWitnessOf sanity
      let bS = compiled (plam $ \w -> pconstantWitnessOf # w)
      evalScript bS [intV 5] @?= Just (witnessD TInt (I 5))
      evalScript bS [opaqueV (h 1)] @?= Nothing
      let bdS = compiled (plam $ \n -> pboolData (pasInt # n #== 1))
      evalScript bdS [I 1] @?= Just (boolD True)
  , testCase "G1/G2_multiScalarMul skips uncompressing trailing points beyond scalars length" $ do
      let pv11S = compiled (plam $ \tag args res -> pbool (pverifyPv11Semantics # (pasInt # tag) # (pasList # args) # res))
          evalCpu :: [Data] -> IO Integer
          evalCpu args = case evaluated pv11S args of
            (Just (PLC.Some (PLC.ValueOf PLC.DefaultUniData d)), ExBudget cpu _) -> do
              d @?= boolD True
              pure (units cpu)
            (other, _) -> fail ("unexpected eval result: " <> show other)
      cpuG1One <- evalCpu [I 92, List [listV TInt [], listV TG1 [B g1GenBytes]], g1V g1InfBytes]
      cpuG1Many <- evalCpu [I 92, List [listV TInt [], listV TG1 (replicate 30 (B g1GenBytes))], g1V g1InfBytes]
      cpuG2One <- evalCpu [I 93, List [listV TInt [], listV TG2 [B g2GenBytes]], g2V g2InfBytes]
      cpuG2Many <- evalCpu [I 93, List [listV TInt [], listV TG2 (replicate 20 (B g2GenBytes))], g2V g2InfBytes]
      -- Uncompressing 29 trailing G1 points costs >1.5B CPU and 19 trailing G2 points costs >1.4B CPU;
      -- zipping with empty scalars uncompresses 0 points so the delta is only CBOR list decoding.
      assertBool ("G1 trailing uncompress delta too high: " <> show (cpuG1Many - cpuG1One)) (cpuG1Many - cpuG1One < 500_000_000)
      assertBool ("G2 trailing uncompress delta too high: " <> show (cpuG2Many - cpuG2One)) (cpuG2Many - cpuG2One < 500_000_000)
  ]
  where
    forM_ = flip mapM_

-- Probes: cek_builtin_bls_v1.ak -------------------------------------------------

blsProbes :: Ledger -> [TestTree]
blsProbes ledger =
  [ probe ledger "cek_builtin_bls_v1.verify_direct_bls_final.mint"
      (plam $ \a -> pbool (pverifyDirectBlsFinal # bytesAt 0 a # pat 1 a # pat 2 a # pat 3 a))
      [ c "cost: 2-leaf generator equality -> True"
          [B (finalBuiltinRoot mlLeafRoot mlLeafRoot), expr1, expr1, boolV True]
          (Returns (boolD True))
      , c "2-leaf generator vs negated -> False result matches"
          [B (finalBuiltinRoot mlLeafRoot mlLeafNegRoot), expr1, expr1Neg, boolV False]
          (Returns (boolD True))
      , c "2-leaf wrong bool result -> False"
          [B (finalBuiltinRoot mlLeafRoot mlLeafRoot), expr1, expr1, boolV False]
          (Returns (boolD False))
      , c "2-leaf wrong builtin root -> False"
          [B (h 9), expr1, expr1, boolV True]
          (Returns (boolD False))
      , c "2-leaf SemanticConstantValue Bool -> True"
          [B (finalBuiltinRoot mlLeafRoot mlLeafRoot), expr1, expr1, semFromConst TBool (boolD True)]
          (Returns (boolD True))
      , c "2-leaf wrong result type -> False"
          [B (finalBuiltinRoot mlLeafRoot mlLeafRoot), expr1, expr1, intV 1]
          (Returns (boolD False))
      , c "2-leaf OpaqueValue result -> False"
          [B (finalBuiltinRoot mlLeafRoot mlLeafRoot), expr1, expr1, opaqueV (h 1)]
          (Returns (boolD False))
      , c "6-leaf equality -> True"
          [B (finalBuiltinRoot mlTripleRoot mlTripleRoot), expr3, expr3, boolV True]
          (Returns (boolD True))
      , c "cost: 10-leaf equality (max reserve) -> True"
          [B (finalBuiltinRoot mlFiveRoot mlFiveRoot), expr5, expr5, boolV True]
          (Returns (boolD True))
      , c "refuses 12-leaf expression over max 10"
          [B (finalBuiltinRoot mlSixRoot mlSixRoot), expr6, expr6, boolV True]
          Fails
      , c "refuses 11-leaf expression (6 + 5)"
          [B (finalBuiltinRoot mlSixRoot mlFiveRoot), expr6, expr5, boolV True]
          Fails
      , c "refuses invalid G1 point in leaf"
          [B (h 1), mlLeafD (witnessD TG1 (B (BS.replicate 48 0))) g2GenWitness, expr1, boolV True]
          Fails
      , c "refuses non-canonical indefinite 48B G1 payload"
          [B (h 1), mlLeafD (Constr 0 [B (tyCbor TG1), B ("\x5f\x58\x30" <> g1GenBytes <> "\xff")]) g2GenWitness, expr1, boolV True]
          Fails
      , c "refuses non-canonical definite 96B G2 payload"
          [B (h 1), mlLeafD g1GenWitness (Constr 0 [B (tyCbor TG2), B ("\x58\x60" <> g2GenBytes)]), expr1, boolV True]
          Fails
      ]
  , probe ledger "cek_builtin_bls_v1.verify_direct_bls_final_roots.mint"
      (plam $ \a -> pbool (pverifyDirectBlsFinalRoots # bytesAt 0 a # bytesAt 1 a # bytesAt 2 a # pat 3 a # pat 4 a # pat 5 a))
      [ c "cost: 2-leaf matching roots -> True"
          [B (finalBuiltinRoot mlLeafRoot mlLeafRoot), B mlLeafRoot, B mlLeafRoot, expr1, expr1, boolV True]
          (Returns (boolD True))
      , c "cost: 10-leaf matching roots -> True"
          [B (finalBuiltinRoot mlFiveRoot mlFiveRoot), B mlFiveRoot, B mlFiveRoot, expr5, expr5, boolV True]
          (Returns (boolD True))
      , c "wrong expected left root -> False"
          [B (finalBuiltinRoot mlLeafRoot mlLeafRoot), B (h 2), B mlLeafRoot, expr1, expr1, boolV True]
          (Returns (boolD False))
      , c "wrong expected right root -> False"
          [B (finalBuiltinRoot mlLeafRoot mlLeafRoot), B mlLeafRoot, B (h 3), expr1, expr1, boolV True]
          (Returns (boolD False))
      , c "wrong builtin root -> False"
          [B (h 4), B mlLeafRoot, B mlLeafRoot, expr1, expr1, boolV True]
          (Returns (boolD False))
      , c "refuses 31-byte expected left root"
          [B (finalBuiltinRoot mlLeafRoot mlLeafRoot), B (BS.replicate 31 0), B mlLeafRoot, expr1, expr1, boolV True]
          Fails
      , c "refuses 33-byte expected right root"
          [B (finalBuiltinRoot mlLeafRoot mlLeafRoot), B mlLeafRoot, B (BS.replicate 33 0), expr1, expr1, boolV True]
          Fails
      , c "refuses 12-leaf expression"
          [B (finalBuiltinRoot mlSixRoot mlSixRoot), B mlSixRoot, B mlSixRoot, expr6, expr6, boolV True]
          Fails
      ]
  , probe ledger "cek_builtin_bls_v1.verify_authenticated_bls_final.mint"
      (plam $ \a -> pbool (pverifyAuthenticatedBlsFinal # pat 0 a # pat 1 a # pat 2 a))
      [ c "cost: 2-leaf generator equality -> True"
          [expr1, expr1, boolV True]
          (Returns (boolD True))
      , c "2-leaf generator vs negated -> False result"
          [expr1, expr1Neg, boolV False]
          (Returns (boolD True))
      , c "2-leaf wrong bool -> False"
          [expr1, expr1, boolV False]
          (Returns (boolD False))
      , c "2-leaf SemanticConstantValue Bool -> True"
          [expr1, expr1, semFromConst TBool (boolD True)]
          (Returns (boolD True))
      , c "cost: 10-leaf equality -> True"
          [expr5, expr5, boolV True]
          (Returns (boolD True))
      , c "refuses invalid G1 point"
          [mlLeafD (witnessD TG1 (B (BS.replicate 48 0x80))) g2GenWitness, expr1, boolV True]
          Fails
      , c "refuses invalid G2 point"
          [mlLeafD g1GenWitness (witnessD TG2 (B (BS.replicate 96 0x80))), expr1, boolV True]
          Fails
      ]
  ]

-- Probes: cek_builtin_direct_v1.ak ----------------------------------------------

directProbes :: Ledger -> [TestTree]
directProbes ledger =
  let sha2, sha3, b2b256, keccak, b2b224, ripemd :: ByteString -> ByteString
      sha2 = Builtins.fromBuiltin . Builtins.sha2_256 . Builtins.toBuiltin
      sha3 = Builtins.fromBuiltin . Builtins.sha3_256 . Builtins.toBuiltin
      b2b256 = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin
      keccak = Builtins.fromBuiltin . Builtins.keccak_256 . Builtins.toBuiltin
      b2b224 = Builtins.fromBuiltin . Builtins.blake2b_224 . Builtins.toBuiltin
      ripemd = Builtins.fromBuiltin . Builtins.ripemd_160 . Builtins.toBuiltin
      bigPayload n = rawConstV (tyCbor TBytes) (BS.replicate n 0x00)
      -- 4464B byte string serialises to 1 + 69*66 + 2 + 48 + 1 = 4606B; 4606 + 4606 + 3 (bool) = 9215B exact!
      exact9215 = [I 15, List [bytesV (BS.replicate 4464 0x41), bytesV (BS.replicate 4464 0x41)], boolV True]
      over9216 = [I 15, List [bytesV (BS.replicate 4465 0x41), bytesV (BS.replicate 4464 0x41)], boolV False]
      revOver9215 = [I 0, List [bigPayload 4608, bigPayload 4608], intV 0]
      sampleData = Constr 1 [I 42, B "ok"]
      sampleMap = Map [(I 1, B "a")]
      g1List = listV TG1 [B g1GenBytes, B g1GenBytes]
      g2List = listV TG2 [B g2GenBytes]
      g1Five = g1CompressB (Builtins.bls12_381_G1_scalarMul 5 g1Gen)
      g2Four = g2CompressB (Builtins.bls12_381_G2_scalarMul 4 g2Gen)
      two4095 = (2 :: Integer) ^ (4095 :: Int)
      g1MaxScalar = g1CompressB (Builtins.bls12_381_G1_scalarMul (two4095 - 1) g1Gen)
      g1MinScalar = g1CompressB (Builtins.bls12_381_G1_scalarMul (-two4095) g1Gen)
      g2MaxScalar = g2CompressB (Builtins.bls12_381_G2_scalarMul (two4095 - 1) g2Gen)
      g2MinScalar = g2CompressB (Builtins.bls12_381_G2_scalarMul (-two4095) g2Gen)
   in [ probe ledger "cek_builtin_direct_v1.verify_direct_scalar_semantics.mint"
          (plam $ \a -> pbool (pverifyDirectScalarSemantics # intAt 0 a # (pasList # pat 1 a) # pat 2 a))
          [ -- Integer binary 0..9
            c "cost: addInteger (0)" [I 0, List [intV 41, intV 1], intV 42] (Returns (boolD True))
          , c "addInteger (0) wrong result -> False" [I 0, List [intV 41, intV 1], intV 43] (Returns (boolD False))
          , c "addInteger (0) SemanticConstantValue -> True" [I 0, List [intV 41, intV 1], semFromConst TInt (I 42)] (Returns (boolD True))
          , c "subtractInteger (1)" [I 1, List [intV 10, intV 17], intV (-7)] (Returns (boolD True))
          , c "multiplyInteger (2)" [I 2, List [intV (-6), intV 7], intV (-42)] (Returns (boolD True))
          , c "divideInteger (3) negative floor" [I 3, List [intV (-7), intV 2], intV (-4)] (Returns (boolD True))
          , c "quotientInteger (4) negative trunc" [I 4, List [intV (-7), intV 2], intV (-3)] (Returns (boolD True))
          , c "remainderInteger (5)" [I 5, List [intV (-7), intV 2], intV (-1)] (Returns (boolD True))
          , c "modInteger (6)" [I 6, List [intV (-7), intV 2], intV 1] (Returns (boolD True))
          , c "equalsInteger (7) true" [I 7, List [intV 5, intV 5], boolV True] (Returns (boolD True))
          , c "lessThanInteger (8) true" [I 8, List [intV 4, intV 5], boolV True] (Returns (boolD True))
          , c "lessThanEqualsInteger (9) equal" [I 9, List [intV 5, intV 5], boolV True] (Returns (boolD True))
          , c "lessThanEqualsInteger (9) greater -> False" [I 9, List [intV 6, intV 5], boolV False] (Returns (boolD True))
          -- Bytes & Strings 10..20, 22..25
          , c "cost: appendByteString (10)" [I 10, List [bytesV "mid", bytesV "gard"], bytesV "midgard"] (Returns (boolD True))
          , c "consByteString (11)" [I 11, List [intV 0x61, bytesV "bc"], bytesV "abc"] (Returns (boolD True))
          , c "sliceByteString (12)" [I 12, List [intV 1, intV 3, bytesV "abcdef"], bytesV "bcd"] (Returns (boolD True))
          , c "sliceByteString (12) int64Min/int64Max on empty" [I 12, List [intV int64Min, intV int64Max, bytesV ""], bytesV ""] (Returns (boolD True))
          , c "lengthOfByteString (13)" [I 13, List [bytesV "abcde"], intV 5] (Returns (boolD True))
          , c "indexByteString (14)" [I 14, List [bytesV "abcd", intV 2], intV 0x63] (Returns (boolD True))
          , c "equalsByteString (15)" [I 15, List [bytesV "ab", bytesV "ab"], boolV True] (Returns (boolD True))
          , c "lessThanByteString (16)" [I 16, List [bytesV "ab", bytesV "ac"], boolV True] (Returns (boolD True))
          , c "lessThanEqualsByteString (17)" [I 17, List [bytesV "ab", bytesV "ab"], boolV True] (Returns (boolD True))
          , c "cost: sha2_256 (18)" [I 18, List [bytesV "midgard"], bytesV (sha2 "midgard")] (Returns (boolD True))
          , c "sha3_256 (19)" [I 19, List [bytesV "midgard"], bytesV (sha3 "midgard")] (Returns (boolD True))
          , c "blake2b_256 (20)" [I 20, List [bytesV "midgard"], bytesV (b2b256 "midgard")] (Returns (boolD True))
          , c "appendString (22)" [I 22, List [strV (utf8 "\xe9"), strV "ok"], strV (utf8 "\xe9ok")] (Returns (boolD True))
          , c "equalsString (23)" [I 23, List [strV "hi", strV "hi"], boolV True] (Returns (boolD True))
          , c "encodeUtf8 (24)" [I 24, List [strV (utf8 "\x1F600")], bytesV (utf8 "\x1F600")] (Returns (boolD True))
          , c "decodeUtf8 (25)" [I 25, List [bytesV (utf8 "\x1F600")], strV (utf8 "\x1F600")] (Returns (boolD True))
          , c "decodeUtf8 (25) SemanticConstantValue -> True" [I 25, List [bytesV "hi"], semFromConst TStr (B "hi")] (Returns (boolD True))
          -- Signatures 21, 52, 53
          , c "cost: verifyEd25519 (21) valid -> True" [I 21, List [bytesV ed25519Pub, bytesV ed25519Msg, bytesV ed25519Sig], boolV True] (Returns (boolD True))
          , c "verifyEd25519 (21) bad sig -> False" [I 21, List [bytesV ed25519Pub, bytesV "x", bytesV (BS.replicate 64 0)], boolV False] (Returns (boolD True))
          , c "cost: verifyEcdsa (52) valid -> True" [I 52, List [bytesV ecdsaPub, bytesV ecdsaMsg, bytesV ecdsaSig], boolV True] (Returns (boolD True))
          , c "verifyEcdsa (52) bad msg -> False" [I 52, List [bytesV ecdsaPub, bytesV (BS.replicate 32 1), bytesV ecdsaSig], boolV False] (Returns (boolD True))
          , c "verifySchnorr (53) valid -> True" [I 53, List [bytesV schnorrPub, bytesV schnorrMsg, bytesV schnorrSig], boolV True] (Returns (boolD True))
          , c "verifySchnorr (53) bad msg -> False" [I 53, List [bytesV schnorrPub, bytesV "bad", bytesV schnorrSig], boolV False] (Returns (boolD True))
          -- Control 26..28
          , c "ifThenElse (26) true opaque" [I 26, List [boolV True, opaqueV (h 1), opaqueV (h 2)], opaqueV (h 1)] (Returns (boolD True))
          , c "ifThenElse (26) false semantic root match" [I 26, List [boolV False, intV 1, intV 2], semFromConst TInt (I 2)] (Returns (boolD True))
          , c "chooseUnit (27)" [I 27, List [unitV, opaqueV (h 3)], opaqueV (h 3)] (Returns (boolD True))
          , c "trace (28)" [I 28, List [strV "log", intV 9], intV 9] (Returns (boolD True))
          -- V3 bytes & bitwise 71..86
          , c "keccak_256 (71)" [I 71, List [bytesV "abc"], bytesV (keccak "abc")] (Returns (boolD True))
          , c "blake2b_224 (72)" [I 72, List [bytesV "abc"], bytesV (b2b224 "abc")] (Returns (boolD True))
          , c "cost: integerToByteString (73) BE padded" [I 73, List [boolV True, intV 4, intV 0x1234], bytesV "\x00\x00\x12\x34"] (Returns (boolD True))
          , c "integerToByteString (73) LE width 0" [I 73, List [boolV False, intV 0, intV 0x1234], bytesV "\x34\x12"] (Returns (boolD True))
          , c "byteStringToInteger (74) BE" [I 74, List [boolV True, bytesV "\x01\x00"], intV 256] (Returns (boolD True))
          , c "andByteString (75) truncate" [I 75, List [boolV False, bytesV "\x0f\xff", bytesV "\xf0"], bytesV "\x00"] (Returns (boolD True))
          , c "andByteString (75) pad" [I 75, List [boolV True, bytesV "\x0f\xff", bytesV "\xf0"], bytesV "\x00\xff"] (Returns (boolD True))
          , c "orByteString (76)" [I 76, List [boolV False, bytesV "\x0f", bytesV "\xf0\xaa"], bytesV "\xff"] (Returns (boolD True))
          , c "xorByteString (77)" [I 77, List [boolV True, bytesV "\x0f", bytesV "\xff\xaa"], bytesV "\xf0\xaa"] (Returns (boolD True))
          , c "complementByteString (78)" [I 78, List [bytesV "\x0f\xf0"], bytesV "\xf0\x0f"] (Returns (boolD True))
          , c "readBit (79)" [I 79, List [bytesV "\x01", intV 0], boolV True] (Returns (boolD True))
          , c "cost: writeBits (80)" [I 80, List [bytesV "\x00\x00", listV TInt [I 0, I 8], boolV True], bytesV "\x01\x01"] (Returns (boolD True))
          , c "replicateByte (81)" [I 81, List [intV 4, intV 0xab], bytesV "\xab\xab\xab\xab"] (Returns (boolD True))
          , c "shiftByteString (82) left" [I 82, List [bytesV "\x01", intV 2], bytesV "\x04"] (Returns (boolD True))
          , c "shiftByteString (82) int64Max on empty" [I 82, List [bytesV "", intV int64Max], bytesV ""] (Returns (boolD True))
          , c "rotateByteString (83) right" [I 83, List [bytesV "\x01", intV (-1)], bytesV "\x80"] (Returns (boolD True))
          , c "countSetBits (84)" [I 84, List [bytesV "\x0f\x81"], intV 6] (Returns (boolD True))
          , c "findFirstSetBit (85) empty -> -1" [I 85, List [bytesV ""], intV (-1)] (Returns (boolD True))
          , c "findFirstSetBit (85) nonzero" [I 85, List [bytesV "\x00\x04"], intV 2] (Returns (boolD True))
          , c "ripemd_160 (86)" [I 86, List [bytesV "abc"], bytesV (ripemd "abc")] (Returns (boolD True))
          -- Unsupported tags return False
          , c "unsupported tag 29 -> False" [I 29, List [], boolV True] (Returns (boolD False))
          , c "unsupported tag 70 -> False" [I 70, List [], boolV True] (Returns (boolD False))
          , c "unsupported tag 87 -> False" [I 87, List [], boolV True] (Returns (boolD False))
          -- Rejecting cases
          , c "refuses divideInteger by zero" [I 3, List [intV 1, intV 0], intV 0] Fails
          , c "refuses consByteString byte 256" [I 11, List [intV 256, bytesV "a"], bytesV "a"] Fails
          , c "refuses sliceByteString start int64Max+1 on empty" [I 12, List [intV (int64Max + 1), intV 0, bytesV ""], bytesV ""] Fails
          , c "refuses indexByteString at length" [I 14, List [bytesV "ab", intV 2], intV 0] Fails
          , c "refuses decodeUtf8 invalid UTF-8" [I 25, List [bytesV "\xff"], strV ""] Fails
          , c "refuses Ed25519 short key (31B)" [I 21, List [bytesV (BS.replicate 31 0), bytesV "", bytesV (BS.replicate 64 0)], boolV False] Fails
          , c "refuses ECDSA bad msg len (31B)" [I 52, List [bytesV ecdsaPub, bytesV (BS.replicate 31 0), bytesV ecdsaSig], boolV False] Fails
          , c "refuses Schnorr short sig (63B)" [I 53, List [bytesV schnorrPub, bytesV schnorrMsg, bytesV (BS.replicate 63 0)], boolV False] Fails
          , c "refuses integerToByteString negative width" [I 73, List [boolV True, intV (-1), intV 0], bytesV ""] Fails
          , c "refuses integerToByteString width 8193" [I 73, List [boolV True, intV 8193, intV 0], bytesV ""] Fails
          , c "refuses readBit index at bit length" [I 79, List [bytesV "\x01", intV 8], boolV False] Fails
          , c "refuses writeBits index -1" [I 80, List [bytesV "\x00", listV TInt [I (-1)], boolV True], bytesV "\x00"] Fails
          , c "refuses writeBits over 4096 bytes" [I 80, List [bytesV (BS.replicate 4097 0), listV TInt [], boolV True], bytesV ""] Fails
          , c "refuses writeBits non-int list" [I 80, List [bytesV "\x00", listV TBytes [B "a"], boolV True], bytesV "\x00"] Fails
          , c "refuses replicateByte byte 256" [I 81, List [intV 1, intV 256], bytesV ""] Fails
          , c "refuses shiftByteString over int64Max on empty" [I 82, List [bytesV "", intV (int64Max + 1)], bytesV ""] Fails
          , c "refuses rotateByteString below int64Min on empty" [I 83, List [bytesV "", intV (int64Min - 1)], bytesV ""] Fails
          , c "equalsByteString (15) exact 9215 revealed bytes" exact9215 (Returns (boolD True))
          , c "refuses equalsByteString (15) 9216 revealed bytes" over9216 Fails
          , c "refuses revealed payload over 9215" revOver9215 Fails
          , c "refuses revealed payload over 9215 even on unsupported tag" [I 70, List [bigPayload 4608, bigPayload 4608], intV 0] Fails
          ]
      , probe ledger "cek_builtin_direct_v1.verify_direct_structured_semantics.mint"
          (plam $ \a -> pbool (pverifyDirectStructuredSemantics # intAt 0 a # (pasList # pat 1 a) # pat 2 a))
          [ -- Pair & List 29..35
            c "cost: fstPair (29)" [I 29, List [pairV TInt TBytes (I 7) (B "a")], intV 7] (Returns (boolD True))
          , c "sndPair (30)" [I 30, List [pairV TInt TBytes (I 7) (B "a")], bytesV "a"] (Returns (boolD True))
          , c "chooseList (31) empty" [I 31, List [listV TInt [], opaqueV (h 1), opaqueV (h 2)], opaqueV (h 1)] (Returns (boolD True))
          , c "chooseList (31) nonempty" [I 31, List [listV TInt [I 1], opaqueV (h 1), opaqueV (h 2)], opaqueV (h 2)] (Returns (boolD True))
          , c "cost: mkCons (32)" [I 32, List [intV 1, listV TInt [I 2, I 3]], listV TInt [I 1, I 2, I 3]] (Returns (boolD True))
          , c "mkCons (32) SemanticConstantValue -> True" [I 32, List [intV 1, listV TInt [I 2]], semFromConst (TList TInt) (List [I 1, I 2])] (Returns (boolD True))
          , c "headList (33)" [I 33, List [listV TInt [I 9, I 8]], intV 9] (Returns (boolD True))
          , c "tailList (34)" [I 34, List [listV TInt [I 9, I 8]], listV TInt [I 8]] (Returns (boolD True))
          , c "nullList (35) empty" [I 35, List [listV TInt []], boolV True] (Returns (boolD True))
          , c "nullList (35) nonempty" [I 35, List [listV TInt [I 1]], boolV False] (Returns (boolD True))
          -- chooseData 36
          , c "cost: chooseData (36) Constr" [I 36, List [dataV sampleData, opaqueV (h 1), opaqueV (h 2), opaqueV (h 3), opaqueV (h 4), opaqueV (h 5)], opaqueV (h 1)] (Returns (boolD True))
          , c "chooseData (36) Map" [I 36, List [dataV sampleMap, opaqueV (h 1), opaqueV (h 2), opaqueV (h 3), opaqueV (h 4), opaqueV (h 5)], opaqueV (h 2)] (Returns (boolD True))
          , c "chooseData (36) Bytes" [I 36, List [dataV (B "x"), opaqueV (h 1), opaqueV (h 2), opaqueV (h 3), opaqueV (h 4), opaqueV (h 5)], opaqueV (h 5)] (Returns (boolD True))
          -- Data 37..51
          , c "cost: constrData (37)" [I 37, List [intV 1, listV TData [I 42, B "ok"]], dataV sampleData] (Returns (boolD True))
          , c "mapData (38) closed -> False" [I 38, List [listV (TPair TData TData) []], dataV (Map [])] (Returns (boolD False))
          , c "listData (39)" [I 39, List [listV TData [I 1, B "a"]], dataV (List [I 1, B "a"])] (Returns (boolD True))
          , c "iData (40)" [I 40, List [intV (-9)], dataV (I (-9))] (Returns (boolD True))
          , c "bData (41)" [I 41, List [bytesV "hi"], dataV (B "hi")] (Returns (boolD True))
          , c "cost: unConstrData (42)" [I 42, List [dataV sampleData], pairV TInt (TList TData) (I 1) (List [I 42, B "ok"])] (Returns (boolD True))
          , c "unConstrData (42) SemanticConstantValue -> True" [I 42, List [dataV sampleData], semFromConst (TPair TInt (TList TData)) (Constr 0 [I 1, List [I 42, B "ok"]])] (Returns (boolD True))
          , c "unMapData (43) closed -> False" [I 43, List [dataV sampleMap], listV (TPair TData TData) []] (Returns (boolD False))
          , c "unListData (44)" [I 44, List [dataV (List [I 1])], listV TData [I 1]] (Returns (boolD True))
          , c "unIData (45)" [I 45, List [dataV (I 99)], intV 99] (Returns (boolD True))
          , c "unBData (46)" [I 46, List [dataV (B "zz")], bytesV "zz"] (Returns (boolD True))
          , c "equalsData (47) true" [I 47, List [dataV sampleData, dataV sampleData], boolV True] (Returns (boolD True))
          , c "equalsData (47) false" [I 47, List [dataV sampleData, dataV (I 0)], boolV False] (Returns (boolD True))
          , c "mkPairData (48)" [I 48, List [dataV (I 1), dataV (B "a")], pairV TData TData (I 1) (B "a")] (Returns (boolD True))
          , c "mkNilData (49)" [I 49, List [unitV], listV TData []] (Returns (boolD True))
          , c "mkNilPairData (50)" [I 50, List [unitV], listV (TPair TData TData) []] (Returns (boolD True))
          , c "cost: serialiseData (51)" [I 51, List [dataV sampleData], bytesV (serialiseD sampleData)] (Returns (boolD True))
          -- BLS G1 54..60
          , c "cost: G1_add (54)" [I 54, List [g1V g1GenBytes, g1V g1GenBytes], g1V g1TwoBytes] (Returns (boolD True))
          , c "G1_neg (55)" [I 55, List [g1V g1GenBytes], g1V g1NegBytes] (Returns (boolD True))
          , c "G1_scalarMul (56)" [I 56, List [intV 2, g1V g1GenBytes], g1V g1TwoBytes] (Returns (boolD True))
          , c "G1_scalarMul (56) upper bound 2^4095-1" [I 56, List [intV (two4095 - 1), g1V g1GenBytes], g1V g1MaxScalar] (Returns (boolD True))
          , c "G1_scalarMul (56) lower bound -2^4095" [I 56, List [intV (-two4095), g1V g1GenBytes], g1V g1MinScalar] (Returns (boolD True))
          , c "G1_equal (57) true" [I 57, List [g1V g1GenBytes, g1V g1GenBytes], boolV True] (Returns (boolD True))
          , c "G1_compress (58)" [I 58, List [g1V g1GenBytes], bytesV g1GenBytes] (Returns (boolD True))
          , c "G1_uncompress (59)" [I 59, List [bytesV g1GenBytes], g1V g1GenBytes] (Returns (boolD True))
          , c "cost: G1_hashToGroup (60)" [I 60, List [bytesV "midgard", bytesV "dst"], g1V g1HashBytes] (Returns (boolD True))
          -- BLS G2 61..67
          , c "cost: G2_add (61)" [I 61, List [g2V g2GenBytes, g2V g2GenBytes], g2V g2TwoBytes] (Returns (boolD True))
          , c "G2_neg (62)" [I 62, List [g2V g2GenBytes], g2V g2NegBytes] (Returns (boolD True))
          , c "G2_scalarMul (63)" [I 63, List [intV 2, g2V g2GenBytes], g2V g2TwoBytes] (Returns (boolD True))
          , c "G2_scalarMul (63) upper bound 2^4095-1" [I 63, List [intV (two4095 - 1), g2V g2GenBytes], g2V g2MaxScalar] (Returns (boolD True))
          , c "G2_scalarMul (63) lower bound -2^4095" [I 63, List [intV (-two4095), g2V g2GenBytes], g2V g2MinScalar] (Returns (boolD True))
          , c "G2_equal (64) false" [I 64, List [g2V g2GenBytes, g2V g2NegBytes], boolV False] (Returns (boolD True))
          , c "G2_compress (65)" [I 65, List [g2V g2GenBytes], bytesV g2GenBytes] (Returns (boolD True))
          , c "G2_uncompress (66)" [I 66, List [bytesV g2GenBytes], g2V g2GenBytes] (Returns (boolD True))
          , c "G2_hashToGroup (67)" [I 67, List [bytesV "midgard", bytesV "dst"], g2V g2HashBytes] (Returns (boolD True))
          -- BLS expressions 68..69
          , c "cost: millerLoop (68)" [I 68, List [g1V g1GenBytes, g2V g2GenBytes], mlV mlLeafRoot] (Returns (boolD True))
          , c "millerLoop (68) wrong root -> False" [I 68, List [g1V g1GenBytes, g2V g2GenBytes], mlV (h 5)] (Returns (boolD False))
          , c "cost: mulMlResult (69)" [I 69, List [mlV mlLeafRoot, mlV mlLeafRoot], mlV mlDoubleRoot] (Returns (boolD True))
          , c "mulMlResult (69) wrong root -> False" [I 69, List [mlV mlLeafRoot, mlV mlLeafRoot], mlV (h 6)] (Returns (boolD False))
          -- Unsupported tags -> False
          , c "unsupported tag 0 -> False" [I 0, List [], boolV True] (Returns (boolD False))
          , c "unsupported tag 70 -> False" [I 70, List [], boolV True] (Returns (boolD False))
          -- Rejecting cases
          , c "refuses mkCons element type mismatch" [I 32, List [bytesV "a", listV TInt [I 1]], listV TInt [I 1]] Fails
          , c "refuses headList on empty" [I 33, List [listV TInt []], intV 0] Fails
          , c "refuses tailList on empty" [I 34, List [listV TInt []], listV TInt []] Fails
          , c "refuses unConstrData on I" [I 42, List [dataV (I 1)], pairV TInt (TList TData) (I 0) (List [])] Fails
          , c "refuses G1_scalarMul scalar 2^4095 out of bound" [I 56, List [intV two4095, g1V g1GenBytes], g1V g1GenBytes] Fails
          , c "refuses G1_scalarMul scalar -2^4095-1 out of bound" [I 56, List [intV (-two4095 - 1), g1V g1GenBytes], g1V g1GenBytes] Fails
          , c "refuses G2_scalarMul scalar 2^4095 out of bound" [I 63, List [intV two4095, g2V g2GenBytes], g2V g2GenBytes] Fails
          , c "refuses G2_scalarMul scalar -2^4095-1 out of bound" [I 63, List [intV (-two4095 - 1), g2V g2GenBytes], g2V g2GenBytes] Fails
          , c "refuses G1_uncompress invalid point" [I 59, List [bytesV (BS.replicate 48 0)], g1V g1InfBytes] Fails
          , c "refuses millerLoop invalid G1 point" [I 68, List [g1V (BS.replicate 48 0), g2V g2GenBytes], mlV mlLeafRoot] Fails
          , c "refuses revealed payload over 9215" [I 29, List [bigPayload 4608, bigPayload 4608], intV 0] Fails
          ]
      , probe ledger "cek_builtin_direct_v1.verify_pv11_semantics.mint"
          (plam $ \a -> pbool (pverifyPv11Semantics # intAt 0 a # (pasList # pat 1 a) # pat 2 a))
          [ c "cost: expModInteger (87) power" [I 87, List [intV 3, intV 5, intV 7], intV 5] (Returns (boolD True))
          , c "expModInteger (87) modular inverse" [I 87, List [intV 3, intV (-1), intV 7], intV 5] (Returns (boolD True))
          , c "expModInteger (87) mod 1" [I 87, List [intV 123, intV 456, intV 1], intV 0] (Returns (boolD True))
          , c "cost: dropList (88) drop 1" [I 88, List [intV 1, listV TInt [I 5, I 6, I 7]], listV TInt [I 6, I 7]] (Returns (boolD True))
          , c "dropList (88) negative count" [I 88, List [intV (-3), listV TInt [I 5, I 6]], listV TInt [I 5, I 6]] (Returns (boolD True))
          , c "dropList (88) count 2^63 clamps to empty" [I 88, List [intV (int64Max + 1), listV TInt [I 5, I 6]], listV TInt []] (Returns (boolD True))
          , c "lengthOfArray (89)" [I 89, List [arrayV TInt [I 5, I 6, I 7]], intV 3] (Returns (boolD True))
          , c "listToArray (90)" [I 90, List [listV TInt [I 5, I 6]], arrayV TInt [I 5, I 6]] (Returns (boolD True))
          , c "listToArray (90) SemanticConstantValue -> True" [I 90, List [listV TInt [I 5, I 6]], semFromConst (TArray TInt) (List [I 5, I 6])] (Returns (boolD True))
          , c "cost: indexArray (91)" [I 91, List [arrayV TInt [I 5, I 6, I 7], intV 2], intV 7] (Returns (boolD True))
          , c "cost: G1_multiScalarMul (92)" [I 92, List [listV TInt [I 2, I 3], g1List], g1V g1Five] (Returns (boolD True))
          , c "G1_multiScalarMul (92) empty -> infinity" [I 92, List [listV TInt [], listV TG1 []], g1V g1InfBytes] (Returns (boolD True))
          , c "cost: G1_multiScalarMul (92) empty scalars with 30 points" [I 92, List [listV TInt [], listV TG1 (replicate 30 (B g1GenBytes))], g1V g1InfBytes] (Returns (boolD True))
          , c "cost: G2_multiScalarMul (93) zip shorter" [I 93, List [listV TInt [I 4, I 9], g2List], g2V g2Four] (Returns (boolD True))
          , c "cost: G2_multiScalarMul (93) empty scalars with 20 points" [I 93, List [listV TInt [], listV TG2 (replicate 20 (B g2GenBytes))], g2V g2InfBytes] (Returns (boolD True))
          , c "cost: insertCoin (94) add token" [I 94, List [bytesV policyA, bytesV tok2, intV 3, valV (oneCoinD policyA tok1 1)], valV twoCoinsD] (Returns (boolD True))
          , c "insertCoin (94) qty 0 removes entry" [I 94, List [bytesV policyA, bytesV tok1, intV 0, valV (oneCoinD policyA tok1 1)], valV emptyValD] (Returns (boolD True))
          , c "insertCoin (94) SemanticConstantValue -> True" [I 94, List [bytesV policyA, bytesV tok2, intV 3, valV (oneCoinD policyA tok1 1)], semFromConst TValue twoCoinsD] (Returns (boolD True))
          , c "lookupCoin (95) present" [I 95, List [bytesV policyA, bytesV tok2, valV twoCoinsD], intV 3] (Returns (boolD True))
          , c "lookupCoin (95) absent -> 0" [I 95, List [bytesV policyB, bytesV tok1, valV twoCoinsD], intV 0] (Returns (boolD True))
          , c "cost: unionValue (96)" [I 96, List [valV (oneCoinD policyA tok1 1), valV (oneCoinD policyA tok1 2)], valV (oneCoinD policyA tok1 3)] (Returns (boolD True))
          , c "unionValue (96) cancellation -> empty" [I 96, List [valV (oneCoinD policyA tok1 1), valV (oneCoinD policyA tok1 (-1))], valV emptyValD] (Returns (boolD True))
          , c "valueContains (97) true" [I 97, List [valV (oneCoinD policyA tok1 2), valV (oneCoinD policyA tok1 1)], boolV True] (Returns (boolD True))
          , c "valueContains (97) false" [I 97, List [valV (oneCoinD policyA tok1 1), valV (oneCoinD policyA tok1 2)], boolV False] (Returns (boolD True))
          , c "valueContains (97) wrong result -> False" [I 97, List [valV (oneCoinD policyA tok1 1), valV (oneCoinD policyA tok1 2)], boolV True] (Returns (boolD False))
          , c "valueData (98)" [I 98, List [valV twoCoinsD], dataV twoCoinsD] (Returns (boolD True))
          , c "unValueData (99)" [I 99, List [dataV twoCoinsD], valV twoCoinsD] (Returns (boolD True))
          , c "cost: scaleValue (100)" [I 100, List [intV 2, valV (oneCoinD policyA tok1 3)], valV (oneCoinD policyA tok1 6)] (Returns (boolD True))
          , c "scaleValue (100) by 0 -> empty" [I 100, List [intV 0, valV twoCoinsD], valV emptyValD] (Returns (boolD True))
          -- Rejecting cases
          , c "refuses expModInteger mod 0" [I 87, List [intV 3, intV 5, intV 0], intV 0] Fails
          , c "refuses expModInteger missing inverse" [I 87, List [intV 2, intV (-1), intV 4], intV 0] Fails
          , c "refuses indexArray negative index" [I 91, List [arrayV TInt [I 5, I 6], intV (-1)], intV 5] Fails
          , c "refuses indexArray index at length" [I 91, List [arrayV TInt [I 5, I 6], intV 2], intV 6] Fails
          , c "refuses insertCoin 33B currency" [I 94, List [bytesV (BS.replicate 33 0xaa), bytesV tok1, intV 1, valV emptyValD], valV emptyValD] Fails
          , c "refuses valueContains negative quantity" [I 97, List [valV (oneCoinD policyA tok1 (-1)), valV emptyValD], boolV True] Fails
          , c "refuses unValueData zero quantity" [I 99, List [dataV (oneCoinD policyA tok1 0)], valV emptyValD] Fails
          , c "refuses non-canonical Value input (zero qty)" [I 95, List [bytesV policyA, bytesV tok1, rawConstV (tyCbor TValue) (serialiseD (oneCoinD policyA tok1 0))], intV 0] Fails
          , c "refuses scaleValue overflow" [I 100, List [intV 2, valV (oneCoinD policyA tok1 170141183460469231731687303715884105727)], valV emptyValD] Fails
          , c "refuses tag 86 (outside PV11)" [I 86, List [bytesV "a"], bytesV (ripemd "a")] Fails
          , c "refuses tag 101 (outside PV11)" [I 101, List [], boolV True] Fails
          , c "refuses revealed payload over 9215" [I 87, List [bigPayload 4608, bigPayload 4608, intV 7], intV 0] Fails
          ]
      , probe ledger "cek_builtin_direct_v1.verify_direct_builtin.mint"
          (plam $ \a -> pbool (pverifyDirectBuiltin # intAt 0 a # (pasList # pat 1 a) # pat 2 a))
          [ c "cost: addInteger (0)" [I 0, List [intV 41, intV 1], intV 42] (Returns (boolD True))
          , c "cost: sha2_256 (18)" [I 18, List [bytesV "midgard"], bytesV (sha2 "midgard")] (Returns (boolD True))
          , c "ifThenElse (26)" [I 26, List [boolV True, intV 1, intV 2], intV 1] (Returns (boolD True))
          , c "mkCons (32)" [I 32, List [intV 1, listV TInt [I 2]], listV TInt [I 1, I 2]] (Returns (boolD True))
          , c "constrData (37)" [I 37, List [intV 1, listV TData [I 42, B "ok"]], dataV sampleData] (Returns (boolD True))
          , c "cost: G1_add (54)" [I 54, List [g1V g1GenBytes, g1V g1GenBytes], g1V g1TwoBytes] (Returns (boolD True))
          , c "millerLoop (68)" [I 68, List [g1V g1GenBytes, g2V g2GenBytes], mlV mlLeafRoot] (Returns (boolD True))
          , c "writeBits (80)" [I 80, List [bytesV "\x00", listV TInt [I 0], boolV True], bytesV "\x01"] (Returns (boolD True))
          , c "cost: insertCoin (94)" [I 94, List [bytesV policyA, bytesV tok2, intV 3, valV (oneCoinD policyA tok1 1)], valV twoCoinsD] (Returns (boolD True))
          , c "unsupported tag -1 -> False" [I (-1), List [], boolV True] (Returns (boolD False))
          , c "unsupported tag 38 (mapData) -> False" [I 38, List [], dataV emptyValD] (Returns (boolD False))
          , c "unsupported tag 43 (unMapData) -> False" [I 43, List [], listV (TPair TData TData) []] (Returns (boolD False))
          , c "unsupported tag 70 (finalVerify) -> False" [I 70, List [], boolV False] (Returns (boolD False))
          , c "unsupported tag 101 -> False" [I 101, List [], boolV True] (Returns (boolD False))
          , c "equalsByteString (15) exact 9215 revealed bytes" exact9215 (Returns (boolD True))
          , c "refuses equalsByteString (15) 9216 revealed bytes" over9216 Fails
          , c "refuses revealed payload over 9215" revOver9215 Fails
          ]
      ]
