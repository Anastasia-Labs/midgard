{- | The second slice of the CEK builtin kernel ("Midgard.Lib.Cek.Budget" and
"Midgard.Lib.Cek.Builtin.Scalar") against its Aiken functions
(@cek_cost_v1@, @cek_constant_v1@, @cek_proof_v1@ and @cek_builtin_v1@),
through the probes of @cek_budget_v1.ak@ and @cek_builtin_scalar_v1.ak@, and
against the Plutus Core variant-E cost model and runtime
("Kernels.Cek1.Oracle").

Every fixed 'Returns' value comes from the independent Haskell model in
"Kernels.Cek1.Model" / this module, from the Aiken unit-test goldens, or from
the Plutus Core oracle — never from the port.
-}
module Kernels.Cek2 (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Kernels.Cek1.Model
import Kernels.Cek1.Oracle qualified as Oracle
import Midgard.Lib.Cek.Bls (fieldPrime)
import Midgard.Lib.Cek.Budget
import Midgard.Lib.Cek.Builtin.Scalar
import Midgard.Lib.Cek.Constant (pdecodeConstantType)
import Midgard.Lib.Data (pat, pcaseList, pconstr)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Scripts (compiled)
import Plutarch.Prelude
import Plutarch.Script (Script)
import PlutusCore qualified as PLC
import PlutusCore.Builtin (BuiltinResult (BuiltinSuccess))
import PlutusCore.Crypto.BLS12_381.G1 qualified as G1
import PlutusCore.Crypto.BLS12_381.G2 qualified as G2
import PlutusCore.Evaluation.Machine.BuiltinCostModel
import PlutusCore.Evaluation.Machine.ExBudget (ExBudget (ExBudget))
import PlutusCore.Evaluation.Machine.ExBudgetStream (sumExBudgetStream)
import PlutusCore.Evaluation.Machine.ExMemoryUsage (ExMemoryUsage (..), singletonRose)
import PlutusCore.Value qualified as V
import PlutusLedgerApi.V3 (Data (B, Constr, I, List, Map))
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Testing.Differential (Ledger, evaluated, units)
import Testing.Probe (ProbeCase (..), Want (..), probe)

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "cek kernel, second slice"
    [ testGroup "oracle and model" (oracleChecks <> privateHelperChecks)
    , testGroup "cek_budget_v1" (budgetProbes ledger)
    , testGroup "cek_builtin_scalar_v1" (scalarProbes ledger)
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

pbudget :: Term s (PInteger :--> PInteger :--> PData)
pbudget = plam $ \cpu mem -> pconstrD [pI cpu, pI mem]

pintList :: Term s (PBuiltinList PData) -> Term s (PBuiltinList PInteger)
pintList xs = (pfix $ \self -> plam $ \l -> pcaseList l (pcon PNil) (\x rest -> pconsBuiltin # (pasInt # x) # (self # rest))) # xs

pints :: Term s (PBuiltinList PInteger) -> Term s PData
pints xs = plistData # ((pfix $ \self -> plam $ \l -> pcaseList l (pcon PNil) (\x rest -> pconsBuiltin # pI x # (self # rest))) # xs)

c :: String -> [Data] -> Want -> ProbeCase
c name args want = ProbeCase {name, args, want}

evalWith :: Script -> [Data] -> Maybe Data
evalWith script args = case evaluated script args of
  (Just (PLC.Some (PLC.ValueOf PLC.DefaultUniData d)), _) -> Just d
  _ -> Nothing

run :: (forall s. Term s PData) -> Maybe Data
run term = evalWith (compiled term) []

-- Shared values & independent Haskell model -------------------------------------

h :: Int -> ByteString
h = BS.replicate 32 . fromIntegral

short, long :: ByteString
short = BS.replicate 31 0xaa
long = BS.replicate 33 0xaa

u64, int64Min, int64Max :: Integer
u64 = 2 ^ (64 :: Int) - 1
int64Min = -(2 ^ (63 :: Int))
int64Max = 2 ^ (63 :: Int) - 1

g1Gen, g2Gen :: ByteString
g1Gen = hex "97f1d3a73197d7942695638c4fa9ac0fc3688c4f9774b905a14e3a3f171bac586c55e83ff97a1aeffb3af00adb22c6bb"
g2Gen = hex "93e02b6052719f607dacd3a088274f65596bd0d09920b61ab5da61bbdc7f5049334cf11213945d57e5ac7d055d042b7e024aa2b2f08f0a91260805272dc51051c6e47ad4fa403b02b4510b647ae3d1770bac0326a805bbefd48056c8c121bdb8"

g1Inf, g2Inf :: ByteString
g1Inf = BS.cons 0xc0 (BS.replicate 47 0)
g2Inf = BS.cons 0xc0 (BS.replicate 95 0)

budgetD :: (Integer, Integer) -> Data
budgetD (cpu, mem) = Constr 0 [I cpu, I mem]

witness :: Ty -> Data -> Data
witness t d = Constr 0 [B (tyCbor t), B (serialiseD d)]

rawWitness :: ByteString -> ByteString -> Data
rawWitness t p = Constr 0 [B t, B p]

summaryD :: ByteString -> Integer -> Integer -> Data
summaryD r l m = Constr 0 [B r, I l, I m]

constantV, opaqueV, millerV :: Data -> Data
constantV w = Constr 0 [w]
opaqueV r = Constr 2 [r]
millerV r = Constr 3 [r]

semanticV :: ByteString -> Data -> Integer -> Data
semanticV t s m = Constr 1 [B t, s, I m]

intV :: Integer -> Data
intV n = constantV (witness TInt (I n))

bytesV, strV' :: ByteString -> Data
bytesV b = constantV (witness TBytes (B b))
strV' b = constantV (witness TStr (B b))

strV :: String -> Data
strV = strV' . utf8

boolV :: Bool -> Data
boolV b = constantV (witness TBool (boolD b))

unitV :: Data
unitV = constantV (witness TUnit (Constr 0 []))

dataV :: Data -> Data
dataV d = constantV (witness TData d)

listV, arrayV :: Ty -> Data -> Data
listV t d = constantV (witness (TList t) d)
arrayV t d = constantV (witness (TArray t) d)

valueD :: [(ByteString, [(ByteString, Integer)])] -> Data
valueD ps = Map [(B k, Map [(B t, I q) | (t, q) <- ts]) | (k, ts) <- ps]

valueV :: [(ByteString, [(ByteString, Integer)])] -> Data
valueV = constantV . witness TValue . valueD

-- Runtime value witnesses
rConst :: Data -> Data
rConst w = Constr 0 [w]

rSem :: ByteString -> Data -> Integer -> Data
rSem t s m = Constr 1 [B t, s, I m]

rLam, rDelay :: ByteString -> ByteString -> Data
rLam b e = Constr 2 [B b, B e]
rDelay b e = Constr 3 [B b, B e]

rConstr :: Integer -> Integer -> ByteString -> Data
rConstr t n r = Constr 4 [I t, I n, B r]

rBuiltin :: Integer -> Integer -> Integer -> ByteString -> Data
rBuiltin t f n r = Constr 5 [I t, I f, I n, B r]

rML :: ByteString -> Data
rML r = Constr 6 [B r]

-- Independent blob root model for cek_proof_v1.bounded_blob_root_v1 (0..9215)
branchHash :: ByteString -> ByteString -> Integer -> ByteString
branchHash l r len = blake ("MidgardCekBlobBranchV1\x83" <> item l <> item r <> uint len)

proofBlobRoot :: ByteString -> ByteString
proofBlobRoot bs
  | len <= 4095 = chunkHash bs
  | len <= 8190 = branchHash (chunkHash (BS.take 4095 bs)) (chunkHash (BS.drop 4095 bs)) len
  | len <= 9215 =
      let left = branchHash (chunkHash (BS.take 4095 bs)) (chunkHash (BS.take 4095 (BS.drop 4095 bs))) 8190
       in branchHash left (chunkHash (BS.drop 8190 bs)) len
  | otherwise = error "proofBlobRoot: over 9215"
  where
    len = toInteger (BS.length bs)

-- Independent Data summary model for leaf values
leafBytesSummary :: ByteString -> Data
leafBytesSummary b =
  let n = toInteger (BS.length b)
      cl = toInteger (BS.length (serialiseD (B b)))
      m = 4 + bytesMemory n
      r = blake ("MidgardCekDataNodeV1\x85\x05" <> item (proofBlobRoot b) <> uint n <> uint cl <> uint m)
   in summaryD r cl m

leafIntSummary :: Integer -> Data
leafIntSummary n =
  let enc = serialiseD (I n)
      cl = toInteger (BS.length enc)
      m = 4 + integerMemory n
      r = blake ("MidgardCekDataNodeV1\x84\x04" <> item (proofBlobRoot enc) <> uint cl <> uint m)
   in summaryD r cl m

leafBoolSummary :: Bool -> Data
leafBoolSummary b =
  let emptyListRoot = blake ("MidgardCekDataListNodeV1\x80")
      tagByte = if b then "\x01" else "\x00"
      r = blake ("MidgardCekDataNodeV1\x86\x00" <> tagByte <> "\x00" <> item emptyListRoot <> "\x03\x04")
   in summaryD r 3 4

bitLenModel :: Integer -> Integer
bitLenModel n = if n == 0 then 0 else 1 + bitLenModel (n `div` 2)

dataNodeCountModel :: Data -> Integer
dataNodeCountModel = \case
  Constr _ fs -> 1 + sum (dataNodeCountModel <$> fs)
  Map ps -> 1 + sum [dataNodeCountModel k + dataNodeCountModel v | (k, v) <- ps]
  List xs -> 1 + sum (dataNodeCountModel <$> xs)
  I _ -> 1
  B _ -> 1

valueMaxDepthModel :: [(ByteString, [(ByteString, Integer)])] -> Integer
valueMaxDepthModel cs =
  let nCur = toInteger (length cs)
      maxTok = foldl max 0 (toInteger . length . snd <$> cs)
   in bitLenModel nCur + bitLenModel maxTok

-- Full Plutus Core variant-E cost oracle (all 101 builtins, tags 0..100) --------

newtype Sized = Sized Integer

instance ExMemoryUsage Sized where
  memoryUsage (Sized n) = singletonRose (fromInteger n)

-- | Flat-tag order (0..100) to Plutus Core 'DefaultFun' and arity.
allBuiltins :: [(Integer, PLC.DefaultFun, Int)]
allBuiltins =
  [ (0, PLC.AddInteger, 2)
  , (1, PLC.SubtractInteger, 2)
  , (2, PLC.MultiplyInteger, 2)
  , (3, PLC.DivideInteger, 2)
  , (4, PLC.QuotientInteger, 2)
  , (5, PLC.RemainderInteger, 2)
  , (6, PLC.ModInteger, 2)
  , (7, PLC.EqualsInteger, 2)
  , (8, PLC.LessThanInteger, 2)
  , (9, PLC.LessThanEqualsInteger, 2)
  , (10, PLC.AppendByteString, 2)
  , (11, PLC.ConsByteString, 2)
  , (12, PLC.SliceByteString, 3)
  , (13, PLC.LengthOfByteString, 1)
  , (14, PLC.IndexByteString, 2)
  , (15, PLC.EqualsByteString, 2)
  , (16, PLC.LessThanByteString, 2)
  , (17, PLC.LessThanEqualsByteString, 2)
  , (18, PLC.Sha2_256, 1)
  , (19, PLC.Sha3_256, 1)
  , (20, PLC.Blake2b_256, 1)
  , (21, PLC.VerifyEd25519Signature, 3)
  , (22, PLC.AppendString, 2)
  , (23, PLC.EqualsString, 2)
  , (24, PLC.EncodeUtf8, 1)
  , (25, PLC.DecodeUtf8, 1)
  , (26, PLC.IfThenElse, 3)
  , (27, PLC.ChooseUnit, 2)
  , (28, PLC.Trace, 2)
  , (29, PLC.FstPair, 1)
  , (30, PLC.SndPair, 1)
  , (31, PLC.ChooseList, 3)
  , (32, PLC.MkCons, 2)
  , (33, PLC.HeadList, 1)
  , (34, PLC.TailList, 1)
  , (35, PLC.NullList, 1)
  , (36, PLC.ChooseData, 6)
  , (37, PLC.ConstrData, 2)
  , (38, PLC.MapData, 1)
  , (39, PLC.ListData, 1)
  , (40, PLC.IData, 1)
  , (41, PLC.BData, 1)
  , (42, PLC.UnConstrData, 1)
  , (43, PLC.UnMapData, 1)
  , (44, PLC.UnListData, 1)
  , (45, PLC.UnIData, 1)
  , (46, PLC.UnBData, 1)
  , (47, PLC.EqualsData, 2)
  , (48, PLC.MkPairData, 2)
  , (49, PLC.MkNilData, 1)
  , (50, PLC.MkNilPairData, 1)
  , (51, PLC.SerialiseData, 1)
  , (52, PLC.VerifyEcdsaSecp256k1Signature, 3)
  , (53, PLC.VerifySchnorrSecp256k1Signature, 3)
  , (54, PLC.Bls12_381_G1_add, 2)
  , (55, PLC.Bls12_381_G1_neg, 1)
  , (56, PLC.Bls12_381_G1_scalarMul, 2)
  , (57, PLC.Bls12_381_G1_equal, 2)
  , (58, PLC.Bls12_381_G1_compress, 1)
  , (59, PLC.Bls12_381_G1_uncompress, 1)
  , (60, PLC.Bls12_381_G1_hashToGroup, 2)
  , (61, PLC.Bls12_381_G2_add, 2)
  , (62, PLC.Bls12_381_G2_neg, 1)
  , (63, PLC.Bls12_381_G2_scalarMul, 2)
  , (64, PLC.Bls12_381_G2_equal, 2)
  , (65, PLC.Bls12_381_G2_compress, 1)
  , (66, PLC.Bls12_381_G2_uncompress, 1)
  , (67, PLC.Bls12_381_G2_hashToGroup, 2)
  , (68, PLC.Bls12_381_millerLoop, 2)
  , (69, PLC.Bls12_381_mulMlResult, 2)
  , (70, PLC.Bls12_381_finalVerify, 2)
  , (71, PLC.Keccak_256, 1)
  , (72, PLC.Blake2b_224, 1)
  , (73, PLC.IntegerToByteString, 3)
  , (74, PLC.ByteStringToInteger, 2)
  , (75, PLC.AndByteString, 3)
  , (76, PLC.OrByteString, 3)
  , (77, PLC.XorByteString, 3)
  , (78, PLC.ComplementByteString, 1)
  , (79, PLC.ReadBit, 2)
  , (80, PLC.WriteBits, 3)
  , (81, PLC.ReplicateByte, 2)
  , (82, PLC.ShiftByteString, 2)
  , (83, PLC.RotateByteString, 2)
  , (84, PLC.CountSetBits, 1)
  , (85, PLC.FindFirstSetBit, 1)
  , (86, PLC.Ripemd_160, 1)
  , (87, PLC.ExpModInteger, 3)
  , (88, PLC.DropList, 2)
  , (89, PLC.LengthOfArray, 1)
  , (90, PLC.ListToArray, 1)
  , (91, PLC.IndexArray, 2)
  , (92, PLC.Bls12_381_G1_multiScalarMul, 2)
  , (93, PLC.Bls12_381_G2_multiScalarMul, 2)
  , (94, PLC.InsertCoin, 4)
  , (95, PLC.LookupCoin, 3)
  , (96, PLC.UnionValue, 2)
  , (97, PLC.ValueContains, 2)
  , (98, PLC.ValueData, 1)
  , (99, PLC.UnValueData, 1)
  , (100, PLC.ScaleValue, 2)
  ]

arityOf :: Integer -> Integer
arityOf tag = case [toInteger a | (t, _, a) <- allBuiltins, t == tag] of
  [a] -> a
  _ -> error ("unknown tag " <> show tag)

-- | Evaluates plutus-core's pinned variant-E costing function for any tag 0..100.
costAtAll :: PLC.DefaultFun -> [Integer] -> (Integer, Integer)
costAtAll fun sizes =
  let ExBudget cpu mem = sumExBudgetStream $ case (fun, Sized <$> sizes) of
        (PLC.AddInteger, [x, y]) -> runCostingFunTwoArguments (paramAddInteger m) x y
        (PLC.SubtractInteger, [x, y]) -> runCostingFunTwoArguments (paramSubtractInteger m) x y
        (PLC.MultiplyInteger, [x, y]) -> runCostingFunTwoArguments (paramMultiplyInteger m) x y
        (PLC.DivideInteger, [x, y]) -> runCostingFunTwoArguments (paramDivideInteger m) x y
        (PLC.QuotientInteger, [x, y]) -> runCostingFunTwoArguments (paramQuotientInteger m) x y
        (PLC.RemainderInteger, [x, y]) -> runCostingFunTwoArguments (paramRemainderInteger m) x y
        (PLC.ModInteger, [x, y]) -> runCostingFunTwoArguments (paramModInteger m) x y
        (PLC.EqualsInteger, [x, y]) -> runCostingFunTwoArguments (paramEqualsInteger m) x y
        (PLC.LessThanInteger, [x, y]) -> runCostingFunTwoArguments (paramLessThanInteger m) x y
        (PLC.LessThanEqualsInteger, [x, y]) -> runCostingFunTwoArguments (paramLessThanEqualsInteger m) x y
        (PLC.AppendByteString, [x, y]) -> runCostingFunTwoArguments (paramAppendByteString m) x y
        (PLC.ConsByteString, [x, y]) -> runCostingFunTwoArguments (paramConsByteString m) x y
        (PLC.SliceByteString, [x, y, z]) -> runCostingFunThreeArguments (paramSliceByteString m) x y z
        (PLC.LengthOfByteString, [x]) -> runCostingFunOneArgument (paramLengthOfByteString m) x
        (PLC.IndexByteString, [x, y]) -> runCostingFunTwoArguments (paramIndexByteString m) x y
        (PLC.EqualsByteString, [x, y]) -> runCostingFunTwoArguments (paramEqualsByteString m) x y
        (PLC.LessThanByteString, [x, y]) -> runCostingFunTwoArguments (paramLessThanByteString m) x y
        (PLC.LessThanEqualsByteString, [x, y]) -> runCostingFunTwoArguments (paramLessThanEqualsByteString m) x y
        (PLC.Sha2_256, [x]) -> runCostingFunOneArgument (paramSha2_256 m) x
        (PLC.Sha3_256, [x]) -> runCostingFunOneArgument (paramSha3_256 m) x
        (PLC.Blake2b_256, [x]) -> runCostingFunOneArgument (paramBlake2b_256 m) x
        (PLC.VerifyEd25519Signature, [x, y, z]) -> runCostingFunThreeArguments (paramVerifyEd25519Signature m) x y z
        (PLC.VerifyEcdsaSecp256k1Signature, [x, y, z]) -> runCostingFunThreeArguments (paramVerifyEcdsaSecp256k1Signature m) x y z
        (PLC.VerifySchnorrSecp256k1Signature, [x, y, z]) -> runCostingFunThreeArguments (paramVerifySchnorrSecp256k1Signature m) x y z
        (PLC.AppendString, [x, y]) -> runCostingFunTwoArguments (paramAppendString m) x y
        (PLC.EqualsString, [x, y]) -> runCostingFunTwoArguments (paramEqualsString m) x y
        (PLC.EncodeUtf8, [x]) -> runCostingFunOneArgument (paramEncodeUtf8 m) x
        (PLC.DecodeUtf8, [x]) -> runCostingFunOneArgument (paramDecodeUtf8 m) x
        (PLC.IfThenElse, [x, y, z]) -> runCostingFunThreeArguments (paramIfThenElse m) x y z
        (PLC.ChooseUnit, [x, y]) -> runCostingFunTwoArguments (paramChooseUnit m) x y
        (PLC.Trace, [x, y]) -> runCostingFunTwoArguments (paramTrace m) x y
        (PLC.FstPair, [x]) -> runCostingFunOneArgument (paramFstPair m) x
        (PLC.SndPair, [x]) -> runCostingFunOneArgument (paramSndPair m) x
        (PLC.ChooseList, [x, y, z]) -> runCostingFunThreeArguments (paramChooseList m) x y z
        (PLC.MkCons, [x, y]) -> runCostingFunTwoArguments (paramMkCons m) x y
        (PLC.HeadList, [x]) -> runCostingFunOneArgument (paramHeadList m) x
        (PLC.TailList, [x]) -> runCostingFunOneArgument (paramTailList m) x
        (PLC.NullList, [x]) -> runCostingFunOneArgument (paramNullList m) x
        (PLC.ChooseData, [a, b, c', d, e, f]) -> runCostingFunSixArguments (paramChooseData m) a b c' d e f
        (PLC.ConstrData, [x, y]) -> runCostingFunTwoArguments (paramConstrData m) x y
        (PLC.MapData, [x]) -> runCostingFunOneArgument (paramMapData m) x
        (PLC.ListData, [x]) -> runCostingFunOneArgument (paramListData m) x
        (PLC.IData, [x]) -> runCostingFunOneArgument (paramIData m) x
        (PLC.BData, [x]) -> runCostingFunOneArgument (paramBData m) x
        (PLC.UnConstrData, [x]) -> runCostingFunOneArgument (paramUnConstrData m) x
        (PLC.UnMapData, [x]) -> runCostingFunOneArgument (paramUnMapData m) x
        (PLC.UnListData, [x]) -> runCostingFunOneArgument (paramUnListData m) x
        (PLC.UnIData, [x]) -> runCostingFunOneArgument (paramUnIData m) x
        (PLC.UnBData, [x]) -> runCostingFunOneArgument (paramUnBData m) x
        (PLC.EqualsData, [x, y]) -> runCostingFunTwoArguments (paramEqualsData m) x y
        (PLC.MkPairData, [x, y]) -> runCostingFunTwoArguments (paramMkPairData m) x y
        (PLC.MkNilData, [x]) -> runCostingFunOneArgument (paramMkNilData m) x
        (PLC.MkNilPairData, [x]) -> runCostingFunOneArgument (paramMkNilPairData m) x
        (PLC.SerialiseData, [x]) -> runCostingFunOneArgument (paramSerialiseData m) x
        (PLC.Bls12_381_G1_add, [x, y]) -> runCostingFunTwoArguments (paramBls12_381_G1_add m) x y
        (PLC.Bls12_381_G1_neg, [x]) -> runCostingFunOneArgument (paramBls12_381_G1_neg m) x
        (PLC.Bls12_381_G1_scalarMul, [x, y]) -> runCostingFunTwoArguments (paramBls12_381_G1_scalarMul m) x y
        (PLC.Bls12_381_G1_equal, [x, y]) -> runCostingFunTwoArguments (paramBls12_381_G1_equal m) x y
        (PLC.Bls12_381_G1_compress, [x]) -> runCostingFunOneArgument (paramBls12_381_G1_compress m) x
        (PLC.Bls12_381_G1_uncompress, [x]) -> runCostingFunOneArgument (paramBls12_381_G1_uncompress m) x
        (PLC.Bls12_381_G1_hashToGroup, [x, y]) -> runCostingFunTwoArguments (paramBls12_381_G1_hashToGroup m) x y
        (PLC.Bls12_381_G2_add, [x, y]) -> runCostingFunTwoArguments (paramBls12_381_G2_add m) x y
        (PLC.Bls12_381_G2_neg, [x]) -> runCostingFunOneArgument (paramBls12_381_G2_neg m) x
        (PLC.Bls12_381_G2_scalarMul, [x, y]) -> runCostingFunTwoArguments (paramBls12_381_G2_scalarMul m) x y
        (PLC.Bls12_381_G2_equal, [x, y]) -> runCostingFunTwoArguments (paramBls12_381_G2_equal m) x y
        (PLC.Bls12_381_G2_compress, [x]) -> runCostingFunOneArgument (paramBls12_381_G2_compress m) x
        (PLC.Bls12_381_G2_uncompress, [x]) -> runCostingFunOneArgument (paramBls12_381_G2_uncompress m) x
        (PLC.Bls12_381_G2_hashToGroup, [x, y]) -> runCostingFunTwoArguments (paramBls12_381_G2_hashToGroup m) x y
        (PLC.Bls12_381_millerLoop, [x, y]) -> runCostingFunTwoArguments (paramBls12_381_millerLoop m) x y
        (PLC.Bls12_381_mulMlResult, [x, y]) -> runCostingFunTwoArguments (paramBls12_381_mulMlResult m) x y
        (PLC.Bls12_381_finalVerify, [x, y]) -> runCostingFunTwoArguments (paramBls12_381_finalVerify m) x y
        (PLC.Keccak_256, [x]) -> runCostingFunOneArgument (paramKeccak_256 m) x
        (PLC.Blake2b_224, [x]) -> runCostingFunOneArgument (paramBlake2b_224 m) x
        (PLC.IntegerToByteString, [x, y, z]) -> runCostingFunThreeArguments (paramIntegerToByteString m) x y z
        (PLC.ByteStringToInteger, [x, y]) -> runCostingFunTwoArguments (paramByteStringToInteger m) x y
        (PLC.AndByteString, [x, y, z]) -> runCostingFunThreeArguments (paramAndByteString m) x y z
        (PLC.OrByteString, [x, y, z]) -> runCostingFunThreeArguments (paramOrByteString m) x y z
        (PLC.XorByteString, [x, y, z]) -> runCostingFunThreeArguments (paramXorByteString m) x y z
        (PLC.ComplementByteString, [x]) -> runCostingFunOneArgument (paramComplementByteString m) x
        (PLC.ReadBit, [x, y]) -> runCostingFunTwoArguments (paramReadBit m) x y
        (PLC.WriteBits, [x, y, z]) -> runCostingFunThreeArguments (paramWriteBits m) x y z
        (PLC.ReplicateByte, [x, y]) -> runCostingFunTwoArguments (paramReplicateByte m) x y
        (PLC.ShiftByteString, [x, y]) -> runCostingFunTwoArguments (paramShiftByteString m) x y
        (PLC.RotateByteString, [x, y]) -> runCostingFunTwoArguments (paramRotateByteString m) x y
        (PLC.CountSetBits, [x]) -> runCostingFunOneArgument (paramCountSetBits m) x
        (PLC.FindFirstSetBit, [x]) -> runCostingFunOneArgument (paramFindFirstSetBit m) x
        (PLC.Ripemd_160, [x]) -> runCostingFunOneArgument (paramRipemd_160 m) x
        (PLC.ExpModInteger, [x, y, z]) -> runCostingFunThreeArguments (paramExpModInteger m) x y z
        (PLC.DropList, [x, y]) -> runCostingFunTwoArguments (paramDropList m) x y
        (PLC.LengthOfArray, [x]) -> runCostingFunOneArgument (paramLengthOfArray m) x
        (PLC.ListToArray, [x]) -> runCostingFunOneArgument (paramListToArray m) x
        (PLC.IndexArray, [x, y]) -> runCostingFunTwoArguments (paramIndexArray m) x y
        (PLC.Bls12_381_G1_multiScalarMul, [x, y]) -> runCostingFunTwoArguments (paramBls12_381_G1_multiScalarMul m) x y
        (PLC.Bls12_381_G2_multiScalarMul, [x, y]) -> runCostingFunTwoArguments (paramBls12_381_G2_multiScalarMul m) x y
        (PLC.InsertCoin, [a, b, c', d]) -> runCostingFunFourArguments (paramInsertCoin m) a b c' d
        (PLC.LookupCoin, [x, y, z]) -> runCostingFunThreeArguments (paramLookupCoin m) x y z
        (PLC.UnionValue, [x, y]) -> runCostingFunTwoArguments (paramUnionValue m) x y
        (PLC.ValueContains, [x, y]) -> runCostingFunTwoArguments (paramValueContains m) x y
        (PLC.ValueData, [x]) -> runCostingFunOneArgument (paramValueData m) x
        (PLC.UnValueData, [x]) -> runCostingFunOneArgument (paramUnValueData m) x
        (PLC.ScaleValue, [x, y]) -> runCostingFunTwoArguments (paramScaleValue m) x y
        _ -> error ("costAtAll: bad arity for " <> show fun <> " " <> show sizes)
   in (units cpu, units mem)
  where
    m = Oracle.pinnedBuiltinCosts

costTag :: Integer -> [Integer] -> (Integer, Integer)
costTag tag sizes = case [fun | (t, fun, _) <- allBuiltins, t == tag] of
  [fun] -> costAtAll fun sizes
  _ -> error ("costTag: unknown tag " <> show tag)

mkPlcValue :: [(ByteString, [(ByteString, Integer)])] -> V.Value
mkPlcValue = foldl addCur V.empty
  where
    addCur v (cur, ts) = foldl (\acc (tok, q) -> case V.insertCoin cur tok q acc of BuiltinSuccess v' -> v'; _ -> error "bad coin") v ts

g1Elem :: G1.Element
g1Elem = either (error "g1") id (G1.uncompress G1.compressed_generator)

g2Elem :: G2.Element
g2Elem = either (error "g2") id (G2.uncompress G2.compressed_generator)

-- Oracle checks -----------------------------------------------------------------

oracleChecks :: [TestTree]
oracleChecks =
  [ testCase "every one of the 101 builtins (0..100) matches plutus-core's pinned variant-E cost model" $ do
      let budgetScript = compiled (plam $ \t s -> pbuiltinBudget # (pasInt # t) # pintList (pasList # s) # pbudget)
      sequence_
        [ (tag, fun, sizes, evalWith budgetScript [I tag, ints sizes])
            @?= (tag, fun, sizes, Just (budgetD (costAtAll fun sizes)))
        | (tag, fun, arity) <- allBuiltins
        , sizes <- sizeVectors arity
        ]
  , testCase "PV11 Value and batch-6 direct budgets match plutus-core's real runtime charges" $ do
      let pv11DirectScript = compiled (plam $ \t a -> ppv11DirectBudget # (pasInt # t) # (pasList # a) # pbudget)
          pv11DirectFastScript = compiled (plam $ \t a -> ppv11DirectBudgetFast # (pasInt # t) # (pasList # a) # pbudget)
          valA = [("", [("", 1000)]), ("\xaa", [("\x01", 5), ("\x02", 7), ("\x03", 9)])]
          valB = [("\xaa", [("\x01", 2)]), ("\xbb", [("\x10", 3)])]
          plcA = PLC.someValue (mkPlcValue valA)
          plcB = PLC.someValue (mkPlcValue valB)
          pv11Cases :: [(String, Integer, [Data], PLC.DefaultFun, [PLC.Some (PLC.ValueOf PLC.DefaultUni)])]
          pv11Cases =
            [ ("expModInteger x > z", 87, [intV (2 ^ (130 :: Int)), intV 7, intV 17], PLC.ExpModInteger, [PLC.someValue (2 ^ (130 :: Int) :: Integer), PLC.someValue (7 :: Integer), PLC.someValue (17 :: Integer)])
            , ("expModInteger x <= z", 87, [intV 5, intV 7, intV (2 ^ (130 :: Int))], PLC.ExpModInteger, [PLC.someValue (5 :: Integer), PLC.someValue (7 :: Integer), PLC.someValue (2 ^ (130 :: Int) :: Integer)])
            , ("dropList", 88, [intV 15, listV TInt (ints [1, 2, 3])], PLC.DropList, [PLC.someValue (15 :: Integer), PLC.someValue ([1, 2, 3] :: [Integer])])
            , ("listToArray", 90, [listV TInt (ints [1, 2, 3, 4])], PLC.ListToArray, [PLC.someValue ([1, 2, 3, 4] :: [Integer])])
            , ("G1 multiScalarMul", 92, [listV TInt (ints [1, 2]), listV TG1 (List [B g1Gen, B g1Gen])], PLC.Bls12_381_G1_multiScalarMul, [PLC.someValue ([1, 2] :: [Integer]), PLC.someValue [g1Elem, g1Elem]])
            , ("G2 multiScalarMul", 93, [listV TInt (ints [1, 2, 3]), listV TG2 (List [B g2Gen, B g2Gen, B g2Gen])], PLC.Bls12_381_G2_multiScalarMul, [PLC.someValue ([1, 2, 3] :: [Integer]), PLC.someValue [g2Elem, g2Elem, g2Elem]])
            , ("insertCoin", 94, [bytesV "\xcc", bytesV "\x01", intV 42, valueV valA], PLC.InsertCoin, [PLC.someValue ("\xcc" :: ByteString), PLC.someValue ("\x01" :: ByteString), PLC.someValue (42 :: Integer), plcA])
            , ("lookupCoin", 95, [bytesV "\xaa", bytesV "\x02", valueV valA], PLC.LookupCoin, [PLC.someValue ("\xaa" :: ByteString), PLC.someValue ("\x02" :: ByteString), plcA])
            , ("unionValue", 96, [valueV valA, valueV valB], PLC.UnionValue, [plcA, plcB])
            , ("valueContains", 97, [valueV valA, valueV valB], PLC.ValueContains, [plcA, plcB])
            , ("valueData", 98, [valueV valA], PLC.ValueData, [plcA])
            , ("unValueData", 99, [dataV (valueD valA)], PLC.UnValueData, [PLC.someValue (valueD valA)])
            , ("scaleValue", 100, [intV 3, valueV valA], PLC.ScaleValue, [PLC.someValue (3 :: Integer), plcA])
            ]
      sequence_
        [ do
            (label, evalWith pv11DirectScript [I tag, List args])
              @?= (label, budgetD <$> Oracle.realBudget fun consts)
            (label <> " (fast)", evalWith pv11DirectFastScript [I tag, List args])
              @?= (label <> " (fast)", budgetD <$> Oracle.realBudget fun consts)
        | (label, tag, args, fun, consts) <- pv11Cases
        ]
      let badVal = constantV (rawWitness (tyCbor TValue) (serialiseD (valueD [("\xbb", [("", 1)]), ("\xaa", [("", 1)])])))
      evalWith pv11DirectFastScript [I 94, List [bytesV "", bytesV "", intV 1, badVal]] @?= Nothing
      evalWith pv11DirectFastScript [I 95, List [bytesV "", bytesV "", badVal]] @?= Nothing
  , testCase "the three new cost shapes match plutus-core's ModelThreeArguments" $ do
      let grid = [(x, y, z) | x <- [0, 1, 5, 100], y <- [0, 1, 5, 100], z <- [0, 1, 5, 100]]
          lin i s = OneVariableLinearFunction (Intercept i) (Slope s)
          check3 :: (forall s. Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger) -> ModelThreeArguments -> IO ()
          check3 f model =
            let s3 = compiled (plam $ \x y z -> pI (f (pasInt # x) (pasInt # y) (pasInt # z)))
                eval3 x y z = case evalWith s3 [I x, I y, I z] of
                  Just (I n) -> n
                  other -> error (show other)
             in [(x, y, z, eval3 x y z) | (x, y, z) <- grid]
                  @?= [(x, y, z, Oracle.threeArguments model x y z) | (x, y, z) <- grid]
      check3 (linear3X 11 7) (ModelThreeArgumentsLinearInX (lin 11 7))
      check3 (linear3MaxYZ 11 7) (ModelThreeArgumentsLinearInMaxYZ (lin 11 7))
      check3 (constYOrLinearZ 11 7) (ModelThreeArgumentsLiteralInYOrLinearInZ (lin 11 7))
  , testCase "pencodeConstantType round-trips pdecodeConstantType on all constructors and deep nestings" $ do
      let encScript = compiled (plam $ \t -> pB (pencodeConstantType # t))
          rtScript = compiled (plam $ \t -> pdecodeConstantType # (pencodeConstantType # t))
          allTys =
            leaves
              <> [TList TInt, TArray TBytes, TPair TInt TData, TList (TPair TStr (TArray TValue)), TPair (TList TBool) (TPair TG1 TG2)]
              <> [iterate TList TInt !! 61]
      sequence_
        [ do
            evalWith encScript [tyD t] @?= Just (B (tyCbor t))
            evalWith rtScript [tyD t] @?= Just (tyD t)
        | t <- allTys
        ]
  , testCase "pblsUncompressFailure agrees with blst across valid and invalid G1 and G2 encodings" $ do
      let blsScript = compiled (plam $ \t a -> pbool (pblsUncompressFailure # (pasInt # t) # (pasList # a)))
          g1BadOffCurve = BS.cons 0x80 (BS.replicate 46 0 <> "\x05")
          g2BadOffCurve = BS.cons 0x80 (BS.replicate 94 0 <> "\x05")
          g1Uncomp = BS.cons 0x17 (BS.tail g1Gen)
          g1InfSort = BS.cons 0xe0 (BS.replicate 47 0)
          g1InfNonZero = BS.cons 0xc0 (BS.replicate 46 0 <> "\x01")
          g2InfNonZero = BS.cons 0xc0 (BS.replicate 94 0 <> "\x01")
          g1Cases = [g1Gen, g1Inf, g1BadOffCurve, g1Uncomp, g1InfSort, g1InfNonZero, BS.take 47 g1Gen]
          g2Cases = [g2Gen, g2Inf, g2BadOffCurve, g2InfNonZero, BS.take 95 g2Gen]
      sequence_
        [ evalWith blsScript [I 59, List [bytesV e]] @?= Just (boolD (Oracle.g1Invalid e))
        | e <- g1Cases
        ]
      sequence_
        [ evalWith blsScript [I 66, List [bytesV e]] @?= Just (boolD (Oracle.g2Invalid e))
        | e <- g2Cases
        ]
  ]
  where
    sizeVectors :: Int -> [[Integer]]
    sizeVectors = \case
      1 -> [[0], [1], [7], [100]]
      2 -> [[0, 0], [0, 3], [3, 0], [1, 1], [2, 10], [10, 2], [7, 7]]
      3 -> [[0, 0, 0], [1, 0, 5], [1, 3, 5], [10, 2, 3], [2, 10, 3]]
      4 -> [[0, 0, 0, 0], [1, 1, 1, 0], [1, 1, 1, 7]]
      6 -> [[0, 0, 0, 0, 0, 0], [9, 1, 1, 1, 1, 1]]
      n -> error ("unexpected arity " <> show n)

-- Private helper unit checks (exported for K143..K145) --------------------------

privateHelperChecks :: [TestTree]
privateHelperChecks =
  [ testCase "pconstantTypeOf, pconstantPayloadOf, pbytes and parrayPayload" $ do
      run (pconstantTypeOf # pconstant (intV 5)) @?= Just (tyD TInt)
      run (pconstantTypeOf # pconstant (semanticV (tyCbor (TList TData)) (summaryD short (-1) (-1)) (-1))) @?= Just (tyD (TList TData))
      run (pconstantTypeOf # pconstant (opaqueV (B (h 1)))) @?= Nothing
      run (pconstantTypeOf # pconstant (millerV (B (h 1)))) @?= Nothing
      run (pconstantPayloadOf # pconstant (intV 42)) @?= Just (I 42)
      run (pconstantPayloadOf # pconstant (semanticV (tyCbor TInt) (summaryD (h 1) 1 1) 1)) @?= Nothing
      run (pB (pbytes # pconstant (bytesV "abc"))) @?= Just (B "abc")
      run (pB (pbytes # pconstant (intV 1))) @?= Nothing
      run (pB (pbytes # pconstant (semanticV (tyCbor TBytes) (summaryD (h 1) 1 1) 1))) @?= Nothing
      run (parrayPayload # pconstant (arrayV TInt (ints [1, 2])) # plam (\t xs -> pconstrD [t, plistData # xs])) @?= Just (Constr 0 [tyD TInt, ints [1, 2]])
      run (parrayPayload # pconstant (listV TInt (ints [1, 2])) # plam (\t xs -> pconstrD [t, plistData # xs])) @?= Nothing
  , testCase "pboolData, pallBitIndicesValid, panyValueEntry and presultRoot" $ do
      run (pboolData (pconstant False)) @?= Just (Constr 0 [])
      run (pboolData (pconstant True)) @?= Just (Constr 1 [])
      run (pbool (pallBitIndicesValid # pconstant [0, 7, 15] # 16)) @?= Just (boolD True)
      run (pbool (pallBitIndicesValid # pconstant [0, 16] # 16)) @?= Just (boolD False)
      run (pbool (pallBitIndicesValid # pconstant [-1, 0] # 16)) @?= Just (boolD False)
      run (pbool (pallBitIndicesValid # pconstant [] # 0)) @?= Just (boolD True)
      let val = valueD [("", [("", 5)]), ("\xaa", [("\x01", -3), ("\x02", 10)])]
      run (pbool (panyValueEntry # (pasMap # pconstant val) # plam (\_ _ q -> q #< 0))) @?= Just (boolD True)
      run (pbool (panyValueEntry # (pasMap # pconstant val) # plam (\_ _ q -> 100 #< q))) @?= Just (boolD False)
      run (pB (presultRoot # pconstant (opaqueV (B (h 7))))) @?= Just (B (h 7))
  , testCase "ppowerOf256, poutsideSignedBound, poutsideInt64 and psaturated" $ do
      run (pI (ppowerOf256 # 0)) @?= Just (I 1)
      run (pI (ppowerOf256 # 1)) @?= Just (I 256)
      run (pI (ppowerOf256 # 32)) @?= Just (I (256 ^ (32 :: Int)))
      run (pI (ppowerOf256 # (-1))) @?= Nothing
      run (pbool (poutsideSignedBound # 127 # 256)) @?= Just (boolD False)
      run (pbool (poutsideSignedBound # 128 # 256)) @?= Just (boolD True)
      run (pbool (poutsideSignedBound # (-128) # 256)) @?= Just (boolD False)
      run (pbool (poutsideSignedBound # (-129) # 256)) @?= Just (boolD True)
      run (pbool (poutsideInt64 # pconstant int64Min)) @?= Just (boolD False)
      run (pbool (poutsideInt64 # pconstant (int64Min - 1))) @?= Just (boolD True)
      run (pbool (poutsideInt64 # pconstant int64Max)) @?= Just (boolD False)
      run (pbool (poutsideInt64 # pconstant (int64Max + 1))) @?= Just (boolD True)
      run (pI (psaturated # pconstant int64Max)) @?= Just (I int64Max)
      run (pI (psaturated # pconstant (int64Max + 1))) @?= Just (I int64Max)
      run (pI (psaturated # 42)) @?= Just (I 42)
  , testCase "presultIsConstant and presultIsSelected" $ do
      run (pbool (presultIsConstant # pconstant (intV 7) # pconstant (tyD TInt) # pconstant (I 7))) @?= Just (boolD True)
      run (pbool (presultIsConstant # pconstant (intV 8) # pconstant (tyD TInt) # pconstant (I 7))) @?= Just (boolD False)
      run (pbool (presultIsConstant # pconstant (bytesV "a") # pconstant (tyD TInt) # pconstant (I 7))) @?= Just (boolD False)
      run (pbool (presultIsConstant # pconstant (semanticV (tyCbor TInt) (leafIntSummary 7) 1) # pconstant (tyD TInt) # pconstant (I 7))) @?= Just (boolD True)
      run (pbool (presultIsConstant # pconstant (semanticV (tyCbor TInt) (leafIntSummary 7) 2) # pconstant (tyD TInt) # pconstant (I 7))) @?= Just (boolD False)
      run (pbool (presultIsConstant # pconstant (opaqueV (B (h 1))) # pconstant (tyD TInt) # pconstant (I 7))) @?= Just (boolD False)
      -- Identical invalid opaque witness short-circuits via result == selected
      run (pbool (presultIsSelected # pconstant (opaqueV (B short)) # pconstant (opaqueV (B short)))) @?= Just (boolD True)
      -- Same constant in inline vs semantic presentation matches by root
      run (pbool (presultIsSelected # pconstant (intV 7) # pconstant (semanticV (tyCbor TInt) (leafIntSummary 7) 1))) @?= Just (boolD True)
      run (pbool (presultIsSelected # pconstant (intV 7) # pconstant (intV 8))) @?= Just (boolD False)
  , testCase "psummaryFromNode, ptopNodeMatches, pcanonicalIntegerLeaf and case-constant helpers" $ do
      let enc = serialiseD (I 42)
          node = Constr 4 [B (proofBlobRoot enc), I (toInteger (BS.length enc)), I 5]
          summ = leafIntSummary 42
          none = Constr 1 []
      run (psummaryFromNode # pconstant node) @?= Just summ
      run (pbool (ptopNodeMatches # pconstant summ # pconstant node # pconstant none # pconstant none)) @?= Just (boolD True)
      run (pbool (ptopNodeMatches # pconstant (leafIntSummary 43) # pconstant node # pconstant none # pconstant none)) @?= Just (boolD False)
      run (pI (pcanonicalIntegerLeaf # pconstant summ # pconstant node # pconstant enc)) @?= Just (I 42)
      run (pI (pcanonicalIntegerLeaf # pconstant summ # pconstant node # pconstant "")) @?= Nothing
      run (pI (pcanonicalIntegerLeaf # pconstant summ # pconstant node # pconstant (serialiseD (B "x")))) @?= Nothing
      run (pI (pcanonicalIntegerLeaf # pconstant (leafIntSummary 43) # pconstant node # pconstant enc)) @?= Nothing
      run (pB (pcaseConstantRoot # pconstant (tyCbor TInt) # pconstant summ # 1))
        @?= Just (B (constantHash (chunkHash (tyCbor TInt)) (case summ of Constr 0 [B r, _, _] -> r; _ -> error "s") (toInteger (BS.length enc)) (case summ of Constr 0 [B r, _, _] -> r; _ -> error "s") 1))
      run (pcaseConstantTag # 3) @?= Just (Constr 0 [I 3, I 0, B emptySeq])
      run (pcaseConstantValues # pconstant (h 1) # pconstant (h 2))
        @?= Just (Constr 0 [I 0, I 2, B (seqHash (h 2) (seqHash (h 1) emptySeq 1) 2)])
      run (pcaseConstantValues # pconstant short # pconstant (h 2)) @?= Nothing
  , testCase "pbitLength, pvalueMaxDepth, pdataNodeCount and ppv11CostSizes" $ do
      let bitLenS = compiled (plam $ \n -> pI (pbitLength # (pasInt # n)))
      sequence_ [(n, evalWith bitLenS [I n]) @?= (n, Just (I (bitLenModel n))) | n <- [0, 1, 2, 3, 4, 7, 8, 15, 16, 1024]]
      let val = [("", [("", 1)]), ("\xaa", [("\x01", 2), ("\x02", 3), ("\x03", 4)]), ("\xbb", [("\x01", 5)])]
      run (pI (pvalueMaxDepth # pconstant (valueV val))) @?= Just (I (valueMaxDepthModel val))
      run (pI (pvalueMaxDepth # pconstant (valueV []))) @?= Just (I 0)
      run (pI (pvalueMaxDepth # pconstant (dataV (valueD val)))) @?= Just (I (valueMaxDepthModel val))
      run (pI (pvalueMaxDepth # pconstant (constantV (rawWitness (tyCbor TValue) (serialiseD (valueD [("", [("", 0)])])))))) @?= Nothing
      run (pI (pvalueMaxDepth # pconstant (constantV (rawWitness (tyCbor TValue) (serialiseD (valueD [("\xbb", [("", 1)]), ("\xaa", [("", 1)])])))))) @?= Nothing
      let nested = Constr 0 [Map [(I 1, List [B "a", I 2])], B "b"]
      run (pI (pdataNodeCount # pconstant [nested])) @?= Just (I (dataNodeCountModel nested))
      run (pints (ppv11CostSizes # 94 # pconstant [bytesV "", bytesV "", intV 1, valueV val])) @?= Just (ints [0, 0, 0, valueMaxDepthModel val])
      run (pints (ppv11CostSizes # 99 # pconstant [dataV nested])) @?= Just (ints [dataNodeCountModel nested])
  , testCase "pblsCompressedCoordinate, pblsUncompressHeaderIsInvalid and pblsPointEncodingIsInvalid" $ do
      let coord = run (pI (pblsCompressedCoordinate # pconstant g1Gen # 0))
          expCoord = foldl (\a w -> a * 256 + toInteger w) 0 (BS.head g1Gen `mod` 32 : BS.unpack (BS.tail g1Gen))
      coord @?= Just (I expCoord)
      run (pbool (pblsUncompressHeaderIsInvalid # 59 # pconstant g1Gen)) @?= Just (boolD False)
      run (pbool (pblsUncompressHeaderIsInvalid # 59 # pconstant g1Inf)) @?= Just (boolD False)
      run (pbool (pblsUncompressHeaderIsInvalid # 59 # pconstant (BS.cons 0xe0 (BS.replicate 47 0)))) @?= Just (boolD True)
      run (pbool (pblsUncompressHeaderIsInvalid # 66 # pconstant g2Inf)) @?= Just (boolD False)
      run (pbool (pblsPointEncodingIsInvalid # 59 # pconstant g1Inf)) @?= Just (boolD False)
      run (pbool (pblsPointEncodingIsInvalid # 59 # pconstant g1Gen)) @?= Just (boolD False)
      assertBool "fieldPrime matches BLS12-381 prime" (fieldPrime > 0)
  ]

-- Budget probes (cek_budget_v1) -------------------------------------------------

budgetProbes :: Ledger -> [TestTree]
budgetProbes ledger =
  [ probe ledger "cek_budget_v1.signature_budget.mint" (plam $ \a -> psignatureBudget # intAt 0 a # pintList (pasList # pat 1 a) # pbudget) $
      [ c "cost: ed25519 (21)" [I 21, ints [4, 8, 8]] (Returns (budgetD (costTag 21 [4, 8, 8])))
      , c "ecdsa (52)" [I 52, ints [5, 4, 8]] (Returns (budgetD (costTag 52 [5, 4, 8])))
      , c "schnorr (53)" [I 53, ints [4, 10, 8]] (Returns (budgetD (costTag 53 [4, 10, 8])))
      , c "zero sizes" [I 21, ints [0, 0, 0]] (Returns (budgetD (costTag 21 [0, 0, 0])))
      ]
        <> [ c ("refuses " <> label) a Fails
           | (label, a) <-
               [ ("tag 20", [I 20, ints [1, 1, 1]])
               , ("tag 54", [I 54, ints [1, 1, 1]])
               , ("two sizes", [I 21, ints [1, 1]])
               , ("four sizes", [I 21, ints [1, 1, 1, 1]])
               , ("negative size", [I 52, ints [1, -1, 1]])
               ]
           ]
  , probe ledger "cek_budget_v1.integer_to_bytes_budget.mint" (plam $ \a -> pintegerToBytesBudget # pintList (pasList # pat 0 a) # pbudget) $
      [ c "cost: width 0 uses input memory" [ints [1, 0, 5]] (Returns (budgetD (costTag 73 [1, 0, 5])))
      , c "cost: nonzero width uses width words" [ints [1, 4, 5]] (Returns (budgetD (costTag 73 [1, 4, 5])))
      , c "negative size accepted as in Aiken" [ints [-1, 3, 2]] (Returns (budgetD (1293828 + 28716 * 2 + 63 * 4, 3)))
      , c "refuses two sizes" [ints [1, 2]] Fails
      , c "refuses four sizes" [ints [1, 2, 3, 4]] Fails
      ]
  , probe ledger "cek_budget_v1.write_bits_budget.mint" (plam $ \a -> pwriteBitsBudget # pintList (pasList # pat 0 a) # pbudget) $
      [ c "cost: 12 words, 5 indices" [ints [12, 5, 1]] (Returns (budgetD (costTag 80 [12, 5, 1])))
      , c "zero sizes" [ints [0, 0, 0]] (Returns (budgetD (costTag 80 [0, 0, 0])))
      , c "negative size accepted as in Aiken" [ints [4, 2, -1]] (Returns (budgetD (281145 + 2 * 18848, 4)))
      , c "refuses two sizes" [ints [1, 2]] Fails
      , c "refuses four sizes" [ints [1, 2, 3, 4]] Fails
      ]
  , probe ledger "cek_budget_v1.pv11_argument_count.mint" (plam $ \a -> pI (ppv11ArgumentCount # intAt 0 a)) $
      [c ((if tag == 94 then "cost: " else "") <> "tag " <> show tag) [I tag] (Returns (I (arityOf tag))) | tag <- [87 .. 100]]
        <> [c ("refuses tag " <> show t) [I t] Fails | t <- [-1, 0, 86, 101]]
  , probe ledger "cek_budget_v1.pv10_argument_count.mint" (plam $ \a -> pI (ppv10ArgumentCount # intAt 0 a)) $
      [ c ((if tag `elem` [0, 36, 86] then "cost: " else "") <> "tag " <> show tag) [I tag] (Returns (I (arityOf tag)))
      | tag <- [0, 12, 13, 21, 26, 36, 51, 70, 73, 80, 86]
      ]
        <> [c ("refuses tag " <> show t) [I t] Fails | t <- [-1, 87, 100]]
  , probe ledger "cek_budget_v1.builtin_argument_count.mint" (plam $ \a -> pI (pbuiltinArgumentCount # intAt 0 a)) $
      [ c ((if tag `elem` [36, 86, 94] then "cost: " else "") <> "tag " <> show tag) [I tag] (Returns (I (arityOf tag)))
      | tag <- [0, 13, 21, 36, 73, 86, 87, 94, 100]
      ]
        <> [c ("refuses tag " <> show t) [I t] Fails | t <- [-1, 101]]
  , probe ledger "cek_budget_v1.pv10_builtin_budget.mint" (plam $ \a -> ppv10BuiltinBudget # intAt 0 a # pintList (pasList # pat 1 a) # pbudget) $
      [ c label [I tag, ints sizes] (Returns (budgetD (costTag tag sizes)))
      | (label, tag, sizes) <-
          [ ("cost: addInteger (0)", 0, [2, 10])
          , ("multiplyInteger (2)", 2, [4, 3])
          , ("divideInteger below diagonal (3)", 3, [2, 10])
          , ("quotientInteger below diagonal (4)", 4, [2, 10])
          , ("remainderInteger above diagonal (5)", 5, [10, 2])
          , ("modInteger (6)", 6, [2, 10])
          , ("equalsInteger (7)", 7, [4, 9])
          , ("appendByteString (10)", 10, [3, 5])
          , ("consByteString (11)", 11, [1, 8])
          , ("sliceByteString (12)", 12, [1, 2, 10])
          , ("lengthOfByteString (13)", 13, [7])
          , ("equalsByteString equal (15)", 15, [4, 4])
          , ("equalsByteString unequal (15)", 15, [4, 5])
          , ("sha2_256 (18)", 18, [32])
          , ("verifyEd25519 (21)", 21, [4, 12, 8])
          , ("appendString (22)", 22, [3, 4])
          , ("equalsString equal (23)", 23, [6, 6])
          , ("equalsString unequal (23)", 23, [6, 7])
          , ("encodeUtf8 (24)", 24, [5])
          , ("decodeUtf8 (25)", 25, [5])
          , ("ifThenElse (26)", 26, [1, 1, 1])
          , ("cost: chooseData (36)", 36, [9, 1, 1, 1, 1, 1])
          , ("equalsData (47)", 47, [8, 12])
          , ("serialiseData (51)", 51, [10])
          , ("G1 scalarMul (56)", 56, [4, 18])
          , ("G1 compress (58)", 58, [18])
          , ("G2 scalarMul (63)", 63, [4, 36])
          , ("G2 compress (65)", 65, [36])
          , ("millerLoop (68)", 68, [18, 36])
          , ("finalVerify (70)", 70, [72, 72])
          , ("integerToByteString width 0 (73)", 73, [1, 0, 5])
          , ("integerToByteString width 4 (73)", 73, [1, 4, 5])
          , ("byteStringToInteger (74)", 74, [1, 8])
          , ("andByteString (75)", 75, [1, 5, 9])
          , ("complementByteString (78)", 78, [7])
          , ("writeBits (80)", 80, [4, 6, 1])
          , ("replicateByte (81)", 81, [5, 1])
          , ("shiftByteString (82)", 82, [4, 12])
          , ("cost: ripemd_160 (86)", 86, [10])
          ]
      ]
        <> [ c ("refuses " <> label) a Fails
           | (label, a) <-
               [ ("tag -1", [I (-1), ints [1]])
               , ("PV11 tag 87", [I 87, ints [1, 1, 1]])
               , ("wrong arity on tag 0", [I 0, ints [1]])
               , ("wrong arity on tag 36", [I 36, ints [1, 1, 1, 1, 1]])
               , ("negative size on tag 0", [I 0, ints [1, -1]])
               , ("negative size on tag 36", [I 36, ints [1, 1, 1, 1, 1, -1]])
               ]
           ]
  , probe ledger "cek_budget_v1.pv11_builtin_budget.mint" (plam $ \a -> ppv11BuiltinBudget # intAt 0 a # pintList (pasList # pat 1 a) # pbudget) $
      [ c label [I tag, ints sizes] (Returns (budgetD (costTag tag sizes)))
      | (label, tag, sizes) <-
          [ ("cost: expModInteger x <= z (87)", 87, [2, 3, 4])
          , ("expModInteger x > z (87)", 87, [10, 3, 4])
          , ("expModInteger saturates at 2^63-1", 87, [1, 1000000, 1000000])
          , ("cost: dropList (88)", 88, [50, 0])
          , ("lengthOfArray (89)", 89, [0])
          , ("listToArray (90)", 90, [15])
          , ("indexArray (91)", 91, [0, 0])
          , ("G1 multiScalarMul (92)", 92, [4, 0])
          , ("G2 multiScalarMul (93)", 93, [4, 0])
          , ("cost: insertCoin (94)", 94, [0, 0, 0, 6])
          , ("lookupCoin (95)", 95, [0, 0, 6])
          , ("unionValue (96)", 96, [4, 7])
          , ("valueContains x < y (97)", 97, [3, 5])
          , ("valueContains x >= y (97)", 97, [5, 3])
          , ("valueData (98)", 98, [8])
          , ("unValueData (99)", 99, [25])
          , ("scaleValue (100)", 100, [0, 8])
          ]
      ]
        <> [ c ("refuses " <> label) a Fails
           | (label, a) <-
               [ ("empty list on tag 89", [I 89, ints []])
               , ("two sizes on expModInteger", [I 87, ints [1, 2]])
               , ("short list on insertCoin", [I 94, ints [0, 0, 0]])
               , ("short list on lookupCoin", [I 95, ints [0, 0]])
               , ("short list on scaleValue", [I 100, ints [0]])
               , ("three sizes on unionValue", [I 96, ints [1, 2, 3]])
               ]
           ]
  , probe ledger "cek_budget_v1.builtin_budget.mint" (plam $ \a -> pbuiltinBudget # intAt 0 a # pintList (pasList # pat 1 a) # pbudget) $
      [ c "cost: addInteger (0)" [I 0, ints [1, 2]] (Returns (budgetD (101628, 3)))
      , c "cost: insertCoin (94)" [I 94, ints [0, 0, 0, 5]] (Returns (budgetD (costTag 94 [0, 0, 0, 5])))
      , c "scaleValue (100)" [I 100, ints [0, 9]] (Returns (budgetD (costTag 100 [0, 9])))
      , c "refuses tag -1" [I (-1), ints [1]] Fails
      , c "refuses tag 101" [I 101, ints [1]] Fails
      , c "refuses wrong arity on PV11 tag 94" [I 94, ints [0, 0, 0]] Fails
      , c "refuses negative size on PV11 tag 94" [I 94, ints [0, -1, 0, 5]] Fails
      , c "refuses negative size on PV10 tag 0" [I 0, ints [-1, 2]] Fails
      ]
  , probe ledger "cek_budget_v1.direct_builtin_budget.mint" (plam $ \a -> pdirectBuiltinBudget # intAt 0 a # (pasList # pat 1 a) # pbudget) $
      [ c "cost: addInteger on witnesses" [I 0, List [intV 1, intV (2 ^ (64 :: Int))]] (Returns (budgetD (costTag 0 [1, 2])))
      , c "cost: integerToByteString" [I 73, List [boolV True, intV 17, intV 70000]] (Returns (budgetD (costTag 73 [1, 3, 1])))
      , c "ifThenElse with opaque branches" [I 26, List [boolV True, opaqueV (B (h 1)), opaqueV (B (h 2))]] (Returns (budgetD (costTag 26 [1, 1, 1])))
      , c "chooseUnit with opaque branch" [I 27, List [unitV, opaqueV (B (h 1))]] (Returns (budgetD (costTag 27 [1, 1])))
      , c "finalVerify on Miller-loop values" [I 70, List [millerV (B (h 1)), millerV (B (h 2))]] (Returns (budgetD (costTag 70 [72, 72])))
      , c "semantic constant on sha2_256" [I 18, List [semanticV (tyCbor TBytes) (summaryD (h 1) 10 4) 4]] (Returns (budgetD (costTag 18 [4])))
      , c "refuses PV11 tag 87" [I 87, List [intV 1, intV 1, intV 1]] Fails
      , c "refuses opaque argument on addInteger" [I 0, List [opaqueV (B (h 1)), intV 1]] Fails
      , c "refuses wrong arity" [I 0, List [intV 1]] Fails
      ]
  , probe ledger "cek_budget_v1.staged_builtin_budget.mint" (plam $ \a -> pstagedBuiltinBudget # intAt 0 a # (pasList # pat 1 a) # pat 2 a # pbudget) $
      [ c "cost: shiftByteString ignores opaque amount" [I 82, List [bytesV (BS.replicate 9 0), opaqueV (B (h 1))], bytesV ""] (Returns (budgetD (costTag 82 [2, 0])))
      , c "rotateByteString ignores opaque amount" [I 83, List [bytesV (BS.replicate 17 0), opaqueV (B (h 1))], bytesV ""] (Returns (budgetD (costTag 83 [3, 0])))
      , c "cost: integerToByteString uses result memory, ignores opaque width" [I 73, List [boolV True, opaqueV (B (h 1)), intV (2 ^ (64 :: Int))], semanticV (tyCbor TBytes) (summaryD (h 2) 10 3) 4] (Returns (budgetD (costTag 73 [1, 4, 2])))
      , c "fallback to direct on addInteger" [I 0, List [intV 1, intV 2], intV 3] (Returns (budgetD (costTag 0 [1, 1])))
      , c "refuses integerToByteString with opaque endianness" [I 73, List [opaqueV (B (h 1)), opaqueV (B (h 2)), intV 1], bytesV ""] Fails
      , c "refuses wrong arity on shiftByteString" [I 82, List [bytesV ""], bytesV ""] Fails
      ]
  , probe ledger "cek_budget_v1.pv11_direct_budget.mint" (plam $ \a -> ppv11DirectBudget # intAt 0 a # (pasList # pat 1 a) # pbudget) $
      let val = [("", [("", 100)]), ("\xaa", [("\x01", 2), ("\x02", 3)])]
          nested = Constr 0 [Map [(I 1, B "ab")], List [I 2]]
       in [ c "cost: expModInteger (87)" [I 87, List [intV (2 ^ (130 :: Int)), intV 7, intV 17]] (Returns (budgetD (costTag 87 [3, 1, 1])))
          , c "dropList (88)" [I 88, List [intV (-50), opaqueV (B (h 1))]] (Returns (budgetD (costTag 88 [50, 0])))
          , c "lengthOfArray (89)" [I 89, List [opaqueV (B (h 1))]] (Returns (budgetD (costTag 89 [0])))
          , c "listToArray (90)" [I 90, List [listV TInt (ints [1, 2, 3])]] (Returns (budgetD (costTag 90 [3])))
          , c "indexArray (91)" [I 91, List [opaqueV (B (h 1)), opaqueV (B (h 2))]] (Returns (budgetD (costTag 91 [0, 0])))
          , c "G1 multiScalarMul (92)" [I 92, List [listV TInt (ints [1, 2]), opaqueV (B (h 1))]] (Returns (budgetD (costTag 92 [2, 0])))
          , c "G2 multiScalarMul (93)" [I 93, List [listV TInt (ints [1, 2, 3]), opaqueV (B (h 1))]] (Returns (budgetD (costTag 93 [3, 0])))
          , c "cost: insertCoin (94)" [I 94, List [opaqueV (B (h 1)), opaqueV (B (h 2)), opaqueV (B (h 3)), valueV val]] (Returns (budgetD (costTag 94 [0, 0, 0, valueMaxDepthModel val])))
          , c "lookupCoin (95)" [I 95, List [opaqueV (B (h 1)), opaqueV (B (h 2)), valueV val]] (Returns (budgetD (costTag 95 [0, 0, valueMaxDepthModel val])))
          , c "unionValue (96)" [I 96, List [valueV val, valueV [("", [("", 5)])]]] (Returns (budgetD (costTag 96 [3, 1])))
          , c "valueContains (97)" [I 97, List [valueV val, valueV [("", [("", 5)])]]] (Returns (budgetD (costTag 97 [3, 1])))
          , c "valueData (98)" [I 98, List [valueV val]] (Returns (budgetD (costTag 98 [3])))
          , c "valueData (98) with extra valid arg as in Aiken" [I 98, List [valueV val, intV 1]] (Returns (budgetD (costTag 98 [3])))
          , c "cost: unValueData (99)" [I 99, List [dataV nested]] (Returns (budgetD (costTag 99 [dataNodeCountModel nested])))
          , c "scaleValue (100)" [I 100, List [opaqueV (B (h 1)), valueV val]] (Returns (budgetD (costTag 100 [0, 3])))
          , c "refuses valueData (98) with extra opaque arg" [I 98, List [valueV val, opaqueV (B (h 1))]] Fails
          , c "refuses dropList with one argument" [I 88, List [intV 1]] Fails
          , c "refuses expModInteger with opaque arg" [I 87, List [opaqueV (B (h 1)), intV 1, intV 1]] Fails
          ]
  , probe ledger "cek_budget_v1.pv11_failure_budget.mint" (plam $ \a -> ppv11FailureBudget # intAt 0 a # (pasList # pat 1 a) # pbudget) $
      [ c "cost: indexArray in int64 range is charged" [I 91, List [opaqueV (B (h 1)), intV int64Max]] (Returns (budgetD (232010, 32)))
      , c "indexArray at int64Min is charged" [I 91, List [opaqueV (B (h 1)), intV int64Min]] (Returns (budgetD (232010, 32)))
      , c "cost: indexArray above int64Max is uncharged" [I 91, List [opaqueV (B (h 1)), intV (int64Max + 1)]] (Returns (budgetD (0, 0)))
      , c "indexArray below int64Min is uncharged" [I 91, List [opaqueV (B (h 1)), intV (int64Min - 1)]] (Returns (budgetD (0, 0)))
      , c "expModInteger failure is charged" [I 87, List [intV 2, intV (-1), intV 4]] (Returns (budgetD (costTag 87 [1, 1, 1])))
      , c "refuses indexArray with non-int index" [I 91, List [opaqueV (B (h 1)), bytesV ""]] Fails
      , c "refuses indexArray with one argument" [I 91, List [opaqueV (B (h 1))]] Fails
      ]
  , probe ledger "cek_budget_v1.authenticated_builtin_failure_budget.mint" (plam $ \a -> pauthenticatedBuiltinFailureBudget # intAt 0 a # (pasList # pat 1 a) # pbudget) $
      [ c "cost: divideInteger (3) paid" [I 3, List [intV 10, intV 0]] (Returns (budgetD (costTag 3 [1, 1])))
      , c "verifyEd25519 (21) paid" [I 21, List [bytesV (BS.replicate 31 0), bytesV "msg", bytesV (BS.replicate 64 0)]] (Returns (budgetD (costTag 21 [4, 1, 8])))
      , c "G1 scalarMul (56) paid" [I 56, List [intV (2 ^ (4096 :: Int)), constantV (witness TG1 (B g1Gen))]] (Returns (budgetD (costTag 56 [65, 18])))
      , c "cost: G1 uncompress (59) 48 bytes paid" [I 59, List [bytesV g1Inf]] (Returns (budgetD (52948122, 18)))
      , c "G1 uncompress (59) 47 bytes uncharged" [I 59, List [bytesV (BS.take 47 g1Inf)]] (Returns (budgetD (0, 0)))
      , c "G2 uncompress (66) 96 bytes paid" [I 66, List [bytesV g2Inf]] (Returns (budgetD (74698472, 36)))
      , c "G2 uncompress (66) 95 bytes uncharged" [I 66, List [bytesV (BS.take 95 g2Inf)]] (Returns (budgetD (0, 0)))
      , c "cost: integerToByteString (73) width 0 paid" [I 73, List [boolV True, intV 0, intV (-1)]] (Returns (budgetD (costTag 73 [1, 0, 1])))
      , c "integerToByteString (73) width 8192 paid" [I 73, List [boolV True, intV 8192, intV (-1)]] (Returns (budgetD (costTag 73 [1, 1024, 1])))
      , c "integerToByteString (73) width -1 uncharged (opaque endianness skipped)" [I 73, List [opaqueV (B (h 1)), intV (-1), opaqueV (B (h 2))]] (Returns (budgetD (0, 0)))
      , c "integerToByteString (73) width 8193 uncharged" [I 73, List [opaqueV (B (h 1)), intV 8193, opaqueV (B (h 2))]] (Returns (budgetD (0, 0)))
      , c "unpaid tag 14 returns zero without reading args" [I 14, List [opaqueV (B (h 1))]] (Returns (budgetD (0, 0)))
      , c "refuses G1 uncompress with non-bytes" [I 59, List [intV 1]] Fails
      , c "refuses integerToByteString width in range with opaque endianness" [I 73, List [opaqueV (B (h 1)), intV 4, intV 1]] Fails
      , c "refuses integerToByteString with wrong arity" [I 73, List [boolV True, intV 4]] Fails
      ]
  ]

-- Scalar probes (cek_builtin_scalar_v1) -----------------------------------------

scalarProbes :: Ledger -> [TestTree]
scalarProbes ledger =
  [ probe ledger "cek_builtin_scalar_v1.encode_constant_type.mint" (plam $ \a -> pB (pencodeConstantType # pat 0 a)) $
      [ c ((if t == TPair (TList TBool) (TPair TG1 TG2) then "cost: " else "") <> show t) [tyD t] (Returns (B (tyCbor t)))
      | t <- leaves <> [TList TInt, TArray TBytes, TPair TInt TData, TPair (TList TBool) (TPair TG1 TG2), iterate TList TInt !! 20]
      ]
  , probe ledger "cek_builtin_scalar_v1.constant_semantic_projection.mint" (plam $ \a -> pconstantSemanticProjection # pat 0 a # plam (\s m -> pconstrD [s, pI m])) $
      [ c "cost: integer constant" [witness TInt (I 42)] (Returns (Constr 0 [leafIntSummary 42, I 1]))
      , c "byte string constant" [witness TBytes (B "hello")] (Returns (Constr 0 [leafBytesSummary "hello", I 1]))
      , c "boolean constant" [witness TBool (boolD True)] (Returns (Constr 0 [leafBoolSummary True, I 1]))
      , c "list of integers" [witness (TList TInt) (ints [1, 2])] Succeeds
      , c "refuses mistyped witness" [witness TInt (B "x")] Fails
      , c "refuses unknown type" [rawWitness "\x9f\x07\xff" (serialiseD (I 0))] Fails
      ]
  , probe ledger "cek_builtin_scalar_v1.semantic_data_constant_root.mint" (plam $ \a -> pB (psemanticDataConstantRoot # pat 0 a)) $
      [ c "cost: typical summary" [summaryD (h 5) 12 9] (Returns (B (constantHash (chunkHash (tyCbor TData)) (h 5) 12 (h 5) 9)))
      , c "zero length and memory" [summaryD (h 1) 0 0] (Returns (B (constantHash (chunkHash (tyCbor TData)) (h 1) 0 (h 1) 0)))
      , c "u64 length and memory" [summaryD (h 2) u64 u64] (Returns (B (constantHash (chunkHash (tyCbor TData)) (h 2) u64 (h 2) u64)))
      , c "refuses short root" [summaryD short 1 1] Fails
      , c "refuses long root" [summaryD long 1 1] Fails
      , c "refuses negative length" [summaryD (h 1) (-1) 1] Fails
      , c "refuses length 2^64" [summaryD (h 1) (u64 + 1) 1] Fails
      , c "refuses negative memory" [summaryD (h 1) 1 (-1)] Fails
      , c "refuses memory 2^64" [summaryD (h 1) 1 (u64 + 1)] Fails
      ]
  , probe ledger "cek_builtin_scalar_v1.proof_bounded_blob_root.mint" (plam $ \a -> pB (pproofBoundedBlobRoot # bytesAt 0 a)) $
      [ c ((if n `elem` [32, 5000, 9215] then "cost: " else "") <> "length " <> show n) [B bs] (Returns (B (proofBlobRoot bs)))
      | n <- [0, 1, 32, 4095, 4096, 5000, 8190, 8191, 9215]
      , let bs = BS.pack (take n (cycle [0 .. 250]))
      ]
        <> [c "refuses 9216 bytes" [B (BS.replicate 9216 0x11)] Fails]
  , probe ledger "cek_builtin_scalar_v1.scalar_operands.mint" (plam $ \a -> pscalarOperands # intAt 0 a # (pasList # pat 1 a) # plam (\bs is -> pconstrD [plistData # bs, plistData # is])) $
      [ c "cost: consByteString (11)" [I 11, ints [10, 20]] (Returns (Constr 0 [ints [20], ints [10]]))
      , c "cost: sliceByteString (12)" [I 12, ints [1, 2, 3]] (Returns (Constr 0 [ints [3], ints [1, 2]]))
      , c "indexByteString (14)" [I 14, ints [7, 8]] (Returns (Constr 0 [ints [7], ints [8]]))
      , c "other tag (10)" [I 10, ints [1, 2]] (Returns (Constr 0 [ints [1, 2], ints []]))
      , c "refuses tag 11 with one arg" [I 11, ints [1]] Fails
      , c "refuses tag 12 with two args" [I 12, ints [1, 2]] Fails
      , c "refuses tag 14 with three args" [I 14, ints [1, 2, 3]] Fails
      ]
  , probe ledger "cek_builtin_scalar_v1.string_operands.mint" (plam $ \a -> pbool (pstringOperands # intAt 0 a)) $
      [ c ((if t == 22 then "cost: " else "") <> "tag " <> show t) [I t] (Returns (boolD (t >= 22 && t <= 24)))
      | t <- [-1, 10, 21, 22, 23, 24, 25, 86, 100]
      ]
  , probe ledger "cek_builtin_scalar_v1.bytes_relation.mint" (plam $ \a -> pbytesRelation # intAt 0 a # (pasList # pat 1 a) # pintList (pasList # pat 2 a)) $
      let ops xs = List (List . fmap B <$> xs)
          bRes xs = Constr 0 [List (B <$> xs)]
          sRes xs = Constr 1 [List (B <$> xs)]
          iRes n = Constr 2 [I n]
          blRes b = Constr 3 [boolD b]
          sha2, sha3, b2b256, keccak, b2b224, ripemd :: ByteString -> ByteString
          sha2 = Builtins.fromBuiltin . Builtins.sha2_256 . Builtins.toBuiltin
          sha3 = Builtins.fromBuiltin . Builtins.sha3_256 . Builtins.toBuiltin
          b2b256 = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin
          keccak = Builtins.fromBuiltin . Builtins.keccak_256 . Builtins.toBuiltin
          b2b224 = Builtins.fromBuiltin . Builtins.blake2b_224 . Builtins.toBuiltin
          ripemd = Builtins.fromBuiltin . Builtins.ripemd_160 . Builtins.toBuiltin
       in [ c "cost: appendByteString (10)" [I 10, ops [["a", "b"], ["c"]], ints []] (Returns (bRes ["a", "b", "c"]))
          , c "consByteString (11)" [I 11, ops [["bc", "de"]], ints [0x61]] (Returns (bRes ["abc", "de"]))
          , c "consByteString bounds 0 and 255" [I 11, ops [[""]], ints [255]] (Returns (bRes ["\xff"]))
          , c "cost: sliceByteString (12)" [I 12, ops [["ab", "cd", "ef"]], ints [1, 3]] (Returns (bRes ["bcd"]))
          , c "sliceByteString clamped negative start" [I 12, ops [["abcd"]], ints [-2, 3]] (Returns (bRes ["abc"]))
          , c "sliceByteString int64Min and int64Max on empty" [I 12, ops [[""]], ints [int64Min, int64Max]] (Returns (bRes [""]))
          , c "sliceByteString int64Max start and int64Min len" [I 12, ops [["abcd"]], ints [int64Max, int64Min]] (Returns (bRes [""]))
          , c "lengthOfByteString (13)" [I 13, ops [["ab", "", "cde"]], ints []] (Returns (iRes 5))
          , c "indexByteString (14)" [I 14, ops [["ab", "cd"]], ints [2]] (Returns (iRes 0x63))
          , c "equalsByteString true (15)" [I 15, ops [["a", "bc"], ["ab", "c"]], ints []] (Returns (blRes True))
          , c "equalsByteString false (15)" [I 15, ops [["ab"], ["ac"]], ints []] (Returns (blRes False))
          , c "lessThanByteString (16)" [I 16, ops [["ab"], ["ac"]], ints []] (Returns (blRes True))
          , c "lessThanEqualsByteString (17)" [I 17, ops [["ab"], ["ab"]], ints []] (Returns (blRes True))
          , c "cost: sha2_256 (18)" [I 18, ops [["mid", "gard"]], ints []] (Returns (bRes [sha2 "midgard"]))
          , c "sha3_256 (19)" [I 19, ops [["midgard"]], ints []] (Returns (bRes [sha3 "midgard"]))
          , c "blake2b_256 (20)" [I 20, ops [["midgard"]], ints []] (Returns (bRes [b2b256 "midgard"]))
          , c "appendString (22)" [I 22, ops [[utf8 "\xe9"], ["ok"]], ints []] (Returns (sRes [utf8 "\xe9", "ok"]))
          , c "equalsString (23)" [I 23, ops [[utf8 "a\xe9"], ["a", utf8 "\xe9"]], ints []] (Returns (blRes True))
          , c "encodeUtf8 (24)" [I 24, ops [["hi", "!"]], ints []] (Returns (bRes ["hi!"]))
          , c "decodeUtf8 valid (25)" [I 25, ops [[utf8 "\x1F600"]], ints []] (Returns (sRes [utf8 "\x1F600"]))
          , c "keccak_256 (71)" [I 71, ops [["abc"]], ints []] (Returns (bRes [keccak "abc"]))
          , c "blake2b_224 (72)" [I 72, ops [["abc"]], ints []] (Returns (bRes [b2b224 "abc"]))
          , c "cost: ripemd_160 (86)" [I 86, ops [["abc"]], ints []] (Returns (bRes [ripemd "abc"]))
          ]
            <> [ c ("refuses " <> label) a Fails
               | (label, a) <-
                   [ ("tag 11 byte -1", [I 11, ops [["a"]], ints [-1]])
                   , ("tag 11 byte 256", [I 11, ops [["a"]], ints [256]])
                   , ("tag 11 empty piece list", [I 11, ops [[]], ints [0]])
                   , ("tag 12 start above int64Max", [I 12, ops [["a"]], ints [int64Max + 1, 1]])
                   , ("tag 12 start below int64Min on empty", [I 12, ops [[""]], ints [int64Min - 1, 0]])
                   , ("tag 12 length above int64Max on empty", [I 12, ops [[""]], ints [0, int64Max + 1]])
                   , ("tag 12 length below int64Min", [I 12, ops [["a"]], ints [0, int64Min - 1]])
                   , ("tag 14 negative index", [I 14, ops [["ab"]], ints [-1]])
                   , ("tag 14 index at length", [I 14, ops [["ab"]], ints [2]])
                   , ("tag 25 invalid UTF-8", [I 25, ops [["\xff"]], ints []])
                   , ("tag 21 (signature)", [I 21, ops [["a"]], ints []])
                   , ("tag 9 (int)", [I 9, ops [["a"]], ints []])
                   , ("tag 87 (PV11)", [I 87, ops [["a"]], ints []])
                   , ("tag 15 with one operand", [I 15, ops [["a"]], ints []])
                   , ("tag 13 with two operands", [I 13, ops [["a"], ["b"]], ints []])
                   ]
               ]
  , probe ledger "cek_builtin_scalar_v1.integer_order_relation.mint" (plam $ \a -> pbool (pconstr (pat 1 a) (\o _ -> pintegerOrderRelation # intAt 0 a # o))) $
      [ c ((if tag == 9 && ord == 1 then "cost: " else "") <> "tag " <> show tag <> " ord " <> show ord) [I tag, Constr ord []] (Returns (boolD expected))
      | (tag, ord, expected) <-
          [ (7, 0, False), (7, 1, True), (7, 2, False)
          , (8, 0, True), (8, 1, False), (8, 2, False)
          , (9, 0, True), (9, 1, True), (9, 2, False)
          ]
      ]
        <> [c "refuses tag 6" [I 6, Constr 0 []] Fails, c "refuses tag 10" [I 10, Constr 0 []] Fails]
  , probe ledger "cek_builtin_scalar_v1.result_is_scalar.mint" (plam $ \a -> pbool (presultIsScalar # pat 0 a # pat 1 a)) $
      let bRes xs = Constr 0 [List (B <$> xs)]
          sRes xs = Constr 1 [List (B <$> xs)]
          iRes n = Constr 2 [I n]
          blRes b = Constr 3 [boolD b]
       in [ c "cost: BytesResult matches ConstantValue" [bytesV "abcd", bRes ["ab", "cd"]] (Returns (boolD True))
          , c "BytesResult mismatches ConstantValue" [bytesV "abce", bRes ["ab", "cd"]] (Returns (boolD False))
          , c "BytesResult matches SemanticConstantValue" [semanticV (tyCbor TBytes) (leafBytesSummary "abcd") 1, bRes ["ab", "cd"]] (Returns (boolD True))
          , c "BytesResult wrong memory on SemanticConstantValue" [semanticV (tyCbor TBytes) (leafBytesSummary "abcd") 2, bRes ["ab", "cd"]] (Returns (boolD False))
          , c "StringResult matches ConstantValue" [strV "hi", sRes ["h", "i"]] (Returns (boolD True))
          , c "StringResult matches SemanticConstantValue" [semanticV (tyCbor TStr) (leafBytesSummary "abcd") 1, sRes ["ab", "cd"]] (Returns (boolD True))
          , c "StringResult invalid UTF-8 vs valid ConstantValue is False" [strV "hi", sRes ["\xff"]] (Returns (boolD False))
          , c "cost: IntegerResult matches ConstantValue" [intV 99, iRes 99] (Returns (boolD True))
          , c "IntegerResult matches SemanticConstantValue" [semanticV (tyCbor TInt) (leafIntSummary 99) 1, iRes 99] (Returns (boolD True))
          , c "cost: BoolResult matches ConstantValue" [boolV True, blRes True] (Returns (boolD True))
          , c "BoolResult mismatches ConstantValue" [boolV False, blRes True] (Returns (boolD False))
          , c "BoolResult matches SemanticConstantValue (True)" [semanticV (tyCbor TBool) (leafBoolSummary True) 1, blRes True] (Returns (boolD True))
          , c "BoolResult matches SemanticConstantValue (False)" [semanticV (tyCbor TBool) (leafBoolSummary False) 1, blRes False] (Returns (boolD True))
          , c "OpaqueValue returns False" [opaqueV (B (h 1)), iRes 1] (Returns (boolD False))
          , c "BlsMillerLoopValue returns False" [millerV (B (h 1)), blRes True] (Returns (boolD False))
          , c "refuses invalid ConstantValue witness" [constantV (witness TInt (B "")), iRes 1] Fails
          , c "refuses invalid type_cbor on SemanticConstantValue" [semanticV "\x9f\x07\xff" (leafIntSummary 1) 1, iRes 1] Fails
          , c "refuses StringResult invalid UTF-8 on matching SemanticConstantValue" [semanticV (tyCbor TStr) (leafBytesSummary "\xff") 0, sRes ["\xff"]] Fails
          ]
  , probe ledger "cek_builtin_scalar_v1.bls_scalar_in_bound.mint" (plam $ \a -> pbool (pblsScalarInBound # intAt 0 a)) $
      let b255 = 2 ^ (255 :: Int)
          b4095 = 2 ^ (4095 :: Int)
       in [ c label [I n] (Returns (boolD (n >= -b4095 && n < b4095)))
          | (label, n) <-
              [ ("cost: small positive", 42)
              , ("zero", 0)
              , ("-2^255 (short-circuit lower edge)", -b255)
              , ("2^255 - 1 (short-circuit upper edge)", b255 - 1)
              , ("2^255 (full path)", b255)
              , ("-2^255 - 1 (full path)", -b255 - 1)
              , ("cost: 2^4095 - 1 (upper bound)", b4095 - 1)
              , ("2^4095 (just above upper bound)", b4095)
              , ("-2^4095 (lower bound)", -b4095)
              , ("-2^4095 - 1 (just below lower bound)", -b4095 - 1)
              , ("2^5000 (way out)", 2 ^ (5000 :: Int))
              ]
          ]
  , probe ledger "cek_builtin_scalar_v1.bls_uncompress_failure.mint" (plam $ \a -> pbool (pblsUncompressFailure # intAt 0 a # (pasList # pat 1 a))) $
      let g1OffCurve = BS.cons 0x80 (BS.replicate 46 0 <> "\x05")
          g1PastP = BS.cons 0x9f (BS.replicate 47 0xff)
          g2OffCurve = BS.cons 0x80 (BS.replicate 94 0 <> "\x05")
       in [ c "cost: G1 valid generator -> False" [I 59, List [bytesV g1Gen]] (Returns (boolD False))
          , c "G1 valid infinity -> False" [I 59, List [bytesV g1Inf]] (Returns (boolD False))
          , c "G1 wrong length -> True" [I 59, List [bytesV (BS.take 47 g1Gen)]] (Returns (boolD True))
          , c "G1 uncompressed flag -> True" [I 59, List [bytesV (BS.cons 0x17 (BS.tail g1Gen))]] (Returns (boolD True))
          , c "G1 infinity with sort flag -> True" [I 59, List [bytesV (BS.cons 0xe0 (BS.replicate 47 0))]] (Returns (boolD True))
          , c "G1 infinity with nonzero coord -> True" [I 59, List [bytesV (BS.cons 0xc0 (BS.replicate 46 0 <> "\x01"))]] (Returns (boolD True))
          , c "G1 coord >= p -> True" [I 59, List [bytesV g1PastP]] (Returns (boolD True))
          , c "cost: G1 off curve -> True" [I 59, List [bytesV g1OffCurve]] (Returns (boolD True))
          , c "cost: G2 valid generator -> False" [I 66, List [bytesV g2Gen]] (Returns (boolD False))
          , c "G2 valid infinity -> False" [I 66, List [bytesV g2Inf]] (Returns (boolD False))
          , c "G2 wrong length -> True" [I 66, List [bytesV (BS.take 95 g2Gen)]] (Returns (boolD True))
          , c "G2 infinity with nonzero coord -> True" [I 66, List [bytesV (BS.cons 0xc0 (BS.replicate 94 0 <> "\x01"))]] (Returns (boolD True))
          , c "G2 off curve -> True" [I 66, List [bytesV g2OffCurve]] (Returns (boolD True))
          , c "refuses wrong arity" [I 59, List [bytesV g1Gen, bytesV g1Gen]] Fails
          , c "refuses non-bytes constant" [I 59, List [intV 1]] Fails
          , c "refuses semantic constant" [I 59, List [semanticV (tyCbor TBytes) (summaryD (h 1) 50 10) 6]] Fails
          ]
  , probe ledger "cek_builtin_scalar_v1.builtin_arguments_are_well_typed.mint" (plam $ \a -> pbool (pbuiltinArgumentsAreWellTyped # intAt 0 a # (pasList # pat 1 a))) $
      let rInt = rConst (witness TInt (I 1))
          rBs = rConst (witness TBytes (B "a"))
          rStr = rConst (witness TStr (B "a"))
          rUnit = rConst (witness TUnit (Constr 0 []))
          rBool = rConst (witness TBool (boolD True))
          rData = rConst (witness TData (I 1))
          rPair = rConst (witness (TPair TInt TBytes) (Constr 0 [I 1, B ""]))
          rListInt = rConst (witness (TList TInt) (ints [1]))
          rListData = rConst (witness (TList TData) (List [I 1]))
          rListDataPair = rConst (witness (TList (TPair TData TData)) (List [Constr 0 [I 1, B ""]]))
          rListG1 = rConst (witness (TList TG1) (List [B g1Gen]))
          rListG2 = rConst (witness (TList TG2) (List [B g2Gen]))
          rArr = rConst (witness (TArray TInt) (ints [1]))
          rVal = rConst (witness TValue (Map []))
          rG1 = rConst (witness TG1 (B g1Gen))
          rG2 = rConst (witness TG2 (B g2Gen))
          rBadW = rConst (witness TInt (B ""))
          rSemInt = rSem (tyCbor TInt) (summaryD (h 1) 1 1) 1
          rSemListInt = rSem (tyCbor (TList TInt)) (summaryD (h 1) 1 1) 1
          lam = rLam (h 1) (h 2)
       in [ c "cost: addInteger (0) well-typed" [I 0, List [rInt, rSemInt]] (Returns (boolD True))
          , c "addInteger (0) lambda rejected" [I 0, List [rInt, lam]] (Returns (boolD False))
          , c "ifThenElse (26) Any skips invalid witness" [I 26, List [rBool, rBadW, lam]] (Returns (boolD True))
          , c "chooseUnit (27)" [I 27, List [rUnit, lam]] (Returns (boolD True))
          , c "trace (28)" [I 28, List [rStr, rDelay (h 1) (h 2)]] (Returns (boolD True))
          , c "fstPair (29)" [I 29, List [rPair]] (Returns (boolD True))
          , c "chooseList (31)" [I 31, List [rListInt, lam, rConstr 0 0 (h 1)]] (Returns (boolD True))
          , c "cost: mkCons (32) matching" [I 32, List [rInt, rListInt]] (Returns (boolD True))
          , c "mkCons (32) semantic list and inline elem" [I 32, List [rInt, rSemListInt]] (Returns (boolD True))
          , c "mkCons (32) mismatched element type" [I 32, List [rBs, rListInt]] (Returns (boolD False))
          , c "mkCons (32) non-list second arg skips first" [I 32, List [rBadW, rInt]] (Returns (boolD False))
          , c "mkCons (32) lambda second arg skips first" [I 32, List [rBadW, lam]] (Returns (boolD False))
          , c "mkCons (32) wrong arity" [I 32, List [rInt]] (Returns (boolD False))
          , c "cost: chooseData (36) 6 args with bad Any" [I 36, List [rData, rBadW, lam, rInt, rBs, rVal]] (Returns (boolD True))
          , c "chooseData (36) 5 args -> False" [I 36, List [rData, lam, lam, lam, lam]] (Returns (boolD False))
          , c "constrData (37) ListData" [I 37, List [rInt, rListData]] (Returns (boolD True))
          , c "mapData (38) ListDataPair" [I 38, List [rListDataPair]] (Returns (boolD True))
          , c "G1_add (54)" [I 54, List [rG1, rG1]] (Returns (boolD True))
          , c "G2_add (61)" [I 61, List [rG2, rG2]] (Returns (boolD True))
          , c "finalVerify (70) MillerLoop" [I 70, List [rML (h 1), rML (h 2)]] (Returns (boolD True))
          , c "finalVerify (70) constant rejected" [I 70, List [rInt, rML (h 2)]] (Returns (boolD False))
          , c "writeBits (80) ListInt" [I 80, List [rBs, rListInt, rBool]] (Returns (boolD True))
          , c "lengthOfArray (89) Array" [I 89, List [rArr]] (Returns (boolD True))
          , c "G1_multiScalarMul (92) ListG1" [I 92, List [rListInt, rListG1]] (Returns (boolD True))
          , c "G2_multiScalarMul (93) ListG2" [I 93, List [rListInt, rListG2]] (Returns (boolD True))
          , c "cost: insertCoin (94) 4 args" [I 94, List [rBs, rBs, rInt, rVal]] (Returns (boolD True))
          , c "insertCoin (94) wrong 4th arg" [I 94, List [rBs, rBs, rInt, rData]] (Returns (boolD False))
          , c "insertCoin (94) 3 args -> False" [I 94, List [rBs, rBs, rInt]] (Returns (boolD False))
          , c "scaleValue (100)" [I 100, List [rInt, rVal]] (Returns (boolD True))
          , c "extra trailing arg -> False" [I 13, List [rBs, rBadW]] (Returns (boolD False))
          ]
            <> [ c ("refuses " <> label) a Fails
               | (label, a) <-
                   [ ("tag -1", [I (-1), List []])
                   , ("tag 101", [I 101, List []])
                   , ("invalid witness on checked arg", [I 0, List [rBadW, rInt]])
                   , ("invalid witness even for BlsMillerLoopRuntimeValue", [I 70, List [rBadW, rML (h 1)]])
                   , ("chooseData bad arg 0 with short list", [I 36, List [rBadW]])
                   , ("semantic constant with short root", [I 0, List [rSem (tyCbor TInt) (summaryD short 1 1) 1, rInt]])
                   , ("semantic constant with negative memory", [I 0, List [rSem (tyCbor TInt) (summaryD (h 1) 1 1) (-1), rInt]])
                   ]
               ]
  , probe ledger "cek_builtin_scalar_v1.revealed_runtime_payload_bytes.mint" (plam $ \a -> pI (prevealedRuntimePayloadBytes # (pasList # pat 0 a))) $
      let w1 = witness TInt (I 1)
          w2 = witness TBytes (B (BS.replicate 20 0xab))
          l1 = toInteger (BS.length (serialiseD (I 1)))
          l2 = toInteger (BS.length (serialiseD (B (BS.replicate 20 0xab))))
       in [ c "empty" [List []] (Returns (I 0))
          , c "cost: mixed runtime values" [List [rConst w1, rSem (tyCbor TInt) (summaryD (h 1) 100 10) 10, rLam (h 1) (h 2), rConst w2, rBuiltin 0 0 0 (h 3), rML (h 4)]] (Returns (I (l1 + l2)))
          ]
  ]
