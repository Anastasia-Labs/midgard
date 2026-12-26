{- | The first slice of the CEK builtin kernel against its Aiken functions
(@cek_constant_v1@, @bls12_381_point_v1@, @cek_cost_v1@, @cek_proof_v1@ and
the foundations of @cek_builtin_v1@), through the probes of
@tests/fixtures/aiken-kernel-probes@, and against the Plutus implementation
("Kernels.Cek1.Oracle").

Fixed expectations come from the goldens of the Aiken unit tests, from the
model in "Kernels.Cek1.Model", or from the oracle; 'Agrees' is used only where
neither gives the value (a commitment over a semantic summary).
-}
module Kernels.Cek1 (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (unfoldr)
import Data.Text qualified as Text
import Data.Word (Word64, Word8)
import Kernels.Cek1.Model
import Kernels.Cek1.Oracle qualified as Oracle
import Midgard.Lib.Cek.Bls (fieldPrime, pg1PointIsInvalid, pg2PointIsInvalid)
import Midgard.Lib.Cek.Builtin
import Midgard.Lib.Cek.Constant
import Midgard.Lib.Cek.Cost
import Midgard.Lib.Cek.Proof
import Midgard.Lib.CekData (pintegerMemory)
import Midgard.Lib.Data (pat, pcaseList, pevaluated)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Scripts (compiled)
import Plutarch.Prelude
import PlutusCore qualified as PLC
import PlutusCore.Crypto.BLS12_381.G1 qualified as G1
import PlutusCore.Crypto.BLS12_381.G2 qualified as G2
import PlutusCore.Evaluation.Machine.CostingFun.Core
import PlutusLedgerApi.V3 (Data (B, Constr, I, List, Map))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Testing.Differential (Ledger, evaluated)
import Testing.Probe (ProbeCase (..), Want (..), probe)

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "cek kernel, first slice"
    [ testGroup "model and oracle" (modelChecks <> oracleChecks)
    , testGroup "cek_proof_v1" (proofProbes ledger)
    , testGroup "cek_constant_v1" (constantProbes ledger)
    , testGroup "bls12_381_point_v1" (blsProbes ledger)
    , testGroup "cek_cost_v1" (costProbes ledger)
    , testGroup "cek_builtin_v1" (builtinProbes ledger)
    ]

-- Port wrappers -------------------------------------------------------------------

bytesAt :: Integer -> Term s (PBuiltinList PData) -> Term s PByteString
bytesAt i xs = pasByteStr # pat i xs

intAt :: Integer -> Term s (PBuiltinList PData) -> Term s PInteger
intAt i xs = pasInt # pat i xs

pbool :: Term s PBool -> Term s PData
pbool b = pif b (pconstant (Constr 1 [])) (pconstant (Constr 0 []))

pints :: Term s (PBuiltinList PInteger) -> Term s PData
pints xs = plistData # ((pfix $ \self -> plam $ \l -> pcaseList l (pcon PNil) (\x rest -> pconsBuiltin # pI x # (self # rest))) # xs)

pintList :: Term s (PBuiltinList PData) -> Term s (PBuiltinList PInteger)
pintList xs = (pfix $ \self -> plam $ \l -> pcaseList l (pcon PNil) (\x rest -> pconsBuiltin # (pasInt # x) # (self # rest))) # xs

-- | A case named by its label, its arguments and what it wants.
c :: String -> [Data] -> Want -> ProbeCase
c name args want = ProbeCase {name, args, want}

-- Values ------------------------------------------------------------------------

h :: Int -> ByteString
h = BS.replicate 32 . fromIntegral

short, long :: ByteString
short = BS.replicate 31 0xaa
long = BS.replicate 33 0xaa

u32, u64 :: Integer
u32 = 2 ^ (32 :: Int) - 1
u64 = 2 ^ (64 :: Int) - 1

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

-- | The G1 and G2 generators, compressed.
g1Gen, g2Gen :: ByteString
g1Gen = hex "97f1d3a73197d7942695638c4fa9ac0fc3688c4f9774b905a14e3a3f171bac586c55e83ff97a1aeffb3af00adb22c6bb"
g2Gen = hex "93e02b6052719f607dacd3a088274f65596bd0d09920b61ab5da61bbdc7f5049334cf11213945d57e5ac7d055d042b7e024aa2b2f08f0a91260805272dc51051c6e47ad4fa403b02b4510b647ae3d1770bac0326a805bbefd48056c8c121bdb8"

-- | A deterministic stream of 64-bit words.
stream :: Word64 -> [Word64]
stream = unfoldr (\s -> let s' = s * 6364136223846793005 + 1442695040888963407 in Just (s', s'))

-- Model checks ------------------------------------------------------------------

modelChecks :: [TestTree]
modelChecks =
  [ testCase "the model reproduces the value and sequence goldens of cek-proof-v1.test.ak" $ do
      let emptyEnv = blake ("MidgardCekEnvironmentNodeV1" <> "\x81\x00")
      emptySeq @?= hex "8ab46e13655026ca6fe253b057ff678ebf9fa088097d6fa4c62276ba140f1743"
      valueHash ("\x83\x01" <> item (h 3) <> item emptyEnv) @?= hex "a103975a15b084afa3e69e3f71ff66b57d3ce83f992df1325d0958245d337941"
      expressionHash 0 (h 1) (h 2) @?= hex "6bd7d80222a87e5a09102534274099c501f82c5d898fe75f24fdc951c2fb3cc0"
      expressionHash 1 (h 1) (h 2) @?= hex "be5de65e45ff867ca8394e227ee30e4f8cfaee0d4cb1d2834fe1af943b806082"
      valueHash ("\x82\x05" <> item (expressionHash 0 (h 1) (h 2))) @?= hex "d93762ca25b0c585073f9e97f50873b76e13de1290182f6bb4744d29d9fb3fb7"
  , testCase "the integer memory goldens of cek-constant-v1.test.ak" $
      integerMemory <$> [-(2 ^ (64 :: Int)), -u64, -1, 0, u64, u64 + 1] @?= [2, 1, 1, 1, 1, 2]
  , testCase "the model's data memory is plutus-core's" $
      [dataMemory d | d <- sweepData] @?= [Oracle.memoryOf d | d <- sweepData]
  ]

-- Proof -------------------------------------------------------------------------

proofProbes :: Ledger -> [TestTree]
proofProbes ledger =
  [ probe ledger "cek_proof_v1.hash_constant_value.mint" (plam $ \a -> pB (phashConstantValue # bytesAt 0 a # bytesAt 1 a # intAt 2 a # bytesAt 3 a # intAt 4 a)) $
      [ c "cost: a constant value" (args (h 1) (h 2) 5 (h 3) 7) (Returns (B (constantHash (h 1) (h 2) 5 (h 3) 7)))
      , c "the widest length and memory" (args (h 1) (h 2) u64 (h 3) u64) (Returns (B (constantHash (h 1) (h 2) u64 (h 3) u64)))
      , c "zero length and memory" (args (h 1) (h 2) 0 (h 3) 0) (Returns (B (constantHash (h 1) (h 2) 0 (h 3) 0)))
      ]
        <> [c ("refuses " <> label) a Fails | (label, a) <- [("a short type root", args short (h 2) 5 (h 3) 7), ("a long payload root", args (h 1) long 5 (h 3) 7), ("a short semantic root", args (h 1) (h 2) 5 short 7), ("a negative length", args (h 1) (h 2) (-1) (h 3) 7), ("a length of 2^64", args (h 1) (h 2) (u64 + 1) (h 3) 7), ("a negative memory", args (h 1) (h 2) 5 (h 3) (-1)), ("a memory of 2^64", args (h 1) (h 2) 5 (h 3) (u64 + 1))]]
  , probe ledger "cek_proof_v1.hash_lambda_value.mint" (plam $ \a -> pB (phashLambdaValue # bytesAt 0 a # bytesAt 1 a)) (pairCases "\x83\x01")
  , probe ledger "cek_proof_v1.hash_delay_value.mint" (plam $ \a -> pB (phashDelayValue # bytesAt 0 a # bytesAt 1 a)) (pairCases "\x83\x02")
  , probe ledger "cek_proof_v1.hash_constr_value.mint" (plam $ \a -> pB (phashConstrValue # intAt 0 a # intAt 1 a # bytesAt 2 a)) $
      [ c ("cost: tag " <> show t <> ", count " <> show n) [I t, I n, B (h 4)] (Returns (B (valueHash ("\x84\x03" <> uint t <> uint n <> item (h 4)))))
      | (t, n) <- [(0, 0), (7, 3), (u64, u32)]
      ]
        <> [c ("refuses " <> label) a Fails | (label, a) <- [("a tag of 2^64", [I (u64 + 1), I 1, B (h 4)]), ("a negative tag", [I (-1), I 1, B (h 4)]), ("a count of 2^32", [I 0, I (u32 + 1), B (h 4)]), ("a negative count", [I 0, I (-1), B (h 4)]), ("a short root", [I 0, I 1, B short])]]
  , probe ledger "cek_proof_v1.hash_builtin_value.mint" (plam $ \a -> pB (phashBuiltinValue # intAt 0 a # intAt 1 a # intAt 2 a # bytesAt 3 a)) $
      [ c ("cost: tag " <> show t) [I t, I f, I n, B (h 5)] (Returns (B (valueHash ("\x85\x04" <> uint t <> uint f <> uint n <> item (h 5)))))
      | (t, f, n) <- [(0, 0, 0), (100, 2, 3), (28, u32, u32)]
      ]
        <> [c ("refuses " <> label) a Fails | (label, a) <- [("tag 101", [I 101, I 0, I 0, B (h 5)]), ("tag -1", [I (-1), I 0, I 0, B (h 5)]), ("forces of 2^32", [I 0, I (u32 + 1), I 0, B (h 5)]), ("a negative count", [I 0, I 0, I (-1), B (h 5)]), ("a long root", [I 0, I 0, I 0, B long])]]
  , probe ledger "cek_proof_v1.hash_bls_miller_loop_value.mint" (plam $ \a -> pB (phashBlsMillerLoopValue # bytesAt 0 a)) $
      [ c "cost: the golden of cek-proof-v1.test.ak" [B (expressionHash 0 (h 1) (h 2))] (Returns (B (hex "d93762ca25b0c585073f9e97f50873b76e13de1290182f6bb4744d29d9fb3fb7")))
      , c "refuses a short root" [B short] Fails
      , c "refuses an empty root" [B ""] Fails
      ]
  , probe ledger "cek_proof_v1.hash_bls_miller_loop_expression.mint" (plam $ \a -> pB (phashBlsMillerLoopExpression # bytesAt 0 a # bytesAt 1 a)) (expressionCases 0 "6bd7d80222a87e5a09102534274099c501f82c5d898fe75f24fdc951c2fb3cc0")
  , probe ledger "cek_proof_v1.hash_bls_multiply_expression.mint" (plam $ \a -> pB (phashBlsMultiplyExpression # bytesAt 0 a # bytesAt 1 a)) (expressionCases 1 "be5de65e45ff867ca8394e227ee30e4f8cfaee0d4cb1d2834fe1af943b806082")
  ]
  where
    args tr pr l sr m = [B tr, B pr, I l, B sr, I m]
    pairCases preimageHead =
      [ c "cost: two hashes" [B (h 3), B (h 4)] (Returns (B (valueHash (preimageHead <> item (h 3) <> item (h 4)))))
      , c "refuses a short body" [B short, B (h 4)] Fails
      , c "refuses a long environment" [B (h 3), B long] Fails
      ]
    expressionCases kind golden =
      [ c "cost: the golden of cek-proof-v1.test.ak" [B (h 1), B (h 2)] (Returns (B (hex golden)))
      , c "two other hashes" [B (h 7), B (h 9)] (Returns (B (expressionHash kind (h 7) (h 9))))
      , c "refuses a short first hash" [B short, B (h 2)] Fails
      , c "refuses a long second hash" [B (h 1), B long] Fails
      ]

-- Constants ---------------------------------------------------------------------

-- | Types at every tag and nesting, and the deepest that fits 64 bytes.
types :: [Ty]
types =
  leaves
    <> [TList TInt, TArray TBytes, TPair TInt TData, TList (TPair TStr (TArray TValue)), TPair (TList (TList TBool)) (TPair TG1 TG2), TArray (TPair TUnit TML)]
    <> [nest 61, nest 30]
  where
    nest :: Int -> Ty
    nest n = iterate TList TInt !! n

-- | A type by its CBOR, in hex.
tyLabel :: Ty -> String
tyLabel t = "type " <> concatMap (\w -> [digits !! (fromIntegral w `div` 16), digits !! (fromIntegral w `mod` 16)]) (BS.unpack (tyCbor t))
  where
    digits = "0123456789abcdef"

-- | Type CBOR that no type has.
badTypes :: [(String, ByteString)]
badTypes =
  [ ("tag 7", "\x9f\x07\xff")
  , ("tag 14", "\x9f\x0e\xff")
  , ("no tag", "\x9f\xff")
  , ("a definite list", "\x81\x00")
  , ("the empty list", "\x80")
  , ("two types", "\x9f\x00\x00\xff")
  , ("a list without its element", "\x9f\x05\xff")
  , ("a pair without its second", "\x9f\x06\x00\xff")
  , ("a two-byte head for 0", "\x9f\x18\x00\xff")
  , ("a tag of 24", "\x9f\x18\x18\xff")
  , ("no break", "\x9f\x00")
  , ("a byte after the break", "\x9f\x00\xff\x00")
  , ("65 bytes: 62 lists of an integer", BS.pack (0x9f : replicate 62 5 <> [0, 0xff]))
  , ("an integer", "\x00")
  , ("no 9f head", "\x00\x00\xff")
  , ("no ff break", "\x9f\x00\x00")
  , ("nothing", "")
  ]

-- | Payloads and the types they are of: every type, at its edges.
typed :: [(String, Ty, Data)]
typed =
  [ ("integer 0", TInt, I 0)
  , ("integer 2^64", TInt, I (u64 + 1))
  , ("integer -2^64 - 1", TInt, I (-u64 - 2))
  , ("integer 2^1000", TInt, I (2 ^ (1000 :: Int)))
  , ("empty bytes", TBytes, B "")
  , ("bytes of 65", TBytes, B (BS.replicate 65 7))
  , ("empty string", TStr, B "")
  , ("a string of four-byte characters", TStr, B (utf8 "\x1F600\x10FFFF"))
  , ("a string with a BOM and NUL", TStr, B (utf8 "\xFEFFa\0b"))
  , ("unit", TUnit, Constr 0 [])
  , ("false", TBool, Constr 0 [])
  , ("true", TBool, Constr 1 [])
  , ("an empty list", TList TInt, List [])
  , ("a list of integers", TList TInt, ints [1, 256, 2 ^ (64 :: Int)])
  , ("a list of strings", TList TStr, List [B "ab", B (utf8 "\xe9")])
  , ("a pair", TPair TInt TBytes, Constr 0 [I 1, B "\x02"])
  , ("a nested pair", TPair (TList TBool) (TPair TData TUnit), Constr 0 [List [Constr 1 []], Constr 0 [Map [], Constr 0 []]])
  , ("data", TData, Map [(I 1, List [B "\x00\x00"])])
  , ("constructor 2^64 - 1", TData, Constr u64 [])
  , ("a G1 point", TG1, B g1Gen)
  , ("a G2 point", TG2, B g2Gen)
  , ("an array", TArray TInt, ints [1, 1000, -5])
  , ("an empty array", TArray TStr, List [])
  , ("a value", TValue, valueD [("", [("", 1000000)]), (BS.replicate 28 0xaa, [("\x01", 5), ("\x01\x02", 2)])])
  , ("the empty value", TValue, Map [])
  ]

valueD :: [(ByteString, [(ByteString, Integer)])] -> Data
valueD ps = Map [(B k, Map [(B t, I q) | (t, q) <- ts]) | (k, ts) <- ps]

-- | Payloads of another type than they are paired with.
mistyped :: [(String, Ty, Data)]
mistyped =
  [ ("bytes as an integer", TInt, B "")
  , ("an integer as bytes", TBytes, I 0)
  , ("invalid UTF-8 as a string", TStr, B "\xff")
  , ("an overlong encoding as a string", TStr, B "\xc0\x80")
  , ("a surrogate as a string", TStr, B "\xed\xa0\x80")
  , ("past U+10FFFF as a string", TStr, B "\xf4\x90\x80\x80")
  , ("constructor 1 as unit", TUnit, Constr 1 [])
  , ("unit with a field", TUnit, Constr 0 [I 0])
  , ("constructor 2 as a boolean", TBool, Constr 2 [])
  , ("true with a field", TBool, Constr 1 [I 0])
  , ("a list holding bytes as integers", TList TInt, List [I 1, B ""])
  , ("a list of an integer then invalid UTF-8, as strings", TList TStr, List [I 1, B "\xff"])
  , ("a pair of three", TPair TInt TInt, Constr 0 [I 1, I 2, I 3])
  , ("a pair under constructor 1", TPair TInt TInt, Constr 1 [I 1, I 2])
  , ("a pair whose second mismatches", TPair TInt TInt, Constr 0 [I 1, B ""])
  , ("47 bytes as G1", TG1, B (BS.take 47 g1Gen))
  , ("97 bytes as G2", TG2, B (g2Gen <> "\x00"))
  , ("anything as a Miller-loop result", TML, B "")
  , ("a map as an array", TArray TInt, Map [])
  , ("a zero quantity as a value", TValue, valueD [("\x01", [("", 0)])])
  , ("an empty token map as a value", TValue, valueD [("\x01", [])])
  ]

-- | Value data: the goldens of cek-constant-v1.test.ak, and each edge.
values :: [(String, Data)]
values =
  [ ("the empty value", Map [])
  , ("32-byte keys", valueD [(longKey, [(longKey, 1)])])
  , ("the quantity bounds", valueD [("\x01", [("", 2 ^ (127 :: Int) - 1), ("\x00", -(2 ^ (127 :: Int)))])])
  , ("a proper prefix first", valueD [("\x01", [("", 1)]), ("\x01\x00", [("\xff", 1), ("\xff\x00", 1)])])
  , ("a 33-byte currency", valueD [("\xaa" <> longKey, one)])
  , ("a 33-byte token", valueD [("\x01", [("\xaa" <> longKey, 1)])])
  , ("2^127", valueD [("\x01", [("", 2 ^ (127 :: Int))])])
  , ("-2^127 - 1", valueD [("\x01", [("", -(2 ^ (127 :: Int)) - 1)])])
  , ("a zero quantity", valueD [("\x01", [("", 0)])])
  , ("an empty token map", valueD [("\x01", [])])
  , ("descending currencies", valueD [("\x02", one), ("\x01", one)])
  , ("a repeated currency", valueD [("\x01", one), ("\x01", [("\x01", 1)])])
  , ("a longer currency first", valueD [("\x01\x00", one), ("\x01", one)])
  , ("descending tokens", valueD [("\x01", [("\x02", 1), ("\x01", 1)])])
  , ("a repeated token", valueD [("\x01", [("\x01", 1), ("\x01", 2)])])
  , ("a list", List [])
  , ("an integer currency", Map [(I 1, Map [(B "", I 1)])])
  , ("a list of tokens", Map [(B "\x01", List [])])
  , ("bytes as a quantity", Map [(B "\x01", Map [(B "", B "\x01")])])
  , ("an integer token", Map [(B "\x01", Map [(I 0, I 1)])])
  ]
  where
    longKey = BS.replicate 32 0xaa
    one = [("", 1)]

-- | The constant root goldens of cek-constant-v1.test.ak, with their memory.
rootGoldens :: [(String, Data, String, Maybe Integer)]
rootGoldens =
  [ ("integer 41", rawWitness "\x9f\x00\xff" "\x18\x29", "35930512fad9db8f38585195d5363af8826bb2b002028fe85af5874a85ab305c", Nothing)
  , ("true", rawWitness "\x9f\x04\xff" "\xd8\x7a\x80", "b9d299a51cb8e6181262d67d07662451930d812d4d79348a86d64361f93a889d", Nothing)
  , ("a list [1, 2]", rawWitness "\x9f\x05\x00\xff" "\x9f\x01\x02\xff", "455063152b571b24bc7ba2e98d14120484eea1fe9a4b7210b639fb413f27f0ba", Nothing)
  , ("4,095 zero bytes", witness TBytes (B (BS.replicate 4095 0)), "f78cf598a2aed2565c1a92207133ec48937408d549b22f702e2803c1017d683e", Nothing)
  , ("8,800 zero bytes", witness TBytes (B (BS.replicate 8800 0)), "3e10cc18dcf520d7b952abdd0cd502bf1c7513c34c4fb810c700ea016194fb78", Nothing)
  , ("the PV 11 value", rawWitness "\x9f\x0d\xff" pv11Value, "927aa3834dec4fd50eeec6ae8276d3496c323129be9af04ba291809b0631d8bd", Just 3)
  , ("the empty value", rawWitness "\x9f\x0d\xff" "\xa0", "4a0ee6f6379d9f5a8aa40f228cc79a5594238830dedfb6bfea54973ed52c1eb8", Nothing)
  , ("an array", rawWitness "\x9f\x0c\x00\xff" (hex "9f011903e824ff"), "b806d66b21c3df91b6272fd7b367f8d4c07612f6fe73fa08187557b2fbeddcbb", Just 3)
  , ("data 1", dataW (I 1), "e057a14e2548433aa820c2162b36ac98168db657696f4a94fc20b450cc533a1b", Nothing)
  , ("data -1", dataW (I (-1)), "0c4d51014e8455817589ef43a949c3502f7acc38c36d8b3c6cdbee77d380ef9e", Nothing)
  , ("data constructor 0", dataW (Constr 0 []), "2fdea9c423cf4307f98d4a2c6079d1313105e5f7697b297e811d14345cdea3bb", Nothing)
  , ("data constructor 7", dataW (Constr 7 []), "ca0f5832b69d147c495db22b97da258a94e69268bea11bebb21b068e5e224472", Nothing)
  , ("integer 2^64 - 1", witness TInt (I u64), "ed8b58dfd83208feb6e15919daba8a5de3a148417c81d493ae44c1e59826c7df", Just 1)
  , ("integer 2^64", witness TInt (I (u64 + 1)), "724fb53b24c2cf2e428cbae76031acc1767339d955adad595b4d93b03e7997e5", Just 2)
  , ("integer -2^64", witness TInt (I (-u64 - 1)), "42b4cefc147377431ccf19107b8f37b9c4840bba6537711070a939a54db0b569", Just 2)
  , ("integer -2^64 - 1", witness TInt (I (-u64 - 2)), "9c1a0767bf83f43d66a797f0fbc5bcf92ab3da6fa2c15d2930b2794b9556f6cc", Just 2)
  , ("data 2^64 - 1", dataW (I u64), "181f91edb58cd6ea394f22951a30f7d732a367096bb66d6dc4cd97b38f13090b", Just 5)
  , ("data 2^64", dataW (I (u64 + 1)), "30f014bc9812674691ef17db74211c691c1aaa0038cda14ef8fda815a6b49a84", Just 6)
  , ("data -2^64", dataW (I (-u64 - 1)), "b78dd41a66dbf0e75f03f04f43e70105e40cefde9e7caecf886f238bdfcf6b95", Just 6)
  , ("data -2^64 - 1", dataW (I (-u64 - 2)), "8dc056c16783dd26bf027e257f2983d1e6a82831cacdad8950bb1c2d0cea4edd", Just 6)
  , ("constructor 127", dataW (Constr 127 []), "6b2b905a952b034a8d8c7fc30281f0dc48885a85582fae52c6776b2034be0717", Just 4)
  , ("constructor 128", dataW (Constr 128 []), "58ac7ef819e383417fc460b0ee8bba1acbfdad9a162c30adcfcc8a9f28ba2ea5", Just 4)
  , ("constructor 127 of 2^64 - 1", dataW (Constr 127 [I u64]), "b99649435247ce2e70c14c017ebde1026da780fb9364633967ea5ae624341d77", Just 9)
  , ("constructor 128 of 2^64", dataW (Constr 128 [I (u64 + 1)]), "db2030ae4a99c18f795583ab02da742c8295078cbd6628d676bc09ffbe18126d", Just 10)
  , ("empty bytes as data", dataW (B ""), "7d8fc47fe0106bf4067f0f776f6dbbf0c13c95e8c7e0ecf0c51390e25a313a1b", Just 5)
  , ("a list of empty bytes", dataW (List [B ""]), "4101754cf6a5ddecd24a6c34fa07ffbe84831bdcfe7f32450357b407732bad99", Just 9)
  , ("a list of two empty bytes", dataW (List [B "", B ""]), "4ea0620e6ebd9551ca6b4e878b15a3b79ff994ed141acfc8d45a7c4a25611127", Just 14)
  , ("constructor 1 of empty bytes", dataW (Constr 1 [B ""]), "52b6dbd7388a7127eaf8d8642346903ed308a293bbad5995b2b390bb02a0737d", Just 9)
  , ("a map to empty bytes", dataW (Map [(I 0, B "")]), "acc70e559a6bd37b416cacee1edc031d20ec3afeb086293f521c02d809f28037", Just 14)
  , ("a map of empty bytes", dataW (Map [(B "", B "")]), "3bf83bc59fcdec011df7bbc526461f1e9cbfe216311f500f74570aef9232f932", Just 14)
  , ("a map of six bytes to empty", dataW (Map [(B (hex "c84797cfa721"), B "")]), "cc9f5c6c2c7158543d0a7ca7c587a097d1249065b71bb4d53fe473d8b94bbacd", Just 14)
  , ("a map with a repeated key", dataW (Map [(B (hex "8d3ed5d7"), I 2), (B (hex "8d3ed5d7"), B "")]), "a37677e60441f8a71e7c3f976ebda7a9b26c6cee8132167754e538b918e0c403", Just 24)
  , ("empty bytes then 0", dataW (List [B "", I 0]), "5e36a939ee38e0f8b480a371c386bbd6649c318ec34c461ba2204825e90d8d6d", Just 14)
  ]
  where
    dataW = witness TData

pv11Value :: ByteString
pv11Value = hex "a240a1401a000f4240581caaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa241010542010222"

-- | Payload CBOR: the decoding goldens of cek-constant-v1.test.ak and other edges.
payloads :: [(String, ByteString)]
payloads =
  [ ("empty bytes", "\x40")
  , ("5800, a long head for empty bytes", "\x58\x00")
  , ("41, one byte past the end", "\x41")
  , ("8141, a list claiming one byte past the end", "\x81\x41")
  , ("the largest unsigned head", hex "1bffffffffffffffff")
  , ("the smallest positive bignum", hex "c249010000000000000000")
  , ("the largest negative head", hex "3bffffffffffffffff")
  , ("the smallest negative bignum", hex "c349010000000000000000")
  , ("constructor 127", hex "d9057880")
  , ("constructor 128", hex "d86682188080")
  , ("a long tag 2 head", hex "d80249010000000000000000")
  , ("a long tag 3 head", hex "d80349010000000000000000")
  , ("tag 102 with a negative index", hex "d866822080")
  , ("tag 102 with a bignum index", hex "d86682c2410180")
  , ("c24101, a bignum 1", hex "c24101")
  , ("1801, a long head for 1", hex "1801")
  , ("c34100, a bignum -1", hex "c34100")
  , ("tag 102 for constructor 0", hex "d866820080")
  , ("a padded bignum 2^64", hex "c24a00010000000000000000")
  , ("the empty value", "\xa0")
  , ("a list ending in empty bytes", "\x9f\x40\xff")
  , ("a map to empty bytes", "\xa1\x00\x40")
  , ("trailing bytes", "\x00\x00")
  , ("nothing", "")
  , ("a text string", "\x61\x61")
  , ("2^71456 - 1, 9,215 bytes", serialiseD (I (2 ^ (71456 :: Int) - 1)))
  , ("-2^71456, 9,215 bytes", serialiseD (I (-(2 ^ (71456 :: Int)))))
  , ("2^71456, 9,216 bytes", serialiseD (I (2 ^ (71456 :: Int))))
  , ("constructor 2^64 - 1", serialiseD (Constr u64 []))
  ]

constantProbes :: Ledger -> [TestTree]
constantProbes ledger =
  [ probe ledger "cek_constant_v1.decode_constant_type.mint" (plam $ \a -> pdecodeConstantType # bytesAt 0 a) $
      [c ((if t `elem` [TInt, TList (TPair TStr (TArray TValue)), last types] then "cost: " else "") <> tyLabel t) [B (tyCbor t)] (Returns (tyD t)) | t <- types]
        <> [c ("refuses " <> label) [B b] Fails | (label, b) <- badTypes]
  , probe ledger "cek_constant_v1.constant_type_is_known.mint" (plam $ \a -> pbool (pconstantTypeIsKnown # bytesAt 0 a)) $
      [c ("cost: " <> tyLabel t) [B (tyCbor t)] (Returns (boolD True)) | t <- [TInt, TList (TPair TStr (TArray TValue))]]
        <> [c ("refuses " <> label) [B b] Fails | (label, b) <- badTypes]
  , probe ledger "cek_constant_v1.decode_constant_payload.mint" (plam $ \a -> pdecodeConstantPayload # bytesAt 0 a) $
      [ c ((if label `elem` costed then "cost: " else "") <> label) [B b] (maybe Fails Returns (Oracle.ledgerPayload b))
      | (label, b) <- payloads
      ]
  , probe ledger "cek_constant_v1.value_data_is_canonical.mint" (plam $ \a -> pbool (pvalueDataIsCanonical # pat 0 a)) $
      [c ((if label == "the quantity bounds" then "cost: " else "") <> label) [d] (Returns (boolD (valueCanonical d))) | (label, d) <- values]
  , probe ledger "cek_constant_v1.decode_constant_witness.mint" (plam $ \a -> pdecodeConstantWitness (pat 0 a) (\t p -> pconstrData t p)) $
      [c ((if label == "a pair" then "cost: " else "") <> label) [witness t d] (Returns (Constr 0 [tyD t, d])) | (label, t, d) <- typed]
        <> [c ("refuses " <> label) [witness t d] Fails | (label, t, d) <- mistyped]
        <> [c "refuses a type of tag 7" [rawWitness "\x9f\x07\xff" "\x00"] Fails, c "refuses a noncanonical payload" [rawWitness "\x9f\x00\xff" "\x19\x00\x17"] Fails]
  , probe ledger "cek_constant_v1.witness_payload.mint" (plam $ \a -> pdecodeConstantWitness (pat 0 a) (\_ p -> p)) $
      [ c "cost: a pair, the payload read alone" [witness (TPair TInt TBytes) (Constr 0 [I 1, B "\x02"])] (Returns (Constr 0 [I 1, B "\x02"]))
      , c "refuses a type of tag 7, which the payload does not read" [rawWitness "\x9f\x07\xff" "\x00"] Fails
      , c "refuses a payload of another type" [witness TBool (I 1)] Fails
      ]
  , probe ledger "cek_constant_v1.constant_root.mint" (plam $ \a -> pB (pconstantRoot # pat 0 a)) $
      [c ((if label `elem` ["integer 41", "a list [1, 2]", "8,800 zero bytes"] then "cost: " else "") <> label) [w] (Returns (B (hex r))) | (label, w, r, _) <- rootGoldens]
        <> [c label [witness t d] Succeeds | (label, t, d) <- typed]
        <> [c ("sweep " <> show k) [witness TData d] Succeeds | (k, d) <- zip [0 :: Int ..] sweepData]
        <> [ c "refuses the noncanonical payload 190017" [rawWitness "\x9f\x00\xff" "\x19\x00\x17"] Fails
           , c "refuses a payload over 9,215 bytes" [witness TBytes (B (BS.replicate 9216 0))] Fails
           , c "refuses the spelling c24101 of data 1" [rawWitness "\x9f\x08\xff" (hex "c24101")] Fails
           , c "refuses the spelling d866820780 of constructor 7" [rawWitness "\x9f\x08\xff" (hex "d866820780")] Fails
           , c "refuses a mistyped payload" [witness TInt (B "")] Fails
           ]
  , probe ledger "cek_constant_v1.semantic_constant_root.mint" (plam $ \a -> pB (psemanticConstantRoot # bytesAt 0 a # pat 1 a # intAt 2 a)) $
      [ c "cost: a data constant" [B (tyCbor TData), summaryD (h 6) 12 9, I 9] (Returns (B (constantHash (chunkHash (tyCbor TData)) (h 6) 12 (h 6) 9)))
      , c "a list type, zero lengths" [B (tyCbor (TList TInt)), summaryD (h 6) 0 0, I 0] (Returns (B (constantHash (chunkHash (tyCbor (TList TInt))) (h 6) 0 (h 6) 0)))
      , c "the widest length and memory" [B (tyCbor TBytes), summaryD (h 6) u64 u64, I u64] (Returns (B (constantHash (chunkHash (tyCbor TBytes)) (h 6) u64 (h 6) u64)))
      , c "a summary memory of 2^64, not hashed" [B (tyCbor TBytes), summaryD (h 6) 1 (u64 + 1), I 1] (Returns (B (constantHash (chunkHash (tyCbor TBytes)) (h 6) 1 (h 6) 1)))
      ]
        <> [ c ("refuses " <> label) a Fails
           | (label, a) <- [("an unknown type", [B "\x9f\x07\xff", summaryD (h 6) 1 1, I 1]), ("a 65-byte type", [B (BS.pack (0x9f : replicate 62 5 <> [0, 0xff])), summaryD (h 6) 1 1, I 1]), ("a short root", [B (tyCbor TData), summaryD short 1 1, I 1]), ("a negative length", [B (tyCbor TData), summaryD (h 6) (-1) 1, I 1]), ("a length of 2^64", [B (tyCbor TData), summaryD (h 6) (u64 + 1) 1, I 1]), ("a negative summary memory", [B (tyCbor TData), summaryD (h 6) 1 (-1), I 1]), ("a negative memory", [B (tyCbor TData), summaryD (h 6) 1 1, I (-1)]), ("a memory of 2^64", [B (tyCbor TData), summaryD (h 6) 1 1, I (u64 + 1)])]
           ]
  , probe ledger "cek_constant_v1.constant_type.mint" (plam $ \a -> pconstantType # pat 0 a) $
      [c ((if label == "a nested pair" then "cost: " else "") <> label) [witness t d] (Returns (tyD t)) | (label, t, d) <- typed]
        <> [c ("refuses " <> label) [witness t d] Fails | (label, t, d) <- take 6 mistyped]
  , probe ledger "cek_constant_v1.constant_payload.mint" (plam $ \a -> pconstantPayload # pat 0 a) $
      [c ((if label == "a list of integers" then "cost: " else "") <> label) [witness t d] (Returns d) | (label, t, d) <- typed]
        <> [c ("refuses " <> label) [witness t d] Fails | (label, t, d) <- drop 6 mistyped]
  , probe ledger "cek_constant_v1.integer_memory_size.mint" (plam $ \a -> pI (pintegerMemory # intAt 0 a)) $
      [c ((if n == u64 + 1 then "cost: " else "") <> "integer " <> show n) [I n] (Returns (I (integerMemory n))) | n <- [-(2 ^ (64 :: Int)), -u64, -1, 0, u64, u64 + 1, 2 ^ (128 :: Int), -(2 ^ (128 :: Int)) - 1]]
  , probe ledger "cek_constant_v1.bytearray_memory_size.mint" (plam $ \a -> pI (pbytearrayMemorySize # bytesAt 0 a)) $
      [c ((if n == 9 then "cost: " else "") <> "bytes of " <> show n) [B (BS.replicate n 1)] (Returns (I (bytesMemory (toInteger n)))) | n <- [0, 1, 8, 9, 16, 17, 4096]]
  , probe ledger "cek_constant_v1.string_memory_size.mint" (plam $ \a -> pI (pstringMemorySize # bytesAt 0 a)) $
      [c ((if n == 5 then "cost: " else "") <> "bytes of " <> show n) [B (BS.replicate n 0x61)] (Returns (I (toInteger n `div` 4))) | n <- [0, 3, 4, 5, 8]]
  , probe ledger "cek_constant_v1.data_memory_size.mint" (plam $ \a -> pI (pdataMemorySize # pat 0 a)) $
      c "cost: the golden of cek-constant-v1.test.ak" [Map [(I 1, List [B "\x00\x00"])]] (Returns (I 18))
        : [c ("sweep " <> show k) [d] (Returns (I (dataMemory d))) | (k, d) <- zip [0 :: Int ..] sweepData]
  , probe ledger "cek_constant_v1.semantic_memory_size.mint" (plam $ \a -> pI (psemanticMemorySize # pat 0 a # pat 1 a)) $
      [c ((if label == "a nested pair" then "cost: " else "") <> label) [tyD t, d] (Returns (I (semMemory t d))) | (label, t, d) <- typed]
        <> [ c "does not read a unit's payload" [tyD TUnit, I 5] (Returns (I 1))
           , c "does not read a G1 payload" [tyD TG1, B ""] (Returns (I 18))
           , c "does not read a string's UTF-8" [tyD TStr, B "\xff\xff\xff\xff"] (Returns (I 1))
           , c "refuses bytes as an integer" [tyD TInt, B ""] Fails
           , c "refuses a pair of three" [tyD (TPair TInt TInt), Constr 0 [I 1, I 2, I 3]] Fails
           , c "refuses a pair under constructor 1" [tyD (TPair TInt TInt), Constr 1 [I 1, I 2]] Fails
           , c "refuses a value whose tokens are a list" [tyD TValue, Map [(B "", List [])]] Fails
           ]
  , probe ledger "cek_constant_v1.constant_payload_memory_size.mint" (plam $ \a -> pI (pconstantPayloadMemorySize # pat 0 a # pat 1 a)) $
      [c ((if label == "a value" then "cost: " else "") <> label) [tyD t, d] (Returns (I (semMemory t d))) | (label, t, d) <- typed]
        <> [c ("refuses " <> label) [tyD t, d] Fails | (label, t, d) <- mistyped]
  , probe ledger "cek_constant_v1.constant_memory_size.mint" (plam $ \a -> pI (pconstantMemorySize # pat 0 a)) $
      [ c "cost: the list golden of cek-constant-v1.test.ak" [rawWitness "\x9f\x05\x00\xff" "\x9f\x01\x19\x01\x00\xff"] (Returns (I 2))
      ]
        <> [c label [w] (Returns (I m)) | (label, w, _, Just m) <- rootGoldens]
        <> [c label [witness t d] (Returns (I (semMemory t d))) | (label, t, d) <- typed]
        <> [c ("refuses " <> label) [witness t d] Fails | (label, t, d) <- take 4 mistyped]
  ]
  where
    costed = ["empty bytes", "constructor 128", "the empty value", "2^71456 - 1, 9,215 bytes"]
    pconstrData t p = pforgetData (pconstrBuiltin # 0 # (pconsBuiltin # t # (pconsBuiltin # p # pcon PNil)))

-- | A deterministic sweep of generated Data within the ledger's decoder.
sweepData :: [Data]
sweepData = take 60 (go (stream 0xc0ffee))
  where
    go ws = let (d, rest) = value 3 ws in d : go rest
    value :: Int -> [Word64] -> (Data, [Word64])
    value depth (w : ws) = case w `mod` (if depth == 0 then 2 else 5) of
      0 -> (I (pick ws [0, -1, 23, -25, 255, 65536, u64, u64 + 1, -u64 - 2, 2 ^ (300 :: Int)]), drop 1 ws)
      1 -> (B (BS.replicate (fromInteger (pick ws [0, 1, 31, 64, 65, 200])) (fromIntegral w)), drop 1 ws)
      2 -> let (fs, rest) = many (depth - 1) ws in (Constr (pick rest [0, 6, 7, 127, 128, 1400, 2 ^ (32 :: Int), u64]) fs, drop 1 rest)
      3 -> let (xs, rest) = many (depth - 1) ws in (List xs, rest)
      _ -> let (ks, rest) = many (depth - 1) ws; (vs, rest') = manyN (length ks) (depth - 1) rest in (Map (zip ks vs), rest')
    value _ [] = error "finite stream"
    many depth (w : ws) = manyN (fromIntegral (w `mod` 4)) depth ws
    many _ [] = error "finite stream"
    manyN :: Int -> Int -> [Word64] -> ([Data], [Word64])
    manyN 0 _ ws = ([], ws)
    manyN k depth ws = let (x, ws') = value depth ws; (xs, ws'') = manyN (k - 1) depth ws' in (x : xs, ws'')
    pick (w : _) xs = xs !! fromIntegral (w `mod` fromIntegral (length xs))
    pick [] _ = error "finite stream"

-- BLS ---------------------------------------------------------------------------

-- | An x coordinate as a big-endian 48-byte string with the compression flag and a sign.
g1Encoding :: Bool -> Integer -> ByteString
g1Encoding sign x = BS.pack (zipWith (+) (flags sign : replicate 47 0) (be48 x))

g2Encoding :: Bool -> Integer -> Integer -> ByteString
g2Encoding sign x0 x1 = g1Encoding sign x1 <> BS.pack (be48 x0)

flags :: Bool -> Word8
flags sign = 0x80 + (if sign then 0x20 else 0)

be48 :: Integer -> [Word8]
be48 n = [fromInteger (n `div` (256 ^ k) `mod` 256) | k <- reverse [0 .. 47 :: Int]]

-- | The x coordinate of a compressed G1 encoding.
xOf :: ByteString -> Integer
xOf b = foldl (\a w -> a * 256 + toInteger w) 0 (BS.unpack (BS.cons (BS.head b `mod` 32) (BS.tail b)))

-- | G1 x coordinates: the generator's multiples, the Aiken tests' points, small values, a sweep.
g1Xs :: [(String, Integer)]
g1Xs =
  [("[" <> show k <> "]G", xOf (G1.compress (G1.scalarMul k g1G))) | k <- [1, 2, 3, 7, 1000003]]
    <> [ ("the Aiken test's multiple", xOf (hex "af95b8218cbee2f4fa48e6b6f1df4e8ee46fee73c270dba395dad523d10c9b35295ccfc92cf0a9db8a065e16dafbfaad"))
       , ("the Aiken test's outside point", xOf (hex "8a2b9fbe12d0fd644c1e951c5983f40ca78f18e62b3b55a1d8e62cddba3d8a3736719efc37f870af7f436c2671752974"))
       , ("an off-curve x whose candidate squares to -rhs", xOf (hex "95d698989e1fd767158b3be455ee17250ba1f0268a36a4a772132d47564c89399d3d20e54cc850d1e3be2cfd2588afd8"))
       ]
    <> [("x = " <> show x, x) | x <- [0, 1, 2, 3, 4, 5, fieldPrime - 1]]
    <> [("sweep " <> show k, toInteger w * 2 ^ (300 :: Int) + toInteger k) | (k, w) <- zip [0 :: Int ..] (take 12 (stream 0xb15))]

-- | G2 x coordinates (c0, c1).
g2Xs :: [(String, Integer, Integer)]
g2Xs =
  [("[" <> show k <> "]G", x0, x1) | k <- [1, 2, 5, 65537], let (x0, x1) = g2X (G2.compress (G2.scalarMul k g2G))]
    <> [ ("x = (1, 0)", 1, 0)
       , ("x = (2, 0)", 2, 0)
       , ("x = (0, 0)", 0, 0)
       , ("the Aiken test's off-twist point", fst (g2X off), snd (g2X off))
       , ("the Aiken test's outside point", fst (g2X outside), snd (g2X outside))
       , ("y squared in Fp", fst (g2X fp), snd (g2X fp))
       , ("y squared in Fp u", fst (g2X fpu), snd (g2X fpu))
       ]
    <> [("sweep " <> show k, toInteger a * 2 ^ (200 :: Int), toInteger b * 2 ^ (190 :: Int) + 3) | (k, (a, b)) <- zip [0 :: Int ..] (pairs (take 16 (stream 0x92)))]
  where
    g2X b = (foldl (\a w -> a * 256 + toInteger w) 0 (BS.unpack (BS.drop 48 b)), xOf (BS.take 48 b))
    off = hex "8b55de6ec1c1b9c65236f5282637f7e67bf524d7e4187af733ef92700eeb1086f4549c5049937408f31ba2e532c0bd501587ca03a248d9ad945e56a3e3ef50f225a92648ed8a647d159479e20ff13c8ed21188535039c8fec81090af5bef34c3"
    outside = hex "937f9ebde4497e13a660d4e184d974218b21d18c9d578ab770360ad3fe41a4217e4ac78c554e05bfd2fc02336b84d90505974a366247ac98e953e9afec7f10dd12080a46e6f7dede942d6265721ee3c807009433d1bc69bf82d69569713244a7"
    fp = hex "8000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000020e31aad2f4b199f7f87e6433692648312e55a89b142b798084e1ac133c07736855bf683690d5fa5f87e90a1b49384db0"
    fpu = hex "800000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000013012ee46c892815c3ee133c0eb6ce1708f7aced12c82cb0a7404ad8ce28e77111a8fe9d10df4f22446c901e8f26165e6a"
    pairs (a : b : rest) = (a, b) : pairs rest
    pairs _ = []

blsProbes :: Ledger -> [TestTree]
blsProbes ledger =
  [ probe ledger "bls12_381_point_v1.field_prime.mint" (plam $ \_ -> pI (pconstant fieldPrime)) [c "cost: the prime" [] (Returns (I fieldPrime))]
  , probe ledger "bls12_381_point_v1.g1_point_is_invalid.mint" (plam $ \a -> pbool (pg1PointIsInvalid # intAt 0 a)) $
      [c ((if label == "[1]G" || label == "x = 1" then "cost: " else "") <> label) [I x] (Returns (boolD (Oracle.g1Invalid (g1Encoding False x)))) | (label, x) <- g1Xs]
        <> [c "x = p + 4: the header check (K142) refuses x >= p first" [I (fieldPrime + 4)] (Returns (boolD True)), c "x = -1" [I (-1)] (Returns (boolD True))]
  , probe ledger "bls12_381_point_v1.g2_point_is_invalid.mint" (plam $ \a -> pbool (pg2PointIsInvalid # intAt 0 a # intAt 1 a)) $
      [c ((if label == "[1]G" || label == "x = (1, 0)" then "cost: " else "") <> label) [I x0, I x1] (Returns (boolD (Oracle.g2Invalid (g2Encoding False x0 x1)))) | (label, x0, x1) <- g2Xs]
  ]

-- Cost --------------------------------------------------------------------------

costProbes :: Ledger -> [TestTree]
costProbes ledger =
  [ probe ledger "cek_cost_v1.division_budget.mint" (plam $ \a -> pdivisionBudget (intAt 0 a) (pintList (pasList # pat 1 a)) (\cpu mem -> pconstrBuiltinData [pI cpu, pI mem])) $
      [ c "cost: divideInteger [2, 10], the golden" [I 3, ints [2, 10]] (Returns (budgetD (176273, 1)))
      , c "modInteger [2, 10], the golden" [I 6, ints [2, 10]] (Returns (budgetD (176273, 10)))
      , c "quotientInteger [2, 10], the golden" [I 4, ints [2, 10]] (Returns (budgetD (85848, 1)))
      ]
        <> [ c (show fun <> " " <> show [x, y]) [I tag, ints [x, y]] (Returns (budgetD (Oracle.costAt fun [x, y])))
           | (tag, fun) <- divisions
           , (x, y) <- sizeGrid
           ]
        <> [ c ("refuses " <> label) a Fails
           | (label, a) <- [("tag 2", [I 2, ints [1, 1]]), ("tag 7", [I 7, ints [1, 1]]), ("one size", [I 3, ints [1]]), ("three sizes", [I 3, ints [1, 1, 1]]), ("a negative size", [I 3, ints [-1, 2]]), ("a negative size among three", [I 3, ints [1, 1, -1]])]
           ]
  ]
  where
    budgetD (cpu, mem) = Constr 0 [I cpu, I mem]
    pconstrBuiltinData fs = pforgetData (pconstrBuiltin # 0 # foldr (\x xs -> pconsBuiltin # x # xs) (pcon PNil) fs)

divisions :: [(Integer, PLC.DefaultFun)]
divisions = [(3, PLC.DivideInteger), (4, PLC.QuotientInteger), (5, PLC.RemainderInteger), (6, PLC.ModInteger)]

-- | Sizes on, above and below the diagonal, where the quadratic's minimum binds, and wide.
sizeGrid :: [(Integer, Integer)]
sizeGrid = [(0, 0), (1, 1), (1, 2), (2, 1), (4096, 1), (1, 4096), (300, 299), (299, 300), (7, 4000), (1152, 1152), (3, 30)]

-- Builtin -------------------------------------------------------------------------

builtinProbes :: Ledger -> [TestTree]
builtinProbes ledger =
  [ probe ledger "cek_builtin_v1.arguments_root.mint" (plam $ \a -> pargumentsRoot # (pasList # pat 0 a) # plam (\r n -> pconstrD [pB r, pI n])) $
      [ c "no argument" [List []] (Returns (rootD emptySeq 0))
      , c "cost: an opaque root and a Miller-loop value" [List [opaqueV (B (h 1)), millerV (B (h 2))]] (Returns (rootD (seqHash (mlHash (h 2)) (seqHash (h 1) emptySeq 1) 2) 2))
      , c "cost: two integers" [List [intV 41, intV 1]] Succeeds
      , c "a semantic constant" [List [semanticV (tyCbor TData) (summaryD (h 6) 12 9) 9]] (Returns (rootD (seqHash (constantHash (chunkHash (tyCbor TData)) (h 6) 12 (h 6) 9) emptySeq 1) 1))
      , c "every kind" [List [intV 0, semanticV (tyCbor TBytes) (summaryD (h 6) 1 1) 1, opaqueV (B (h 3)), millerV (B (h 4))]] Succeeds
      , c "refuses a short opaque root" [List [opaqueV (B short)]] Fails
      , c "refuses a long Miller-loop root" [List [millerV (B long)]] Fails
      , c "refuses a semantic constant of an unknown type" [List [semanticV "\x9f\x07\xff" (summaryD (h 6) 1 1) 1]] Fails
      , c "refuses a mistyped constant after a good one" [List [intV 1, constantV (witness TInt (B ""))]] Fails
      ]
  , probe ledger "cek_builtin_v1.runtime_arguments_root.mint" (plam $ \a -> pruntimeArgumentsRoot # (pasList # pat 0 a) # plam (\r n -> pconstrD [pB r, pI n])) $
      [ c "no argument" [List []] (Returns (rootD emptySeq 0))
      , c "cost: a lambda and a delay" [List [Constr 2 [B (h 1), B (h 2)], Constr 3 [B (h 3), B (h 4)]]] (Returns (rootD (seqHash (valueHash ("\x83\x02" <> item (h 3) <> item (h 4))) (seqHash (valueHash ("\x83\x01" <> item (h 1) <> item (h 2))) emptySeq 1) 2) 2))
      , c "a constr and a builtin" [List [Constr 4 [I 7, I 2, B (h 5)], Constr 5 [I 100, I 1, I 2, B (h 6)]]] (Returns (rootD (seqHash (valueHash ("\x85\x04" <> uint 100 <> uint 1 <> uint 2 <> item (h 6))) (seqHash (valueHash ("\x84\x03" <> uint 7 <> uint 2 <> item (h 5))) emptySeq 1) 2) 2))
      , c "a Miller-loop value" [List [Constr 6 [B (h 2)]]] (Returns (rootD (seqHash (mlHash (h 2)) emptySeq 1) 1))
      , c "constants" [List [Constr 0 [witness TInt (I 5)], Constr 1 [B (tyCbor TData), summaryD (h 6) 12 9, I 9]]] Succeeds
      , c "refuses builtin tag 101" [List [Constr 5 [I 101, I 0, I 0, B (h 6)]]] Fails
      , c "refuses builtin tag -1" [List [Constr 5 [I (-1), I 0, I 0, B (h 6)]]] Fails
      , c "refuses a constr count of 2^32" [List [Constr 4 [I 0, I (u32 + 1), B (h 5)]]] Fails
      , c "refuses a short lambda body" [List [Constr 2 [B short, B (h 2)]]] Fails
      , c "refuses a long delay environment" [List [Constr 3 [B (h 3), B long]]] Fails
      ]
  , probe ledger "cek_builtin_v1.value_memory_size.mint" (plam $ \a -> pI (pvalueMemorySize # pat 0 a)) $
      [c ((if label == "a list of integers" then "cost: " else "") <> label) [constantV (witness t d)] (Returns (I (semMemory t d))) | (label, t, d) <- typed]
        <> [ c "a semantic constant" [semanticV (tyCbor TData) (summaryD (h 6) 12 9) 7] (Returns (I 7))
           , c "a semantic constant of zeros" [semanticV (tyCbor TData) (summaryD (h 6) 0 0) 0] (Returns (I 0))
           , c "a Miller-loop value" [millerV (B (h 2))] (Returns (I 72))
           , c "refuses an opaque value" [opaqueV (B (h 2))] Fails
           , c "refuses a short Miller-loop root" [millerV (B short)] Fails
           , c "refuses a semantic constant of an unknown type" [semanticV "\x9f\x0e\xff" (summaryD (h 6) 1 1) 1] Fails
           , c "refuses a semantic constant with a short root" [semanticV (tyCbor TData) (summaryD short 1 1) 1] Fails
           , c "refuses a negative semantic length" [semanticV (tyCbor TData) (summaryD (h 6) (-1) 1) 1] Fails
           , c "refuses a negative summary memory" [semanticV (tyCbor TData) (summaryD (h 6) 1 (-1)) 1] Fails
           , c "refuses a negative memory" [semanticV (tyCbor TData) (summaryD (h 6) 1 1) (-1)] Fails
           , c "refuses a mistyped constant" [constantV (witness TBool (Constr 2 []))] Fails
           ]
  , probe ledger "cek_builtin_v1.width_cost_size.mint" (plam $ \a -> pI (pwidthCostSize # intAt 0 a)) $
      [c ((if w == 9 then "cost: " else "") <> "width " <> show w) [I w] (Returns (I (if w <= 0 then 0 else (w - 1) `div` 8 + 1))) | w <- [-5, 0, 1, 8, 9, 16, 17, 8192]]
  , probe ledger "cek_builtin_v1.builtin_cost_sizes.mint" (plam $ \a -> pints (pbuiltinCostSizes # intAt 0 a # (pasList # pat 1 a))) $
      [c ((if label `elem` costedTags then "cost: " else "") <> label) [I tag, List vs] (Returns (ints sizes)) | (label, tag, vs, sizes, _) <- costCases]
        <> [c ("refuses " <> label) [I tag, List vs] Fails | (label, tag, vs) <- refusedCosts]
  , probe ledger "cek_builtin_v1.verify_bls_expression_roots.mint" (plam $ \a -> pbool (pverifyBlsExpressionRoots # pat 0 a # pat 1 a # bytesAt 2 a # bytesAt 3 a)) $
      [ c "cost: two Miller loops" [ml, ml, B mlRoot, B mlRoot] (Returns (boolD True))
      , c "a product of five against one" [five, ml, B (blsRoot five), B mlRoot] (Returns (boolD True))
      , c "ten leaves" [five, five, B (blsRoot five), B (blsRoot five)] (Returns (boolD True))
      , c "eleven leaves" [six, five, B (blsRoot six), B (blsRoot five)] (Returns (boolD False))
      , c "a wrong left root" [ml, ml, B (h 1), B mlRoot] (Returns (boolD False))
      , c "a wrong right root" [ml, ml, B mlRoot, B (h 1)] (Returns (boolD False))
      , c "refuses a leaf whose constant is not canonical" [Constr 0 [rawWitness "\x9f\x09\xff" "\x00", g2W], ml, B mlRoot, B mlRoot] Fails
      , c "eleven leaves, one not canonical: False, its root is not computed" [mul six (Constr 0 [rawWitness "\x9f\x09\xff" "\x00", g2W]), five, B mlRoot, B mlRoot] (Returns (boolD False))
      ]
  , probe ledger "cek_builtin_v1.arguments_count.mint" (plam $ \a -> pargumentsRoot # (pasList # pat 0 a) # plam (\_ n -> pI n)) $
      [ c "cost: two integers, the count read alone" [List [intV 41, intV 1]] (Returns (I 2))
      , c "refuses a short opaque root, which the count does not read" [List [intV 1, opaqueV (B short)]] Fails
      ]
  ]
  where
    pconstrD fs = pforgetData (pconstrBuiltin # 0 # foldr (\x xs -> pconsBuiltin # x # xs) (pcon PNil) fs)
    rootD r n = Constr 0 [B r, I n]
    mlHash e = valueHash ("\x82\x05" <> item e)
    g1W = witness TG1 (B g1Gen)
    g2W = witness TG2 (B g2Gen)
    ml = Constr 0 [g1W, g2W]
    mul a b = Constr 1 [a, b]
    triple = mul (mul ml ml) ml
    five = mul triple (mul ml ml)
    six = mul triple triple
    mlRoot = expressionHash 0 (rootOf (TG1, B g1Gen)) (rootOf (TG2, B g2Gen))
    blsRoot = \case
      Constr 0 _ -> mlRoot
      Constr 1 [a, b] -> expressionHash 1 (blsRoot a) (blsRoot b)
      _ -> error "not an expression"
    rootOf (t, d) = constantHash (chunkHash (tyCbor t)) (dataSummaryRoot d) (toInteger (BS.length (serialiseD d))) (dataSummaryRoot d) (semMemory t d)
    -- The summary of a byte string of one chunk (@bytes_data_summary_v1@).
    dataSummaryRoot = \case
      B b ->
        let n = toInteger (BS.length b)
            cl = toInteger (BS.length (serialiseD (B b)))
         in blake ("MidgardCekDataNodeV1" <> "\x85\x05" <> item (chunkHash b) <> uint n <> uint cl <> uint (4 + bytesMemory n))
      _ -> error "a byte string"
    costedTags = ["ifThenElse", "integerToByteString", "addInteger"]

-- | Builtin cost-size cases: label, tag, arguments, the Aiken sizes, and the builtin's constants for the oracle.
costCases :: [(String, Integer, [Data], [Integer], Maybe (PLC.DefaultFun, [Constant]))]
costCases =
  [ ("addInteger", 0, [intV 1, intV (2 ^ (64 :: Int))], [1, 2], Just (PLC.AddInteger, [cI 1, cI (2 ^ (64 :: Int))]))
  , ("appendByteString", 10, [bytesV (BS.replicate 9 0), bytesV ""], [2, 1], Just (PLC.AppendByteString, [cB (BS.replicate 9 0), cB ""]))
  , ("lengthOfByteString", 13, [bytesV (BS.replicate 17 0)], [3], Just (PLC.LengthOfByteString, [cB (BS.replicate 17 0)]))
  , ("appendString of multi-byte characters", 22, [strV "\xe9\xe9\xe9", strV "abcd"], [1, 1], Just (PLC.AppendString, [cS "\xe9\xe9\xe9", cS "abcd"]))
  , ("equalsString", 23, [strV "\x1F600\x1F600", strV "\x1F600\x1F600"], [2, 2], Just (PLC.EqualsString, [cS "\x1F600\x1F600", cS "\x1F600\x1F600"]))
  , ("encodeUtf8", 24, [strV "abcdefgh\xe9"], [2], Just (PLC.EncodeUtf8, [cS "abcdefgh\xe9"]))
  , ("ifThenElse", 26, [boolV True, opaqueV (B (h 1)), opaqueV (B (h 2))], [1, 1, 1], Just (PLC.IfThenElse, [cBool True, cI 1, cI 2]))
  , ("chooseUnit", 27, [unitV, opaqueV (B (h 1))], [1, 1], Just (PLC.ChooseUnit, [cU (), cI 1]))
  , ("trace of the empty string, the golden", 28, [strV "", intV 1], [0, 1], Just (PLC.Trace, [cS "", cI 1]))
  , ("trace of a two-byte character", 28, [strV "\xe9", opaqueV (B (h 1))], [2, 1], Just (PLC.Trace, [cS "\xe9", cI 1]))
  , ("chooseList of a list of big integers", 31, [listV TInt (ints [2 ^ (64 :: Int), 2 ^ (128 :: Int)]), opaqueV (B (h 1)), opaqueV (B (h 2))], [5, 1, 1], Just (PLC.ChooseList, [cIs [2 ^ (64 :: Int), 2 ^ (128 :: Int)], cI 1, cI 2]))
  , ("chooseData", 36, [dataV (List [I 1]), o, o, o, o, o], [9, 1, 1, 1, 1, 1], Just (PLC.ChooseData, [cD (List [I 1]), ci, ci, ci, ci, ci]))
  , ("mkCons onto a list of data", 32, [dataV (I 1), listV TData (List [I 1, B ""])], [5, 10], Just (PLC.MkCons, [cD (I 1), cDs [I 1, B ""]]))
  , ("headList of a list of strings", 33, [listV TStr (List [B "abcdefgh"])], [2], Just (PLC.HeadList, [cSs ["abcdefgh"]]))
  , ("listData of data", 39, [listV TData (List [I 1, I 2])], [10], Just (PLC.ListData, [cDs [I 1, I 2]]))
  , ("equalsData", 47, [dataV (Map [(I 1, B "ab")]), dataV (I 0)], [14, 5], Just (PLC.EqualsData, [cD (Map [(I 1, B "ab")]), cD (I 0)]))
  , ("serialiseData", 51, [dataV (List [I 1, B (BS.replicate 70 1)])], [22], Just (PLC.SerialiseData, [cD (List [I 1, B (BS.replicate 70 1)])]))
  , ("G1 add", 54, [g1V, g1V], [18, 18], Just (PLC.Bls12_381_G1_add, [g1C, g1C]))
  , ("millerLoop", 68, [g1V, constantV (witness TG2 (B g2Gen))], [18, 36], Just (PLC.Bls12_381_millerLoop, [g1C, PLC.someValue g2G]))
  , ("integerToByteString", 73, [boolV True, intV 17, intV 70000], [1, 3, 1], Just (PLC.IntegerToByteString, [cBool True, cI 17, cI 70000]))
  , ("integerToByteString of width 0", 73, [boolV False, intV 0, intV (2 ^ (64 :: Int))], [1, 0, 2], Just (PLC.IntegerToByteString, [cBool False, cI 0, cI (2 ^ (64 :: Int))]))
  , ("writeBits", 80, [bytesV (BS.replicate 9 0), listV TInt (ints [0, 70, 2 ^ (64 :: Int)]), boolV True], [2, 3, 1], Just (PLC.WriteBits, [cB (BS.replicate 9 0), cIs [0, 70, 2 ^ (64 :: Int)], cBool True]))
  , ("replicateByte", 81, [intV 17, intV 255], [3, 1], Just (PLC.ReplicateByte, [cI 17, cI 255]))
  , ("shiftByteString by -2^63", 82, [bytesV "\x01", intV (-(2 ^ (63 :: Int)))], [1, 9223372036854775807], Just (PLC.ShiftByteString, [cB "\x01", cI (-(2 ^ (63 :: Int)))]))
  , ("shiftByteString by -2^70, which the machine refuses uncharged", 82, [bytesV "\x01", intV (-(2 ^ (70 :: Int)))], [1, 9223372036854775807], Nothing)
  , ("rotateByteString by 9", 83, [bytesV (BS.replicate 9 0), intV 9], [2, 9], Just (PLC.RotateByteString, [cB (BS.replicate 9 0), cI 9]))
  , ("countSetBits", 84, [bytesV (BS.replicate 33 0)], [5], Just (PLC.CountSetBits, [cB (BS.replicate 33 0)]))
  , ("a semantic constant", 13, [semanticV (tyCbor TBytes) (summaryD (h 6) 1 1) 7], [7], Nothing)
  , ("a Miller-loop value", 13, [millerV (B (h 1))], [72], Nothing)
  , ("chooseUnit of an integer branch", 27, [unitV, constantV (witness TInt (I 1))], [1, 1], Nothing)
  ]
  where
    o = opaqueV (B (h 1))
    ci = cI 1
    g1V = constantV (witness TG1 (B g1Gen))
    g1C = PLC.someValue g1G

refusedCosts :: [(String, Integer, [Data])]
refusedCosts =
  [ ("ifThenElse of two arguments", 26, [boolV True, intV 1])
  , ("ifThenElse over an integer", 26, [intV 1, intV 1, intV 1])
  , ("ifThenElse over a semantic boolean", 26, [semanticV (tyCbor TBool) (summaryD (h 6) 1 1) 1, intV 1, intV 1])
  , ("chooseUnit over an integer", 27, [intV 1, intV 1])
  , ("trace of bytes", 28, [bytesV "a", intV 1])
  , ("trace of invalid UTF-8", 28, [constantV (rawWitness (tyCbor TStr) (serialiseD (B "\xff"))), intV 1])
  , ("ifThenElse over a boolean payload of constructor 2", 26, [constantV (rawWitness (tyCbor TBool) (serialiseD (Constr 2 []))), intV 1, intV 1])
  , ("chooseUnit over a unit payload of constructor 1", 27, [constantV (rawWitness (tyCbor TUnit) (serialiseD (Constr 1 []))), intV 1])
  , ("chooseList of five arguments", 31, [listV TInt (List []), intV 1, intV 1, intV 1, intV 1])
  , ("chooseData of five", 36, replicate 5 (intV 1))
  , ("integerToByteString with bytes as the width", 73, [boolV True, bytesV "", intV 1])
  , ("integerToByteString with an opaque input", 73, [boolV True, intV 1, opaqueV (B (h 1))])
  , ("writeBits with an array of indices", 80, [bytesV "", constantV (witness (TArray TInt) (List [])), boolV True])
  , ("replicateByte of a semantic count", 81, [semanticV (tyCbor TInt) (summaryD (h 6) 1 1) 1, intV 0])
  , ("shiftByteString of three", 82, [bytesV "", intV 1, intV 1])
  , ("rotateByteString by bytes", 83, [bytesV "", bytesV ""])
  , ("addInteger of an opaque value", 0, [opaqueV (B (h 1)), intV 1])
  ]

type Constant = PLC.Some (PLC.ValueOf PLC.DefaultUni)

cI :: Integer -> Constant
cI = PLC.someValue

cB :: ByteString -> Constant
cB = PLC.someValue

cS :: Text.Text -> Constant
cS = PLC.someValue

cBool :: Bool -> Constant
cBool = PLC.someValue

cU :: () -> Constant
cU = PLC.someValue

cD :: Data -> Constant
cD = PLC.someValue

cIs :: [Integer] -> Constant
cIs = PLC.someValue

cDs :: [Data] -> Constant
cDs = PLC.someValue

cSs :: [Text.Text] -> Constant
cSs = PLC.someValue

g1G :: G1.Element
g1G = either (error "the G1 generator") id (G1.uncompress G1.compressed_generator)

g2G :: G2.Element
g2G = either (error "the G2 generator") id (G2.uncompress G2.compressed_generator)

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

listV :: Ty -> Data -> Data
listV t d = constantV (witness (TList t) d)

-- Oracle checks -----------------------------------------------------------------

-- | The port evaluated on its own: the result, or none if it fails.
run :: (forall s. Term s PData) -> Maybe Data
run term = case evaluated (compiled term) [] of
  (Just (PLC.Some (PLC.ValueOf PLC.DefaultUniData d)), _) -> Just d
  _ -> Nothing

oracleChecks :: [TestTree]
oracleChecks =
  [ testCase "the cost-model view is the 350 parameters, and builtin tags are Plutus's" $ do
      length Oracle.pinnedParameters @?= 350
      fromEnum PLC.ExpModInteger @?= 87
      fromEnum PLC.ScaleValue @?= 100
  , testCase "the division budget is the pinned costing function, on every size of the grid" $
      sequence_
        [ (fun, x, y, run (pdivisionBudget (pconstant tag) (pconstant [x, y]) (\cpu mem -> plistData # (pconsBuiltin # pI cpu # (pconsBuiltin # pI mem # pcon PNil)))))
            @?= (fun, x, y, Just (ints [fst (Oracle.costAt fun [x, y]), snd (Oracle.costAt fun [x, y])]))
        | (tag, fun) <- divisions
        , (x, y) <- sizeGrid <> [(a, b) | a <- [0 .. 12], b <- [0 .. 12]]
        ]
  , testCase "the division budget of real integers is what the machine charges" $
      sequence_
        [ (fun, x, y, Oracle.realBudget fun [cI (wide x), cI (wide y)]) @?= (fun, x, y, Just (Oracle.costAt fun [x, y]))
        | (_, fun) <- divisions
        , (x, y) <- [(1, 1), (1, 2), (2, 1), (5, 3), (3, 5), (20, 1), (1, 20)]
        ]
  , testCase "each cost shape is plutus-core's model of that shape, at its breakpoints" $ do
      let grid = [(x, y) | x <- [0, 1, 2, 5, 9, 1000], y <- [0, 1, 2, 5, 9, 1000]]
          two :: (forall s. Term s PInteger -> Term s PInteger -> Term s PInteger) -> ModelTwoArguments -> IO ()
          two f model = [(x, y, shape2 f x y) | (x, y) <- grid] @?= [(x, y, Oracle.twoArguments model x y) | (x, y) <- grid]
          three :: (forall s. Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger) -> ModelThreeArguments -> IO ()
          three f model = [(y, z, shape3 f y z) | (y, z) <- grid] @?= [(y, z, Oracle.threeArguments model 3 y z) | (y, z) <- grid]
          lin i s = OneVariableLinearFunction (Intercept i) (Slope s)
      two (linear2X 11 7) (ModelTwoArgumentsLinearInX (lin 11 7))
      two (linear2Y 11 7) (ModelTwoArgumentsLinearInY (lin 11 7))
      two (linear2Add 11 7) (ModelTwoArgumentsAddedSizes (lin 11 7))
      two (linear2Mul 11 7) (ModelTwoArgumentsMultipliedSizes (lin 11 7))
      two (linear2Sub 11 7 3) (ModelTwoArgumentsSubtractedSizes (ModelSubtractedSizes (Intercept 11) (Slope 7) 3))
      two (linear2Min 11 7) (ModelTwoArgumentsMinSize (lin 11 7))
      two (linear2Max 11 7) (ModelTwoArgumentsMaxSize (lin 11 7))
      two (linearOnEqual 11 7 500) (ModelTwoArgumentsLinearOnDiagonal (ModelConstantOrLinear 500 (Intercept 11) (Slope 7)))
      two (quadratic2Y 11 7 3) (ModelTwoArgumentsQuadraticInY (OneVariableQuadraticFunction (Coefficient0 11) (Coefficient1 7) (Coefficient2 3)))
      three (linear3Y 11 7) (ModelThreeArgumentsLinearInY (lin 11 7))
      three (linear3Z 11 7) (ModelThreeArgumentsLinearInZ (lin 11 7))
      three (linear3YZ 11 7 5) (ModelThreeArgumentsLinearInYAndZ (TwoVariableLinearFunction (Intercept 11) (Slope 7) (Slope 5)))
      three (quadratic3Z 11 7 3) (ModelThreeArgumentsQuadraticInZ (OneVariableQuadraticFunction (Coefficient0 11) (Coefficient1 7) (Coefficient2 3)))
      [(x, shape1 (linear1 11 7) x) | x <- [0, 1, 1000]] @?= [(x, 11 + 7 * x) | x <- [0, 1, 1000]]
  , testCase "the sizes builtin_cost_sizes_v1 gives cost each builtin what the machine charges" $
      sequence_
        [ (label, Oracle.realBudget fun constants) @?= (label, Just (Oracle.costAt fun sizes))
        | (label, _, _, sizes, Just (fun, constants)) <- costCases
        ]
  , testCase "the machine refuses a shift amount outside 64 bits before costing it" $
      Oracle.realBudget PLC.ShiftByteString [cB "\x01", cI (-(2 ^ (70 :: Int)))] @?= Just (0, 0)
  , testCase "the port's sizes are the cases' sizes" $
      sequence_
        [ (label, run (pints (pbuiltinCostSizes # pconstant tag # pconstant vs))) @?= (label, Just (ints sizes))
        | (label, tag, vs, sizes, _) <- costCases
        ]
  , testCase "constant memory is plutus-core's memory usage of the constant, except lists, pairs and strings" $
      sequence_
        [ (label, semMemory t d) @?= (label, plutusMemory t d)
        | (label, t, d) <- typed
        , not (string t || listy t || pairy t)
        ]
  , testCase "the memory of a list constant differs from plutus-core's" $ do
      (semMemory (TList TInt) (ints [2 ^ (64 :: Int)]), Oracle.memoryOf [2 ^ (64 :: Int) :: Integer]) @?= (2, 1)
      (semMemory (TList TData) (List [I 1]), Oracle.memoryOf [I 1]) @?= (5, 1)
  , testCase "pboolean and punit give the reading Aiken's boolean_v1 and unit_v1 give" $ do
      run (pbool (pboolean # pconstant (boolV True))) @?= Just (boolD True)
      run (pbool (pboolean # pconstant (boolV False))) @?= Just (boolD False)
      run (pevaluated (punit # pconstant unitV) (pconstant (I 0))) @?= Just (I 0)
      run (pevaluated (punit # pconstant (boolV True)) (pconstant (I 0))) @?= Nothing
      run (pevaluated (pboolean # pconstant unitV) (pconstant (I 0))) @?= Nothing
  , testCase "every G1 x and both sign bits: blst's verdict does not depend on the sign" $
      sequence_ [(label, Oracle.g1Invalid (g1Encoding True x)) @?= (label, Oracle.g1Invalid (g1Encoding False x)) | (label, x) <- g1Xs]
  , testCase "every G2 x and both sign bits: blst's verdict does not depend on the sign" $
      sequence_ [(label, Oracle.g2Invalid (g2Encoding True x0 x1)) @?= (label, Oracle.g2Invalid (g2Encoding False x0 x1)) | (label, x0, x1) <- g2Xs]
  , testCase "the encodings the point functions never see are refused by blst" $ do
      assertBool "infinity with an x" (Oracle.g1Invalid (BS.cons 0xc0 (BS.replicate 46 0 <> "\x01")))
      assertBool "x = p" (Oracle.g1Invalid (g1Encoding False fieldPrime))
      assertBool "uncompressed flag" (Oracle.g1Invalid (BS.cons 0x17 (BS.tail g1Gen)))
      assertBool "47 bytes" (Oracle.g1Invalid (BS.take 47 g1Gen))
      assertBool "the point at infinity is valid" (not (Oracle.g1Invalid (BS.cons 0xc0 (BS.replicate 47 0))))
  ]
  where
    wide n = 2 ^ (64 * (n - 1))
    shape1 :: (forall s. Term s PInteger -> Term s PInteger) -> Integer -> Integer
    shape1 f x = case run (pI (f (pconstant x))) of
      Just (I n) -> n
      other -> error (show other)
    shape2 :: (forall s. Term s PInteger -> Term s PInteger -> Term s PInteger) -> Integer -> Integer -> Integer
    shape2 f x y = case run (pI (f (pconstant x) (pconstant y))) of
      Just (I n) -> n
      other -> error (show other)
    shape3 :: (forall s. Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger) -> Integer -> Integer -> Integer
    shape3 f y z = case run (pI (f (pconstant 3) (pconstant y) (pconstant z))) of
      Just (I n) -> n
      other -> error (show other)
    string = (== TStr)
    listy = \case TList _ -> True; _ -> False
    pairy = \case TPair _ _ -> True; _ -> False

-- | plutus-core's memory usage of a constant of the type.
plutusMemory :: Ty -> Data -> Integer
plutusMemory t d = case (t, d) of
  (TInt, I n) -> Oracle.memoryOf n
  (TBytes, B b) -> Oracle.memoryOf b
  (TUnit, _) -> Oracle.memoryOf ()
  (TBool, Constr k _) -> Oracle.memoryOf (k == 1)
  (TData, _) -> Oracle.memoryOf d
  (TG1, _) -> Oracle.memoryOf g1G
  (TG2, _) -> Oracle.memoryOf g2G
  (TArray _, List xs) -> toInteger (length xs)
  (TValue, Map ps) -> sum [toInteger (length ts) | (_, Map ts) <- ps]
  _ -> error ("no plutus memory for " <> show t)
