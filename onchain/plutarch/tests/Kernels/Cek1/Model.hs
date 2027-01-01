{- | An independent model of what the kernel's functions compute, for the
expected values of the probe cases: CBOR heads, the value and sequence
hashes, constant types and their encoding, the payload rules and memory. It
shares nothing with the port or the Aiken code but the layouts, the domains
and the hash.
-}
module Kernels.Cek1.Model (
  -- * Bytes
  hex,
  blake,
  uint,
  cborHead,
  item,
  serialiseD,
  utf8,

  -- * Data
  boolD,
  ints,

  -- * Types
  Ty (..),
  tyD,
  tyCbor,
  leaves,

  -- * Values and memory
  valueCanonical,
  bitLength,
  integerMemory,
  bytesMemory,
  dataMemory,
  semMemory,

  -- * Hashes
  chunkHash,
  branchHash,
  proofBlobRoot,
  valueHash,
  constantHash,
  emptySeq,
  seqHash,
  expressionHash,
) where

import Data.Bits (shiftR)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.ByteString.Char8 qualified as Char8
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Word (Word8)
import PlutusLedgerApi.V3 (Data (B, Constr, I, List, Map))
import PlutusTx.Builtins qualified as Builtins

hex :: String -> ByteString
hex = either error id . Base16.decode . Char8.pack

blake :: ByteString -> ByteString
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

serialiseD :: Data -> ByteString
serialiseD = Builtins.fromBuiltin . Builtins.serialiseData . Builtins.dataToBuiltinData

utf8 :: String -> ByteString
utf8 = Text.encodeUtf8 . Text.pack

cborHead :: Integer -> Integer -> ByteString
cborHead major n
  | n < 24 = BS.singleton (fromInteger (32 * major + n))
  | n < 256 = BS.singleton (fromInteger (32 * major + 24)) <> be 1
  | n < 65536 = BS.singleton (fromInteger (32 * major + 25)) <> be 2
  | n < 2 ^ (32 :: Int) = BS.singleton (fromInteger (32 * major + 26)) <> be 4
  | otherwise = BS.singleton (fromInteger (32 * major + 27)) <> be 8
  where
    be :: Int -> ByteString
    be w = BS.pack [fromInteger (n `div` (256 ^ k) `mod` 256) | k <- reverse [0 .. w - 1]]

uint :: Integer -> ByteString
uint = cborHead 0

item :: ByteString -> ByteString
item b = cborHead 2 (toInteger (BS.length b)) <> b

boolD :: Bool -> Data
boolD b = Constr (if b then 1 else 0) []

ints :: [Integer] -> Data
ints = List . fmap I

-- Types -------------------------------------------------------------------------

data Ty = TInt | TBytes | TStr | TUnit | TBool | TList Ty | TPair Ty Ty | TData | TG1 | TG2 | TML | TArray Ty | TValue
  deriving stock (Eq, Show)

-- | The type as the Aiken @ConstantTypeV1@ data.
tyD :: Ty -> Data
tyD = \case
  TInt -> Constr 0 []
  TBytes -> Constr 1 []
  TStr -> Constr 2 []
  TUnit -> Constr 3 []
  TBool -> Constr 4 []
  TList e -> Constr 5 [tyD e]
  TPair a b -> Constr 6 [tyD a, tyD b]
  TData -> Constr 7 []
  TG1 -> Constr 8 []
  TG2 -> Constr 9 []
  TML -> Constr 10 []
  TArray e -> Constr 11 [tyD e]
  TValue -> Constr 12 []

tags :: Ty -> [Word8]
tags = \case
  TInt -> [0]
  TBytes -> [1]
  TStr -> [2]
  TUnit -> [3]
  TBool -> [4]
  TList e -> 5 : tags e
  TPair a b -> 6 : tags a <> tags b
  TData -> [8]
  TG1 -> [9]
  TG2 -> [10]
  TML -> [11]
  TArray e -> 12 : tags e
  TValue -> [13]

-- | The canonical type CBOR: an indefinite list of the one-byte tags.
tyCbor :: Ty -> ByteString
tyCbor t = BS.pack (0x9f : tags t <> [0xff])

leaves :: [Ty]
leaves = [TInt, TBytes, TStr, TUnit, TBool, TData, TG1, TG2, TML, TValue]

-- | Cardano's rule for a Value's data: ascending keys of at most 32 bytes, no empty token map, non-zero 128-bit quantities.
valueCanonical :: Data -> Bool
valueCanonical = \case
  Map policies -> ascending (fst <$> policies) && all policy policies
  _ -> False
  where
    key = \case
      B b -> BS.length b <= 32
      _ -> False
    ascending ks = all key ks && and (zipWith less ks (drop 1 ks))
    less (B a) (B b) = a < b
    less _ _ = False
    policy (_, Map tokens) = not (null tokens) && ascending (fst <$> tokens) && all quantity (snd <$> tokens)
    policy _ = False
    quantity (I q) = q /= 0 && q >= -(2 ^ (127 :: Int)) && q < 2 ^ (127 :: Int)
    quantity _ = False

-- Memory ------------------------------------------------------------------------

bitLength :: Integer -> Integer
bitLength = toInteger . length . takeWhile (> 0) . iterate (`shiftR` 1)

integerMemory, bytesMemory :: Integer -> Integer
integerMemory n = if n == 0 then 1 else (bitLength (abs n) - 1) `div` 64 + 1
bytesMemory n = (n - 1) `quot` 8 + 1

dataMemory :: Data -> Integer
dataMemory = \case
  Constr _ fs -> 4 + sum (dataMemory <$> fs)
  Map ps -> 4 + sum [dataMemory k + dataMemory v | (k, v) <- ps]
  List xs -> 4 + sum (dataMemory <$> xs)
  I n -> 4 + integerMemory n
  B b -> 4 + bytesMemory (toInteger (BS.length b))

-- | @semantic_memory_size_v1@ as the Aiken source defines it.
semMemory :: Ty -> Data -> Integer
semMemory t d = case (t, d) of
  (TInt, I n) -> integerMemory n
  (TBytes, B b) -> bytesMemory (toInteger (BS.length b))
  (TStr, B b) -> toInteger (BS.length b) `div` 4
  (TUnit, _) -> 1
  (TBool, _) -> 1
  (TList e, List xs) -> sum (semMemory e <$> xs)
  (TPair a b, Constr 0 [x, y]) -> semMemory a x + semMemory b y
  (TData, _) -> dataMemory d
  (TG1, _) -> 18
  (TG2, _) -> 36
  (TML, _) -> 72
  (TArray _, List xs) -> toInteger (length xs)
  (TValue, Map ps) -> sum [toInteger (length ts) | (_, Map ts) <- ps]
  _ -> error ("no memory for " <> show (t, d))

-- Hashes ------------------------------------------------------------------------

chunkHash :: ByteString -> ByteString
chunkHash c = blake ("MidgardCekBlobChunkV1" <> item c)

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

valueHash :: ByteString -> ByteString
valueHash preimage = blake ("MidgardCekValueNodeV1" <> preimage)

-- | @hash_constant_value_v1@ of its five parts.
constantHash :: ByteString -> ByteString -> Integer -> ByteString -> Integer -> ByteString
constantHash typeRoot payloadRoot len semanticRoot memory =
  valueHash ("\x86" <> uint 0 <> item typeRoot <> item payloadRoot <> uint len <> item semanticRoot <> uint memory)

emptySeq :: ByteString
emptySeq = blake ("MidgardCekSequenceNodeV1" <> "\x81\x00")

seqHash :: ByteString -> ByteString -> Integer -> ByteString
seqHash h t n = blake ("MidgardCekSequenceNodeV1" <> "\x84" <> uint 1 <> item h <> item t <> uint n)

-- | A BLS expression node of a kind (0 Miller loop, 1 multiply).
expressionHash :: Integer -> ByteString -> ByteString -> ByteString
expressionHash kind a b = blake ("MidgardCekBlsExpressionV1" <> "\x83" <> uint kind <> item a <> item b)
