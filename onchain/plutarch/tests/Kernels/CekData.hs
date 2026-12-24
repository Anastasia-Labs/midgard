{- | 'Midgard.Lib.CekData' against @midgard/cek_data_v1@, through the probes
of @tests/fixtures/aiken-kernel-probes@, and the forms of
"Midgard.Lib.ScriptDecode.Summary" and "Midgard.Lib.ScriptDecode.Sink" that
compute the same values, against the same probes.

Expected values come from the model below, which shares nothing with the port
or the Aiken code but the record layouts, the domains and the hash: CBOR
lengths are those of the @serialiseData@ builtin (or of the Plutus encoding's
definition, checked against the builtin), memory sizes the cost model's
formula, and a blob splits at the largest power of two of chunks below its
count. The model reproduces the goldens of @cek-data-v1.test.ak@ and
@cek-proof-v1.test.ak@ before any case relies on it.
-}
module Kernels.CekData (tests) where

import Data.Bits (shiftR)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.ByteString.Char8 qualified as Char8
import Data.List (unfoldr)
import Data.Word (Word64)
import Midgard.Lib.CekData
import Midgard.Lib.Data (pat, pconstrFields, punpair)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptDecode.Sink (pemptySink, pmagFinish, pmagNew, pmagPush, psinkPush, psinkRoot)
import Midgard.Lib.ScriptDecode.Summary (pbytesSummary, phashBlobChunk, pintegerNode, pintegerSummary, pshortBytesSummary)
import Plutarch.Builtin.ByteString (pintegerToByteString, pmostSignificantFirst)
import Plutarch.Prelude
import PlutusLedgerApi.V3 (Data (B, Constr, I, List, Map))
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Testing.Differential (Ledger)
import Testing.Probe (ProbeCase (..), Want (..), probe)

-- Bytes -------------------------------------------------------------------------

hex :: String -> ByteString
hex = either error id . Base16.decode . Char8.pack

blake :: ByteString -> ByteString
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

-- | The @serialiseData@ builtin.
serialise :: Data -> ByteString
serialise = Builtins.fromBuiltin . Builtins.serialiseData . Builtins.dataToBuiltinData

len :: ByteString -> Integer
len = toInteger . BS.length

-- | A CBOR head of a major type with its argument in the shortest form.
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
item b = cborHead 2 (len b) <> b

-- Lengths and memory ------------------------------------------------------------

{- | The length of a byte string's CBOR as the Plutus encoding defines it: a
definite string up to 64 bytes, else an indefinite one of 64-byte chunks and
a shorter last chunk.
-}
bytesCborLength :: Integer -> Integer
bytesCborLength n
  | n <= 64 = len (cborHead 2 n) + n
  | otherwise = 1 + (n `div` 64) * (len (cborHead 2 64) + 64) + rest + 1
  where
    r = n `mod` 64
    rest = if r == 0 then 0 else len (cborHead 2 r) + r

bitLength :: Integer -> Integer
bitLength = toInteger . length . takeWhile (> 0) . iterate (`shiftR` 1)

-- | The cost model's memory of an integer, a byte string and a @Data@ value.
integerMemory, bytesMemory :: Integer -> Integer
integerMemory n = if n == 0 then 1 else (bitLength (abs n) - 1) `div` 64 + 1
bytesMemory n = (n - 1) `quot` 8 + 1

dataMemory :: Data -> Integer
dataMemory = \case
  Constr _ fs -> 4 + sum (dataMemory <$> fs)
  Map ps -> 4 + sum [dataMemory k + dataMemory v | (k, v) <- ps]
  List xs -> 4 + sum (dataMemory <$> xs)
  I n -> 4 + integerMemory n
  B b -> 4 + bytesMemory (len b)

-- Blobs -------------------------------------------------------------------------

chunkHash :: ByteString -> ByteString
chunkHash c = blake ("MidgardCekBlobChunkV1" <> item c)

blobRoot :: ByteString -> ByteString
blobRoot b
  | n <= 4095 = chunkHash b
  | otherwise =
      blake ("MidgardCekBlobBranchV1" <> "\x83" <> item (blobRoot l) <> item (blobRoot r) <> uint (len b))
  where
    n = BS.length b
    chunks = (n + 4094) `div` 4095
    left = last (takeWhile (< chunks) (iterate (* 2) 1))
    (l, r) = BS.splitAt (left * 4095) b

-- Nodes -------------------------------------------------------------------------

data Node
  = Small Integer Integer ByteString Integer Integer
  | Large ByteString Integer Integer Integer ByteString Integer Integer
  | MapN Integer ByteString Integer Integer
  | ListN Integer ByteString Integer Integer
  | IntN ByteString Integer Integer
  | BytesN ByteString Integer Integer Integer

nodeD :: Node -> Data
nodeD = \case
  Small c n r cl m -> Constr 0 [I c, I n, B r, I cl, I m]
  Large cr ccl cm n r cl m -> Constr 1 [B cr, I ccl, I cm, I n, B r, I cl, I m]
  MapN n r cl m -> Constr 2 [I n, B r, I cl, I m]
  ListN n r cl m -> Constr 3 [I n, B r, I cl, I m]
  IntN r cl m -> Constr 4 [B r, I cl, I m]
  BytesN r n cl m -> Constr 5 [B r, I n, I cl, I m]

nodeHash :: Node -> ByteString
nodeHash node = blake ("MidgardCekDataNodeV1" <> preimage)
  where
    preimage = case node of
      Small c n r cl m -> "\x86" <> uint 0 <> uint c <> uint n <> item r <> uint cl <> uint m
      Large cr ccl cm n r cl m -> "\x88" <> uint 1 <> item cr <> uint ccl <> uint cm <> uint n <> item r <> uint cl <> uint m
      MapN n r cl m -> "\x85" <> uint 2 <> uint n <> item r <> uint cl <> uint m
      ListN n r cl m -> "\x85" <> uint 3 <> uint n <> item r <> uint cl <> uint m
      IntN r cl m -> "\x84" <> uint 4 <> item r <> uint cl <> uint m
      BytesN r n cl m -> "\x85" <> uint 5 <> item r <> uint n <> uint cl <> uint m

nodeCbor, nodeMemory :: Node -> Integer
nodeCbor = \case
  Small _ _ _ cl _ -> cl
  Large _ _ _ _ _ cl _ -> cl
  MapN _ _ cl _ -> cl
  ListN _ _ cl _ -> cl
  IntN _ cl _ -> cl
  BytesN _ _ cl _ -> cl
nodeMemory = \case
  Small _ _ _ _ m -> m
  Large _ _ _ _ _ _ m -> m
  MapN _ _ _ m -> m
  ListN _ _ _ m -> m
  IntN _ _ m -> m
  BytesN _ _ _ m -> m

-- | @DataListNodeV1@: head, its CBOR length and memory, tail, length, payload, memory.
data Link = Link ByteString Integer Integer ByteString Integer Integer Integer

linkD :: Link -> Data
linkD (Link h hl hm t n p m) = Constr 0 [B h, I hl, I hm, B t, I n, I p, I m]

linkHash :: Link -> ByteString
linkHash (Link h hl hm t n p m) =
  blake ("MidgardCekDataListNodeV1" <> "\x87" <> item h <> uint hl <> uint hm <> item t <> uint n <> uint p <> uint m)

-- | @DataPairNodeV1@.
data PairLink = PairLink ByteString Integer Integer ByteString Integer Integer ByteString Integer Integer Integer

pairLinkD :: PairLink -> Data
pairLinkD (PairLink k kl km v vl vm t n p m) = Constr 0 [B k, I kl, I km, B v, I vl, I vm, B t, I n, I p, I m]

pairLinkHash :: PairLink -> ByteString
pairLinkHash (PairLink k kl km v vl vm t n p m) =
  blake
    ( "MidgardCekDataPairNodeV1"
        <> "\x8a"
        <> item k
        <> uint kl
        <> uint km
        <> item v
        <> uint vl
        <> uint vm
        <> item t
        <> uint n
        <> uint p
        <> uint m
    )

emptyList, emptyPairs :: ByteString
emptyList = blake ("MidgardCekDataListNodeV1" <> "\x80")
emptyPairs = blake ("MidgardCekDataPairNodeV1" <> "\x80")

-- Summaries ---------------------------------------------------------------------

-- | @DataSummaryV1@ and @DataSequenceSummaryV1@.
data Summ = Summ ByteString Integer Integer

data Seqn = Seqn ByteString Integer Integer Integer

summD :: Summ -> Data
summD (Summ r c m) = Constr 0 [B r, I c, I m]

seqD :: Seqn -> Data
seqD (Seqn r n p m) = Constr 0 [B r, I n, I p, I m]

noSeq, noPairs :: Seqn
noSeq = Seqn emptyList 0 0 0
noPairs = Seqn emptyPairs 0 0 0

summOf :: Node -> Summ
summOf node = Summ (nodeHash node) (nodeCbor node) (nodeMemory node)

prepend :: Summ -> Seqn -> (Link, Seqn)
prepend (Summ h hl hm) (Seqn t n p m) = (link, Seqn (linkHash link) (n + 1) (hl + p) (hm + m))
  where
    link = Link h hl hm t (n + 1) (hl + p) (hm + m)

prependPair :: Summ -> Summ -> Seqn -> (PairLink, Seqn)
prependPair (Summ k kl km) (Summ v vl vm) (Seqn t n p m) = (link, Seqn (pairLinkHash link) (n + 1) (kl + vl + p) (km + vm + m))
  where
    link = PairLink k kl km v vl vm t (n + 1) (kl + vl + p) (km + vm + m)

-- | The sequence summary of items and its first node.
commit :: [Data] -> (Maybe Link, Seqn)
commit = foldr (\x (_, rest) -> let (l, s) = prepend (summary x) rest in (Just l, s)) (Nothing, noSeq)

commitPairs :: [(Data, Data)] -> (Maybe PairLink, Seqn)
commitPairs = foldr (\(k, v) (_, rest) -> let (l, s) = prependPair (summary k) (summary v) rest in (Just l, s)) (Nothing, noPairs)

-- | The node of a value: its CBOR length and memory are the builtin's and the cost model's.
node :: Data -> Node
node d = case d of
  Constr c fs
    | c <= 127 -> Small c n r cl m
    | otherwise -> let enc = serialise (I c) in Large (blobRoot enc) (len enc) (4 + integerMemory c) n r cl m
    where
      Seqn r n _ _ = snd (commit fs)
  Map ps -> let Seqn r n _ _ = snd (commitPairs ps) in MapN n r cl m
  List xs -> let Seqn r n _ _ = snd (commit xs) in ListN n r cl m
  I _ -> IntN (blobRoot (serialise d)) cl m
  B b -> BytesN (blobRoot b) (len b) cl m
  where
    cl = len (serialise d)
    m = dataMemory d

summary :: Data -> Summ
summary = summOf . node

-- | The options @verify_data_node_v1@ takes with a value's node: its first list or pair node.
options :: Data -> (Data, Data)
options = \case
  Constr _ fs -> (opt linkD (fst (commit fs)), none)
  List xs -> (opt linkD (fst (commit xs)), none)
  Map ps -> (none, opt pairLinkD (fst (commitPairs ps)))
  _ -> (none, none)
  where
    opt f = maybe none (some . f)

some :: Data -> Data
some x = Constr 0 [x]

none :: Data
none = Constr 1 []

boolD :: Bool -> Data
boolD b = Constr (if b then 1 else 0) []

-- Values ------------------------------------------------------------------------

hA, hB, short, long :: ByteString
hA = BS.replicate 32 0xaa
hB = BS.replicate 32 0xbb
short = BS.replicate 31 0xaa
long = BS.replicate 33 0xaa

u32, u64 :: Integer
u32 = 2 ^ (32 :: Int) - 1
u64 = 2 ^ (64 :: Int) - 1

blob :: Int -> ByteString
blob n = BS.pack [fromIntegral (i * 7 + 3) | i <- [0 .. n - 1]]

-- | Integers at every CBOR width and both signs, and bignums.
integers :: [Integer]
integers =
  [0, 1, -1, 23, -24, 24, -25, 255, -256, 256, -257, 65535, 65536, -65537, u32, u32 + 1, -u32 - 2, u64, u64 + 1, -u64 - 1, -u64 - 2]
    <> [2 ^ (8 * k :: Int) | k <- [9, 32, 63, 64, 65, 200]]
    <> [-(2 ^ (8 * k :: Int)) - 1 | k <- [9, 64, 65, 500]]

-- | Byte strings at the chunk edges of the CBOR and the blob.
byteLengths :: [Int]
byteLengths = [0, 1, 23, 24, 64, 65, 87, 88, 127, 128, 129, 4095, 4096, 8190, 8191, 16380, 16381, 16384]

-- | One value of each shape, nested.
shapes :: [Data]
shapes =
  [Constr c [] | c <- [0, 6, 7, 127, 128, 255, 256, 65536, 2 ^ (64 :: Int), 2 ^ (70 :: Int)]]
    <> [ Constr 0 [I 1, B "\x01"]
       , Constr 121 [List [], Map []]
       , Constr 3 [Constr 0 [Constr 1 [I (-5)]], B (blob 70)]
       , Map []
       , Map [(I 1, I 2)]
       , Map [(I 1, I 2), (I 1, I 3)]
       , Map [(B "\x11", I 1), (B "", I 2)]
       , Map [(I k, B (blob (fromInteger k))) | k <- [0 .. 23]]
       , Map [(I k, I k) | k <- [0 .. 24]]
       , List []
       , List [I 1]
       , List [List [List []], Map [(List [], Constr 0 [])]]
       , List (I <$> [0 .. 30])
       ]
    <> (I <$> integers)
    <> [B (blob n) | n <- byteLengths]
    <> [Map [(I k, I k) | k <- [0 .. 22]], Constr u64 [], Constr (overIndex - 1) []]

{- | The first constructor index whose CBOR inside a constructor (one definite
byte string) is not that of the integer alone (chunked past 64 bytes). No
ledger value holds it: the ledger's decoder requires a 64-bit index.
-}
overIndex :: Integer
overIndex = 2 ^ (512 :: Int)

over :: Data
over = Constr overIndex []

{- | The node of 'over' with the builtin's CBOR length, which is the summary
of @semantic_data_summary_v1@, and with the length computed from the index's
own CBOR, which is what @verify_data_node_v1@ and
@large_constr_data_summary_v1@ require and what the port's summary holds.
-}
overBuiltin, overComputed :: Node
overBuiltin = node over
overComputed = case overBuiltin of
  Large cr ccl cm n r _ m -> Large cr ccl cm n r (3 + ccl + 1) m
  other -> other

-- | Values with a label each: their shape, and their place in the list.
labelled :: [Data] -> [(String, Data)]
labelled ds = [("shape " <> show k <> ", " <> describe d, d) | (k, d) <- zip [0 :: Int ..] ds]
  where
    describe = \case
      Constr c fs -> "constructor " <> intLabel c <> " of " <> show (length fs) <> " fields"
      Map ps -> "map of " <> show (length ps)
      List xs -> "list of " <> show (length xs)
      I n -> "integer " <> intLabel n
      B b -> "bytes of " <> show (BS.length b)

-- | An integer, or the power of two below a large one's magnitude.
intLabel :: Integer -> String
intLabel n = if abs n < 2 ^ (70 :: Int) then show n else (if n < 0 then "-" else "") <> "2^" <> show (bitLength (abs n) - 1) <> "+"

-- | A deterministic sweep of generated values.
sweep :: [Data]
sweep = take 300 (unfoldr (Just . value 3) 0x5eed)
  where
    next :: Word64 -> Word64
    next s = s * 6364136223846793005 + 1442695040888963407
    pick :: Word64 -> Int -> Int
    pick s n = fromIntegral ((s `shiftR` 33) `mod` fromIntegral n)
    value :: Int -> Word64 -> (Data, Word64)
    value depth s0 =
      let s = next s0
       in case pick s (if depth == 0 then 2 else 5) of
            0 -> (I (signed s (magnitude s)), next s)
            1 -> (B (BS.take (sizes !! pick (next s) (length sizes)) (blob 4200)), next (next s))
            2 -> let (fs, s') = many (depth - 1) s in (Constr (tags !! pick (next s) (length tags)) fs, s')
            3 -> let (xs, s') = many (depth - 1) s in (List xs, s')
            _ ->
              let (ks, s1) = many (depth - 1) s
                  (vs, s2) = manyN (length ks) (depth - 1) s1
               in (Map (zip ks vs), s2)
    many depth s = manyN (pick (next (next s)) 4) depth (next (next (next s)))
    manyN :: Int -> Int -> Word64 -> ([Data], Word64)
    manyN 0 _ s = ([], s)
    manyN k depth s = let (x, s') = value depth s; (xs, s'') = manyN (k - 1) depth s' in (x : xs, s'')
    magnitude s = [0, 23, 24, 255, 256, 65535, 65536, u32, u32 + 1, u64, u64 + 1, 2 ^ (300 :: Int), 2 ^ (520 :: Int) + 12345] !! pick (next s) 13
    signed s m = if pick (next (next s)) 2 == 0 then m else -m - 1
    sizes = [0, 1, 23, 24, 63, 64, 65, 100, 128, 200, 4095, 4096]
    tags = [0, 1, 6, 7, 100, 127, 128, 1000, 2 ^ (32 :: Int), 2 ^ (64 :: Int), 2 ^ (70 :: Int)]

-- Goldens of cek-data-v1.test.ak ----------------------------------------------------

goldenBytes, goldenInteger, goldenRoot :: Node
goldenBytes = BytesN (hex "27bffb36b7607480b9af8e0abd0a28042d953fb5791792e2c0e9c28015cad8f1") 65 70 13
goldenInteger = IntN (hex "e727db15461df0c95814206c4df3ca7397b8bdeab92da97eb2e87141dd3cd178") 1 5
goldenRoot = Large (hex "3ba6e86f178af94b2662ab108e98320a100ccd6b2c517f0eee2ab72a2c562fcf") 2 5 2 (linkHash goldenFields) 78 22

goldenLast, goldenFields :: Link
goldenLast = Link (nodeHash goldenBytes) 70 13 emptyList 1 70 13
goldenFields = Link (nodeHash goldenInteger) 1 5 (linkHash goldenLast) 2 71 18

-- | The model reproduces the goldens and its lengths are the builtin's.
modelChecks :: TestTree
modelChecks =
  testGroup
    "the model"
    [ testCase "the node goldens of cek-data-v1.test.ak" $ do
        nodeHash goldenBytes @?= hex "bf990a87fc44de2dcf2c9ffbe5e8e33562949ce2a2669d818eb682b5a97f6df8"
        nodeHash goldenInteger @?= hex "045b6d8572fcb30c6ac06398f3dda84638c1f44e43df6acce9ec954870dfdc37"
        linkHash goldenLast @?= hex "6a383e4909c43eb4d9da08bbc2f12876b8afa1062677a72e3c3dfdc6ef8fcbbb"
        linkHash goldenFields @?= hex "fffd15ae30656d195b90b5efba7ee0162e5a5e95b4641f799677b0676ba0174e"
        nodeHash goldenRoot @?= hex "f37e29e366cb173ba3d65f8f0a0c5494b0edf067cdafd7b55557849be02b0d4b"
    , testCase "the map goldens of cek-data-v1.test.ak" $ do
        let Summ r1 c1 m1 = summary (Map [(I 1, I 2), (I 1, I 3)])
            Summ r2 c2 m2 = summary (Map [(B "\x11", I 1), (B "", I 2)])
        (r1, c1, m1) @?= (hex "aef1afbc4af14bed532f136ec0e9db7d1f297752cbe935c6af79d0f49b0817e5", 5, 24)
        (r2, c2, m2) @?= (hex "96cf66f3acdee22a9661894a6fdae1deb78e5b434338a19cdc23df2d73fabb51", 6, 24)
    , testCase "the chunk golden of cek-proof-v1.test.ak" $
        chunkHash "\x01\x02\x03" @?= hex "0bb4f6f24cd0080e59e98d57a13c6453e07991452b80f14ff1d9791c02db1fc9"
    , testCase "byte string CBOR lengths are the builtin's" $
        [bytesCborLength (toInteger n) | n <- [0 :: Int .. 300] <> [4095, 4096, 10000]]
          @?= [len (serialise (B (BS.replicate n 0))) | n <- [0 .. 300] <> [4095, 4096, 10000]]
    , testCase "integer CBOR heads are the builtin's below 2^64" $
        [uint n | n <- integers, 0 <= n, n <= u64] @?= [serialise (I n) | n <- integers, 0 <= n, n <= u64]
    , testCase "a constructor's CBOR holds its index's own CBOR below 2^512 and not from there" $ do
        let own c = 3 + len (serialise (I c)) + 1
        [len (serialise (Constr c [])) | c <- [128, u64, u64 + 1, overIndex - 1]] @?= (own <$> [128, u64, u64 + 1, overIndex - 1])
        (len (serialise over), own overIndex) @?= (72, 75)
        (nodeCbor overBuiltin, nodeCbor overComputed) @?= (72, 75)
    ]

-- Ports as the probes see them --------------------------------------------------

str :: Integer -> Term s (PBuiltinList PData) -> Term s PByteString
str n a = pasByteStr # pat n a

num :: Integer -> Term s (PBuiltinList PData) -> Term s PInteger
num n a = pasInt # pat n a

arg :: Integer -> Term s (PBuiltinList PData) -> Term s PData
arg = pat

bool :: Term s PBool -> Term s PData
bool b = pif b (pconstant (Constr 1 [])) (pconstant (Constr 0 []))

-- Cases -------------------------------------------------------------------------

-- | A case per value, each expecting the model's result.
returns :: (a -> String) -> (a -> [Data]) -> (a -> Data) -> [a] -> [ProbeCase]
returns label args result = fmap (\x -> ProbeCase (label x) (args x) (Returns (result x)))

failing :: [(String, [Data])] -> [ProbeCase]
failing = fmap (\(l, as) -> ProbeCase l as Fails)

bytesLabel :: Int -> String
bytesLabel n = show n <> " bytes"

chunkCases :: [ProbeCase]
chunkCases =
  ProbeCase "the cek-proof-v1 golden" [B "\x01\x02\x03"] (Returns (B (hex "0bb4f6f24cd0080e59e98d57a13c6453e07991452b80f14ff1d9791c02db1fc9")))
    : returns bytesLabel (\n -> [B (blob n)]) (B . chunkHash . blob) [0, 1, 23, 24, 64, 65, 255, 256, 4094, 4095]

blobCases :: [ProbeCase]
blobCases = returns bytesLabel (\n -> [B (blob n)]) (B . blobRoot . blob) (byteLengths <> [12285, 12286])

-- | Nodes of every kind at the edges of their checks, with valid parts.
validNodes :: [(String, Node)]
validNodes =
  [ ("constructor " <> show c <> ", widest parts", Small c u32 hA u64 u64) | c <- [0, 6, 7, 23, 24, 127]
  ]
    <> [ ("small constructor, zero parts", Small 0 0 emptyList 0 0)
       , ("large constructor, widest parts", Large hA u32 u64 u32 hB u64 u64)
       , ("large constructor, zero parts", Large hA 0 0 0 hB 0 0)
       , ("map, widest parts", MapN u32 hA u64 u64)
       , ("list, widest parts", ListN u32 hA u64 u64)
       , ("integer, widest parts", IntN hA u32 u64)
       , ("integer, zero parts", IntN hA 0 0)
       , ("bytes, widest parts", BytesN hA u32 u32 u64)
       , ("the golden bytes node", goldenBytes)
       , ("the golden integer node", goldenInteger)
       , ("the golden large constructor", goldenRoot)
       ]

invalidNodes :: [(String, Data)]
invalidNodes =
  [ ("constructor 128", Constr 0 [I 128, I 0, B hA, I 0, I 0])
  , ("constructor -1", Constr 0 [I (-1), I 0, B hA, I 0, I 0])
  , ("small: 2^32 fields", Constr 0 [I 0, I (u32 + 1), B hA, I 0, I 0])
  , ("small: -1 fields", Constr 0 [I 0, I (-1), B hA, I 0, I 0])
  , ("small: a 31-byte root", Constr 0 [I 0, I 0, B short, I 0, I 0])
  , ("small: a CBOR length of 2^64", Constr 0 [I 0, I 0, B hA, I (u64 + 1), I 0])
  , ("small: a memory of -1", Constr 0 [I 0, I 0, B hA, I 0, I (-1)])
  , ("large: a 33-byte constructor root", Constr 1 [B long, I 0, I 0, I 0, B hA, I 0, I 0])
  , ("large: a constructor CBOR length of 2^32", Constr 1 [B hA, I (u32 + 1), I 0, I 0, B hA, I 0, I 0])
  , ("large: a constructor memory of 2^64", Constr 1 [B hA, I 0, I (u64 + 1), I 0, B hA, I 0, I 0])
  , ("large: 2^32 fields", Constr 1 [B hA, I 0, I 0, I (u32 + 1), B hA, I 0, I 0])
  , ("large: a 31-byte fields root", Constr 1 [B hA, I 0, I 0, I 0, B short, I 0, I 0])
  , ("large: a memory of 2^64", Constr 1 [B hA, I 0, I 0, I 0, B hA, I 0, I (u64 + 1)])
  , ("map: 2^32 entries", Constr 2 [I (u32 + 1), B hA, I 0, I 0])
  , ("map: an empty root", Constr 2 [I 0, B "", I 0, I 0])
  , ("list: a CBOR length of -1", Constr 3 [I 0, B hA, I (-1), I 0])
  , ("list: a memory of 2^64", Constr 3 [I 0, B hA, I 0, I (u64 + 1)])
  , ("integer: a 31-byte root", Constr 4 [B short, I 0, I 0])
  , ("integer: a CBOR length of 2^32", Constr 4 [B hA, I (u32 + 1), I 0])
  , ("integer: a memory of 2^64", Constr 4 [B hA, I 0, I (u64 + 1)])
  , ("bytes: a 33-byte root", Constr 5 [B long, I 0, I 0, I 0])
  , ("bytes: a length of 2^32", Constr 5 [B hA, I (u32 + 1), I 0, I 0])
  , ("bytes: a length of -1", Constr 5 [B hA, I (-1), I 0, I 0])
  , ("bytes: a CBOR length of 2^32", Constr 5 [B hA, I 0, I (u32 + 1), I 0])
  , ("bytes: a memory of -1", Constr 5 [B hA, I 0, I 0, I (-1)])
  ]

nodeHashCases :: [ProbeCase]
nodeHashCases =
  returns fst (\(_, n) -> [nodeD n]) (B . nodeHash . snd) validNodes
    <> returns (("the node of " <>) . fst) (pure . nodeD . node . snd) (B . nodeHash . node . snd) (labelled shapes)
    <> failing [(l, [d]) | (l, d) <- invalidNodes]

validLinks :: [(String, Link)]
validLinks =
  [ ("widest parts", Link hA u32 u64 hB u32 u64 u64)
  , ("zero parts", Link hA 0 0 emptyList 0 0 0)
  , ("the golden last field", goldenLast)
  , ("the golden fields", goldenFields)
  ]

linkCases :: [ProbeCase]
linkCases =
  returns fst (\(_, l) -> [linkD l]) (B . linkHash . snd) validLinks
    <> failing
      [ ("a 31-byte head", [linkD (Link short 0 0 hB 0 0 0)])
      , ("a head CBOR length of 2^32", [linkD (Link hA (u32 + 1) 0 hB 0 0 0)])
      , ("a head memory of -1", [linkD (Link hA 0 (-1) hB 0 0 0)])
      , ("a 33-byte tail", [linkD (Link hA 0 0 long 0 0 0)])
      , ("a length of 2^32", [linkD (Link hA 0 0 hB (u32 + 1) 0 0)])
      , ("a payload of 2^64", [linkD (Link hA 0 0 hB 0 (u64 + 1) 0)])
      , ("a memory of 2^64", [linkD (Link hA 0 0 hB 0 0 (u64 + 1))])
      ]

pairCases :: [ProbeCase]
pairCases =
  returns
    fst
    (\(_, l) -> [pairLinkD l])
    (B . pairLinkHash . snd)
    [ ("widest parts", PairLink hA u32 u64 hB u32 u64 hA u32 u64 u64)
    , ("zero parts", PairLink hA 0 0 hB 0 0 emptyPairs 0 0 0)
    ]
    <> failing
      [ ("a 31-byte key", [pairLinkD (PairLink short 0 0 hB 0 0 hA 0 0 0)])
      , ("a key CBOR length of 2^32", [pairLinkD (PairLink hA (u32 + 1) 0 hB 0 0 hA 0 0 0)])
      , ("a key memory of 2^64", [pairLinkD (PairLink hA 0 (u64 + 1) hB 0 0 hA 0 0 0)])
      , ("a 33-byte value", [pairLinkD (PairLink hA 0 0 long 0 0 hA 0 0 0)])
      , ("a value CBOR length of -1", [pairLinkD (PairLink hA 0 0 hB (-1) 0 hA 0 0 0)])
      , ("a value memory of -1", [pairLinkD (PairLink hA 0 0 hB 0 (-1) hA 0 0 0)])
      , ("an empty tail", [pairLinkD (PairLink hA 0 0 hB 0 0 "" 0 0 0)])
      , ("a length of 2^32", [pairLinkD (PairLink hA 0 0 hB 0 0 hA (u32 + 1) 0 0)])
      , ("a payload of 2^64", [pairLinkD (PairLink hA 0 0 hB 0 0 hA 0 (u64 + 1) 0)])
      , ("a memory of 2^64", [pairLinkD (PairLink hA 0 0 hB 0 0 hA 0 0 (u64 + 1))])
      ]

-- | The CBOR length and memory are read from any node, in range or not.
fieldCases :: (Node -> Integer) -> [ProbeCase]
fieldCases field =
  returns fst (\(_, n) -> [nodeD n]) (I . field . snd) (validNodes <> [("negative parts", Small 0 0 hA (-5) (-7)), ("negative bytes parts", BytesN hA 0 (-5) (-7))])

bytesCborCases :: [ProbeCase]
bytesCborCases =
  returns show (pure . I) (I . bytesCborLength) [0, 1, 23, 24, 63, 64, 65, 87, 88, 127, 128, 129, 4095, 4096, maxBytesDataLength, maxBytesDataLength + 1, u32]
    <> failing [("-1", [I (-1)]), ("2^32", [I (u32 + 1)])]

integerMemoryCases :: [ProbeCase]
integerMemoryCases = returns intLabel (pure . I) (I . integerMemory) (integers <> [2 ^ (128 :: Int) - 1, 2 ^ (128 :: Int)])

bytesMemoryCases :: [ProbeCase]
bytesMemoryCases =
  returns show (pure . I) (I . bytesMemory) [0, 1, 7, 8, 9, 16, 17, 4096]
    <> [ProbeCase ("length " <> show n) [I n] Succeeds | n <- [-1, -8, -9, -17]]

-- | Values of every shape with the options their node is verified with.
verified :: [(String, Data)]
verified = labelled shapes <> [("sweep value " <> show k, d) | (k, d) <- zip [0 :: Int ..] (take 40 sweep)]

verifyNodeArgs :: Data -> [Data]
verifyNodeArgs d = let (l, p) = options d in [nodeD (node d), l, p]

-- | A link with one part changed.
data Part = Head | HeadLength | HeadMemory | Tail | Length | Payload | Memory
  deriving stock (Show, Enum, Bounded)

changed :: Part -> Link -> Link
changed part (Link h hl hm t n p m) = case part of
  Head -> Link hB hl hm t n p m
  HeadLength -> Link h (hl + 1) hm t n p m
  HeadMemory -> Link h hl (hm + 1) t n p m
  Tail -> Link h hl hm hB n p m
  Length -> Link h hl hm t (n + 1) p m
  Payload -> Link h hl hm t n (p + 1) m
  Memory -> Link h hl hm t n p (m + 1)

-- | The two links of @[I 1, B #"aa"]@.
firstLink, secondLink :: Link
secondLink = fst (prepend (summary (B "\xaa")) noSeq)
firstLink = fst (prepend (summary (I 1)) (snd (prepend (summary (B "\xaa")) noSeq)))

verifyNodeCases :: [ProbeCase]
verifyNodeCases =
  returns fst (verifyNodeArgs . snd) (const (boolD True)) verified
    <> [ ProbeCase "the golden large constructor" [nodeD goldenRoot, some (linkD goldenFields), none] (Returns (boolD True))
       , -- Aiken's verify refuses the node its own semantic summary commits to.
         ProbeCase "constructor 2^512 with the builtin's CBOR length" [nodeD overBuiltin, none, none] (Returns (boolD False))
       , ProbeCase "constructor 2^512 with the computed CBOR length" [nodeD overComputed, none, none] (Returns (boolD True))
       , ProbeCase "the golden bytes node with a CBOR length of 69" [nodeD (BytesN (hex "27bffb36b7607480b9af8e0abd0a28042d953fb5791792e2c0e9c28015cad8f1") 65 69 13), none, none] (Returns (boolD False))
       ]
    <> returns fst snd (const (boolD False)) wrongNodes
    <> failing failingNodes
  where
    two = Constr 0 [I 1, B "\xaa"]
    (twoRoot, twoCbor, twoMemory) = case node two of
      Small _ _ r cl m -> (r, cl, m)
      _ -> error "verifyNodeCases: expected Small"
    twoList = some (linkD firstLink)
    list2 = List [I 1, B "\xaa"]
    (listCbor, listMemory) = case node list2 of
      ListN _ _ cl m -> (cl, m)
      _ -> error "verifyNodeCases: expected ListN"
    large = Constr 200 [I 1, B "\xaa"]
    (lr, lcl, lcm, largeCbor, largeMemory) = case node large of
      Large cr ccl cm _ _ cl m -> (cr, ccl, cm, cl, m)
      _ -> error "verifyNodeCases: expected Large"
    m1 = Map [(I 1, I 2)]
    (mapRoot, mapCbor, mapMemory) = case node m1 of
      MapN _ r cl m -> (r, cl, m)
      _ -> error "verifyNodeCases: expected MapN"
    mapPairs = snd (options m1)
    (ir, icl, im) = case node (I 7) of
      IntN r cl m -> (r, cl, m)
      _ -> error "verifyNodeCases: expected IntN"
    (br, bl, bcl, bm) = case node (B "\xaa") of
      BytesN r n cl m -> (r, n, cl, m)
      _ -> error "verifyNodeCases: expected BytesN"
    wrongNodes =
      [ ("small: another fields root", [nodeD (Small 0 2 hB twoCbor twoMemory), twoList, none])
      , ("small: a pair option", [nodeD (Small 0 2 twoRoot twoCbor twoMemory), twoList, mapPairs])
      , ("small: a CBOR length one over", [nodeD (Small 0 2 twoRoot (twoCbor + 1) twoMemory), twoList, none])
      , ("small: constructor 7 with the length of 0", [nodeD (Small 7 2 twoRoot twoCbor twoMemory), twoList, none])
      , ("small: a memory one over", [nodeD (Small 0 2 twoRoot twoCbor (twoMemory + 1)), twoList, none])
      , ("small: no fields with a list option", [nodeD (Small 0 0 emptyList 3 4), twoList, none])
      , ("small: one field less than the option", [nodeD (Small 0 1 twoRoot twoCbor twoMemory), twoList, none])
      , ("small: no fields and another root", [nodeD (Small 0 0 hA 3 4), none, none])
      , ("list: another root", [nodeD (ListN 2 hB listCbor listMemory), twoList, none])
      , ("list: a pair option", [nodeD (ListN 2 twoRoot listCbor listMemory), twoList, mapPairs])
      , ("list: a CBOR length one under", [nodeD (ListN 2 twoRoot (listCbor - 1) listMemory), twoList, none])
      , ("list: a memory one under", [nodeD (ListN 2 twoRoot listCbor (listMemory - 1)), twoList, none])
      , -- The items' CBOR length is not reached: the root differs first.
        ("list: another root and 2^32 items", [nodeD (ListN (u32 + 1) hB listCbor listMemory), twoList, none])
      , ("large: another fields root", [nodeD (Large lr lcl lcm 2 hB largeCbor largeMemory), twoList, none])
      , ("large: a pair option", [nodeD (Large lr lcl lcm 2 twoRoot largeCbor largeMemory), twoList, mapPairs])
      , ("large: a 31-byte constructor root", [nodeD (Large short lcl lcm 2 twoRoot largeCbor largeMemory), twoList, none])
      , ("large: a constructor CBOR length of 0", [nodeD (Large lr 0 lcm 2 twoRoot (largeCbor - lcl) largeMemory), twoList, none])
      , ("large: a constructor memory of 4", [nodeD (Large lr lcl 4 2 twoRoot largeCbor largeMemory), twoList, none])
      , ("large: a CBOR length one over", [nodeD (Large lr lcl lcm 2 twoRoot (largeCbor + 1) largeMemory), twoList, none])
      , ("large: a memory one over", [nodeD (Large lr lcl lcm 2 twoRoot largeCbor (largeMemory + 1)), twoList, none])
      , -- The fields' CBOR length is not reached: the root differs first.
        ("large: another root and 2^32 fields", [nodeD (Large lr lcl lcm (u32 + 1) hB largeCbor largeMemory), twoList, none])
      , ("map: another root", [nodeD (MapN 1 hB mapCbor mapMemory), none, mapPairs])
      , ("map: another root and 2^32 entries", [nodeD (MapN (u32 + 1) hB mapCbor mapMemory), none, mapPairs])
      , ("map: a list option", [nodeD (MapN 1 mapRoot mapCbor mapMemory), twoList, mapPairs])
      , ("map: a CBOR length one over", [nodeD (MapN 1 mapRoot (mapCbor + 1) mapMemory), none, mapPairs])
      , ("map: a memory one over", [nodeD (MapN 1 mapRoot mapCbor (mapMemory + 1)), none, mapPairs])
      , ("integer: a list option", [nodeD (IntN ir icl im), twoList, none])
      , ("integer: a pair option", [nodeD (IntN ir icl im), none, mapPairs])
      , ("integer: a 33-byte root", [nodeD (IntN long icl im), none, none])
      , ("integer: a CBOR length of 0", [nodeD (IntN ir 0 im), none, none])
      , ("integer: a memory of 4", [nodeD (IntN ir icl 4), none, none])
      , ("bytes: a list option", [nodeD (BytesN br bl bcl bm), twoList, none])
      , ("bytes: a pair option", [nodeD (BytesN br bl bcl bm), none, mapPairs])
      , ("bytes: a 31-byte root", [nodeD (BytesN short bl bcl bm), none, none])
      , ("bytes: a length of -1", [nodeD (BytesN br (-1) bcl bm), none, none])
      , ("bytes: a CBOR length one over", [nodeD (BytesN br bl (bcl + 1) bm), none, none])
      , ("bytes: a memory one over", [nodeD (BytesN br bl bcl (bm + 1)), none, none])
      ]
    failingNodes =
      [ ("small: constructor 128", [nodeD (Small 128 2 twoRoot twoCbor twoMemory), twoList, none])
      , ("small: constructor -1", [nodeD (Small (-1) 2 twoRoot twoCbor twoMemory), twoList, none])
      , ("small: fields without a list option", [nodeD (Small 0 2 twoRoot twoCbor twoMemory), none, none])
      , ("small: a list option with a 31-byte head", [nodeD (Small 0 2 twoRoot twoCbor twoMemory), some (linkD (Link short 1 5 hA 2 3 9)), none])
      , -- The fields' CBOR length is a let used twice: it runs before the conjunction.
        ("small: no fields with an option of payload 2^64", [nodeD (Small 0 0 emptyList 3 4), some (linkD (Link hA 1 5 hA 1 (u64 + 1) 5)), none])
      , ("small: another root and 2^32 fields", [nodeD (Small 0 (u32 + 1) hB twoCbor twoMemory), twoList, none])
      , -- Without the length's lower bound this is False: the option's length is 2.
        ("small: -1 fields with a list option", [nodeD (Small 0 (-1) twoRoot twoCbor twoMemory), twoList, none])
      , ("list: items without a list option", [nodeD (ListN 2 twoRoot listCbor listMemory), none, none])
      , ("large: fields without a list option", [nodeD (Large lr lcl lcm 2 twoRoot largeCbor largeMemory), none, none])
      , ("map: entries without a pair option", [nodeD (MapN 1 mapRoot mapCbor mapMemory), none, none])
      , ("map: a pair option with a 33-byte value", [nodeD (MapN 1 mapRoot mapCbor mapMemory), none, some (pairLinkD (PairLink hA 1 5 long 1 5 emptyPairs 1 2 10))])
      , ("bytes: a length of 2^32", [nodeD (BytesN br (u32 + 1) bcl bm), none, none])
      ]

-- | @verify_constr_small_data_node_v1@ and @verify_list_data_node_v1@ take the node's parts.
smallArgs :: [Data] -> Maybe [Data]
smallArgs = \case
  [Constr 0 fs, l, p] -> Just (fs <> [l, p])
  _ -> Nothing

listArgs :: [Data] -> Maybe [Data]
listArgs = \case
  [Constr 3 fs, l, p] -> Just (fs <> [l, p])
  _ -> Nothing

partsOf :: ([Data] -> Maybe [Data]) -> [ProbeCase] -> [ProbeCase]
partsOf parts cs = [c {args = fields} | c <- cs, Just fields <- [parts c.args]]

linkCheckCases :: [ProbeCase]
linkCheckCases =
  [ ProbeCase "the golden last field" [linkD goldenLast, nodeD goldenBytes, none] (Returns (boolD True))
  , ProbeCase "the golden fields" [linkD goldenFields, nodeD goldenInteger, some (linkD goldenLast)] (Returns (boolD True))
  , ProbeCase "the first of two links" [linkD firstLink, nodeD (node (I 1)), some (linkD secondLink)] (Returns (boolD True))
  , ProbeCase "the second of two links" [linkD secondLink, nodeD (node (B "\xaa")), none] (Returns (boolD True))
  , ProbeCase "a last link given a tail" [linkD secondLink, nodeD (node (B "\xaa")), some (linkD secondLink)] (Returns (boolD False))
  , ProbeCase "a first link given no tail" [linkD firstLink, nodeD (node (I 1)), none] (Returns (boolD False))
  , ProbeCase "another head node" [linkD firstLink, nodeD (node (I 2)), some (linkD secondLink)] (Returns (boolD False))
  , -- The tail's root is hashed only once the head's checks hold.
    ProbeCase "another head and a tail with a 31-byte head" [linkD (changed Head firstLink), nodeD (node (I 1)), some (linkD (Link short 1 5 hA 1 1 5))] (Returns (boolD False))
  ]
    <> [ ProbeCase ("the first link with its " <> show part <> " changed") [linkD (changed part firstLink), nodeD (node (I 1)), some (linkD secondLink)] (Returns (boolD False))
       | part <- [minBound .. maxBound]
       ]
    <> [ ProbeCase ("the last link with its " <> show part <> " changed") [linkD (changed part secondLink), nodeD (node (B "\xaa")), none] (Returns (boolD False))
       | part <- [minBound .. maxBound]
       ]
    <> failing
      [ ("a head node with a 31-byte root", [linkD firstLink, nodeD (IntN short 1 5), some (linkD secondLink)])
      , ("a tail with a 33-byte tail root", [linkD firstLink, nodeD (node (I 1)), some (linkD (Link hA 1 5 long 1 1 5))])
      ]
    <> [ ProbeCase ("link " <> show k <> " of sweep value " <> show i) [linkD l, nodeD (node x), maybe none (some . linkD) t] (Returns (boolD True))
       | (i, List xs) <- zip [0 :: Int ..] sweep
       , let links = linksOf xs
       , (k, (l, x, t)) <- zip [0 :: Int ..] (zip3 links xs (fmap Just (drop 1 links) <> [Nothing]))
       ]
  where
    linksOf xs = [l | Just l <- fst . commit <$> takeWhile (not . null) (iterate (drop 1) xs)]

prependCases :: [ProbeCase]
prependCases =
  [ ProbeCase ("onto " <> show n <> " items") [summD (summary x), seqD (snd (commit rest))] (Returns (seqD (snd (commit (x : rest)))))
  | (n, x, rest) <- [(0 :: Int, I 1, []), (1, B "\xaa", [I 1]), (3, List [], [I 1, B "", Map []])]
  ]
    <> [ ProbeCase "the widest parts" [summD (Summ hA u32 (u64 - 1)), seqD (Seqn hB (u32 - 1) (u64 - u32) 1)] (Returns (seqD (snd (prepend (Summ hA u32 (u64 - 1)) (Seqn hB (u32 - 1) (u64 - u32) 1)))))
       , ProbeCase "a negative tail memory" [summD (Summ hA 0 5), seqD (Seqn hB 0 0 (-5))] (Returns (seqD (snd (prepend (Summ hA 0 5) (Seqn hB 0 0 (-5))))))
       ]
    <> failing
      [ ("a 31-byte head", [summD (Summ short 0 0), seqD noSeq])
      , ("a head CBOR length of 2^32", [summD (Summ hA (u32 + 1) 0), seqD noSeq])
      , ("a head memory of -1 and a tail memory of 1", [summD (Summ hA 0 (-1)), seqD (Seqn hB 0 0 1)])
      , ("a 33-byte tail", [summD (Summ hA 0 0), seqD (Seqn long 0 0 0)])
      , ("a tail of 2^32 - 1 items", [summD (Summ hA 0 0), seqD (Seqn hB u32 0 0)])
      , ("a payload of 2^64", [summD (Summ hA 1 0), seqD (Seqn hB 0 u64 0)])
      , ("a memory of 2^64", [summD (Summ hA 0 1), seqD (Seqn hB 0 0 u64)])
      ]

prependPairCases :: [ProbeCase]
prependPairCases =
  [ ProbeCase ("onto " <> show n <> " entries") [summD (summary k), summD (summary v), seqD (snd (commitPairs rest))] (Returns (seqD (snd (commitPairs ((k, v) : rest)))))
  | (n, k, v, rest) <- [(0 :: Int, I 1, I 2, []), (1, B "", List [], [(I 1, I 2)])]
  ]
    <> [ ProbeCase "the widest parts" [summD wk, summD wv, seqD wt] (Returns (seqD (snd (prependPair wk wv wt))))
       ]
    <> failing
      [ ("a 31-byte key", [summD (Summ short 0 0), summD (Summ hA 0 0), seqD noPairs])
      , ("a key CBOR length of 2^32", [summD (Summ hA (u32 + 1) 0), summD (Summ hA 0 0), seqD noPairs])
      , ("a key memory of -1", [summD (Summ hA 0 (-1)), summD (Summ hA 0 1), seqD noPairs])
      , ("a 33-byte value", [summD (Summ hA 0 0), summD (Summ long 0 0), seqD noPairs])
      , ("a value CBOR length of 2^32", [summD (Summ hA 0 0), summD (Summ hA (u32 + 1) 0), seqD noPairs])
      , ("a value memory of 2^64", [summD (Summ hA 0 0), summD (Summ hA 0 (u64 + 1)), seqD noPairs])
      , ("an empty tail", [summD (Summ hA 0 0), summD (Summ hA 0 0), seqD (Seqn "" 0 0 0)])
      , ("a tail of 2^32 - 1 entries", [summD (Summ hA 0 0), summD (Summ hA 0 0), seqD (Seqn hB u32 0 0)])
      , ("a payload of 2^64", [summD (Summ hA 1 0), summD (Summ hA 0 0), seqD (Seqn hB 0 u64 0)])
      , ("a memory of 2^64", [summD (Summ hA 0 1), summD (Summ hA 0 0), seqD (Seqn hB 0 0 u64)])
      ]
  where
    wk = Summ hA u32 1
    wv = Summ hB (u32 - 1) 2
    wt = Seqn hA (u32 - 1) (u64 - 2 * u32) (u64 - 3)

-- | The summary of a node of fields.
listCbor :: Integer -> Integer -> Integer
listCbor n p = if n == 0 then 1 else 2 + p

mapCbor :: Integer -> Integer -> Integer
mapCbor n p = len (cborHead 5 n) + p

smallCases :: [ProbeCase]
smallCases =
  [ ProbeCase ("constructor " <> show c <> " of " <> show (length fs) <> " fields") [I c, seqD (snd (commit fs))] (Returns (summD (summary (Constr c fs))))
  | c <- [0, 6, 7, 127]
  , fs <- [[], [I 1, B "\xaa"]]
  ]
    <> [ProbeCase "the widest parts" [I 6, seqD wide] (Returns (summD (summOf (Small 6 u32 hA u64 u64))))]
    <> [ProbeCase "fields of memory -4" [I 0, seqD (Seqn hA 1 0 (-4))] (Returns (summD (summOf (Small 0 1 hA 4 0))))]
    <> failing
      [ ("constructor 128", [I 128, seqD noSeq])
      , ("constructor -1", [I (-1), seqD noSeq])
      , ("2^32 fields", [I 0, seqD (Seqn hA (u32 + 1) 0 0)])
      , ("no fields of payload -1", [I 0, seqD (Seqn emptyList 0 (-1) 0)])
      , ("a 31-byte root", [I 0, seqD (Seqn short 0 0 0)])
      , ("a CBOR length of 2^64", [I 6, seqD (Seqn hA 1 (u64 - 3) 0)])
      , ("constructor 7 at a CBOR length of 2^64", [I 7, seqD (Seqn hA 1 (u64 - 4) 0)])
      , ("a memory of 2^64", [I 0, seqD (Seqn hA 0 0 (u64 - 3))])
      ]
  where
    wide = Seqn hA u32 (u64 - 4) (u64 - 4)

largeCases :: [ProbeCase]
largeCases =
  [ ProbeCase ("constructor " <> intLabel c) [I c, B hA, seqD (snd (commit fs))] (Returns (summD (largeOf c hA fs)))
  | c <- [128, 255, 256, 65535, 65536, u32, u32 + 1, u64, u64 + 1, 2 ^ (200 :: Int), overIndex - 1, overIndex]
  , let fs = [I 1]
  ]
    <> [ProbeCase "a large constructor's own summary" [I 300, B (blobRoot (serialise (I 300))), seqD (snd (commit [I 1, B "\xaa"]))] (Returns (summD (summary (Constr 300 [I 1, B "\xaa"]))))]
    <> failing
      [ ("constructor 127", [I 127, B hA, seqD noSeq])
      , ("a 31-byte constructor root", [I 128, B short, seqD noSeq])
      , ("2^32 fields", [I 128, B hA, seqD (Seqn hA (u32 + 1) 0 0)])
      , ("no fields of payload 2^64", [I 128, B hA, seqD (Seqn emptyList 0 (u64 + 1) 0)])
      , ("a 33-byte fields root", [I 128, B hA, seqD (Seqn long 0 0 0)])
      , ("a CBOR length of 2^64", [I 128, B hA, seqD (Seqn hA 1 (u64 - 6) 0)])
      ]
  where
    largeOf c r fs =
      let Seqn root n p m = snd (commit fs)
          enc = serialise (I c)
       in summOf (Large r (len enc) (4 + integerMemory c) n root (3 + len enc + listCbor n p) (4 + m))

fromCborCases :: [ProbeCase]
fromCborCases =
  [ ProbeCase label [B hA, I ccl, I cm, seqD fields] (Returns (summD (summOf (Large hA ccl cm n r (3 + ccl + listCbor n p) (4 + m)))))
  | (label, ccl, cm, fields@(Seqn r n p m)) <-
      [ ("the least constructor parts", 1, 5, noSeq)
      , ("the widest constructor parts", u32, u64, Seqn hB 2 10 20)
      , ("the widest fields", 1, 5, Seqn hB u32 (u64 - 6) (u64 - 4))
      ]
  ]
    <> failing
      [ ("a 31-byte constructor root", [B short, I 1, I 5, seqD noSeq])
      , ("a constructor CBOR length of 0", [B hA, I 0, I 5, seqD noSeq])
      , ("a constructor CBOR length of 2^32", [B hA, I (u32 + 1), I 5, seqD noSeq])
      , ("a constructor memory of 4", [B hA, I 1, I 4, seqD noSeq])
      , ("a constructor memory of 2^64", [B hA, I 1, I (u64 + 1), seqD noSeq])
      , ("2^32 fields", [B hA, I 1, I 5, seqD (Seqn hB (u32 + 1) 0 0)])
      , ("fields of payload -1", [B hA, I 1, I 5, seqD (Seqn hB 1 (-1) 0)])
      , ("a CBOR length of 2^64", [B hA, I 1, I 5, seqD (Seqn hB 1 (u64 - 5) 0)])
      , ("a memory of 2^64", [B hA, I 1, I 5, seqD (Seqn hB 1 0 (u64 - 3))])
      ]

listSummaryCases :: [ProbeCase]
listSummaryCases =
  [ ProbeCase (show (length xs) <> " items") [seqD (snd (commit xs))] (Returns (summD (summary (List xs))))
  | xs <- [[], [I 1], [I 1, B "", List [], Map []]]
  ]
    <> [ ProbeCase "the widest parts" [seqD (Seqn hA u32 (u64 - 2) (u64 - 4))] (Returns (summD (summOf (ListN u32 hA u64 u64))))
       , ProbeCase "no items of payload 2^64 - 1" [seqD (Seqn emptyList 0 u64 0)] (Returns (summD (summOf (ListN 0 emptyList 1 4))))
       ]
    <> failing
      [ ("2^32 items", [seqD (Seqn hA (u32 + 1) 0 0)])
      , ("no items of payload 2^64", [seqD (Seqn emptyList 0 (u64 + 1) 0)])
      , ("no items of payload -1", [seqD (Seqn emptyList 0 (-1) 0)])
      , ("a CBOR length of 2^64", [seqD (Seqn hA 1 (u64 - 1) 0)])
      , ("a 31-byte root", [seqD (Seqn short 1 1 1)])
      , ("a memory of 2^64", [seqD (Seqn hA 1 1 (u64 - 3))])
      ]

mapSummaryCases :: [ProbeCase]
mapSummaryCases =
  [ ProbeCase (show (length ps) <> " entries") [seqD (snd (commitPairs ps))] (Returns (summD (summary (Map ps))))
  | ps <- [[], [(I 1, I 2)], [(I k, I k) | k <- [0 .. 23]], [(I k, I k) | k <- [0 .. 24]]]
  ]
    <> [ ProbeCase (show n <> " entries in range") [seqD (Seqn hA n 10 20)] (Returns (summD (summOf (MapN n hA (mapCbor n 10) 24))))
       | n <- [23, 24, 255, 256, 65535, 65536, u32]
       ]
    <> [ProbeCase "a payload of 2^64 - 6" [seqD (Seqn hA u32 (u64 - 5) 0)] (Returns (summD (summOf (MapN u32 hA u64 4))))]
    <> failing
      [ ("2^32 entries", [seqD (Seqn hA (u32 + 1) 0 0)])
      , ("a payload of 2^64", [seqD (Seqn hA 1 (u64 + 1) 0)])
      , ("a payload of -1", [seqD (Seqn hA 1 (-1) 0)])
      , ("a CBOR length of 2^64", [seqD (Seqn hA u32 (u64 - 4) 0)])
      , ("a 33-byte root", [seqD (Seqn long 1 1 1)])
      , ("a memory of -5", [seqD (Seqn hA 1 1 (-5))])
      ]

integerSummaryCases :: [ProbeCase]
integerSummaryCases =
  returns intLabel (\n -> [I n, B hA]) (\n -> summD (summOf (IntN hA (len (serialise (I n))) (4 + integerMemory n)))) integers
    <> failing [("a 31-byte root", [I 1, B short]), ("a 33-byte root", [I 1, B long])]

-- | The lengths in range, which the unchecked form takes too.
bytesSummaryReturns :: [ProbeCase]
bytesSummaryReturns =
  returns show (\n -> [I n, B hA]) (\n -> summD (summOf (BytesN hA n (bytesCborLength n) (4 + bytesMemory n)))) [0, 1, 23, 24, 64, 65, 87, 88, 4095, 4096, maxBytesDataLength]

bytesSummaryCases :: [ProbeCase]
bytesSummaryCases =
  bytesSummaryReturns
    <> failing
      [ ("-1", [I (-1), B hA])
      , ("the first length whose CBOR length is 2^32", [I (maxBytesDataLength + 1), B hA])
      , ("2^32", [I (u32 + 1), B hA])
      , ("a 31-byte root", [I 1, B short])
      ]

commitCases :: [ProbeCase]
commitCases =
  returns (\xs -> show (length xs) <> " items") (pure . List) (seqD . snd . commit) [[], [I 1], [B "", List [I 1]], take 8 shapes]
    <> [ ProbeCase ("sweep list " <> show k) [List xs] (Returns (seqD (snd (commit xs)))) | (k, List xs) <- zip [0 :: Int ..] sweep]
    <> failing [("an item of 16,385 bytes", [List [I 1, B (blob 16385)]])]

semanticCases :: [ProbeCase]
semanticCases =
  returns fst (pure . snd) (summD . summary . snd) (labelled shapes)
    <> failing
      [ ("16,385 bytes", [B (blob 16385)])
      , ("an integer of 16,385 bytes of CBOR", [I (2 ^ (8 * 16390 :: Int))])
      , ("constructor -1", [Constr (-1) []])
      , ("a constructor of 16,385 bytes of CBOR", [Constr (2 ^ (8 * 16390 :: Int)) []])
      , ("a nested item of 16,385 bytes", [Map [(I 1, List [B (blob 16385)])]])
      ]

sweepCases :: [ProbeCase]
sweepCases = [ProbeCase ("sweep value " <> show k) [d] (Returns (summD (summary d))) | (k, d) <- zip [0 :: Int ..] sweep]

-- Twins in "Midgard.Lib.ScriptDecode" ---------------------------------------------

-- | The integer's summary through the magnitude sink, its magnitude pushed in one piece.
pmagSummary :: Term s PInteger -> Term s PData
pmagSummary n =
  plet (n #< 0) $ \negative ->
    plet (pif negative (-1 - n) n) $ \m ->
      punpair (pmagFinish # (pmagPush # pmagNew negative # (pintegerToByteString # pmostSignificantFirst # 0 # m))) const

twins :: Ledger -> TestTree
twins ledger =
  testGroup
    "twins in Midgard.Lib.ScriptDecode"
    [ run "hash_blob_chunk" (plam $ \a -> pB (phashBlobChunk # str 0 a)) (drop 1 chunkCases)
    , run "bounded_blob_root" (plam $ \a -> pB (psinkRoot # (psinkPush # pemptySink # str 0 a))) blobCases
    , run "hash_data_node" (plam $ \a -> pat 0 (pconstrFields (intNode (pconstrFields (arg 0 a))))) intNodes
    , run "bytes_data_summary" (plam $ \a -> pbytesSummary # num 0 a # str 1 a) bytesSummaryReturns
    , run
        "integer_data_summary"
        (plam $ \a -> pintegerSummary # num 0 a)
        [ProbeCase (intLabel n) [I n, B (chunkHash (serialise (I n)))] (Returns (summD (summary (I n)))) | n <- integers, BS.length (serialise (I n)) <= 4095]
    , run
        "semantic_data_summary"
        (plam $ \a -> pshortBytesSummary # (pasByteStr # arg 0 a))
        [ProbeCase (bytesLabel n) [B (blob n)] (Returns (summD (summary (B (blob n))))) | n <- byteLengths, n <= 4095]
    , run
        "semantic_data_summary"
        (plam $ \a -> pmagSummary (pasInt # arg 0 a))
        [ProbeCase (intLabel n) [I n] (Returns (summD (summary (I n)))) | n <- integers <> [2 ^ (8 * 4090 :: Int), -(2 ^ (8 * 8000 :: Int))]]
    ]
  where
    run function = probe ledger ("cek_data_v1." <> function <> ".mint")
    intNode fs = pintegerNode # (pasByteStr # pat 0 fs) # (pasInt # pat 1 fs) # (pasInt # pat 2 fs)
    intNodes = [ProbeCase l [nodeD n] (Returns (B (nodeHash n))) | (l, n@IntN {}) <- validNodes]

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "cek_data_v1"
    [ modelChecks
    , run "hash_blob_chunk" (plam $ \a -> pB (phashBlobChunkChecked # str 0 a)) (chunkCases <> failing [("4,096 bytes", [B (blob 4096)])])
    , run "bounded_blob_root" (plam $ \a -> pB (pboundedBlobRoot # str 0 a)) (blobCases <> failing [("16,385 bytes", [B (blob 16385)])])
    , run "hash_data_node" (plam $ \a -> pB (phashDataNode # arg 0 a)) nodeHashCases
    , run "hash_data_list_node" (plam $ \a -> pB (phashDataListNode # arg 0 a)) linkCases
    , run "hash_data_pair_node" (plam $ \a -> pB (phashDataPairNode # arg 0 a)) pairCases
    , run "empty_data_list_root" (plam $ \_ -> pB (pconstant emptyDataListRoot)) [ProbeCase "the root" [] (Returns (B emptyList))]
    , run "empty_data_pair_root" (plam $ \_ -> pB (pconstant emptyDataPairRoot)) [ProbeCase "the root" [] (Returns (B emptyPairs))]
    , run "data_node_cbor_length" (plam $ \a -> pI (pdataNodeCborLength # arg 0 a)) (fieldCases nodeCbor)
    , run "data_node_memory" (plam $ \a -> pI (pdataNodeMemory # arg 0 a)) (fieldCases nodeMemory)
    , run "bytes_data_cbor_length" (plam $ \a -> pI (pbytesDataCborLength # num 0 a)) bytesCborCases
    , run
        "verify_constr_small_data_node"
        (plam $ \a -> bool (pverifyConstrSmallDataNode # num 0 a # num 1 a # str 2 a # num 3 a # num 4 a # arg 5 a # arg 6 a))
        (partsOf smallArgs verifyNodeCases)
    , run
        "verify_list_data_node"
        (plam $ \a -> bool (pverifyListDataNode # num 0 a # str 1 a # num 2 a # num 3 a # arg 4 a # arg 5 a))
        (partsOf listArgs verifyNodeCases)
    , run "verify_data_node" (plam $ \a -> bool (pverifyDataNode # arg 0 a # arg 1 a # arg 2 a)) verifyNodeCases
    , run "verify_data_list_link" (plam $ \a -> bool (pverifyDataListLink # arg 0 a # arg 1 a # arg 2 a)) linkCheckCases
    , run "integer_memory_size" (plam $ \a -> pI (pintegerMemory # num 0 a)) integerMemoryCases
    , run "bytes_memory_size" (plam $ \a -> pI (pbytesMemory # num 0 a)) bytesMemoryCases
    , run "empty_data_list_summary" (plam $ \_ -> pemptyDataListSummary) [ProbeCase "the summary" [] (Returns (seqD noSeq))]
    , run "empty_data_pair_summary" (plam $ \_ -> pemptyDataPairSummary) [ProbeCase "the summary" [] (Returns (seqD noPairs))]
    , run "prepend_data_list_summary" (plam $ \a -> pprependDataListSummary # arg 0 a # arg 1 a) prependCases
    , run "prepend_data_pair_summary" (plam $ \a -> pprependDataPairSummary # arg 0 a # arg 1 a # arg 2 a) prependPairCases
    , run "small_constr_data_summary" (plam $ \a -> psmallConstrDataSummary # num 0 a # arg 1 a) smallCases
    , run "large_constr_data_summary" (plam $ \a -> plargeConstrDataSummary # num 0 a # str 1 a # arg 2 a) largeCases
    , run
        "large_constr_data_summary_from_cbor"
        (plam $ \a -> plargeConstrDataSummaryFromCbor # str 0 a # num 1 a # num 2 a # arg 3 a)
        fromCborCases
    , run "list_data_summary" (plam $ \a -> plistDataSummary # arg 0 a) listSummaryCases
    , run "map_data_summary" (plam $ \a -> pmapDataSummary # arg 0 a) mapSummaryCases
    , run "integer_data_summary" (plam $ \a -> pintegerDataSummary # num 0 a # str 1 a) integerSummaryCases
    , run "bytes_data_summary" (plam $ \a -> pbytesDataSummary # num 0 a # str 1 a) bytesSummaryCases
    , run "commit_data_list" (plam $ \a -> pcommitDataList # (pasList # arg 0 a)) commitCases
    , run "semantic_data_summary" (plam $ \a -> psemanticDataSummary # arg 0 a) semanticCases
    , testGroup "sweep" [run "semantic_data_summary" (plam $ \a -> psemanticDataSummary # arg 0 a) sweepCases]
    , -- Aiken differs: its summary of this value is that of 'overBuiltin'.
      testCase "semantic_data_summary of constructor 2^512 holds the computed CBOR length" $
        plift (psemanticDataSummary # pconstant over) @?= summD (summOf overComputed)
    , twins ledger
    ]
  where
    run function = probe ledger ("cek_data_v1." <> function <> ".mint")
