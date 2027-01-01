{- | A model of the ledger-output kernel in plain Haskell, written from the
Aiken sources and, for a Cardano value's size, from the ledger's CDDL
(@value = coin / [coin, multiasset]@). It shares nothing with the port: its
CBOR is "Kernels.Cbor.Model", its hashes the builtins'.

A function that can fail the script returns 'Nothing' for the failure.
-}
module Kernels.LedgerOutput.Model (
  -- * Bytes
  hx,
  blake,
  blake224,
  uintC,
  intC,
  bytesC,

  -- * Frontiers and items
  branch,
  peaksOf,
  pathOf,
  frontierWf,
  frontierCommitment,
  verifyMembership,
  itemCommitment,
  chunkHash,

  -- * Summaries
  Summary (..),
  Seq (..),
  summaryD,
  seqD,
  peaksD,
  emptyPairs,
  prependPair,
  mapSummary,
  bytesSummary,
  intSummary,

  -- * Value controls
  Control (..),
  Witness (..),
  controlD,
  controlWire,
  witnessD,
  controlWf,
  initialControl,
  encodeControl,
  controlFields,
  controlShape,
  readField,
  finalizeRaw,
  stepM,
  finalizeM,

  -- * Addresses
  Addr (..),
  addrD,
  encodeAddr,
  decodeAddr,

  -- * Descriptors
  Desc (..),
  descD,
  descWf,
  encodeDesc,
  descItems,
  decodeDesc,
  schemaDesc,
  assetLeaf,

  -- * Outputs
  Output (..),
  outputD,
  encodeOutput,
  assembleM,

  -- * Bridged policies
  l2Policy,
  sortUnique,
  project,
) where

import Control.Monad (guard)
import Data.Bits (shiftL, testBit)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.List (groupBy, nub, sortOn)
import Data.Function (on)
import Kernels.Cbor.Model (decode, headAt, minimalHead, serialise)
import PlutusLedgerApi.V3 (Data (B, Constr, I, List, Map))
import PlutusTx.Builtins qualified as Builtins

-- Bytes ---------------------------------------------------------------------------

hx :: ByteString -> ByteString
hx = either error id . Base16.decode

blake, blake224 :: ByteString -> ByteString
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin
blake224 = Builtins.fromBuiltin . Builtins.blake2b_224 . Builtins.toBuiltin

-- | An unsigned integer below @2^64@ under its shortest head.
uintC :: Integer -> ByteString
uintC = minimalHead 0

-- | @cbor.serialise@ of any integer.
intC :: Integer -> ByteString
intC = serialise . I

-- | A definite byte string under its shortest head.
bytesC :: ByteString -> ByteString
bytesC b = minimalHead 2 (toInteger (BS.length b)) <> b

u32, u64 :: Integer -> Bool
u32 n = 0 <= n && n <= 4_294_967_295
u64 n = 0 <= n && n <= 18_446_744_073_709_551_615

len :: ByteString -> Integer
len = toInteger . BS.length

-- Frontiers -----------------------------------------------------------------------

branch :: ByteString -> ByteString -> ByteString
branch l r = blake ("MidgardValidationMerkleBranchV1" <> l <> r)

full :: [ByteString] -> ByteString
full [x] = x
full xs = branch (full l) (full r) where (l, r) = splitAt (length xs `div` 2) xs

-- | The blocks of leaves under each peak, highest first, with their heights.
blocks :: [ByteString] -> [(Int, [ByteString])]
blocks leaves = go 31 leaves
  where
    go h rest
      | h < 0 = []
      | testBit (length leaves) h = let (mine, others) = splitAt (1 `shiftL` h) rest in (h, mine) : go (h - 1) others
      | otherwise = go (h - 1) rest

-- | The peaks, lowest first.
peaksOf :: [ByteString] -> [(Integer, ByteString)]
peaksOf leaves = reverse [(toInteger h, full b) | (h, b) <- blocks leaves]

-- | The siblings of the leaf at an index, lowest first.
pathOf :: [ByteString] -> Int -> [ByteString]
pathOf leaves index = go (blocks leaves) index
  where
    go ((_, b) : more) at
      | at < length b = within b at
      | otherwise = go more (at - length b)
    go [] _ = error "pathOf: no such leaf"
    within [_] _ = []
    within xs at
      | at < half = within l at <> [full r]
      | otherwise = within r (at - half) <> [full l]
      where
        half = length xs `div` 2
        (l, r) = splitAt half xs

-- | @frontier_is_well_formed@.
frontierWf :: Integer -> [(Integer, ByteString)] -> Bool
frontierWf count peaks =
  u32 count
    && fmap fst peaks == [h | h <- [0 .. 31], testBit count (fromInteger h)]
    && all ((== 32) . BS.length . snd) peaks

-- | @frontier_commitment@.
frontierCommitment :: Integer -> [(Integer, ByteString)] -> Maybe ByteString
frontierCommitment count peaks = do
  guard (frontierWf count peaks)
  Just . blake $
    "MidgardValidationMerkleFrontierV1"
      <> uintC count
      <> minimalHead 4 (toInteger (length peaks))
      <> mconcat ["\x82" <> uintC h <> bytesC hash | (h, hash) <- peaks]

-- | @verify_membership@: 'Nothing' for a sibling that is not 32 bytes in a path of the right length.
verifyMembership :: Integer -> [(Integer, ByteString)] -> Integer -> ByteString -> [ByteString] -> Maybe Bool
verifyMembership count peaks index leaf siblings
  | not (frontierWf count peaks && 0 <= index && index < count && BS.length leaf == 32) = Just False
  | toInteger (length siblings) /= height = Just False
  | any ((/= 32) . BS.length) siblings = Nothing
  | otherwise = Just (climb local leaf siblings == peak)
  where
    (height, local) = locate (reverse (fst <$> peaks)) 0
    locate (h : more) offset
      | index < offset + 2 ^ h = (h, index - offset)
      | otherwise = locate more (offset + 2 ^ h)
    locate [] _ = error "verifyMembership: no peak"
    peak = head [hash | (h, hash) <- peaks, h == height]
    climb _ current [] = current
    climb at current (s : more) = climb (at `div` 2) (if even at then branch current s else branch s current) more

-- | @bounded_item_v1.hash_chunk@.
chunkHash :: Integer -> Integer -> Integer -> ByteString -> ByteString
chunkHash field item index chunk =
  blake ("MidgardBoundedItemChunkV1\x85\x01" <> intC field <> intC item <> intC index <> bytesC chunk)

-- | @bounded_item_v1.from_bytes@: chunks of 4,095 bytes, at least one.
itemCommitment :: Integer -> Integer -> ByteString -> ByteString
itemCommitment field item bytes =
  blake ("MidgardBoundedItemCommitmentV1\x85\x01" <> intC field <> intC item <> intC (len bytes) <> bytesC root)
  where
    chunks = case cut bytes of [] -> [""]; cs -> cs
    cut b = if BS.null b then [] else BS.take 4095 b : cut (BS.drop 4095 b)
    leaves = zipWith (chunkHash field item) [0 ..] chunks
    root = maybe (error "itemCommitment") id (frontierCommitment (toInteger (length leaves)) (peaksOf leaves))

-- Summaries -----------------------------------------------------------------------

data Summary = Summary {sRoot :: ByteString, sLength :: Integer, sMemory :: Integer}
  deriving stock (Eq, Show)

data Seq = Seq {qRoot :: ByteString, qCount :: Integer, qPayload :: Integer, qMemory :: Integer}
  deriving stock (Eq, Show)

summaryD :: Summary -> Data
summaryD (Summary r c m) = Constr 0 [B r, I c, I m]

seqD :: Seq -> Data
seqD (Seq r n p m) = Constr 0 [B r, I n, I p, I m]

peaksD :: [(Integer, ByteString)] -> Data
peaksD peaks = List [Constr 0 [I h, B hash] | (h, hash) <- peaks]

summaryWf :: Summary -> Bool
summaryWf (Summary r c m) = BS.length r == 32 && u64 c && u64 m

seqWf :: Seq -> Bool
seqWf (Seq r n p m) = BS.length r == 32 && u32 n && u64 p && u64 m

emptyPairs :: Seq
emptyPairs = Seq (blake "MidgardCekDataPairNodeV1\x80") 0 0 0

node :: ByteString -> ByteString
node preimage = blake ("MidgardCekDataNodeV1" <> preimage)

-- | @prepend_data_pair_summary_v1@; the pair node's encoding refuses what does not fit.
prependPair :: Summary -> Summary -> Seq -> Maybe Seq
prependPair (Summary kr kc km) (Summary vr vc vm) (Seq tr tn tp tm) = do
  let n = tn + 1
      p = kc + vc + tp
      m = km + vm + tm
  guard (all ((== 32) . BS.length) [kr, vr, tr] && all u32 [kc, vc, n] && all u64 [km, vm, p, m])
  Just (Seq (blake ("MidgardCekDataPairNodeV1\x8a" <> bytesC kr <> uintC kc <> uintC km <> bytesC vr <> uintC vc <> uintC vm <> bytesC tr <> uintC n <> uintC p <> uintC m)) n p m)

-- | @map_data_summary_v1@.
mapSummary :: Seq -> Maybe Summary
mapSummary (Seq r n p m) = do
  guard (u32 n && u64 p && BS.length r == 32)
  let c = (if n < 24 then 1 else if n <= 255 then 2 else if n <= 65_535 then 3 else 5) + p
      memory = 4 + m
  guard (u64 c && u64 memory)
  Just (Summary (node ("\x85\x02" <> uintC n <> bytesC r <> uintC c <> uintC memory)) c memory)

chunkRoot :: ByteString -> ByteString
chunkRoot b = blake ("MidgardCekBlobChunkV1" <> bytesC b)

-- | @semantic_data_summary_v1@ of a byte string of at most 64 bytes.
bytesSummary :: ByteString -> Summary
bytesSummary b = Summary (node ("\x85\x05" <> bytesC (chunkRoot b) <> uintC (len b) <> uintC c <> uintC m)) c m
  where
    c = len (serialise (B b))
    m = 4 + (if BS.null b then 1 else (len b - 1) `div` 8 + 1)

-- | @semantic_data_summary_v1@ of an integer.
intSummary :: Integer -> Summary
intSummary n = Summary (node ("\x84\x04" <> bytesC (chunkRoot e) <> uintC (len e) <> uintC m)) (len e) m
  where
    e = intC n
    m = 4 + words64 (abs n)
    words64 v = if v < 2 ^ (64 :: Integer) then 1 else 1 + words64 (v `div` 2 ^ (64 :: Integer))

-- Value controls ------------------------------------------------------------------

data Control = Control
  { cVersion :: Integer
  , cStage :: Integer
  , cRemaining :: Integer
  , cPolicy :: ByteString
  , cAssets :: Seq
  , cEntries :: Seq
  , cResult :: Maybe Summary
  }
  deriving stock (Eq, Show)

data Witness = NoWitness | Asset ByteString ByteString Integer [ByteString]
  deriving stock (Eq, Show)

optionD :: Maybe Data -> Data
optionD = maybe (Constr 1 []) (\d -> Constr 0 [d])

-- | The @Data@ of the Aiken record.
controlD :: Control -> Data
controlD (Control v s r p a e res) = Constr 0 [I v, I s, I r, B p, seqD a, seqD e, optionD (summaryD <$> res)]

-- | The @Data@ @control_from_data_v1@ reads: lists where the wire has arrays.
controlWire :: Control -> Data
controlWire (Control v s r p a e res) =
  List [I v, I s, I r, B p, wireSeq a, wireSeq e, optionD ((\(Summary x c m) -> List [B x, I c, I m]) <$> res)]
  where
    wireSeq (Seq x n pl m) = List [B x, I n, I pl, I m]

witnessD :: Witness -> Data
witnessD NoWitness = Constr 0 []
witnessD (Asset p n q s) = Constr 1 [B p, B n, I q, List (B <$> s)]

-- | @control_is_well_formed@.
controlWf :: Control -> Bool
controlWf (Control v s r p a e res) =
  v == 1
    && 0 <= s
    && s <= 2
    && u32 r
    && (BS.null p || BS.length p == 28)
    && seqWf a
    && seqWf e
    && maybe (s /= 2) (\x -> s == 2 && summaryWf x) res
    && if s == 2
      then r == 0 && BS.null p && a == emptyPairs && e == emptyPairs
      else (not (BS.null p) || a == emptyPairs) && (s /= 1 || r == 0)

-- | @initial_control_v1@.
initialControl :: Integer -> Maybe Control
initialControl n = let c = Control 1 0 n "" emptyPairs emptyPairs Nothing in c <$ guard (controlWf c)

-- | @encode_control_v1@.
encodeControl :: Control -> Maybe ByteString
encodeControl c@(Control _ s r p a e res) = do
  guard (controlWf c)
  Just ("\x87\x01" <> intC s <> intC r <> bytesC p <> encSeq a <> encSeq e <> maybe "\xd8\x7a\x80" (\x -> "\xd8\x79\x9f" <> encSummary x <> "\xff") res)
  where
    encSeq (Seq x n pl m) = "\x84" <> bytesC x <> intC n <> intC pl <> intC m

encSummary :: Summary -> ByteString
encSummary (Summary x c m) = "\x83" <> bytesC x <> intC c <> intC m

-- | @control_fields_v1@ of decoded @Data@.
controlFields :: Data -> Maybe Control
controlFields = \case
  List [I v, I s, I r, B p, a, e, res] -> Control v s r p <$> fromSeq a <*> fromSeq e <*> fromOption res
  _ -> Nothing
  where
    fromSeq = \case List [B x, I n, I pl, I m] -> Just (Seq x n pl m); _ -> Nothing
    fromOption = \case
      Constr 1 [] -> Just Nothing
      Constr 0 [List [B x, I c, I m]] -> Just (Just (Summary x c m))
      _ -> Nothing

{- | What the compiled @control_fields_v1@ keeps of decoded @Data@: the twelve
scalar items in order, and the result's three if there is one. It checks the
shapes and no item's kind.
-}
controlShape :: Data -> Maybe ([Data], Maybe [Data])
controlShape = \case
  List [v, s, r, p, List [a0, a1, a2, a3], List [e0, e1, e2, e3], res] ->
    ([v, s, r, p, a0, a1, a2, a3, e0, e1, e2, e3],) <$> case res of
      Constr 1 [] -> Just Nothing
      Constr 0 [List [x, c, m]] -> Just (Just [x, c, m])
      _ -> Nothing
  _ -> Nothing

{- | Reading one field of such a control, which fails on an item of the wrong
kind: an integer plus one, or a byte string's length. Fields 0 to 11 are the
scalar items, 12 whether there is a result, 13 to 15 the result's items (0
without one); any other reads nothing and gives 0.
-}
readField :: ([Data], Maybe [Data]) -> Integer -> Maybe Integer
readField (parts, res) i
  | i `elem` [3, 4, 8] = size (parts !! fromInteger i)
  | 0 <= i && i < 12 = number (parts !! fromInteger i)
  | i == 12 = Just (maybe 0 (const 1) res)
  | i == 13 = maybe (Just 0) (size . head) res
  | i == 14 || i == 15 = maybe (Just 0) (number . (!! fromInteger (i - 13))) res
  | otherwise = Just 0
  where
    number = \case I n -> Just (n + 1); _ -> Nothing
    size = \case B b -> Just (len b); _ -> Nothing

{- | @finalize_v1@ of such a control: 'Nothing' where the script fails, which is
where @control_is_well_formed@ reads an item of the wrong kind before an
earlier conjunct has decided it.
-}
finalizeRaw :: ([Data], Maybe [Data]) -> Maybe (Maybe Summary)
finalizeRaw (parts, res) = case parts of
  [v, s, r, p, a0, a1, a2, a3, e0, e1, e2, e3] -> do
    inDomain <-
      allOf
        [ (== 1) <$> number v
        , (\x -> 0 <= x && x <= 2) <$> number s
        , u32 <$> number r
        , (\b -> BS.null b || BS.length b == 28) <$> bytesOf p
        , sequenceOk [a0, a1, a2, a3]
        , sequenceOk [e0, e1, e2, e3]
        , case res of
            Nothing -> (/= 2) <$> number s
            Just [x, c, m] -> allOf [(== 2) <$> number s, (== 32) . BS.length <$> bytesOf x, u64 <$> number c, u64 <$> number m]
            Just _ -> Nothing
        , -- Every kind is known by here: the typed check decides the rest.
          controlWf <$> controlFields (List [v, s, r, p, List [a0, a1, a2, a3], List [e0, e1, e2, e3], maybe (Constr 1 []) (\x -> Constr 0 [List x]) res])
        ]
    if not inDomain
      then Just Nothing
      else do
        stage <- number s
        Just (if stage == 2 then res >>= \case [B x, I c, I m] -> Just (Summary x c m); _ -> Nothing else Nothing)
  _ -> Nothing
  where
    number = \case I n -> Just n; _ -> Nothing
    bytesOf = \case B b -> Just b; _ -> Nothing
    sequenceOk [x, n, pl, m] = allOf [(== 32) . BS.length <$> bytesOf x, u32 <$> number n, u64 <$> number pl, u64 <$> number m]
    sequenceOk _ = Nothing
    -- A conjunction that stops at its first false conjunct and fails at its first failing one.
    allOf [] = Just True
    allOf (c : more) = c >>= \ok -> if ok then allOf more else Just False

finalizePolicy :: Control -> Maybe Seq
finalizePolicy c
  | BS.null (cPolicy c) = Just (cEntries c)
  | otherwise = do
      inner <- mapSummary (cAssets c)
      prependPair (bytesSummary (cPolicy c)) inner (cEntries c)

advanced :: Control -> Maybe Control
advanced c = c <$ guard (controlWf c)

{- | @step_v1@: 'Nothing' where the script fails, @Just Nothing@ for @None@.
It keeps Aiken's @advanced@, which the port leaves out.
-}
stepM :: Control -> Integer -> [(Integer, ByteString)] -> Integer -> Witness -> Maybe (Maybe Control)
stepM c count peaks coin witness
  | not (controlWf c) || not (u32 count) || cRemaining c > count || not (frontierWf count peaks) || not (u64 coin) = Just Nothing
  | cStage c == 0 && cRemaining c == 0 = Just (if witness == NoWitness then advanced c {cStage = 1} else Nothing)
  | cStage c == 0 = case witness of
      Asset p n q siblings
        | BS.length p /= 28 || BS.length n > 32 || q <= 0 || not (u64 q) -> Just Nothing
        | otherwise -> do
            leaf <- assetLeaf p n q
            member <- verifyMembership count peaks (cRemaining c - 1) leaf siblings
            if not member
              then Just Nothing
              else do
                let changed = p /= cPolicy c
                entries <- if changed && not (BS.null (cPolicy c)) then finalizePolicy c else Just (cEntries c)
                assets <- prependPair (bytesSummary n) (intSummary q) (if changed then emptyPairs else cAssets c)
                Just (advanced c {cRemaining = cRemaining c - 1, cPolicy = p, cAssets = assets, cEntries = entries})
      NoWitness -> Just Nothing
  | cStage c == 1 && witness == NoWitness = do
      policies <- finalizePolicy c
      entries <-
        if coin == 0
          then Just policies
          else do
            coinAssets <- prependPair (bytesSummary "") (intSummary coin) emptyPairs
            inner <- mapSummary coinAssets
            prependPair (bytesSummary "") inner policies
      result <- mapSummary entries
      Just (advanced c {cStage = 2, cPolicy = "", cAssets = emptyPairs, cEntries = emptyPairs, cResult = Just result})
  | otherwise = Just Nothing

-- | @finalize_v1@.
finalizeM :: Control -> Maybe Summary
finalizeM c = if controlWf c && cStage c == 2 then cResult c else Nothing

-- Addresses -----------------------------------------------------------------------

-- | @MidgardAddress@; a credential is whether it is a script, and its hash.
data Addr = Addr {aProtected :: Bool, aNetwork :: Integer, aPayment :: (Bool, ByteString), aStake :: Maybe (Bool, ByteString)}
  deriving stock (Eq, Show)

credentialD :: (Bool, ByteString) -> Data
credentialD (script, h) = Constr (if script then 1 else 0) [B h]

addrD :: Addr -> Data
addrD (Addr p n pay stake) = Constr 0 [Constr (if p then 1 else 0) [], I n, credentialD pay, optionD (credentialD <$> stake)]

-- | @encode_midgard_address@.
encodeAddr :: Addr -> Maybe ByteString
encodeAddr (Addr p n (payScript, payHash) stake) = do
  guard (0 <= n && n <= 7 && BS.length payHash == 28)
  let kind = case stake of
        Just (stakeScript, _) -> fromEnum payScript + 2 * fromEnum stakeScript
        Nothing -> 6 + fromEnum payScript
      header = fromIntegral (kind * 16) + fromInteger n + (if p then 8 else 0)
  rest <- case stake of
    Just (_, h) -> h <$ guard (BS.length h == 28)
    Nothing -> Just ""
  Just (BS.cons header payHash <> rest)

-- | @decode_canonical_address_bytes@.
decodeAddr :: ByteString -> Maybe Addr
decodeAddr b
  | BS.length b == 29 && kind `elem` [6, 7] = Just (Addr protected network payment Nothing)
  | BS.length b == 57 && kind <= 3 = Just (Addr protected network payment (Just (kind `elem` [2, 3], BS.drop 29 b)))
  | otherwise = Nothing
  where
    header = toInteger (BS.head b)
    kind = header `div` 16
    nibble = header `mod` 16
    protected = nibble >= 8
    network = if protected then nibble - 8 else nibble
    payment = (kind `elem` [1, 3, 7], BS.take 28 (BS.drop 1 b))

-- Descriptors ---------------------------------------------------------------------

data Desc = Desc
  { dVersion :: Integer
  , dIndex :: Integer
  , dTotal :: Integer
  , dItem :: ByteString
  , dAddress :: ByteString
  , dCoin :: Integer
  , dAssetCount :: Integer
  , dFrontier :: ByteString
  , dValueSize :: Integer
  , dLanguage :: Integer
  , dScriptHash :: ByteString
  , dScriptTotal :: Integer
  , dScriptItem :: ByteString
  , dS1 :: Summary
  , dS2 :: Summary
  , dS3 :: Summary
  }
  deriving stock (Eq, Show)

descD :: Desc -> Data
descD (Desc v i t it a c n f vs l h st si s1 s2 s3) =
  Constr 0 [I v, I i, I t, B it, B a, I c, I n, B f, I vs, I l, B h, I st, B si, summaryD s1, summaryD s2, summaryD s3]

-- | @descriptor_is_well_formed@.
descWf :: Desc -> Bool
descWf d =
  dVersion d == 1
    && 0 <= dIndex d
    && dIndex d <= 65_535
    && 0 <= dTotal d
    && dTotal d <= 16_384
    && BS.length (dItem d) == 32
    && (BS.length (dAddress d) `elem` [29, 57] && decodeAddr (dAddress d) /= Nothing)
    && u64 (dCoin d)
    && u32 (dAssetCount d)
    && BS.length (dFrontier d) == 32
    && 0 <= dValueSize d
    && dValueSize d <= 5_000
    && ( if dLanguage d == -1
          then BS.null (dScriptHash d) && dScriptTotal d == 0 && BS.null (dScriptItem d)
          else
            dLanguage d `elem` [0, 3, 128]
              && BS.length (dScriptHash d) == 28
              && dScriptTotal d > 0
              && u64 (dScriptTotal d)
              && (dLanguage d /= 0 || dScriptTotal d <= 16_384)
              && BS.length (dScriptItem d) == 32
       )
    && all summaryWf [dS1 d, dS2 d, dS3 d]

-- | @encode@: sixteen items under a definite head.
encodeDesc :: Desc -> Maybe ByteString
encodeDesc d = ("\x90" <> mconcat (descItems d)) <$ guard (descWf d)

-- | The sixteen items of a descriptor in the domain, each encoded.
descItems :: Desc -> [ByteString]
descItems d =
    [ "\x01"
    , intC (dIndex d)
    , intC (dTotal d)
    , bytesC (dItem d)
    , bytesC (dAddress d)
    , intC (dCoin d)
    , intC (dAssetCount d)
    , bytesC (dFrontier d)
    , intC (dValueSize d)
    , intC (dLanguage d)
    , bytesC (dScriptHash d)
    , intC (dScriptTotal d)
    , bytesC (dScriptItem d)
    , encSummary (dS1 d)
    , encSummary (dS2 d)
    , encSummary (dS3 d)
    ]

-- | @decode@: the lenient @Data@ reading of the bytes, which must encode back to them.
decodeDesc :: ByteString -> Maybe Desc
decodeDesc bytes = do
  List [I v, I i, I t, B it, B a, I c, I n, B f, I vs, I l, B h, I st, B si, s1, s2, s3] <- decode (Just 64) bytes
  [x1, x2, x3] <- mapM (\case List [B r, I cl, I m] -> Just (Summary r cl m); _ -> Nothing) [s1, s2, s3]
  let d = Desc v i t it a c n f vs l h st si x1 x2 x3
  encoded <- encodeDesc d
  d <$ guard (encoded == bytes)

-- | @decode_canonical_schema@: shortest-form heads read one after another.
schemaDesc :: ByteString -> Maybe Desc
schemaDesc bytes = do
  guard (BS.take 2 bytes == "\x90\x01")
  (o1, i) <- uint 2
  (o2, t) <- uint o1
  (o3, it) <- str o2
  (o4, a) <- str o3
  (o5, c) <- uint o4
  (o6, n) <- uint o5
  (o7, f) <- str o6
  (o8, vs) <- uint o7
  (o9, l) <- case headAt bytes o8 0 of
    Just x -> Just x
    Nothing -> (\(o, v) -> (o, -1 - v)) <$> headAt bytes o8 1
  (o10, h) <- str o9
  (o11, st) <- uint o10
  (o12, si) <- str o11
  (o13, s1) <- summary o12
  (o14, s2) <- summary o13
  (end, s3) <- summary o14
  guard (end == len bytes)
  let d = Desc 1 i t it a c n f vs l h st si s1 s2 s3
  d <$ guard (descWf d)
  where
    uint o = headAt bytes o 0
    str o = do
      (start, n) <- headAt bytes o 2
      guard (start + n <= len bytes)
      Just (start + n, BS.take (fromInteger n) (BS.drop (fromInteger start) bytes))
    summary o = do
      guard (0 <= o && o < len bytes && BS.index bytes (fromInteger o) == 0x83)
      (o1, r) <- str (o + 1)
      (o2, c) <- uint o1
      (o3, m) <- uint o2
      Just (o3, Summary r c m)

-- | @asset_leaf_hash@.
assetLeaf :: ByteString -> ByteString -> Integer -> Maybe ByteString
assetLeaf p n q = do
  guard (BS.length p == 28 && BS.length n <= 32 && q > 0)
  Just (blake ("MidgardLedgerOutputAssetLeafV1\x83" <> bytesC p <> bytesC n <> intC q))

-- Outputs -------------------------------------------------------------------------

-- | @MidgardTxOutput@: assets as @(policy ++ name, quantity)@, a script as its language index and bytes.
data Output = Output
  { oAddress :: Addr
  , oCoin :: Integer
  , oAssets :: [(ByteString, Integer)]
  , oDatum :: Maybe ByteString
  , oScript :: Maybe (Integer, ByteString)
  }
  deriving stock (Eq, Show)

outputD :: Output -> Data
outputD (Output a c assets datum script) =
  Constr
    0
    [ addrD a
    , Constr 0 [I c, Map [(B u, I q) | (u, q) <- assets]]
    , optionD (B <$> datum)
    , optionD ((\(l, b) -> Constr 0 [Constr l [], B b]) <$> script)
    ]

languageTag :: Integer -> Integer
languageTag l = [0, 3, 128] !! fromInteger l

scriptCbor :: (Integer, ByteString) -> ByteString
scriptCbor (l, b) = "\x82" <> intC (languageTag l) <> bytesC b

-- | The assets grouped by policy, in the order given.
grouped :: [(ByteString, Integer)] -> [(ByteString, [(ByteString, Integer)])]
grouped assets =
  [ (BS.take 28 (fst (head g)), [(BS.drop 28 u, q) | (u, q) <- g])
  | g <- groupBy ((==) `on` (BS.take 28 . fst)) assets
  ]

multiasset :: [(ByteString, Integer)] -> ByteString
multiasset assets =
  minimalHead 5 (toInteger (length groups))
    <> mconcat [bytesC p <> minimalHead 5 (toInteger (length names)) <> mconcat [bytesC n <> intC q | (n, q) <- names] | (p, names) <- groups]
  where
    groups = grouped assets

-- | The Cardano value by the ledger's CDDL: a bare coin, or @[coin, multiasset]@.
cardanoValue :: Integer -> [(ByteString, Integer)] -> ByteString
cardanoValue coin [] = intC coin
cardanoValue coin assets = "\x82" <> intC coin <> multiasset assets

-- | Midgard's own wire of an output: a map of two to four entries, the value always a pair.
encodeOutput :: Output -> ByteString
encodeOutput (Output a c assets datum script) =
  minimalHead 5 (2 + toInteger (length datum) + toInteger (length script))
    <> "\x00"
    <> bytesC (maybe (error "encodeOutput: address") id (encodeAddr a))
    <> "\x01\x82"
    <> intC c
    <> multiasset assets
    <> maybe "" (\d -> "\x02" <> bytesC d) datum
    <> maybe "" (\s -> "\x03" <> scriptCbor s) script

{- | @assemble@: 'Nothing' where the script fails, @Just Nothing@ for @None@.
The output's bytes are only measured and committed to.
-}
assembleM :: Integer -> Output -> ByteString -> Summary -> Summary -> Summary -> Maybe (Maybe Desc)
assembleM index (Output a coin assets _ script) outputCbor s1 s2 s3
  | index < 0 || index > 65_535 = Just Nothing
  | otherwise = do
      leaves <- mapM (\(u, q) -> assetLeaf (BS.take 28 u) (BS.drop 28 u) q) assets
      let count = toInteger (length leaves)
      frontier <- frontierCommitment count (peaksOf leaves)
      address <- encodeAddr a
      let (language, hash, total, item) = case script of
            Nothing -> (-1, "", 0, "")
            Just s@(l, b) ->
              let sc = scriptCbor s
               in (languageTag l, blake224 (BS.cons (fromInteger (languageTag l)) b), len sc, itemCommitment 2 index sc)
          d = Desc 1 index (len outputCbor) (itemCommitment 2 index outputCbor) address coin count frontier (len (cardanoValue coin assets)) language hash total item s1 s2 s3
      Just (d <$ guard (descWf d))

-- Bridged policies ----------------------------------------------------------------

-- | @bridged_l2_policy_id@.
l2Policy :: ByteString -> Maybe ByteString
l2Policy p = blake224 ("\xffMidgardBridgedL1PolicyV1" <> p) <$ guard (BS.length p == 28)

-- | @sort_unique_policies@: 'Nothing' for a repeated key.
sortUnique :: [(ByteString, a)] -> Maybe [(ByteString, a)]
sortUnique xs = sortOn fst xs <$ guard (length (nub (fst <$> xs)) == length xs)

-- | @project_l1_non_ada_policies@.
project :: [(ByteString, a)] -> Maybe [(ByteString, a)]
project value = mapM (\(p, tokens) -> (,tokens) <$> l2Policy p) [e | e@(p, _) <- value, not (BS.null p)] >>= sortUnique
