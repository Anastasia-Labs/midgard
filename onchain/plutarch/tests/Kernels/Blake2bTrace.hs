{- | 'Midgard.Lib.Blake2bTrace' against @midgard/blake2b_trace_v1@,
@midgard/blake2b_224_trace_v1@, and @midgard/blake2b_256_trace_v1@, through
the probes of @tests/fixtures/aiken-kernel-probes@.

Expected values come from the Aiken unit-test goldens
(@blake2b-224-trace-v1.test.ak@, @blake2b-256-trace-v1.test.ak@), from Plutus's
own @blake2b_224@ / @blake2b_256@ builtins, and from an independent Haskell
implementation of RFC 7693 Blake2b-512 compression and its wire codec.
-}
module Kernels.Blake2bTrace (tests) where

import Data.Bits (rotateR, shiftL, shiftR, xor, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.Maybe (fromJust)
import Data.Word (Word64)
import Kernels.Cbor.Batch (probes)
import Kernels.Cbor.Model (decode, minimalHead, serialise)
import Midgard.Lib.Blake2bTrace
import Midgard.Lib.Data (pat, pconstrOf)
import Midgard.Lib.ScriptDecode.Exec (pB)
import Plutarch.Prelude
import PlutusLedgerApi.V3 (Data (B, Constr, I, List))
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Testing.Differential (Ledger)
import Testing.Probe (ProbeCase (..), Want (..))

-- Helpers -------------------------------------------------------------------------

hx :: ByteString -> ByteString
hx s = case Base16.decode s of
  Right b -> b
  Left err -> error ("bad hex: " <> err)

blake224Builtin, blake256Builtin :: ByteString -> ByteString
blake224Builtin = Builtins.fromBuiltin . Builtins.blake2b_224 . Builtins.toBuiltin
blake256Builtin = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

boolData :: Bool -> Data
boolData b = Constr (if b then 1 else 0) []

optionData :: Maybe Data -> Data
optionData = maybe (Constr 1 []) (\d -> Constr 0 [d])

expecting :: (a -> Data) -> Maybe a -> Want
expecting f = maybe Fails (Returns . f)

wordMod :: Integer
wordMod = 18_446_744_073_709_551_616

-- Independent RFC 7693 Blake2b-512 model ------------------------------------------

ivWords :: [Word64]
ivWords =
  [ 0x6a09e667f3bcc908
  , 0xbb67ae8584caa73b
  , 0x3c6ef372fe94f82b
  , 0xa54ff53a5f1d36f1
  , 0x510e527fade682d1
  , 0x9b05688c2b3e6c1f
  , 0x1f83d9abfb41bd6b
  , 0x5be0cd19137e2179
  ]

sigmaM :: [[Int]]
sigmaM =
  [ [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15]
  , [14, 10, 4, 8, 9, 15, 13, 6, 1, 12, 0, 2, 11, 7, 5, 3]
  , [11, 8, 12, 0, 5, 2, 15, 13, 10, 14, 3, 6, 7, 1, 9, 4]
  , [7, 9, 3, 1, 13, 12, 11, 14, 2, 6, 5, 10, 4, 0, 15, 8]
  , [9, 0, 5, 7, 2, 4, 10, 15, 14, 1, 11, 12, 6, 8, 3, 13]
  , [2, 12, 6, 10, 0, 11, 8, 3, 4, 13, 7, 5, 15, 14, 1, 9]
  , [12, 5, 1, 15, 14, 13, 4, 10, 0, 7, 6, 3, 9, 2, 8, 11]
  , [13, 11, 7, 14, 12, 1, 3, 9, 5, 0, 15, 4, 8, 6, 2, 10]
  , [6, 15, 14, 9, 11, 3, 0, 8, 12, 2, 13, 7, 1, 4, 10, 5]
  , [10, 2, 8, 4, 7, 6, 1, 5, 15, 11, 9, 14, 3, 12, 13, 0]
  ]

putLE64 :: Word64 -> ByteString
putLE64 w = BS.pack [fromIntegral ((w `shiftR` (8 * i)) .&. 0xff) | i <- [0 .. 7]]

getLE64 :: ByteString -> Int -> Word64
getLE64 bs idx =
  foldr (\i acc -> (acc `shiftL` 8) + fromIntegral (BS.index bs (idx * 8 + i))) 0 [0 .. 7]

wordsToBS :: [Word64] -> ByteString
wordsToBS = mconcat . fmap putLE64

bsToWords :: ByteString -> [Word64]
bsToWords bs = [getLE64 bs i | i <- [0 .. BS.length bs `div` 8 - 1]]

initChainingM :: Integer -> ByteString
initChainingM digestBytes =
  let p0 :: Word64
      p0 = fromInteger ((16_842_752 + digestBytes) `mod` wordMod)
   in wordsToBS ((head ivWords `xor` p0) : tail ivWords)

initWorkingM :: ByteString -> Integer -> Bool -> ByteString
initWorkingM cv compressed isFinal =
  let low = fromInteger (compressed `mod` wordMod) :: Word64
      high = fromInteger ((compressed `div` wordMod) `mod` wordMod) :: Word64
      ws = bsToWords cv <> ivWords
      upd i f xs = take i xs <> [f (xs !! i)] <> drop (i + 1) xs
   in wordsToBS
        . (if isFinal then upd 14 (`xor` maxBound) else id)
        . upd 13 (`xor` high)
        . upd 12 (`xor` low)
        $ ws

gMixM :: [Word64] -> Int -> Int -> Int -> Int -> Word64 -> Word64 -> [Word64]
gMixM vs a b c d x y =
  let va1 = (vs !! a) + (vs !! b) + x
      vd1 = rotateR ((vs !! d) `xor` va1) 32
      vc1 = (vs !! c) + vd1
      vb1 = rotateR ((vs !! b) `xor` vc1) 24
      va2 = va1 + vb1 + y
      vd2 = rotateR (vd1 `xor` va2) 16
      vc2 = vc1 + vd2
      vb2 = rotateR (vb1 `xor` vc2) 63
      set i v xs = take i xs <> [v] <> drop (i + 1) xs
   in set d vd2 (set c vc2 (set b vb2 (set a va2 vs)))

applyRoundM :: ByteString -> ByteString -> Integer -> ByteString
applyRoundM wv blk rnd =
  let row = sigmaM !! fromInteger (rnd `mod` 10)
      ms = bsToWords blk
      m i = ms !! (row !! i)
      v0 = bsToWords wv
      v1 = gMixM v0 0 4 8 12 (m 0) (m 1)
      v2 = gMixM v1 1 5 9 13 (m 2) (m 3)
      v3 = gMixM v2 2 6 10 14 (m 4) (m 5)
      v4 = gMixM v3 3 7 11 15 (m 6) (m 7)
      v5 = gMixM v4 0 5 10 15 (m 8) (m 9)
      v6 = gMixM v5 1 6 11 12 (m 10) (m 11)
      v7 = gMixM v6 2 7 8 13 (m 12) (m 13)
      v8 = gMixM v7 3 4 9 14 (m 14) (m 15)
   in wordsToBS v8

foldChainingM :: ByteString -> ByteString -> ByteString
foldChainingM cv wv =
  let hs = bsToWords cv
      vs = bsToWords wv
   in wordsToBS [hs !! i `xor` vs !! i `xor` vs !! (i + 8) | i <- [0 .. 7]]

-- Independent control model -------------------------------------------------------

data Control = Control
  { cVersion :: Integer
  , cStage :: Integer
  , cCursor :: Integer
  , cTotalLength :: Integer
  , cChainingValue :: ByteString
  , cActiveBlock :: ByteString
  , cActiveBlockLength :: Integer
  , cWorkingValue :: ByteString
  , cRound :: Integer
  }
  deriving stock (Eq, Show)

controlD :: Control -> Data
controlD c =
  Constr
    0
    [ I c.cVersion
    , I c.cStage
    , I c.cCursor
    , I c.cTotalLength
    , B c.cChainingValue
    , B c.cActiveBlock
    , I c.cActiveBlockLength
    , B c.cWorkingValue
    , I c.cRound
    ]

controlDataM :: Control -> Data
controlDataM c =
  List
    [ I 1
    , I c.cStage
    , I c.cCursor
    , I c.cTotalLength
    , B c.cChainingValue
    , B c.cActiveBlock
    , I c.cActiveBlockLength
    , B c.cWorkingValue
    , I c.cRound
    ]

controlWfM :: Control -> Integer -> Bool
controlWfM c digestBytes =
  c.cVersion == 1
    && c.cStage >= 0
    && c.cStage <= 3
    && c.cCursor >= 0
    && c.cTotalLength > 0
    && c.cCursor <= c.cTotalLength
    && BS.length c.cChainingValue == 64
    && (c.cCursor /= 0 || c.cChainingValue == initChainingM digestBytes)
    && case c.cStage of
      0 -> c.cCursor < c.cTotalLength && c.cCursor `mod` 128 == 0 && emptyActive
      3 -> c.cCursor == c.cTotalLength && emptyActive
      _ ->
        c.cCursor < c.cTotalLength
          && c.cCursor `mod` 128 == 0
          && BS.length c.cActiveBlock == 128
          && c.cActiveBlockLength == expectedLen
          && (expectedLen == 128 || BS.drop (fromInteger expectedLen) c.cActiveBlock == BS.replicate (fromInteger (128 - expectedLen)) 0)
          && BS.length c.cWorkingValue == 128
          && if c.cStage == 1 then c.cRound >= 0 && c.cRound < 12 else c.cRound == 12
  where
    emptyActive = BS.null c.cActiveBlock && c.cActiveBlockLength == 0 && BS.null c.cWorkingValue && c.cRound == 0
    expectedLen = min 128 (c.cTotalLength - c.cCursor)

initialControlM :: Integer -> Integer -> Maybe Control
initialControlM tot digestBytes =
  let c = Control 1 0 0 tot (initChainingM digestBytes) "" 0 "" 0
   in if controlWfM c digestBytes then Just c else Nothing

encodeCheckedM :: Control -> ByteString
encodeCheckedM c =
  "\x89"
    <> serialise (I 1)
    <> serialise (I c.cStage)
    <> serialise (I c.cCursor)
    <> serialise (I c.cTotalLength)
    <> serialise (B c.cChainingValue)
    <> serialise (B c.cActiveBlock)
    <> serialise (I c.cActiveBlockLength)
    <> serialise (B c.cWorkingValue)
    <> serialise (I c.cRound)

encodeControlM :: Control -> Integer -> Maybe ByteString
encodeControlM c digestBytes = if controlWfM c digestBytes then Just (encodeCheckedM c) else Nothing

controlFromDataM :: Data -> Integer -> Maybe Control
controlFromDataM (List [I v, I st, I cu, I tot, B cv, B ab, I abl, B wv, I rnd]) digestBytes =
  let c = Control v st cu tot cv ab abl wv rnd
   in if controlWfM c digestBytes then Just c else Nothing
controlFromDataM _ _ = Nothing

decodeControlM :: ByteString -> Integer -> Maybe Control
decodeControlM bs digestBytes = do
  d <- decode (Just 64) bs
  c <- controlFromDataM d digestBytes
  if encodeCheckedM c == bs then Just c else Nothing

stepM :: Control -> Maybe ByteString -> Integer -> Maybe Control
stepM c mBlk digestBytes
  | not (controlWfM c digestBytes) = Nothing
  | c.cStage == 0 = case mBlk of
      Nothing -> Nothing
      Just blk ->
        let expected = min 128 (c.cTotalLength - c.cCursor)
         in if toInteger (BS.length blk) /= expected
              then Nothing
              else
                let compressed = c.cCursor + expected
                    padded = blk <> BS.replicate (fromInteger (128 - expected)) 0
                    next =
                      c
                        { cStage = 1
                        , cActiveBlock = padded
                        , cActiveBlockLength = expected
                        , cWorkingValue = initWorkingM c.cChainingValue compressed (compressed == c.cTotalLength)
                        , cRound = 0
                        }
                 in if controlWfM next digestBytes then Just next else Nothing
  | mBlk /= Nothing = Nothing
  | c.cStage == 1 =
      let rnd' = c.cRound + 1
          next =
            c
              { cStage = if rnd' == 12 then 2 else 1
              , cWorkingValue = applyRoundM c.cWorkingValue c.cActiveBlock c.cRound
              , cRound = rnd'
              }
       in if controlWfM next digestBytes then Just next else Nothing
  | c.cStage == 2 =
      let cu' = c.cCursor + c.cActiveBlockLength
          next =
            c
              { cStage = if cu' == c.cTotalLength then 3 else 0
              , cCursor = cu'
              , cChainingValue = foldChainingM c.cChainingValue c.cWorkingValue
              , cActiveBlock = ""
              , cActiveBlockLength = 0
              , cWorkingValue = ""
              , cRound = 0
              }
       in if controlWfM next digestBytes then Just next else Nothing
  | otherwise = Nothing

digestM :: Control -> Integer -> Maybe ByteString
digestM c digestBytes
  | controlWfM c digestBytes && c.cStage == 3 =
      Just (BS.take (max 0 (fromInteger digestBytes)) c.cChainingValue)
  | otherwise = Nothing

-- | Runs a complete multi-block trace on a non-empty message, returning every step.
traceMessage :: Integer -> ByteString -> [(Control, Maybe ByteString, Control)]
traceMessage digestBytes msg = go (fromJust (initialControlM total digestBytes))
  where
    total = toInteger (BS.length msg)
    go c
      | c.cStage == 3 = []
      | c.cStage == 0 =
          let chunk = BS.take 128 (BS.drop (fromInteger c.cCursor) msg)
              next = fromJust (stepM c (Just chunk) digestBytes)
           in (c, Just chunk, next) : go next
      | otherwise =
          let next = fromJust (stepM c Nothing digestBytes)
           in (c, Nothing, next) : go next

-- Aiken goldens -------------------------------------------------------------------

goldenTerminal224Cbor :: ByteString
goldenTerminal224Cbor =
  hx "8901031917711917715840634e9ca63abb532a52c53389db12d1514358f8ff155e3d82c0622098dbdd88d3a54a6646cce0bede0423668a5079fb08595004db249d66dbc8e10681056a775c40004000"

goldenActive224Cbor :: ByteString
goldenActive224Cbor =
  hx "890101001881584014c9bdf267e6096a3ba7ca8485ae67bb2bf894fe72f36e3cf1361d5f3af54fa5d182e6ad7f520e511f6c3e2b8c68059b6bbd41fbabd9831f79217e1319cde05b5f5840"
    <> BS.replicate 64 107
    <> "\x58\x40"
    <> BS.replicate 64 107
    <> hx "ff18805f584014c9bdf267e6096a3ba7ca8485ae67bb2bf894fe72f36e3cf1361d5f3af54fa5d182e6ad7f520e511f6c3e2b8c68059b6bbd41fbabd9831f79217e1319cde05b584008c9bcf367e6096a3ba7ca8485ae67bb2bf894fe72f36e3cf1361d5f3af54fa55182e6ad7f520e511f6c3e2b8c68059b6bbd41fbabd9831f79217e1319cde05bff00"

goldenTerminal256Cbor :: ByteString
goldenTerminal256Cbor =
  hx "8901031917711917715840f9ddc8a9845baa65c817312211978ef15f2755c6187cfb471438370299d41f38ea7d74eaac2dcc2326180f6a187e4ce0b6ddae62fabd56ad1643beca144b1fb840004000"

goldenTerminal224, goldenActive224, goldenTerminal256 :: Control
goldenTerminal224 = fromJust (decodeControlM goldenTerminal224Cbor 28)
goldenActive224 = fromJust (decodeControlM goldenActive224Cbor 28)
goldenTerminal256 = fromJust (decodeControlM goldenTerminal256Cbor 32)

-- Case builders -------------------------------------------------------------------

sampleControls :: Integer -> [(String, Control)]
sampleControls d =
  let init1 = fromJust (initialControlM 1 d)
      init129 = fromJust (initialControlM 129 d)
      partialRound0 = fromJust (stepM init1 (Just "\x03") d)
      partial23Round0 = fromJust (stepM (fromJust (initialControlM 23 d)) (Just (BS.replicate 23 0x17)) d)
      partial24Round0 = fromJust (stepM (fromJust (initialControlM 24 d)) (Just (BS.replicate 24 0x18)) d)
      fullRound0 = fromJust (stepM init129 (Just (BS.replicate 128 0x6b)) d)
      fullRound11 = iterate (\c -> fromJust (stepM c Nothing d)) fullRound0 !! 11
      fullFinish = fromJust (stepM fullRound11 Nothing d)
      readyBlock2 = fromJust (stepM fullFinish Nothing d)
      terminal1 = (\c -> fromJust (stepM c Nothing d)) (iterate (\c -> fromJust (stepM c Nothing d)) partialRound0 !! 12)
      bignumReady = Control 1 0 (wordMod * 2) (wordMod * 2 + 17) (BS.replicate 64 0x42) "" 0 "" 0
      bignumActive = fromJust (stepM bignumReady (Just (BS.replicate 17 0x5a)) d)
      hugeBignumReady = Control 1 0 (1 `shiftL` 520) ((1 `shiftL` 520) + 5) (BS.replicate 64 0x24) "" 0 "" 0
      maxDefiniteBignum = Control 1 3 ((1 `shiftL` 512) - 1) ((1 `shiftL` 512) - 1) (BS.replicate 64 0x33) "" 0 "" 0
      minChunkedBignum = Control 1 3 (1 `shiftL` 512) (1 `shiftL` 512) (BS.replicate 64 0x34) "" 0 "" 0
   in [ ("ready initial (len 1)", init1)
      , ("ready initial (len 129)", init129)
      , ("ready block 2 (cursor 128)", readyBlock2)
      , ("round 0 partial (1B)", partialRound0)
      , ("round 0 full (128B)", fullRound0)
      , ("round 11 full (128B)", fullRound11)
      , ("finish full (round 12)", fullFinish)
      , ("terminal (len 1)", terminal1)
      , ("bignum ready (2*2^64)", bignumReady)
      , ("bignum active (2*2^64)", bignumActive)
      , ("chunked bignum ready (2^520)", hugeBignumReady)
      , ("round 0 partial (23B, 1B cbor len)", partial23Round0)
      , ("round 0 partial (24B, 2B cbor len)", partial24Round0)
      , ("terminal max definite bignum (2^512-1)", maxDefiniteBignum)
      , ("terminal min chunked bignum (2^512)", minChunkedBignum)
      ]
        <> [ ("terminal uint boundary " <> show n, Control 1 3 n n (BS.replicate 64 0x77) "" 0 "" 0)
           | n <- [23, 24, 255, 256, 65_535, 65_536, 4_294_967_295, 4_294_967_296, wordMod - 1, wordMod]
           ]

domainTweaks :: Integer -> [(String, Control -> Control)]
domainTweaks d =
  [ ("unchanged", id)
  , ("version 0", \c -> c {cVersion = 0})
  , ("version 2", \c -> c {cVersion = 2})
  , ("stage -1", \c -> c {cStage = -1})
  , ("stage 4", \c -> c {cStage = 4})
  , ("cursor -1", \c -> c {cCursor = -1})
  , ("cursor misaligned 1", \c -> c {cCursor = 1})
  , ("cursor misaligned 127", \c -> c {cCursor = 127})
  , ("cursor == total", \c -> c {cCursor = c.cTotalLength})
  , ("cursor > total", \c -> c {cCursor = c.cTotalLength + 1})
  , ("total 0", \c -> c {cTotalLength = 0})
  , ("total -1", \c -> c {cTotalLength = -1})
  , ("chaining 63B", \c -> c {cChainingValue = BS.take 63 c.cChainingValue})
  , ("chaining 65B", \c -> c {cChainingValue = c.cChainingValue <> "\x00"})
  , ("chaining forged at cursor 0", \c -> c {cCursor = 0, cChainingValue = BS.replicate 64 0})
  , ("chaining other digest at cursor 0", \c -> c {cCursor = 0, cChainingValue = initChainingM (if d == 28 then 32 else 28)})
  , ("active_block non-empty", \c -> c {cActiveBlock = "\x00"})
  , ("active_block 127B", \c -> c {cActiveBlock = BS.replicate 127 0})
  , ("active_block 129B", \c -> c {cActiveBlock = BS.replicate 129 0})
  , ("active_block nonzero tail pad", \c -> c {cActiveBlock = BS.take 127 c.cActiveBlock <> "\x01"})
  , ("active_block_length 0", \c -> c {cActiveBlockLength = 0})
  , ("active_block_length -1", \c -> c {cActiveBlockLength = -1})
  , ("active_block_length +1", \c -> c {cActiveBlockLength = c.cActiveBlockLength + 1})
  , ("active_block_length 128", \c -> c {cActiveBlockLength = 128})
  , ("working_value non-empty", \c -> c {cWorkingValue = "\x00"})
  , ("working_value 127B", \c -> c {cWorkingValue = BS.replicate 127 0})
  , ("working_value 129B", \c -> c {cWorkingValue = BS.replicate 129 0})
  , ("round -1", \c -> c {cRound = -1})
  , ("round 0", \c -> c {cRound = 0})
  , ("round 11", \c -> c {cRound = 11})
  , ("round 12", \c -> c {cRound = 12})
  , ("round 13", \c -> c {cRound = 13})
  ]

domainVariants :: Integer -> [(String, Control)]
domainVariants d =
  [ (bName <> ", " <> tName, f base)
  | (bName, base) <- take 8 (sampleControls d)
  , (tName, f) <- domainTweaks d
  ]

misshapenData :: Integer -> [(String, Data)]
misshapenData d =
  let base = case controlDataM (snd (head (sampleControls d))) of List xs -> xs; _ -> error "list"
      replaceAt i x xs = take i xs <> [x] <> drop (i + 1) xs
      other = \case I _ -> B ""; _ -> I 0
   in [ ("8 items", List (take 8 base))
      , ("10 items", List (base <> [I 0]))
      , ("constructor", Constr 0 base)
      , ("integer", I 1)
      , ("bytes", B "")
      ]
        <> [("field " <> show i <> " wrong kind", List (replaceAt i (other (base !! i)) base)) | i <- [0 .. 8]]

badDecodeBytes :: Integer -> [(String, ByteString)]
badDecodeBytes d =
  let termCbor = fromJust (encodeControlM (snd (sampleControls d !! 7)) d)
      activeFull = fromJust (encodeControlM (snd (sampleControls d !! 4)) d)
      activePartial = fromJust (encodeControlM (snd (sampleControls d !! 3)) d)
      -- Definite 128-byte active_block (valid envelope CBOR, refused by Plutus Data 64B bound).
      definiteActive =
        "\x89\x01\x01\x00\x18\x81\x58\x40"
          <> initChainingM d
          <> minimalHead 2 128
          <> BS.replicate 128 0x6b
          <> "\x18\x80"
          <> minimalHead 2 128
          <> BS.replicate 128 0x00
          <> "\x00"
      -- Non-canonical chunk split (63 + 65 -> 65 > 64; and 32*4 -> valid Plutus Data but fails round-trip encode_checked_control!).
      fourChunks32 = "\x5f" <> mconcat ["\x58\x20" <> BS.replicate 32 0x6b | _ <- [1 :: Int .. 4]] <> "\xff"
      nonCanonChunked =
        let c = snd (sampleControls d !! 4)
         in "\x89\x01\x01\x00\x18\x81\x58\x40"
              <> c.cChainingValue
              <> fourChunks32
              <> "\x18\x80"
              <> serialise (B c.cWorkingValue)
              <> "\x00"
      -- Non-minimal integer cursor (0x18 0x00 instead of 0x00).
      nonMinCursor = "\x89\x01\x00\x18\x00\x01\x58\x40" <> initChainingM d <> "\x40\x00\x40\x00"
      -- Non-minimal active_block_length (0x18 0x01 instead of 0x01).
      nonMinAbl =
        let c = snd (sampleControls d !! 3)
         in "\x89\x01\x01\x00\x01\x58\x40"
              <> c.cChainingValue
              <> serialise (B c.cActiveBlock)
              <> "\x18\x01"
              <> serialise (B c.cWorkingValue)
              <> "\x00"
      -- Indefinite outer array (0x9f ... 0xff): decodes to same Data List, refused by round-trip!
      indefOuter = "\x9f" <> BS.drop 1 termCbor <> "\xff"
      -- Bignum tag 2 encoding a small integer (< 2^64) -> refused by round-trip!
      smallBignum = "\x89\x01\x00\xc2\x41\x00\x01\x58\x40" <> initChainingM d <> "\x40\x00\x40\x00"
      -- Bignum with leading zero byte -> refused by round-trip!
      leadingZeroBignum = "\x89\x01\x00\xc2\x4a\x00\x01\x00\x00\x00\x00\x00\x00\x00\x00\xc2\x49\x01\x00\x00\x00\x00\x00\x00\x00\x01\x58\x40" <> BS.replicate 64 0x11 <> "\x40\x00\x40\x00"
      -- Non-minimal uint width encodings.
      nonMin17 = "\x89\x01\x03\x18\x17\x17\x58\x40" <> BS.replicate 64 0x11 <> "\x40\x00\x40\x00"
      nonMinFF = "\x89\x01\x03\x19\x00\xff\x18\xff\x58\x40" <> BS.replicate 64 0x11 <> "\x40\x00\x40\x00"
      nonMinFFFF = "\x89\x01\x03\x1a\x00\x00\xff\xff\x19\xff\xff\x58\x40" <> BS.replicate 64 0x11 <> "\x40\x00\x40\x00"
      nonMinU32 = "\x89\x01\x03\x1b\x00\x00\x00\x00\xff\xff\xff\xff\x1a\xff\xff\xff\xff\x58\x40" <> BS.replicate 64 0x11 <> "\x40\x00\x40\x00"
      -- Bignum edge cases: empty chunked, chunked 9B (should be definite), definite 65B (> 64B), bad chunk split for 2^520, non-minimal tag 2, negative cursor.
      emptyChunkedBignum = "\x89\x01\x00\xc2\x5f\xff\x01\x58\x40" <> initChainingM d <> "\x40\x00\x40\x00"
      chunkedSmallBignum = "\x89\x01\x03\xc2\x5f\x49\x01\x00\x00\x00\x00\x00\x00\x00\x00\xff\xc2\x49\x01\x00\x00\x00\x00\x00\x00\x00\x00\x58\x40" <> BS.replicate 64 0x11 <> "\x40\x00\x40\x00"
      definite65Bignum = "\x89\x01\x03\xc2\x58\x41\x01" <> BS.replicate 64 0 <> "\xc2\x58\x41\x01" <> BS.replicate 64 0 <> "\x58\x40" <> BS.replicate 64 0x11 <> "\x40\x00\x40\x00"
      badChunkSplit520 =
        let p1 = "\x58\x20\x01" <> BS.replicate 31 0
            p2 = "\x58\x22" <> BS.replicate 34 0
            enc = "\xc2\x5f" <> p1 <> p2 <> "\xff"
         in "\x89\x01\x03" <> enc <> enc <> "\x58\x40" <> BS.replicate 64 0x11 <> "\x40\x00\x40\x00"
      nonMinTag2 = "\x89\x01\x03\xd8\x02\x49\x01\x00\x00\x00\x00\x00\x00\x00\x00\xc2\x49\x01\x00\x00\x00\x00\x00\x00\x00\x00\x58\x40" <> BS.replicate 64 0x11 <> "\x40\x00\x40\x00"
      negCursor = "\x89\x01\x00\x20\x01\x58\x40" <> BS.replicate 64 0x11 <> "\x40\x00\x40\x00"
      nonCanonWorking =
        let c = snd (sampleControls d !! 4)
         in "\x89\x01\x01\x00\x18\x81\x58\x40"
              <> c.cChainingValue
              <> serialise (B c.cActiveBlock)
              <> "\x18\x80"
              <> fourChunks32
              <> "\x00"
      wrongRoundInRound = BS.init activeFull <> "\x0c"
      wrongRoundInFinish =
        let finCbor = fromJust (encodeControlM (snd (sampleControls d !! 6)) d)
         in BS.init finCbor <> "\x0b"
      forgedInitChaining = "\x89\x01\x00\x00\x01\x58\x40" <> BS.replicate 64 0 <> "\x40\x00\x40\x00"
      misalignedReady = "\x89\x01\x00\x01\x02\x58\x40" <> BS.replicate 64 0x11 <> "\x40\x00\x40\x00"
      shortChaining = "\x89\x01\x03\x01\x01\x58\x3f" <> BS.replicate 63 0x11 <> "\x40\x00\x40\x00"
   in [ ("empty", "")
      , ("cut to 2B", BS.take 2 termCbor)
      , ("cut to 74B", BS.take 74 termCbor)
      , ("cut terminal -1B", BS.init termCbor)
      , ("cut active -1B", BS.init activeFull)
      , ("cut partial active -1B", BS.init activePartial)
      , ("trailing 0x00 on terminal", termCbor <> "\x00")
      , ("trailing 0x00 on active", activeFull <> "\x00")
      , ("wrong header 0x88", "\x88" <> BS.drop 1 termCbor)
      , ("version 2", "\x89\x02" <> BS.drop 2 termCbor)
      , ("stage 4", "\x89\x01\x04" <> BS.drop 3 termCbor)
      , ("indefinite outer array", indefOuter)
      , ("non-minimal cursor 0x18 0x00", nonMinCursor)
      , ("non-minimal active_block_length 0x18 0x01", nonMinAbl)
      , ("non-minimal uint 0x18 0x17", nonMin17)
      , ("non-minimal uint 0x19 0x00ff", nonMinFF)
      , ("non-minimal uint 0x1a 0x0000ffff", nonMinFFFF)
      , ("non-minimal uint 0x1b 0x00000000ffffffff", nonMinU32)
      , ("definite 128B active_block", definiteActive)
      , ("4x32B chunked active_block (non-canonical)", nonCanonChunked)
      , ("4x32B chunked working_value (non-canonical)", nonCanonWorking)
      , ("bignum tag 2 for small int", smallBignum)
      , ("bignum tag 2 with leading zero", leadingZeroBignum)
      , ("empty chunked bignum 0xc2 0x5f 0xff", emptyChunkedBignum)
      , ("chunked 9B bignum (should be definite)", chunkedSmallBignum)
      , ("definite 65B bignum (> 64B chunk bound)", definite65Bignum)
      , ("non-canonical 32+34 chunk split bignum", badChunkSplit520)
      , ("non-minimal tag 2 (0xd8 0x02)", nonMinTag2)
      , ("negative cursor (0x20)", negCursor)
      , ("wrong round 12 in stage_round", wrongRoundInRound)
      , ("wrong round 11 in stage_finish", wrongRoundInFinish)
      , ("forged initial chaining at cursor 0", forgedInitChaining)
      , ("misaligned cursor 1 in stage_ready", misalignedReady)
      , ("short 63B chaining_value", shortChaining)
      , ("bad trailing empty active bytes", BS.take (BS.length termCbor - 4) termCbor <> "\x40\x00\x40\x01")
      , ("nonzero padding byte in partial active", BS.take (BS.length activePartial - 140) activePartial <> "\x01" <> BS.drop (BS.length activePartial - 139) activePartial)
      ]

stepGuardCases :: Integer -> [(String, Control, Maybe ByteString)]
stepGuardCases d =
  let ss = sampleControls d
      init1 = snd (ss !! 0)
      init129 = snd (ss !! 1)
      ready2 = snd (ss !! 2)
      pRound0 = snd (ss !! 3)
      fRound0 = snd (ss !! 4)
      fRound11 = snd (ss !! 5)
      fFinish = snd (ss !! 6)
      term1 = snd (ss !! 7)
      bigReady = snd (ss !! 8)
      bigActive = snd (ss !! 9)
      wrap128Ready = Control 1 0 (1 `shiftL` 128) ((1 `shiftL` 128) + 3) (BS.replicate 64 0x45) "" 0 "" 0
      pFinish = iterate (\c -> fromJust (stepM c Nothing d)) pRound0 !! 12
   in [ ("cost: begin full 128B block", init129, Just (BS.replicate 128 0x6b))
      , ("cost: begin partial 1B block (final)", init1, Just "\x03")
      , ("cost: round 0 compression", fRound0, Nothing)
      , ("cost: round 11 -> finish", fRound11, Nothing)
      , ("cost: finish non-final block", fFinish, Nothing)
      , ("cost: finish final block -> terminal", pFinish, Nothing)
      , ("begin block 2 (final 1B of 129B)", ready2, Just "\x6b")
      , ("begin bignum counter (>= 2^64)", bigReady, Just (BS.replicate 17 0x5a))
      , ("begin counter wrap (>= 2^128)", wrap128Ready, Just "\x01\x02\x03")
      , ("round 0 on bignum control", bigActive, Nothing)
      , ("ready with None refused", init129, Nothing)
      , ("ready wrong length 127B refused", init129, Just (BS.replicate 127 0))
      , ("ready wrong length 129B refused", init129, Just (BS.replicate 129 0))
      , ("ready empty block refused", init1, Just "")
      , ("ready partial wrong length 2B refused", init1, Just "\x03\x04")
      , ("round with Some block refused", fRound0, Just "\x00")
      , ("finish with Some block refused", fFinish, Just "\x00")
      , ("terminal with None refused", term1, Nothing)
      , ("terminal with Some refused", term1, Just "\x00")
      , ("malformed chaining 63B refused", init129 {cChainingValue = BS.replicate 63 0}, Just (BS.replicate 128 0))
      , ("forged initial chaining refused", init129 {cChainingValue = BS.replicate 64 0}, Just (BS.replicate 128 0))
      , ("nonzero padding refused", pRound0 {cActiveBlock = "\x03" <> BS.replicate 126 0 <> "\x01"}, Nothing)
      , ("wrong round 12 in stage_round refused", fRound0 {cRound = 12}, Nothing)
      , ("wrong round 11 in stage_finish refused", fFinish {cRound = 11}, Nothing)
      ]

-- | Full trace of a 129-byte (2-block) message: exercises every stage and all 12 rounds (incl. rounds 10 & 11 wrapping sigma).
twoBlockTrace :: Integer -> [(String, Control, Maybe ByteString)]
twoBlockTrace d =
  [("2-block trace step " <> show i <> " (stage " <> show c.cStage <> ", round " <> show c.cRound <> ")", c, mBlk) | (i, (c, mBlk, _)) <- zip [0 :: Int ..] (traceMessage d (BS.replicate 129 0x6b))]

-- Port marshalling ----------------------------------------------------------------

intArg :: Integer -> Term s (PBuiltinList PData) -> Term s PInteger
intArg n xs = pasInt # pat n xs

strArg :: Integer -> Term s (PBuiltinList PData) -> Term s PByteString
strArg n xs = pasByteStr # pat n xs

boolD :: Term s PBool -> Term s PData
boolD b = pif b (pconstant (Constr 1 [])) (pconstant (Constr 0 []))

maybeD :: (PlutusType a) => (Term s a -> Term s PData) -> Term s (PMaybe a) -> Term s PData
maybeD f m = pmatch m $ \case
  PJust x -> pconstrOf 0 [f x]
  PNothing -> pconstant (Constr 1 [])

-- Test tree -----------------------------------------------------------------------

tests :: Ledger -> TestTree
tests _ =
  testGroup
    "blake2b_trace_v1"
    [ modelSanityTests
    , genericProbes
    , fixed224Probes
    , fixed256Probes
    ]
  where
    modelSanityTests =
      testGroup
        "independent model against Aiken goldens and builtins"
        [ testCase "224 partial block matches builtin blake2b_224" $ do
            let tr = traceMessage 28 "\x03"
                (_, _, term) = last tr
            length tr @?= 14
            digestM term 28 @?= Just (blake224Builtin "\x03")
        , testCase "224 full 128B and 2-block 129B match builtin blake2b_224" $ do
            let (_, _, t128) = last (traceMessage 28 (BS.replicate 128 0x6b))
                (_, _, t129) = last (traceMessage 28 (BS.replicate 129 0x6b))
            digestM t128 28 @?= Just (blake224Builtin (BS.replicate 128 0x6b))
            digestM t129 28 @?= Just (blake224Builtin (BS.replicate 129 0x6b))
        , testCase "256 partial, 128B, and 129B match builtin blake2b_256" $ do
            let (_, _, t1) = last (traceMessage 32 "\x6b")
                (_, _, t128) = last (traceMessage 32 (BS.replicate 128 0x6b))
                (_, _, t129) = last (traceMessage 32 (BS.replicate 129 0x6b))
            digestM t1 32 @?= Just (blake256Builtin "\x6b")
            digestM t128 32 @?= Just (blake256Builtin (BS.replicate 128 0x6b))
            digestM t129 32 @?= Just (blake256Builtin (BS.replicate 129 0x6b))
        , testCase "cross-language 224 terminal and active CBOR goldens" $ do
            goldenTerminal224.cStage @?= 3
            goldenTerminal224.cCursor @?= 6_001
            goldenTerminal224.cTotalLength @?= 6_001
            digestM goldenTerminal224 28 @?= Just (hx "634e9ca63abb532a52c53389db12d1514358f8ff155e3d82c0622098")
            encodeControlM goldenTerminal224 28 @?= Just goldenTerminal224Cbor
            goldenActive224.cStage @?= 1
            goldenActive224.cTotalLength @?= 129
            goldenActive224.cActiveBlockLength @?= 128
            encodeControlM goldenActive224 28 @?= Just goldenActive224Cbor
        , testCase "cross-language 256 terminal CBOR golden" $ do
            goldenTerminal256.cStage @?= 3
            goldenTerminal256.cCursor @?= 6_001
            digestM goldenTerminal256 32 @?= Just (hx "f9ddc8a9845baa65c817312211978ef15f2755c6187cfb471438370299d41f38")
            encodeControlM goldenTerminal256 32 @?= Just goldenTerminal256Cbor
        ]

    genericProbes =
      testGroup
        "generic blake2b_trace_v1"
        [ probes
            "blake2b_trace_v1.control_is_well_formed.mint"
            (plam $ \a -> boolD (pcontrolIsWellFormed # pfromControlData (pat 0 a) # intArg 1 a))
            [ ( "cost cases"
              , [ ProbeCase "cost: ready 224" [controlD (snd (head (sampleControls 28))), I 28] (Returns (boolData True))
                , ProbeCase "cost: active round 224" [controlD goldenActive224, I 28] (Returns (boolData True))
                , ProbeCase "cost: terminal 256" [controlD goldenTerminal256, I 32] (Returns (boolData True))
                ]
              )
            , ("domain bounds (224 & 256 & custom 64)", [ProbeCase (l <> " (d=" <> show d <> ")") [controlD c, I d] (Returns (boolData (controlWfM c d))) | d <- [28, 32], (l, c) <- domainVariants d] <> [ProbeCase "custom digest 64" [controlD (fromJust (initialControlM 10 64)), I 64] (Returns (boolData True))])
            ]
        , probes
            "blake2b_trace_v1.initial_control.mint"
            (plam $ \a -> ptoControlData (pinitialControl # intArg 0 a # intArg 1 a))
            [("lengths and widths", [ProbeCase "cost: len 129, d=28" [I 129, I 28] (expecting controlD (initialControlM 129 28)), ProbeCase "cost: len 129, d=32" [I 129, I 32] (expecting controlD (initialControlM 129 32))] <> [ProbeCase ("len " <> show n <> ", d=" <> show d) [I n, I d] (expecting controlD (initialControlM n d)) | n <- [-1, 0, 1, 128, 6_001, wordMod], d <- [-16_842_753, -1, 0, 28, 32, 64, 100]])]
        , probes
            "blake2b_trace_v1.encode_control.mint"
            (plam $ \a -> pB (pencodeControl # pfromControlData (pat 0 a) # intArg 1 a))
            [ ( "cost & goldens"
              , [ ProbeCase "cost: ready 224" [controlD (snd (head (sampleControls 28))), I 28] (expecting B (encodeControlM (snd (head (sampleControls 28))) 28))
                , ProbeCase "cost: active 224 golden" [controlD goldenActive224, I 28] (Returns (B goldenActive224Cbor))
                , ProbeCase "cost: terminal 256 golden" [controlD goldenTerminal256, I 32] (Returns (B goldenTerminal256Cbor))
                ]
                  <> [ProbeCase (l <> " (d=" <> show d <> ")") [controlD c, I d] (expecting B (encodeControlM c d)) | d <- [28, 32], (l, c) <- sampleControls d]
              )
            , ("malformed refused", [ProbeCase l [controlD c, I 28] (expecting B (encodeControlM c 28)) | (l, c) <- take 40 (domainVariants 28)])
            ]
        , probes
            "blake2b_trace_v1.control_data.mint"
            (plam $ \a -> pcontrolData # pfromControlData (pat 0 a))
            [ ( "controls (incl. version != 1)"
              , [ ProbeCase "cost: terminal 256" [controlD goldenTerminal256] (Returns (controlDataM goldenTerminal256))
                , ProbeCase "cost: active 224" [controlD goldenActive224] (Returns (controlDataM goldenActive224))
                , ProbeCase "version 9 overwritten with 1" [controlD goldenTerminal256 {cVersion = 9}] (Returns (controlDataM goldenTerminal256 {cVersion = 9}))
                ]
                  <> [ProbeCase l [controlD c] (Returns (controlDataM c)) | (l, c) <- sampleControls 32]
              )
            ]
        , probes
            "blake2b_trace_v1.control_from_data.mint"
            (plam $ \a -> ptoControlData (pcontrolFromData # pat 0 a # intArg 1 a))
            [ ( "cost & valid"
              , [ ProbeCase "cost: active 224" [controlDataM goldenActive224, I 28] (Returns (controlD goldenActive224))
                , ProbeCase "cost: terminal 256" [controlDataM goldenTerminal256, I 32] (Returns (controlD goldenTerminal256))
                ]
                  <> [ProbeCase l [controlDataM c, I 28] (expecting controlD (controlFromDataM (controlDataM c) 28)) | (l, c) <- take 60 (domainVariants 28)]
              )
            , ("misshapen data", [ProbeCase l [d, I 28] Fails | (l, d) <- misshapenData 28])
            ]
        , probes
            "blake2b_trace_v1.decode_control.mint"
            (plam $ \a -> ptoControlData (pdecodeControl # strArg 0 a # intArg 1 a))
            [ ( "cost & valid"
              , [ ProbeCase "cost: terminal 224 golden" [B goldenTerminal224Cbor, I 28] (Returns (controlD goldenTerminal224))
                , ProbeCase "cost: active 224 golden" [B goldenActive224Cbor, I 28] (Returns (controlD goldenActive224))
                , ProbeCase "cost: terminal 256 golden" [B goldenTerminal256Cbor, I 32] (Returns (controlD goldenTerminal256))
                ]
                  <> [ProbeCase (l <> " (d=" <> show d <> ")") [B (fromJust (encodeControlM c d)), I d] (Returns (controlD c)) | d <- [28, 32], (l, c) <- sampleControls d]
              )
            , ("rejected wire inputs", [ProbeCase l [B bs, I 28] Fails | (l, bs) <- badDecodeBytes 28])
            ]
        , probes
            "blake2b_trace_v1.step.mint"
            (plam $ \a -> maybeD ptoControlData (pstep # pfromControlData (pat 0 a) # pat 1 a # intArg 2 a))
            [ ("guards & cost", [ProbeCase l [controlD c, optionData (B <$> mb), I 28] (Returns (optionData (controlD <$> stepM c mb 28))) | (l, c, mb) <- stepGuardCases 28])
            , ("2-block full trace (28)", [ProbeCase l [controlD c, optionData (B <$> mb), I 28] (Returns (optionData (controlD <$> stepM c mb 28))) | (l, c, mb) <- twoBlockTrace 28])
            , ("2-block full trace (32)", [ProbeCase l [controlD c, optionData (B <$> mb), I 32] (Returns (optionData (controlD <$> stepM c mb 32))) | (l, c, mb) <- twoBlockTrace 32])
            ]
        , probes
            "blake2b_trace_v1.digest.mint"
            (plam $ \a -> maybeD pB (pdigest # pfromControlData (pat 0 a) # intArg 1 a))
            [ ( "terminal & non-terminal"
              , [ ProbeCase "cost: terminal 224" [controlD goldenTerminal224, I 28] (Returns (optionData (B <$> digestM goldenTerminal224 28)))
                , ProbeCase "cost: terminal 256" [controlD goldenTerminal256, I 32] (Returns (optionData (B <$> digestM goldenTerminal256 32)))
                ]
                  <> [ProbeCase (l <> " (d=" <> show d <> ")") [controlD c, I d] (Returns (optionData (B <$> digestM c d))) | d <- [28, 32], (l, c) <- sampleControls d]
                  <> [ProbeCase "malformed terminal" [controlD goldenTerminal224 {cVersion = 2}, I 28] (Returns (optionData Nothing))]
                  <> [ProbeCase ("digest_bytes " <> show d) [controlD goldenTerminal224, I d] (Returns (optionData (B <$> digestM goldenTerminal224 d))) | d <- [-1, 0, 64, 100]]
              )
            ]
        ]

    fixed224Probes =
      testGroup
        "blake2b_224_trace_v1"
        [ probes
            "blake2b_trace_v1.control_is_well_formed_224.mint"
            (plam $ \a -> boolD (p224ControlIsWellFormed # pfromControlData (pat 0 a)))
            [ ( "cost & domain"
              , [ ProbeCase "cost: ready 224" [controlD (snd (head (sampleControls 28)))] (Returns (boolData True))
                , ProbeCase "cost: active 224" [controlD goldenActive224] (Returns (boolData True))
                , ProbeCase "cost: terminal 224" [controlD goldenTerminal224] (Returns (boolData True))
                ]
                  <> [ProbeCase l [controlD c] (Returns (boolData (controlWfM c 28))) | (l, c) <- domainVariants 28]
              )
            ]
        , probes
            "blake2b_trace_v1.initial_control_224.mint"
            (plam $ \a -> ptoControlData (p224InitialControl # intArg 0 a))
            [("lengths", [ProbeCase ((if n == 129 then "cost: " else "") <> "len " <> show n) [I n] (expecting controlD (initialControlM n 28)) | n <- [-1, 0, 1, 128, 129, 6_001, wordMod]])]
        , probes
            "blake2b_trace_v1.encode_control_224.mint"
            (plam $ \a -> pB (p224EncodeControl # pfromControlData (pat 0 a)))
            [ ( "goldens & samples"
              , [ ProbeCase "cost: terminal 224 golden" [controlD goldenTerminal224] (Returns (B goldenTerminal224Cbor))
                , ProbeCase "cost: active 224 golden" [controlD goldenActive224] (Returns (B goldenActive224Cbor))
                ]
                  <> [ProbeCase l [controlD c] (expecting B (encodeControlM c 28)) | (l, c) <- sampleControls 28]
                  <> [ProbeCase "malformed" [controlD goldenTerminal224 {cVersion = 0}] Fails]
              )
            ]
        , probes
            "blake2b_trace_v1.control_from_data_224.mint"
            (plam $ \a -> ptoControlData (p224ControlFromData # pat 0 a))
            [ ( "valid & misshapen"
              , [ ProbeCase "cost: active 224" [controlDataM goldenActive224] (Returns (controlD goldenActive224))
                , ProbeCase "cost: terminal 224" [controlDataM goldenTerminal224] (Returns (controlD goldenTerminal224))
                ]
                  <> [ProbeCase l [d] Fails | (l, d) <- misshapenData 28]
              )
            ]
        , probes
            "blake2b_trace_v1.decode_control_224.mint"
            (plam $ \a -> ptoControlData (p224DecodeControl # strArg 0 a))
            [ ( "goldens & samples"
              , [ ProbeCase "cost: terminal 224 golden" [B goldenTerminal224Cbor] (Returns (controlD goldenTerminal224))
                , ProbeCase "cost: active 224 golden" [B goldenActive224Cbor] (Returns (controlD goldenActive224))
                ]
                  <> [ProbeCase l [B (fromJust (encodeControlM c 28))] (Returns (controlD c)) | (l, c) <- sampleControls 28]
              )
            , ("rejected wire inputs", [ProbeCase l [B bs] Fails | (l, bs) <- badDecodeBytes 28])
            ]
        , probes
            "blake2b_trace_v1.step_224.mint"
            (plam $ \a -> maybeD ptoControlData (p224Step # pfromControlData (pat 0 a) # pat 1 a))
            [ ("guards & cost", [ProbeCase l [controlD c, optionData (B <$> mb)] (Returns (optionData (controlD <$> stepM c mb 28))) | (l, c, mb) <- stepGuardCases 28])
            , ("2-block full trace", [ProbeCase l [controlD c, optionData (B <$> mb)] (Returns (optionData (controlD <$> stepM c mb 28))) | (l, c, mb) <- twoBlockTrace 28])
            ]
        , probes
            "blake2b_trace_v1.digest_224.mint"
            (plam $ \a -> maybeD pB (p224Digest # pfromControlData (pat 0 a)))
            [ ( "terminal & non-terminal"
              , [ProbeCase "cost: terminal 224" [controlD goldenTerminal224] (Returns (optionData (B <$> digestM goldenTerminal224 28)))]
                  <> [ProbeCase l [controlD c] (Returns (optionData (B <$> digestM c 28))) | (l, c) <- sampleControls 28]
                  <> [ProbeCase "malformed terminal" [controlD goldenTerminal224 {cRound = 1}] (Returns (optionData Nothing))]
              )
            ]
        ]

    fixed256Probes =
      testGroup
        "blake2b_256_trace_v1"
        [ probes
            "blake2b_trace_v1.control_is_well_formed_256.mint"
            (plam $ \a -> boolD (p256ControlIsWellFormed # pfromControlData (pat 0 a)))
            [ ( "cost & domain"
              , [ ProbeCase "cost: ready 256" [controlD (snd (head (sampleControls 32)))] (Returns (boolData True))
                , ProbeCase "cost: active 256" [controlD (snd (sampleControls 32 !! 4))] (Returns (boolData True))
                , ProbeCase "cost: terminal 256" [controlD goldenTerminal256] (Returns (boolData True))
                ]
                  <> [ProbeCase l [controlD c] (Returns (boolData (controlWfM c 32))) | (l, c) <- domainVariants 32]
              )
            ]
        , probes
            "blake2b_trace_v1.initial_control_256.mint"
            (plam $ \a -> ptoControlData (p256InitialControl # intArg 0 a))
            [("lengths", [ProbeCase ((if n == 129 then "cost: " else "") <> "len " <> show n) [I n] (expecting controlD (initialControlM n 32)) | n <- [-1, 0, 1, 128, 129, 6_001, wordMod]])]
        , probes
            "blake2b_trace_v1.encode_control_256.mint"
            (plam $ \a -> pB (p256EncodeControl # pfromControlData (pat 0 a)))
            [ ( "goldens & samples"
              , [ ProbeCase "cost: terminal 256 golden" [controlD goldenTerminal256] (Returns (B goldenTerminal256Cbor))
                , ProbeCase "cost: active 256" [controlD (snd (sampleControls 32 !! 4))] (expecting B (encodeControlM (snd (sampleControls 32 !! 4)) 32))
                ]
                  <> [ProbeCase l [controlD c] (expecting B (encodeControlM c 32)) | (l, c) <- sampleControls 32]
                  <> [ProbeCase "malformed" [controlD goldenTerminal256 {cVersion = 0}] Fails]
              )
            ]
        , probes
            "blake2b_trace_v1.control_data_256.mint"
            (plam $ \a -> pcontrolData # pfromControlData (pat 0 a))
            [ ( "controls"
              , [ ProbeCase "cost: terminal 256" [controlD goldenTerminal256] (Returns (controlDataM goldenTerminal256))
                , ProbeCase "version 7 overwritten with 1" [controlD goldenTerminal256 {cVersion = 7}] (Returns (controlDataM goldenTerminal256 {cVersion = 7}))
                ]
                  <> [ProbeCase l [controlD c] (Returns (controlDataM c)) | (l, c) <- sampleControls 32]
              )
            ]
        , probes
            "blake2b_trace_v1.control_from_data_256.mint"
            (plam $ \a -> ptoControlData (p256ControlFromData # pat 0 a))
            [ ( "valid & misshapen"
              , [ ProbeCase "cost: terminal 256" [controlDataM goldenTerminal256] (Returns (controlD goldenTerminal256))
                , ProbeCase "cost: active 256" [controlDataM (snd (sampleControls 32 !! 4))] (Returns (controlD (snd (sampleControls 32 !! 4))))
                ]
                  <> [ProbeCase l [d] Fails | (l, d) <- misshapenData 32]
              )
            ]
        , probes
            "blake2b_trace_v1.decode_control_256.mint"
            (plam $ \a -> ptoControlData (p256DecodeControl # strArg 0 a))
            [ ( "goldens & samples"
              , [ ProbeCase "cost: terminal 256 golden" [B goldenTerminal256Cbor] (Returns (controlD goldenTerminal256))
                , ProbeCase "cost: active 256" [B (fromJust (encodeControlM (snd (sampleControls 32 !! 4)) 32))] (Returns (controlD (snd (sampleControls 32 !! 4))))
                ]
                  <> [ProbeCase l [B (fromJust (encodeControlM c 32))] (Returns (controlD c)) | (l, c) <- sampleControls 32]
              )
            , ("rejected wire inputs", [ProbeCase l [B bs] Fails | (l, bs) <- badDecodeBytes 32])
            ]
        , probes
            "blake2b_trace_v1.step_256.mint"
            (plam $ \a -> maybeD ptoControlData (p256Step # pfromControlData (pat 0 a) # pat 1 a))
            [ ("guards & cost", [ProbeCase l [controlD c, optionData (B <$> mb)] (Returns (optionData (controlD <$> stepM c mb 32))) | (l, c, mb) <- stepGuardCases 32])
            , ("2-block full trace", [ProbeCase l [controlD c, optionData (B <$> mb)] (Returns (optionData (controlD <$> stepM c mb 32))) | (l, c, mb) <- twoBlockTrace 32])
            ]
        , probes
            "blake2b_trace_v1.digest_256.mint"
            (plam $ \a -> maybeD pB (p256Digest # pfromControlData (pat 0 a)))
            [ ( "terminal & non-terminal"
              , [ProbeCase "cost: terminal 256" [controlD goldenTerminal256] (Returns (optionData (B <$> digestM goldenTerminal256 32)))]
                  <> [ProbeCase l [controlD c] (Returns (optionData (B <$> digestM c 32))) | (l, c) <- sampleControls 32]
                  <> [ProbeCase "malformed terminal" [controlD goldenTerminal256 {cCursor = 6_000}] (Returns (optionData Nothing))]
              )
            ]
        ]
