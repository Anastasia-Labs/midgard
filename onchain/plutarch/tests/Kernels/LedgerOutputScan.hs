{- | 'Midgard.Lib.LedgerOutput.Scan' against @midgard/ledger_output_scan_v1@,
through the probes of @tests/fixtures/aiken-kernel-probes@.

Expected values come from the Aiken unit-test goldens
(@ledger-output-scan-v1.test.ak@, @ledger-output-scan-narrow.test.ak@,
@ledger-output-value-size-fixture-v1.ak@) and from an independent Haskell model
of the scanner and its wire codec in this module.
-}
module Kernels.LedgerOutputScan (tests) where

import Data.Bits (shiftL, testBit)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.ByteString.Char8 qualified as Char8
import Data.Maybe (fromJust)
import Data.Text (Text)
import Kernels.Cbor.Batch (Family, probes)
import Kernels.Cbor.Model (decode, headAt, minimalHead, serialise)
import Midgard.Lib.Data (pat, pcaseInt, pcaseList, pcheck, pconstr, pconstrFields, pconstrOf, pnonEmpty)
import Midgard.Lib.LedgerOutput.Scan
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Scripts (compiled)
import Plutarch.Prelude
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3 (CurrencySymbol (CurrencySymbol), Data (B, Constr, I, List), ScriptPurpose (Minting), TokenName (TokenName), toData)
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Testing.Differential (Ledger, evaluated)
import Testing.Probe (ProbeCase (..), Want (..))
import Testing.Tx (Tx (..), emptyTx, mintingContext)

-- Helpers -------------------------------------------------------------------------

hx :: ByteString -> ByteString
hx s = case Base16.decode s of
  Right b -> b
  Left err -> error ("bad hex: " <> err)

blake256 :: ByteString -> ByteString
blake256 = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

maxLeafCount, maxValueBytes, uint64Bound :: Integer
maxLeafCount = 4_294_967_295
maxValueBytes = 5_000
uint64Bound = 18_446_744_073_709_551_616

boolData :: Bool -> Data
boolData b = Constr (if b then 1 else 0) []

optionData :: Maybe Data -> Data
optionData = maybe (Constr 1 []) (\d -> Constr 0 [d])

expecting :: (a -> Data) -> Maybe a -> Want
expecting f = maybe Fails (Returns . f)

hexName :: ByteString -> String
hexName b
  | BS.length b <= 20 = Char8.unpack (Base16.encode b)
  | otherwise = Char8.unpack (Base16.encode (BS.take 10 b)) <> "..(" <> show (BS.length b) <> "B)"

-- Independent Merkle frontier & CBOR model ----------------------------------------

branchHash :: ByteString -> ByteString -> ByteString
branchHash l r = blake256 ("MidgardValidationMerkleBranchV1" <> l <> r)

fullTree :: [ByteString] -> ByteString
fullTree [x] = x
fullTree xs = branchHash (fullTree l) (fullTree r)
  where
    (l, r) = splitAt (length xs `div` 2) xs

peaksOf :: [ByteString] -> [(Integer, ByteString)]
peaksOf leaves = reverse (go 31 leaves)
  where
    go :: Int -> [ByteString] -> [(Integer, ByteString)]
    go h rest
      | h < 0 = []
      | testBit (length leaves) h =
          let (mine, others) = splitAt (1 `shiftL` h) rest
           in (toInteger h, fullTree mine) : go (h - 1) others
      | otherwise = go (h - 1) rest

frontierWfM :: Integer -> [(Integer, ByteString)] -> Bool
frontierWfM count peaks = count >= 0 && count <= maxLeafCount && go count 0 peaks
  where
    go 0 _ [] = True
    go 0 _ _ = False
    go remCount h ps
      | remCount `mod` 2 == 1 = case ps of
          ((ph, hsh) : more) -> ph == h && BS.length hsh == 32 && go (remCount `div` 2) (h + 1) more
          [] -> False
      | otherwise = go (remCount `div` 2) (h + 1) ps

appendLeafM :: Integer -> [(Integer, ByteString)] -> ByteString -> Maybe [(Integer, ByteString)]
appendLeafM count peaks leaf
  | count >= 0 && count < maxLeafCount && BS.length leaf == 32 && frontierWfM count peaks =
      Just (carry count 0 leaf peaks)
  | otherwise = Nothing
  where
    carry remCount h c ps
      | remCount `mod` 2 == 0 = (h, c) : ps
      | otherwise = case ps of
          ((_, l) : more) -> carry (remCount `div` 2) (h + 1) (branchHash l c) more
          [] -> error "well-formed frontier missing peak"

encodeBytesM :: ByteString -> ByteString
encodeBytesM b = minimalHead 2 (toInteger (BS.length b)) <> b

encodeIntM :: Integer -> ByteString
encodeIntM n
  | n >= 0 && n < uint64Bound = minimalHead 0 n
  | otherwise = serialise (I n)

encodeFrontierM :: [(Integer, ByteString)] -> ByteString
encodeFrontierM peaks =
  minimalHead 4 (toInteger (length peaks))
    <> mconcat ["\x82" <> encodeIntM h <> encodeBytesM hsh | (h, hsh) <- peaks]

assetLeafHashM :: ByteString -> ByteString -> Integer -> Maybe ByteString
assetLeafHashM policy name qty
  | BS.length policy == 28 && BS.length name <= 32 && qty > 0 =
      Just . blake256 $
        "MidgardLedgerOutputAssetLeafV1\x83\x58\x1c"
          <> policy
          <> encodeBytesM name
          <> encodeIntM qty
  | otherwise = Nothing

isCanonicalAddrM :: ByteString -> Bool
isCanonicalAddrM bs = case BS.length bs of
  29 -> let t = BS.index bs 0 `div` 16 in t == 6 || t == 7
  57 -> BS.index bs 0 `div` 16 <= 3
  _ -> False

bytesAtM :: ByteString -> Integer -> Maybe (Integer, ByteString)
bytesAtM bs offset = do
  (start, width) <- headAt bs offset 2
  let end = start + width
  if end <= toInteger (BS.length bs)
    then Just (end, BS.take (fromInteger width) (BS.drop (fromInteger start) bs))
    else Nothing

keyAtM :: ByteString -> Integer -> Integer -> Maybe Integer
keyAtM bs offset expected = do
  (next, v) <- headAt bs offset 0
  if v == expected then Just next else Nothing

majorHeadLenM :: Integer -> Integer
majorHeadLenM v
  | v < 0 = error "negative major head"
  | v < 24 = 1
  | v <= 255 = 2
  | v <= 65_535 = 3
  | v <= 4_294_967_295 = 5
  | otherwise = 9

-- Independent scanner control model -----------------------------------------------

data Control = Control
  { cVersion :: Integer
  , cStage :: Integer
  , cCursor :: Integer
  , cMapEntryCount :: Integer
  , cOptionalFieldCount :: Integer
  , cAddress :: ByteString
  , cLovelace :: Integer
  , cCardanoValueSize :: Integer
  , cPolicyRemaining :: Integer
  , cAssetRemaining :: Integer
  , cPolicyAssetCursor :: Integer
  , cPreviousPolicy :: ByteString
  , cCurrentPolicy :: ByteString
  , cPreviousAssetName :: ByteString
  , cAssetCount :: Integer
  , cAssetPeaks :: [(Integer, ByteString)]
  , cDatumOffset :: Integer
  , cDatumLength :: Integer
  , cPayloadRemaining :: Integer
  , cRefScriptLang :: Integer
  , cRefScriptItemOffset :: Integer
  , cRefScriptOffset :: Integer
  , cRefScriptLength :: Integer
  }
  deriving stock (Eq, Show)

initialControlM :: Control
initialControlM =
  Control
    { cVersion = 1
    , cStage = 0
    , cCursor = 0
    , cMapEntryCount = 0
    , cOptionalFieldCount = 0
    , cAddress = ""
    , cLovelace = 0
    , cCardanoValueSize = 0
    , cPolicyRemaining = 0
    , cAssetRemaining = 0
    , cPolicyAssetCursor = 0
    , cPreviousPolicy = ""
    , cCurrentPolicy = ""
    , cPreviousAssetName = ""
    , cAssetCount = 0
    , cAssetPeaks = []
    , cDatumOffset = -1
    , cDatumLength = 0
    , cPayloadRemaining = 0
    , cRefScriptLang = -1
    , cRefScriptItemOffset = -1
    , cRefScriptOffset = -1
    , cRefScriptLength = 0
    }

controlD :: Control -> Data
controlD c =
  Constr
    0
    [ I c.cVersion
    , I c.cStage
    , I c.cCursor
    , I c.cMapEntryCount
    , I c.cOptionalFieldCount
    , B c.cAddress
    , I c.cLovelace
    , I c.cCardanoValueSize
    , I c.cPolicyRemaining
    , I c.cAssetRemaining
    , I c.cPolicyAssetCursor
    , B c.cPreviousPolicy
    , B c.cCurrentPolicy
    , B c.cPreviousAssetName
    , I c.cAssetCount
    , List [Constr 0 [I h, B hsh] | (h, hsh) <- c.cAssetPeaks]
    , I c.cDatumOffset
    , I c.cDatumLength
    , I c.cPayloadRemaining
    , I c.cRefScriptLang
    , I c.cRefScriptItemOffset
    , I c.cRefScriptOffset
    , I c.cRefScriptLength
    ]

controlWire :: Control -> Data
controlWire c =
  List
    [ I c.cVersion
    , I c.cStage
    , I c.cCursor
    , I c.cMapEntryCount
    , I c.cOptionalFieldCount
    , B c.cAddress
    , I c.cLovelace
    , I c.cCardanoValueSize
    , I c.cPolicyRemaining
    , I c.cAssetRemaining
    , I c.cPolicyAssetCursor
    , B c.cPreviousPolicy
    , B c.cCurrentPolicy
    , B c.cPreviousAssetName
    , I c.cAssetCount
    , List [List [I h, B hsh] | (h, hsh) <- c.cAssetPeaks]
    , I c.cDatumOffset
    , I c.cDatumLength
    , I c.cPayloadRemaining
    , I c.cRefScriptLang
    , I c.cRefScriptItemOffset
    , I c.cRefScriptOffset
    , I c.cRefScriptLength
    ]

controlWfM :: Control -> Bool
controlWfM c =
  c.cVersion == 1
    && c.cStage >= 0
    && c.cStage <= 7
    && c.cCursor >= 0
    && (c.cMapEntryCount == 0 || (c.cMapEntryCount >= 2 && c.cMapEntryCount <= 4))
    && c.cOptionalFieldCount >= 0
    && c.cOptionalFieldCount <= 2
    && (BS.null c.cAddress || isCanonicalAddrM c.cAddress)
    && c.cLovelace >= 0
    && c.cCardanoValueSize >= 0
    && c.cCardanoValueSize <= maxValueBytes
    && c.cPolicyRemaining >= 0
    && c.cAssetRemaining >= 0
    && c.cPolicyAssetCursor >= 0
    && (BS.null c.cPreviousPolicy || BS.length c.cPreviousPolicy == 28)
    && (BS.null c.cCurrentPolicy || BS.length c.cCurrentPolicy == 28)
    && BS.length c.cPreviousAssetName <= 32
    && frontierWfM c.cAssetCount c.cAssetPeaks
    && c.cDatumOffset >= -1
    && c.cDatumLength >= 0
    && (c.cDatumOffset /= -1 || c.cDatumLength == 0)
    && c.cPayloadRemaining >= 0
    && c.cRefScriptLang `elem` [-1, 0, 3, 128]
    && c.cRefScriptItemOffset >= -1
    && c.cRefScriptOffset >= -1
    && c.cRefScriptLength >= 0
    && if c.cRefScriptLang == -1
      then c.cRefScriptItemOffset == -1 && c.cRefScriptOffset == -1 && c.cRefScriptLength == 0
      else c.cRefScriptItemOffset >= 0 && c.cRefScriptOffset > c.cRefScriptItemOffset

encodeControlM :: Control -> Maybe ByteString
encodeControlM c
  | not (controlWfM c) = Nothing
  | otherwise =
      Just . mconcat $
        [ "\x97"
        , encodeIntM 1
        , encodeIntM c.cStage
        , encodeIntM c.cCursor
        , encodeIntM c.cMapEntryCount
        , encodeIntM c.cOptionalFieldCount
        , encodeBytesM c.cAddress
        , encodeIntM c.cLovelace
        , encodeIntM c.cCardanoValueSize
        , encodeIntM c.cPolicyRemaining
        , encodeIntM c.cAssetRemaining
        , encodeIntM c.cPolicyAssetCursor
        , encodeBytesM c.cPreviousPolicy
        , encodeBytesM c.cCurrentPolicy
        , encodeBytesM c.cPreviousAssetName
        , encodeIntM c.cAssetCount
        , encodeFrontierM c.cAssetPeaks
        , encodeIntM c.cDatumOffset
        , encodeIntM c.cDatumLength
        , encodeIntM c.cPayloadRemaining
        , encodeIntM c.cRefScriptLang
        , encodeIntM c.cRefScriptItemOffset
        , encodeIntM c.cRefScriptOffset
        , encodeIntM c.cRefScriptLength
        ]

-- | Raw structural control: 23 raw Data items plus peaks as (heightData, hashData).
data RawControl = RawControl [Data] [(Data, Data)]
  deriving stock (Eq, Show)

controlShapeM :: Data -> Maybe RawControl
controlShapeM (List xs)
  | length xs == 23 = do
      peaksRaw <- case xs !! 15 of
        List ps -> mapM pairOf ps
        _ -> Nothing
      Just (RawControl xs peaksRaw)
  where
    pairOf (List [h, hsh]) = Just (h, hsh)
    pairOf _ = Nothing
controlShapeM _ = Nothing

controlFieldsM :: Data -> Maybe Control
controlFieldsM d = do
  RawControl xs ps <- controlShapeM d
  case xs of
    [ I v
      , I st
      , I cu
      , I entries
      , I opt
      , B addr
      , I coin
      , I vsz
      , I prem
      , I arem
      , I pac
      , B ppol
      , B cpol
      , B pan
      , I acnt
      , _
      , I doff
      , I dlen
      , I payrem
      , I rlang
      , I ritem
      , I roff
      , I rlen
      ] -> do
        peaks <- mapM (\(h, hsh) -> case (h, hsh) of (I hi, B hb) -> Just (hi, hb); _ -> Nothing) ps
        Just
          Control
            { cVersion = v
            , cStage = st
            , cCursor = cu
            , cMapEntryCount = entries
            , cOptionalFieldCount = opt
            , cAddress = addr
            , cLovelace = coin
            , cCardanoValueSize = vsz
            , cPolicyRemaining = prem
            , cAssetRemaining = arem
            , cPolicyAssetCursor = pac
            , cPreviousPolicy = ppol
            , cCurrentPolicy = cpol
            , cPreviousAssetName = pan
            , cAssetCount = acnt
            , cAssetPeaks = peaks
            , cDatumOffset = doff
            , cDatumLength = dlen
            , cPayloadRemaining = payrem
            , cRefScriptLang = rlang
            , cRefScriptItemOffset = ritem
            , cRefScriptOffset = roff
            , cRefScriptLength = rlen
            }
    _ -> Nothing

-- | Mirrors @written_field@ in the probe: fails iff the read field has the wrong kind.
readWrittenFieldM :: RawControl -> Integer -> Maybe Integer
readWrittenFieldM (RawControl xs ps) field
  | field >= 0 && field <= 22 = case field of
      5 -> bytesLen 5
      11 -> bytesLen 11
      12 -> bytesLen 12
      13 -> bytesLen 13
      15 -> Just (toInteger (length ps))
      _ -> intPlus2 (fromInteger field)
  | field == 23 = case ps of
      [] -> Just 0
      ((I h, _) : _) -> Just (h + 2)
      _ -> Nothing
  | field == 24 = case ps of
      [] -> Just 0
      ((_, B hsh) : _) -> Just (toInteger (BS.length hsh))
      _ -> Nothing
  | otherwise = Just 0
  where
    intPlus2 i = case xs !! i of I n -> Just (n + 2); _ -> Nothing
    bytesLen i = case xs !! i of B b -> Just (toInteger (BS.length b)); _ -> Nothing

-- | Short-circuiting monadic conjunction for ill-kinded raw evaluation.
andM :: [Maybe Bool] -> Maybe Bool
andM [] = Just True
andM (m : ms) = m >>= \b -> if b then andM ms else Just False

rawInt :: [Data] -> Int -> Maybe Integer
rawInt xs i = case xs !! i of I n -> Just n; _ -> Nothing

rawBytes :: [Data] -> Int -> Maybe ByteString
rawBytes xs i = case xs !! i of B b -> Just b; _ -> Nothing

-- | @control_is_well_formed@ on raw fields in exact Aiken evaluation order.
wellFormedRawM :: RawControl -> Maybe Bool
wellFormedRawM (RawControl xs ps) =
  andM
    [ (== 1) <$> rawInt xs 0
    , (\n -> n >= 0 && n <= 7) <$> rawInt xs 1
    , (>= 0) <$> rawInt xs 2
    , (\n -> n == 0 || (n >= 2 && n <= 4)) <$> rawInt xs 3
    , (\n -> n >= 0 && n <= 2) <$> rawInt xs 4
    , (\b -> BS.null b || isCanonicalAddrM b) <$> rawBytes xs 5
    , (>= 0) <$> rawInt xs 6
    , (\n -> n >= 0 && n <= maxValueBytes) <$> rawInt xs 7
    , (>= 0) <$> rawInt xs 8
    , (>= 0) <$> rawInt xs 9
    , (>= 0) <$> rawInt xs 10
    , (\b -> BS.null b || BS.length b == 28) <$> rawBytes xs 11
    , (\b -> BS.null b || BS.length b == 28) <$> rawBytes xs 12
    , (\b -> BS.length b <= 32) <$> rawBytes xs 13
    , do
        n <- rawInt xs 14
        if n < 0 || n > maxLeafCount then Just False else peaksWfRaw n 0 ps
    , do
        off <- rawInt xs 16
        if off < -1
          then Just False
          else do
            len <- rawInt xs 17
            Just (len >= 0 && (off /= -1 || len == 0))
    , (>= 0) <$> rawInt xs 18
    , do
        lang <- rawInt xs 19
        if lang `notElem` [-1, 0, 3, 128]
          then Just False
          else do
            item <- rawInt xs 20
            if item < -1
              then Just False
              else do
                off <- rawInt xs 21
                if off < -1
                  then Just False
                  else do
                    len <- rawInt xs 22
                    if len < 0
                      then Just False
                      else
                        Just $
                          if lang == -1
                            then item == -1 && off == -1 && len == 0
                            else item >= 0 && off > item
    ]
  where
    peaksWfRaw 0 _ [] = Just True
    peaksWfRaw 0 _ _ = Just False
    peaksWfRaw remCount h cur
      | remCount `mod` 2 == 1 = case cur of
          [] -> Just False
          ((hd, hshd) : more) -> do
            hi <- case hd of I v -> Just v; _ -> Nothing
            if hi /= h
              then Just False
              else do
                hb <- case hshd of B b -> Just b; _ -> Nothing
                if BS.length hb /= 32
                  then Just False
                  else peaksWfRaw (remCount `div` 2) (h + 1) more
      | otherwise = peaksWfRaw (remCount `div` 2) (h + 1) cur

-- | @terminal_is_exact_well_formed_v1@ on raw fields in exact Aiken evaluation order.
terminalWellFormedRawM :: RawControl -> Integer -> Maybe Bool
terminalWellFormedRawM (RawControl xs _) total =
  andM
    [ (== 7) <$> rawInt xs 1
    , (== total) <$> rawInt xs 2
    , do
        entries <- rawInt xs 3
        if entries < 2
          then Just False
          else (\opt -> opt + 2 == entries) <$> rawInt xs 4
    , (\b -> BS.length b == 29 || BS.length b == 57) <$> rawBytes xs 5
    , (> 0) <$> rawInt xs 7
    , (== 0) <$> rawInt xs 8
    , (== 0) <$> rawInt xs 9
    , (== 0) <$> rawInt xs 10
    , BS.null <$> rawBytes xs 12
    , BS.null <$> rawBytes xs 13
    , (== 0) <$> rawInt xs 18
    , do
        off <- rawInt xs 16
        if off == -1
          then Just True
          else (\len -> len > 0 && off + len <= total) <$> rawInt xs 17
    , do
        lang <- rawInt xs 19
        if lang == -1
          then Just True
          else do
            off <- rawInt xs 21
            len <- rawInt xs 22
            Just (off + len == total)
    ]

terminalRawM :: RawControl -> Integer -> Maybe Bool
terminalRawM raw total = andM [wellFormedRawM raw, terminalWellFormedRawM raw total]

-- Independent scanner transitions -------------------------------------------------

absOff :: Control -> Integer -> Integer -> Integer
absOff c wOff local = c.cCursor + local - wOff

stepRequiredM :: Control -> ByteString -> Integer -> Maybe Control
stepRequiredM c win wOff = do
  (afterMap, entries) <- headAt win wOff 5
  if entries < 2 || entries > 4
    then Nothing
    else do
      addrOff <- keyAtM win afterMap 0
      (next, addr) <- bytesAtM win addrOff
      if isCanonicalAddrM addr
        then Just c {cStage = 1, cCursor = absOff c wOff next, cMapEntryCount = entries, cAddress = addr}
        else Nothing

stepValueHeaderM :: Control -> ByteString -> Integer -> Maybe Control
stepValueHeaderM c win wOff = do
  valOff <- keyAtM win wOff 1
  (coinOff, items) <- headAt win valOff 4
  if items /= 2
    then Nothing
    else do
      (polOff, coin) <- headAt win coinOff 0
      (next, policies) <- headAt win polOff 5
      if policies > maxLeafCount
        then Nothing
        else
          let coinLen = toInteger (BS.length (encodeIntM coin))
              valSize = if policies == 0 then coinLen else 1 + coinLen + majorHeadLenM policies
           in Just
                c
                  { cStage = if policies == 0 then 4 else 2
                  , cCursor = absOff c wOff next
                  , cLovelace = coin
                  , cCardanoValueSize = valSize
                  , cPolicyRemaining = policies
                  }

stepPolicyHeaderM :: Control -> ByteString -> Integer -> Maybe Control
stepPolicyHeaderM c win wOff = do
  (assetsOff, pol) <- bytesAtM win wOff
  (next, assets) <- headAt win assetsOff 5
  let ordered = BS.null c.cPreviousPolicy || c.cPreviousPolicy < pol
  if BS.length pol == 28 && ordered && assets > 0 && assets <= maxLeafCount && c.cPolicyRemaining > 0
    then
      Just
        c
          { cStage = 3
          , cCursor = absOff c wOff next
          , cAssetRemaining = assets
          , cPolicyAssetCursor = 0
          , cCurrentPolicy = pol
          , cPreviousAssetName = ""
          , cCardanoValueSize = c.cCardanoValueSize + toInteger (BS.length (encodeBytesM pol)) + majorHeadLenM assets
          }
    else Nothing

stepAssetM :: Control -> ByteString -> Integer -> Maybe Control
stepAssetM c win wOff = do
  (qtyOff, name) <- bytesAtM win wOff
  (next, qty) <- headAt win qtyOff 0
  let ordered = c.cPolicyAssetCursor == 0 || c.cPreviousAssetName < name
  if BS.length c.cCurrentPolicy == 28 && BS.length name <= 32 && ordered && qty > 0 && c.cAssetRemaining > 0 && c.cAssetCount < maxLeafCount
    then do
      leaf <- assetLeafHashM c.cCurrentPolicy name qty
      peaks' <- appendLeafM c.cAssetCount c.cAssetPeaks leaf
      let remA = c.cAssetRemaining - 1
          donePol = remA == 0
          remP = c.cPolicyRemaining - if donePol then 1 else 0
      Just
        c
          { cStage = if donePol then (if remP == 0 then 4 else 2) else 3
          , cCursor = absOff c wOff next
          , cPolicyRemaining = remP
          , cAssetRemaining = remA
          , cPolicyAssetCursor = if donePol then 0 else c.cPolicyAssetCursor + 1
          , cPreviousPolicy = if donePol then c.cCurrentPolicy else c.cPreviousPolicy
          , cCurrentPolicy = if donePol then "" else c.cCurrentPolicy
          , cPreviousAssetName = if donePol then "" else name
          , cAssetCount = c.cAssetCount + 1
          , cAssetPeaks = peaks'
          , cCardanoValueSize = c.cCardanoValueSize + toInteger (BS.length (encodeBytesM name)) + toInteger (BS.length (encodeIntM qty))
          }
    else Nothing

stepRefScriptHeaderM :: Control -> ByteString -> Integer -> Maybe Control
stepRefScriptHeaderM c win wOff = do
  scriptOff <- keyAtM win wOff 3
  let itemOff = absOff c wOff scriptOff
  (langOff, items) <- headAt win scriptOff 4
  if items /= 2
    then Nothing
    else do
      (payOff, lang) <- headAt win langOff 0
      (next, payLen) <- headAt win payOff 2
      if lang `elem` [0, 3, 128]
        then
          Just
            c
              { cStage = if payLen == 0 then 7 else 6
              , cCursor = absOff c wOff next
              , cOptionalFieldCount = c.cOptionalFieldCount + 1
              , cPayloadRemaining = payLen
              , cRefScriptLang = lang
              , cRefScriptItemOffset = itemOff
              , cRefScriptOffset = absOff c wOff next
              , cRefScriptLength = payLen
              }
        else Nothing

stepOptionalFieldM :: Control -> ByteString -> Integer -> Maybe Control
stepOptionalFieldM c win wOff
  | c.cOptionalFieldCount + 2 == c.cMapEntryCount = Just c {cStage = 7}
  | c.cMapEntryCount == 4 && c.cOptionalFieldCount == 0 = do
      datumOff <- keyAtM win wOff 2
      (next, dlen) <- headAt win datumOff 2
      if dlen == 0
        then Nothing
        else
          Just
            c
              { cStage = 5
              , cCursor = absOff c wOff next
              , cOptionalFieldCount = 1
              , cDatumOffset = absOff c wOff next
              , cDatumLength = dlen
              , cPayloadRemaining = dlen
              }
  | otherwise = do
      (afterKey, key) <- headAt win wOff 0
      if key == 2 && c.cOptionalFieldCount == 0
        then do
          (next, dlen) <- headAt win afterKey 2
          if dlen == 0
            then Nothing
            else
              Just
                c
                  { cStage = 5
                  , cCursor = absOff c wOff next
                  , cOptionalFieldCount = c.cOptionalFieldCount + 1
                  , cDatumOffset = absOff c wOff next
                  , cDatumLength = dlen
                  , cPayloadRemaining = dlen
                  }
        else
          if key == 3
            then stepRefScriptHeaderM c win wOff
            else Nothing

stepPayloadM :: Control -> Integer -> Maybe Control
stepPayloadM c total =
  let chunkRem = 4_095 - (c.cCursor `mod` 4_095)
      outRem = total - c.cCursor
      consumed = min c.cPayloadRemaining chunkRem
   in if c.cPayloadRemaining <= 0 || consumed <= 0 || consumed > outRem
        then Nothing
        else
          let nextRem = c.cPayloadRemaining - consumed
           in Just
                c
                  { cStage = if nextRem == 0 then 4 else c.cStage
                  , cCursor = c.cCursor + consumed
                  , cPayloadRemaining = nextRem
                  }

postStepM :: Control -> Integer -> Maybe Control -> Maybe Control
postStepM c total mNext = do
  next <- mNext
  if controlWfM next
    && next.cCursor >= c.cCursor
    && next.cCursor <= total
    && (next.cCursor > c.cCursor || next.cStage /= c.cStage)
    then Just next
    else Nothing

stepWellFormedM :: Control -> Integer -> ByteString -> Integer -> Maybe Control
stepWellFormedM c total win wOff
  | c.cCursor >= 0 && c.cCursor <= total && wOff >= 0 && wOff < toInteger (BS.length win) =
      postStepM c total $ case c.cStage of
        0 -> stepRequiredM c win wOff
        1 -> stepValueHeaderM c win wOff
        2 -> stepPolicyHeaderM c win wOff
        3 -> stepAssetM c win wOff
        4 -> stepOptionalFieldM c win wOff
        5 -> stepPayloadM c total
        6 -> stepPayloadM c total
        _ -> Nothing
  | otherwise = Nothing

stepM :: Control -> Integer -> ByteString -> Integer -> Maybe Control
stepM c total win wOff = if controlWfM c then stepWellFormedM c total win wOff else Nothing

narrowStepM :: [Integer] -> Control -> Integer -> ByteString -> Integer -> Maybe Control
narrowStepM allowed c total win wOff
  | controlWfM c && c.cStage `elem` allowed = stepWellFormedM c total win wOff
  | otherwise = Nothing

finishWellFormedM :: Control -> Integer -> Maybe Control
finishWellFormedM c total
  | c.cStage == 4 && c.cOptionalFieldCount + 2 == c.cMapEntryCount && c.cCursor == total && c.cPayloadRemaining == 0 =
      Just c {cStage = 7}
  | otherwise = Nothing

finishM :: Control -> Integer -> Maybe Control
finishM c total = if controlWfM c then finishWellFormedM c total else Nothing

terminalIsExactWellFormedM :: Control -> Integer -> Bool
terminalIsExactWellFormedM c total =
  c.cStage == 7
    && c.cCursor == total
    && c.cMapEntryCount >= 2
    && c.cOptionalFieldCount + 2 == c.cMapEntryCount
    && (BS.length c.cAddress == 29 || BS.length c.cAddress == 57)
    && c.cCardanoValueSize > 0
    && c.cPolicyRemaining == 0
    && c.cAssetRemaining == 0
    && c.cPolicyAssetCursor == 0
    && BS.null c.cCurrentPolicy
    && BS.null c.cPreviousAssetName
    && c.cPayloadRemaining == 0
    && (c.cDatumOffset == -1 || (c.cDatumLength > 0 && c.cDatumOffset + c.cDatumLength <= total))
    && (c.cRefScriptLang == -1 || c.cRefScriptOffset + c.cRefScriptLength == total)

terminalIsExactM :: Control -> Integer -> Bool
terminalIsExactM c total = controlWfM c && terminalIsExactWellFormedM c total

-- | Runs a full output scan through the model, returning each step's arguments and result.
traceScan :: ByteString -> [(Control, Integer, ByteString, Integer, Maybe Control)]
traceScan output = go initialControlM (BS.length output + 64)
  where
    total = toInteger (BS.length output)
    go _ 0 = error "scan did not terminate"
    go c fuel = case finishM c total of
      Just _ -> []
      Nothing ->
        let chunkStart = c.cCursor - (c.cCursor `mod` 4_095)
            spanLen = if c.cStage <= 4 then 8_190 else 4_095
            win = BS.take spanLen (BS.drop (fromInteger chunkStart) output)
            wOff = c.cCursor - chunkStart
            res = stepM c total win wOff
         in (c, total, win, wOff, res) : maybe [] (\next -> go next (fuel - 1)) res

-- | Runs to the last control reached (finishing if possible).
runScan :: ByteString -> (Control, Bool)
runScan output = go initialControlM (BS.length output + 64)
  where
    total = toInteger (BS.length output)
    go _ 0 = error "scan did not terminate"
    go c fuel = case finishM c total of
      Just term -> (term, terminalIsExactM term total)
      Nothing ->
        let chunkStart = c.cCursor - (c.cCursor `mod` 4_095)
            spanLen = if c.cStage <= 4 then 8_190 else 4_095
            win = BS.take spanLen (BS.drop (fromInteger chunkStart) output)
            wOff = c.cCursor - chunkStart
         in case stepM c total win wOff of
              Nothing -> (c, False)
              Just next -> go next (fuel - 1)

-- Aiken goldens & canonical fixtures ----------------------------------------------

enterpriseAddr, baseAddr :: ByteString
enterpriseAddr = hx "6011111111111111111111111111111111111111111111111111111111"
baseAddr = hx "002222222222222222222222222222222222222222222222222222222233333333333333333333333333333333333333333333333333333333"

outputSimple, outputNonMinimalMap, outputEmptyDatum, outputMultiAsset, outputLargeDatumPrefix, outputDistinctAscending :: ByteString
outputSimple = hx "a200581d601111111111111111111111111111111111111111111111111111111101821a004c4b40a0"
outputNonMinimalMap = hx "b80200581d6011111111111111111111111111111111111111111111111111111101821a004c4b40a0"
outputEmptyDatum = hx "a300581d601111111111111111111111111111111111111111111111111111111101821a004c4b40a00240"
outputMultiAsset = hx "a200581d601111111111111111111111111111111111111111111111111111111101821a007a1200a1581c55555555555555555555555555555555555555555555555555555555a2420000182a41ff07"
outputLargeDatumPrefix = hx "a300581d601111111111111111111111111111111111111111111111111111111101821a004c4b40a002591388"
outputDistinctAscending = hx "a200581d604747474747474747474747474747474747474747474747474747474701821a001e8480a2581c11111111111111111111111111111111111111111111111111110001a2410101410202581c11111111111111111111111111111111111111111111111111110002a1410201"

outputLargeDatum :: ByteString
outputLargeDatum = outputLargeDatumPrefix <> BS.replicate 5_000 0x5a

-- | Cross-language TypeScript terminal control golden from @ledger-output-scan-v1.test.ak@.
crossLanguageTerminalCbor :: ByteString
crossLanguageTerminalCbor =
  hx "970107192bf10402581d78111111111111111111111111111111111111111111111111111111111a007a1200182e000000581c555555555555555555555555555555555555555555555555555555554040028182015820de4ab123673d8a9958247e2b709508944a6f64a4db4c7208d0a871d3358804c01854191427000319147c191481191770"

terminalControl :: Control
terminalControl = fromJust (decode Nothing crossLanguageTerminalCbor >>= controlFieldsM)

widestControl :: Control
widestControl =
  terminalControl
    { cAddress = baseAddr
    , cPreviousPolicy = BS.replicate 28 4
    , cCurrentPolicy = BS.replicate 28 5
    , cPreviousAssetName = BS.replicate 32 6
    }

-- | Builds the 5,000-byte (tailQty = 24) and 5,001-byte (tailQty = 256) value outputs of
-- @ledger-output-value-size-fixture-v1.ak@.
longNameOutput :: Integer -> ByteString
longNameOutput tailQty =
  "\xa2\x00\x58\x1d"
    <> enterpriseAddr
    <> "\x01\x82\x1a\x00\x1e\x84\x80\xa1\x58\x1c"
    <> BS.replicate 28 0x55
    <> "\xb8\x8e"
    <> mconcat ["\x58\x20" <> BS.cons i (BS.replicate 31 0xaa) <> "\x01" | i <- [0 .. 140]]
    <> "\x57\xff"
    <> BS.replicate 22 0xbb
    <> encodeIntM tailQty

-- | Output with 57-byte base address, inline datum and PlutusV3 reference script.
outputFullFourEntry :: Integer -> ByteString -> ByteString
outputFullFourEntry lang scriptPayload =
  "\xa4\x00"
    <> encodeBytesM baseAddr
    <> "\x01\x82\x1a\x00\x1e\x84\x80\xa0"
    <> "\x02"
    <> encodeBytesM "\x01\x02\x03"
    <> "\x03\x82"
    <> encodeIntM lang
    <> encodeBytesM scriptPayload

-- | Output with 3 entries and a reference script only.
outputRefScriptOnly :: Integer -> ByteString -> ByteString
outputRefScriptOnly lang scriptPayload =
  "\xa3\x00"
    <> encodeBytesM enterpriseAddr
    <> "\x01\x82\x00\xa0"
    <> "\x03\x82"
    <> encodeIntM lang
    <> encodeBytesM scriptPayload

-- | Suspected Aiken defect: 4-entry output with duplicate key 2 and no key 3.
outputDuplicateKey2 :: ByteString
outputDuplicateKey2 =
  "\xa4\x00"
    <> encodeBytesM enterpriseAddr
    <> "\x01\x82\x01\xa0"
    <> "\x02\x41\xaa"
    <> "\x02\x41\xbb"

-- Domain boundary variants --------------------------------------------------------

pol28A, pol28B, hash32A, hash32B :: ByteString
pol28A = BS.replicate 28 0x11
pol28B = BS.replicate 28 0x22
hash32A = BS.replicate 32 0xaa
hash32B = BS.replicate 32 0xbb

maxFrontierPeaks :: [(Integer, ByteString)]
maxFrontierPeaks = [(h, BS.replicate 32 (fromInteger h)) | h <- [0 .. 31]]

domainTweaks :: [(String, Control -> Control)]
domainTweaks =
  [ ("unchanged", id)
  , ("version 0", \c -> c {cVersion = 0})
  , ("version 2", \c -> c {cVersion = 2})
  , ("version -1", \c -> c {cVersion = -1})
  ]
    <> [("stage " <> show s, \c -> c {cStage = s}) | s <- [-1, 0, 4, 7, 8]]
    <> [("cursor " <> show n, \c -> c {cCursor = n}) | n <- [-1, 0, uint64Bound - 1, uint64Bound]]
    <> [("map entries " <> show n, \c -> c {cMapEntryCount = n}) | n <- [-1, 0, 1, 2, 3, 4, 5]]
    <> [("optional count " <> show n, \c -> c {cOptionalFieldCount = n}) | n <- [-1, 0, 1, 2, 3]]
    <> [ ("address empty", \c -> c {cAddress = ""})
       , ("address enterprise 0x60", \c -> c {cAddress = "\x60" <> BS.replicate 28 1})
       , ("address enterprise 0x7f", \c -> c {cAddress = "\x7f" <> BS.replicate 28 1})
       , ("address enterprise bad header 0x5f", \c -> c {cAddress = "\x5f" <> BS.replicate 28 1})
       , ("address enterprise bad header 0x80", \c -> c {cAddress = "\x80" <> BS.replicate 28 1})
       , ("address base 0x00", \c -> c {cAddress = "\x00" <> BS.replicate 56 1})
       , ("address base 0x3f", \c -> c {cAddress = "\x3f" <> BS.replicate 56 1})
       , ("address base bad header 0x40", \c -> c {cAddress = "\x40" <> BS.replicate 56 1})
       , ("address 28 bytes", \c -> c {cAddress = BS.take 28 enterpriseAddr})
       , ("address 30 bytes", \c -> c {cAddress = enterpriseAddr <> "\x00"})
       , ("address 56 bytes", \c -> c {cAddress = BS.take 56 baseAddr})
       , ("address 58 bytes", \c -> c {cAddress = baseAddr <> "\x00"})
       ]
    <> [("lovelace " <> show n, \c -> c {cLovelace = n}) | n <- [-1, 0, uint64Bound - 1, uint64Bound]]
    <> [("value size " <> show n, \c -> c {cCardanoValueSize = n}) | n <- [-1, 0, 5_000, 5_001]]
    <> [("policy remaining " <> show n, \c -> c {cPolicyRemaining = n}) | n <- [-1, 0, uint64Bound]]
    <> [("asset remaining " <> show n, \c -> c {cAssetRemaining = n}) | n <- [-1, 0, uint64Bound]]
    <> [("policy asset cursor " <> show n, \c -> c {cPolicyAssetCursor = n}) | n <- [-1, 0, uint64Bound]]
    <> [("previous policy " <> show n <> "B", \c -> c {cPreviousPolicy = BS.replicate n 0x11}) | n <- [0, 27, 28, 29]]
    <> [("current policy " <> show n <> "B", \c -> c {cCurrentPolicy = BS.replicate n 0x22}) | n <- [0, 27, 28, 29]]
    <> [("previous asset name " <> show n <> "B", \c -> c {cPreviousAssetName = BS.replicate n 0x33}) | n <- [0, 32, 33]]
    <> [ ("frontier count -1 empty", \c -> c {cAssetCount = -1, cAssetPeaks = []})
       , ("frontier count -1 with peak", \c -> c {cAssetCount = -1, cAssetPeaks = [(0, hash32A)]})
       , ("frontier count 0 with peak", \c -> c {cAssetCount = 0, cAssetPeaks = [(0, hash32A)]})
       , ("frontier count 1 empty", \c -> c {cAssetCount = 1, cAssetPeaks = []})
       , ("frontier count 1 valid", \c -> c {cAssetCount = 1, cAssetPeaks = [(0, hash32A)]})
       , ("frontier count 1 wrong height", \c -> c {cAssetCount = 1, cAssetPeaks = [(1, hash32A)]})
       , ("frontier count 1 31B hash", \c -> c {cAssetCount = 1, cAssetPeaks = [(0, BS.take 31 hash32A)]})
       , ("frontier count 1 33B hash", \c -> c {cAssetCount = 1, cAssetPeaks = [(0, hash32A <> "\x00")]})
       , ("frontier count 3 valid", \c -> c {cAssetCount = 3, cAssetPeaks = [(0, hash32A), (1, hash32B)]})
       , ("frontier count 3 swapped", \c -> c {cAssetCount = 3, cAssetPeaks = [(1, hash32B), (0, hash32A)]})
       , ("frontier count 2^25 peak height 25", \c -> c {cAssetCount = 1 `shiftL` 25, cAssetPeaks = [(25, hash32A)]})
       , ("frontier count maxLeafCount valid", \c -> c {cAssetCount = maxLeafCount, cAssetPeaks = maxFrontierPeaks})
       , ("frontier count maxLeafCount+1", \c -> c {cAssetCount = maxLeafCount + 1, cAssetPeaks = [(32, hash32A)]})
       ]
    <> [ ("datum (-2, 0)", \c -> c {cDatumOffset = -2, cDatumLength = 0})
       , ("datum (-1, -1)", \c -> c {cDatumOffset = -1, cDatumLength = -1})
       , ("datum (-1, 0)", \c -> c {cDatumOffset = -1, cDatumLength = 0})
       , ("datum (-1, 1)", \c -> c {cDatumOffset = -1, cDatumLength = 1})
       , ("datum (0, -1)", \c -> c {cDatumOffset = 0, cDatumLength = -1})
       , ("datum (0, 0)", \c -> c {cDatumOffset = 0, cDatumLength = 0})
       , ("datum (0, 1)", \c -> c {cDatumOffset = 0, cDatumLength = 1})
       , ("datum bignum", \c -> c {cDatumOffset = uint64Bound, cDatumLength = uint64Bound + 1})
       ]
    <> [("payload remaining " <> show n, \c -> c {cPayloadRemaining = n}) | n <- [-1, 0, uint64Bound]]
    <> [ ("ref script lang -2", \c -> c {cRefScriptLang = -2, cRefScriptItemOffset = -1, cRefScriptOffset = -1, cRefScriptLength = 0})
       , ("ref script lang 1", \c -> c {cRefScriptLang = 1, cRefScriptItemOffset = 10, cRefScriptOffset = 13, cRefScriptLength = 0})
       , ("ref script lang 2", \c -> c {cRefScriptLang = 2, cRefScriptItemOffset = 10, cRefScriptOffset = 13, cRefScriptLength = 0})
       , ("ref script lang 129", \c -> c {cRefScriptLang = 129, cRefScriptItemOffset = 10, cRefScriptOffset = 13, cRefScriptLength = 0})
       , ("ref script absent clean", \c -> c {cRefScriptLang = -1, cRefScriptItemOffset = -1, cRefScriptOffset = -1, cRefScriptLength = 0})
       , ("ref script absent item 0", \c -> c {cRefScriptLang = -1, cRefScriptItemOffset = 0, cRefScriptOffset = -1, cRefScriptLength = 0})
       , ("ref script absent offset 0", \c -> c {cRefScriptLang = -1, cRefScriptItemOffset = -1, cRefScriptOffset = 0, cRefScriptLength = 0})
       , ("ref script absent len 1", \c -> c {cRefScriptLang = -1, cRefScriptItemOffset = -1, cRefScriptOffset = -1, cRefScriptLength = 1})
       , ("ref script absent item -2", \c -> c {cRefScriptLang = -1, cRefScriptItemOffset = -2, cRefScriptOffset = -1, cRefScriptLength = 0})
       , ("ref script absent offset -2", \c -> c {cRefScriptLang = -1, cRefScriptItemOffset = -1, cRefScriptOffset = -2, cRefScriptLength = 0})
       , ("ref script absent len -1", \c -> c {cRefScriptLang = -1, cRefScriptItemOffset = -1, cRefScriptOffset = -1, cRefScriptLength = -1})
       , ("ref script lang 0 valid", \c -> c {cRefScriptLang = 0, cRefScriptItemOffset = 0, cRefScriptOffset = 1, cRefScriptLength = 0})
       , ("ref script lang 3 valid", \c -> c {cRefScriptLang = 3, cRefScriptItemOffset = 10, cRefScriptOffset = 14, cRefScriptLength = 50})
       , ("ref script lang 128 valid", \c -> c {cRefScriptLang = 128, cRefScriptItemOffset = 10, cRefScriptOffset = 15, cRefScriptLength = 50})
       , ("ref script present item -1", \c -> c {cRefScriptLang = 3, cRefScriptItemOffset = -1, cRefScriptOffset = 14, cRefScriptLength = 50})
       , ("ref script present offset == item", \c -> c {cRefScriptLang = 3, cRefScriptItemOffset = 14, cRefScriptOffset = 14, cRefScriptLength = 50})
       , ("ref script present offset < item", \c -> c {cRefScriptLang = 3, cRefScriptItemOffset = 15, cRefScriptOffset = 14, cRefScriptLength = 50})
       , ("ref script present len -1", \c -> c {cRefScriptLang = 3, cRefScriptItemOffset = 10, cRefScriptOffset = 14, cRefScriptLength = -1})
       , ("ref script present bignum", \c -> c {cRefScriptLang = 128, cRefScriptItemOffset = uint64Bound, cRefScriptOffset = uint64Bound + 5, cRefScriptLength = uint64Bound + 9})
       ]

domainVariants :: [(String, Control)]
domainVariants =
  [(bName <> ", " <> tName, f base) | (bName, base) <- [("initial", initialControlM), ("terminal", terminalControl)], (tName, f) <- domainTweaks]

-- Wire & ill-kinded cases ---------------------------------------------------------

replaceAt :: Int -> a -> [a] -> [a]
replaceAt i x xs = take i xs <> [x] <> drop (i + 1) xs

otherKind :: Data -> Data
otherKind = \case
  I _ -> B ""
  _ -> I 0

encodeDataCbor :: Data -> ByteString
encodeDataCbor = \case
  I n -> encodeIntM n
  B b -> encodeBytesM b
  List xs -> minimalHead 4 (toInteger (length xs)) <> mconcat (encodeDataCbor <$> xs)
  d -> serialise d

-- | Misshapen @Data@ for @control_from_data_v1@.
misshapenDataCases :: [ProbeCase]
misshapenDataCases =
  [ ProbeCase l [d] (expecting controlD (controlFieldsM d >>= \c -> if controlWfM c then Just c else Nothing))
  | (l, d) <-
      [ ("22 items", List (take 22 baseFields))
      , ("24 items", List (baseFields <> [I 0]))
      , ("a constructor", Constr 0 baseFields)
      , ("an integer", I 1)
      , ("bytes", B "")
      ]
        <> [("field " <> show i <> " wrong kind", List (replaceAt i (otherKind (baseFields !! i)) baseFields)) | i <- [0 .. 22]]
        <> [ ("peaks not a list", List (replaceAt 15 (I 0) baseFields))
           , ("peak not a list", List (replaceAt 15 (List [I 0]) baseFields))
           , ("peak of 1 item", List (replaceAt 15 (List [List [I 1]]) baseFields))
           , ("peak of 3 items", List (replaceAt 15 (List [List [I 1, B hash32A, I 0]]) baseFields))
           , ("peak height wrong kind", List (replaceAt 15 (List [List [B "", B hash32A]]) baseFields))
           , ("peak hash wrong kind", List (replaceAt 15 (List [List [I 1, I 0]]) baseFields))
           ]
  ]
  where
    baseFields = case controlWire terminalControl of List xs -> xs; _ -> error "wire"

-- | Valid encoded controls for wire round-trip & cost checks.
validEncoded :: [(String, ByteString)]
validEncoded =
  [ ("cost: initial control", initialControlCbor)
  , ("cost: cross-language terminal", crossLanguageTerminalCbor)
  , ("cost: widest fields", fromJust (encodeControlM widestControl))
  , ("lang 0 ref script", fromJust (encodeControlM terminalControl {cRefScriptLang = 0}))
  , ("lang 128 ref script", fromJust (encodeControlM terminalControl {cRefScriptLang = 128}))
  , ("bignum cursor and coin", fromJust (encodeControlM initialControlM {cCursor = uint64Bound + 7, cLovelace = uint64Bound + 9}))
  , ("height 25 peak", fromJust (encodeControlM initialControlM {cAssetCount = 1 `shiftL` 25, cAssetPeaks = [(25, hash32A)]}))
  ]

truncations :: ByteString -> [(String, ByteString)]
truncations b = [("cut to " <> show n <> " of " <> hexName b, BS.take n b) | n <- [0 .. BS.length b - 1]]

-- | Structural wire failures (must fail decode_written_control even when no field is read).
structuralBadWire :: [(String, ByteString)]
structuralBadWire =
  truncations initialControlCbor
    <> [("cut " <> show n <> " of terminal", BS.take n crossLanguageTerminalCbor) | n <- [0, 1, 10, 50, BS.length crossLanguageTerminalCbor - 1]]
    <> [("trailing 0x00", crossLanguageTerminalCbor <> "\x00"), ("trailing 0xff", initialControlCbor <> "\xff")]
    <> [ ("22-item array", encodeDataCbor (List (take 22 termFields)))
       , ("24-item array", encodeDataCbor (List (termFields <> [I 0])))
       , ("not a list (integer)", encodeDataCbor (I 1))
       , ("not a list (bytes)", encodeDataCbor (B "abc"))
       , ("peaks not a list", encodeDataCbor (List (replaceAt 15 (I 0) termFields)))
       , ("peak not a list", encodeDataCbor (List (replaceAt 15 (List [I 0]) termFields)))
       , ("peak of 1 item", encodeDataCbor (List (replaceAt 15 (List [List [I 1]]) termFields)))
       , ("peak of 3 items", encodeDataCbor (List (replaceAt 15 (List [List [I 1, B hash32A, I 0]]) termFields)))
       ]
  where
    termFields = case controlWire terminalControl of List xs -> xs; _ -> error "wire"

-- | Structurally valid 23-item wire controls where exactly one scalar/peak leaf has the wrong kind.
illKindedControls :: [(String, Int, ByteString)]
illKindedControls =
  [("field " <> show i <> " wrong kind", i, encodeDataCbor (List (replaceAt i (otherKind (termFields !! i)) termFields))) | i <- [0 .. 22], i /= 15]
    <> [ ("peak height wrong kind", 23, encodeDataCbor (List (replaceAt 15 (List [List [B "", B hash32A]]) termFields)))
       , ("peak hash wrong kind", 24, encodeDataCbor (List (replaceAt 15 (List [List [I 1, I 0]]) termFields)))
       ]
  where
    termFields = case controlWire terminalControl of List xs -> xs; _ -> error "wire"

-- | Ill-kinded controls specifically crafted to verify short-circuit order in
-- @terminal_is_exact_v1@ and @terminal_is_exact_well_formed_v1@.
shortCircuitIllKinded :: [(String, ByteString, Integer)]
shortCircuitIllKinded =
  [ -- In wellFormed: version=2 short-circuits before every later ill-kinded field.
    ("version 2 hides ill-kinded field " <> show i, encodeDataCbor (List (replaceAt 0 (I 2) (replaceAt i (otherKind (termFields !! i)) termFields))), 11_249)
  | i <- [1, 5, 14, 16, 19, 22]
  ]
    <> [ -- In wellFormed: stage=-1 hides ill-kinded later fields; assetCount=-1 hides ill-kinded peak.
         ("assetCount -1 hides ill-kinded peak", encodeDataCbor (List (replaceAt 14 (I (-1)) (replaceAt 15 (List [List [B "", I 0]]) termFields))), 11_249)
       , ("peak wrong height hides ill-kinded hash", encodeDataCbor (List (replaceAt 15 (List [List [I 0, I 0]]) termFields)), 11_249)
       , ("datumOffset -2 hides ill-kinded datumLength", encodeDataCbor (List (replaceAt 16 (I (-2)) (replaceAt 17 (B "") termFields))), 11_249)
       , ("datumOffset -1 with ill-kinded datumLength still unwraps in wellFormed", encodeDataCbor (List (replaceAt 16 (I (-1)) (replaceAt 17 (B "") termFields))), 11_249)
       , ("refLang -1, itemOffset 0, ill-kinded refOffset fails in wellFormed", encodeDataCbor (List (replaceAt 19 (I (-1)) (replaceAt 20 (I 0) (replaceAt 21 (B "") termFields)))), 11_249)
       , ("refLang -1, itemOffset -2 hides ill-kinded refOffset", encodeDataCbor (List (replaceAt 19 (I (-1)) (replaceAt 20 (I (-2)) (replaceAt 21 (B "") termFields)))), 11_249)
       , ("refLang 99 hides ill-kinded refItemOffset", encodeDataCbor (List (replaceAt 19 (I 99) (replaceAt 20 (B "") termFields))), 11_249)
       , -- In terminalIsExactWellFormed: stage=0 hides everything later; mapEntryCount=0 hides optCount;
         -- datumOffset=-1 hides ill-kinded datumLength; refLang=-1 hides ill-kinded refOffset & refLength!
         ("stage 0 hides ill-kinded cursor", encodeDataCbor (List (replaceAt 1 (I 0) (replaceAt 2 (B "") termFields))), 11_249)
       , ("mapEntryCount 0 hides ill-kinded optionalFieldCount", encodeDataCbor (List (replaceAt 3 (I 0) (replaceAt 4 (B "") termFields))), 11_249)
       , ("refLang -1 hides ill-kinded refOffset in terminalWellFormed", encodeDataCbor (List (replaceAt 19 (I (-1)) (replaceAt 21 (B "") termFields))), 11_249)
       , ("refLang -1 hides ill-kinded refLength in terminalWellFormed", encodeDataCbor (List (replaceAt 19 (I (-1)) (replaceAt 22 (B "") termFields))), 11_249)
       , ("untouched field (lovelace) ill-kinded in terminalWellFormed", encodeDataCbor (List (replaceAt 6 (B "") termFields)), 11_249)
       , ("untouched field (version) ill-kinded in terminalWellFormed", encodeDataCbor (List (replaceAt 0 (B "") termFields)), 11_249)
       ]
  where
    termFields = case controlWire terminalControl of List xs -> xs; _ -> error "wire"

-- Step cases ----------------------------------------------------------------------

stepCase :: String -> Control -> Integer -> ByteString -> Integer -> ProbeCase
stepCase label c total win wOff =
  ProbeCase label [controlD c, I total, B win, I wOff] (Returns (optionData (controlD <$> stepM c total win wOff)))

stepWfCase :: String -> Control -> Integer -> ByteString -> Integer -> ProbeCase
stepWfCase label c total win wOff =
  ProbeCase label [controlD c, I total, B win, I wOff] (Returns (optionData (controlD <$> stepWellFormedM c total win wOff)))

narrowCase :: [Integer] -> String -> Control -> Integer -> ByteString -> Integer -> ProbeCase
narrowCase allowed label c total win wOff =
  ProbeCase label [controlD c, I total, B win, I wOff] (Returns (optionData (controlD <$> narrowStepM allowed c total win wOff)))

-- | Named full-output traces for step, step_well_formed, and narrow-step parity.
tracedOutputs :: [(String, ByteString)]
tracedOutputs =
  [ ("simple", outputSimple)
  , ("multi-asset", outputMultiAsset)
  , ("distinct ascending", outputDistinctAscending)
  , ("large datum across chunk", outputLargeDatum)
  , ("four-entry native script", outputFullFourEntry 0 "\x01\x02")
  , ("four-entry PlutusV3 empty script", outputFullFourEntry 3 "")
  , ("four-entry lang 128 script", outputFullFourEntry 128 (BS.replicate 10 0x77))
  , ("three-entry ref script only", outputRefScriptOnly 3 "\xde\xad\xbe\xef")
  , ("three-entry empty ref script", outputRefScriptOnly 0 "")
  , ("non-minimal map", outputNonMinimalMap)
  , ("empty inline datum", outputEmptyDatum)
  ]

traceStepCases :: (String -> Control -> Integer -> ByteString -> Integer -> ProbeCase) -> [ProbeCase]
traceStepCases mk =
  [ mk (oName <> ", step " <> show i <> " (stage " <> show c.cStage <> ")") c total win wOff
  | (oName, bytes) <- tracedOutputs
  , (i, (c, total, win, wOff, _)) <- zip [0 :: Int ..] (traceScan bytes)
  ]

-- | Boundary steps from the 5,000-byte and 5,001-byte two-chunk value outputs.
capBoundarySteps :: (String -> Control -> Integer -> ByteString -> Integer -> ProbeCase) -> [ProbeCase]
capBoundarySteps mk =
  [ mk ("5000B cap, crossing step " <> show i) c total win wOff
  | (i, (c, total, win, wOff, _)) <- selected (traceScan (longNameOutput 24))
  ]
    <> [ mk ("5001B over cap, step " <> show i) c total win wOff
       | (i, (c, total, win, wOff, _)) <- takeLast 3 (zip [0 :: Int ..] (traceScan (longNameOutput 256)))
       ]
  where
    -- Pick initial, chunk-boundary crossing, and the last 3 steps (including exact 5,000 cap).
    selected ts =
      let indexed = zip [0 :: Int ..] ts
          crossing = [x | x@(_, (c, _, _, _, _)) <- indexed, c.cCursor >= 4_060 && c.cCursor <= 4_130]
       in take 4 indexed <> take 3 crossing <> takeLast 3 indexed
    takeLast n xs = drop (max 0 (length xs - n)) xs

-- | Stage-by-stage boundary and guard cases (all starting from well-formed controls).
wellFormedGuardSteps :: [Integer] -> (String -> Control -> Integer -> ByteString -> Integer -> ProbeCase) -> [ProbeCase]
wellFormedGuardSteps costStages mk =
  preconditionGuards
    <> stage0Guards
    <> stage1Guards
    <> stage2Guards
    <> stage3Guards
    <> stage4Guards
    <> stage56Guards
    <> stage7Guards
  where
    costFor s label = if s `elem` costStages then "cost: " <> label else label
    c0 = initialControlM
    c1 = fromJust (stepM c0 (toInteger (BS.length outputSimple)) outputSimple 0)
    c2 = fromJust (stepM c1 (toInteger (BS.length outputMultiAsset)) outputMultiAsset c1.cCursor)
    c3 = fromJust (stepM c2 (toInteger (BS.length outputMultiAsset)) outputMultiAsset c2.cCursor)
    c3Second = fromJust (stepM c3 (toInteger (BS.length outputMultiAsset)) outputMultiAsset c3.cCursor)
    c4Done2 = fromJust (stepM c1 (toInteger (BS.length outputSimple)) outputSimple c1.cCursor)
    c4Need1 = c4Done2 {cMapEntryCount = 3, cOptionalFieldCount = 0}
    c4Need2 = c4Done2 {cMapEntryCount = 4, cOptionalFieldCount = 0}
    c4SecondOf4 = c4Done2 {cMapEntryCount = 4, cOptionalFieldCount = 1, cDatumOffset = 45, cDatumLength = 10}
    c4Full2Of0 = initialControlM {cStage = 4, cMapEntryCount = 0, cOptionalFieldCount = 2}
    c5Datum = c4Need1 {cStage = 5, cCursor = 45, cDatumOffset = 45, cDatumLength = 5_000, cPayloadRemaining = 5_000}
    c6Script = c4Need1 {cStage = 6, cCursor = 50, cPayloadRemaining = 100, cRefScriptLang = 3, cRefScriptItemOffset = 45, cRefScriptOffset = 50, cRefScriptLength = 100}

    preconditionGuards =
      [ mk "cursor > total" c0 {cCursor = 10} 9 outputSimple 0
      , mk "cursor == total on token stage" c0 {cCursor = 10} 10 outputSimple 0
      , mk "window_offset -1" c0 100 outputSimple (-1)
      , mk "window_offset == length window" c0 100 outputSimple (toInteger (BS.length outputSimple))
      , mk "empty window" c0 100 "" 0
      , mk "nonzero window_offset" c0 100 ("\xff\xff" <> outputSimple) 2
      ]

    stage0Guards =
      [ mk (costFor 0 "stage 0 enterprise 29B") c0 100 outputSimple 0
      , mk (costFor 0 "stage 0 base 57B") c0 200 (outputFullFourEntry 3 "x") 0
      , mk "stage 0 map count 1" c0 100 ("\xa1\x00" <> encodeBytesM enterpriseAddr) 0
      , mk "stage 0 map count 5" c0 100 ("\xa5\x00" <> encodeBytesM enterpriseAddr) 0
      , mk "stage 0 wrong major (array)" c0 100 ("\x82\x00" <> encodeBytesM enterpriseAddr) 0
      , mk "stage 0 non-minimal map" c0 100 outputNonMinimalMap 0
      , mk "stage 0 wrong key 1" c0 100 ("\xa2\x01" <> encodeBytesM enterpriseAddr) 0
      , mk "stage 0 non-minimal key 0" c0 100 ("\xa2\x18\x00" <> encodeBytesM enterpriseAddr) 0
      , mk "stage 0 non-bytes address" c0 100 "\xa2\x00\x01" 0
      , mk "stage 0 non-minimal address head" c0 100 ("\xa2\x00\x59\x00\x1d" <> enterpriseAddr) 0
      , mk "stage 0 truncated 29B addr" c0 100 (BS.take 32 outputSimple) 0
      , mk "stage 0 truncated 57B addr" c0 200 (BS.take 60 (outputFullFourEntry 3 "x")) 0
      , mk "stage 0 28B address" c0 100 ("\xa2\x00" <> encodeBytesM (BS.take 28 enterpriseAddr)) 0
      , mk "stage 0 30B address" c0 100 ("\xa2\x00" <> encodeBytesM (enterpriseAddr <> "\x00")) 0
      , mk "stage 0 enterprise header 0x7f accepted" c0 100 ("\xa2\x00\x58\x1d\x7f" <> BS.replicate 28 1) 0
      , mk "stage 0 base header 0x3f accepted" c0 200 ("\xa2\x00\x58\x39\x3f" <> BS.replicate 56 1) 0
      , mk "stage 0 bad enterprise header 0x5f" c0 100 ("\xa2\x00\x58\x1d\x5f" <> BS.replicate 28 1) 0
      , mk "stage 0 bad enterprise header 0x80" c0 100 ("\xa2\x00\x58\x1d\x80" <> BS.replicate 28 1) 0
      , mk "stage 0 bad base header 0x40" c0 100 ("\xa2\x00\x58\x39\x40" <> BS.replicate 56 1) 0
      , mk "stage 0 runs past total_length" c0 32 outputSimple 0
      , mk "stage 0 ends exactly at total_length" c0 33 outputSimple 0
      ]

    valWin coin pols = "\x01\x82" <> encodeIntM coin <> minimalHead 5 pols
    stage1Guards =
      [ mk (costFor 1 "stage 1 zero policies") c1 200 (valWin 5_000_000 0) 0
      , mk (costFor 1 "stage 1 one policy") c1 200 (valWin 8_000_000 1) 0
      , mk "stage 1 coin 0, 0 policies" c1 200 (valWin 0 0) 0
      , mk "stage 1 coin 23, 1 policy" c1 200 (valWin 23 1) 0
      , mk "stage 1 coin 24, 24 policies" c1 200 (valWin 24 24) 0
      , mk "stage 1 coin 256, 256 policies" c1 200 (valWin 256 256) 0
      , mk "stage 1 coin 65536, 65536 policies" c1 200 (valWin 65_536 65_536) 0
      , mk "stage 1 coin 2^64-1, maxLeafCount policies" c1 200 (valWin (uint64Bound - 1) maxLeafCount) 0
      , mk "stage 1 policies maxLeafCount+1 refused" c1 200 (valWin 1 (maxLeafCount + 1)) 0
      , mk "stage 1 wrong key 0" c1 200 "\x00\x82\x01\xa0" 0
      , mk "stage 1 non-minimal key 1" c1 200 "\x18\x01\x82\x01\xa0" 0
      , mk "stage 1 truncated after key" c1 200 "\x01" 0
      , mk "stage 1 array len 1" c1 200 "\x01\x81\x01" 0
      , mk "stage 1 array len 3" c1 200 "\x01\x83\x01\xa0\x00" 0
      , mk "stage 1 non-minimal array 2" c1 200 "\x01\x98\x02\x01\xa0" 0
      , mk "stage 1 negative coin" c1 200 "\x01\x82\x20\xa0" 0
      , mk "stage 1 non-minimal coin" c1 200 "\x01\x82\x18\x00\xa0" 0
      , mk "stage 1 non-map policies" c1 200 "\x01\x82\x01\x80" 0
      , mk "stage 1 non-minimal policies" c1 200 "\x01\x82\x01\xb8\x00" 0
      , mk "stage 1 runs past total_length" c1 (c1.cCursor + 3) (valWin 1 0) 0
      , mk "stage 1 ends at total_length" c1 (c1.cCursor + 4) (valWin 1 0) 0
      ]

    polWin p aCnt = encodeBytesM p <> minimalHead 5 aCnt
    stage2Guards =
      [ mk (costFor 2 "stage 2 first policy") c2 500 (polWin pol28A 2) 0
      , mk "stage 2 ascending second policy resets cursor and name" c2 {cPreviousPolicy = pol28A, cPolicyAssetCursor = 5, cPreviousAssetName = "old"} 500 (polWin pol28B 1) 0
      , mk "stage 2 repeated policy refused" c2 {cPreviousPolicy = pol28A} 500 (polWin pol28A 1) 0
      , mk "stage 2 descending policy refused" c2 {cPreviousPolicy = pol28B} 500 (polWin pol28A 1) 0
      , mk "stage 2 policy 27B refused" c2 500 (polWin (BS.take 27 pol28A) 1) 0
      , mk "stage 2 policy 29B refused" c2 500 (polWin (pol28A <> "\x00") 1) 0
      , mk "stage 2 non-minimal 28B policy head" c2 500 ("\x59\x00\x1c" <> pol28A <> "\xa1") 0
      , mk "stage 2 non-bytes policy" c2 500 "\x01\xa1" 0
      , mk "stage 2 truncated policy" c2 500 (BS.take 29 (polWin pol28A 1)) 0
      , mk "stage 2 assets == 0 refused" c2 500 (polWin pol28A 0) 0
      , mk "stage 2 assets == maxLeafCount accepted" c2 500 (polWin pol28A maxLeafCount) 0
      , mk "stage 2 assets == maxLeafCount+1 refused" c2 500 (polWin pol28A (maxLeafCount + 1)) 0
      , mk "stage 2 policy_remaining == 0 refused" c2 {cPolicyRemaining = 0} 500 (polWin pol28A 1) 0
      , mk "stage 2 cardano_value_size hits exact 5000" c2 {cCardanoValueSize = 4_969} 500 (polWin pol28A 1) 0
      , mk "stage 2 cardano_value_size hits 5001 refused" c2 {cCardanoValueSize = 4_970} 500 (polWin pol28A 1) 0
      , mk "stage 2 runs past total_length" c2 (c2.cCursor + 30) (polWin pol28A 1) 0
      ]

    assetWin nm qty = encodeBytesM nm <> encodeIntM qty
    stage3Guards =
      [ mk (costFor 3 "stage 3 continuing asset") c3 500 (assetWin "\x00\x00" 42) 0
      , mk (costFor 3 "stage 3 closing last policy") c3Second 500 (assetWin "\xff" 7) 0
      , mk "stage 3 closing policy with another remaining" c3Second {cPolicyRemaining = 2} 500 (assetWin "\xff" 7) 0
      , mk "stage 3 empty asset name as first asset" c3 500 (assetWin "" 1) 0
      , mk "stage 3 empty asset name as second asset refused" c3 {cPolicyAssetCursor = 1, cPreviousAssetName = ""} 500 (assetWin "" 1) 0
      , mk "stage 3 23B name" c3 500 (assetWin (BS.replicate 23 0x41) 24) 0
      , mk "stage 3 24B name" c3 500 (assetWin (BS.replicate 24 0x41) 256) 0
      , mk "stage 3 32B name and 2^64-1 qty" c3 500 (assetWin (BS.replicate 32 0x41) (uint64Bound - 1)) 0
      , mk "stage 3 32B name ordered after 32B previous" c3 {cPolicyAssetCursor = 1, cPreviousAssetName = BS.replicate 32 0x40} 500 (assetWin (BS.replicate 32 0x41) 1) 0
      , mk "stage 3 32B name equal to 32B previous refused" c3 {cPolicyAssetCursor = 1, cPreviousAssetName = BS.replicate 32 0x41} 500 (assetWin (BS.replicate 32 0x41) 1) 0
      , mk "stage 3 33B name refused" c3 500 (assetWin (BS.replicate 33 0x41) 1) 0
      , mk "stage 3 non-minimal name 0x58 0x01" c3 500 "\x58\x01\x41\x01" 0
      , mk "stage 3 non-bytes name" c3 500 "\x01\x01" 0
      , mk "stage 3 truncated after 0x58" c3 500 "\x58" 0
      , mk "stage 3 truncated inside name" c3 500 "\x45\x01\x02" 0
      , mk "stage 3 repeated name refused" c3Second 500 (assetWin "\x00\x00" 1) 0
      , mk "stage 3 length-first name order refused" c3 {cPolicyAssetCursor = 1, cPreviousAssetName = "\xff"} 500 (assetWin "\x00\x00" 1) 0
      , mk "stage 3 quantity 0 refused" c3 500 (assetWin "a" 0) 0
      , mk "stage 3 non-minimal quantity" c3 500 "\x41\x61\x18\x01" 0
      , mk "stage 3 negative quantity" c3 500 "\x41\x61\x20" 0
      , mk "stage 3 empty current_policy refused" c3 {cCurrentPolicy = ""} 500 (assetWin "a" 1) 0
      , mk "stage 3 asset_remaining == 0 refused" c3 {cAssetRemaining = 0} 500 (assetWin "a" 1) 0
      , mk "stage 3 closes with policy_remaining == 0 refused" c3Second {cPolicyRemaining = 0} 500 (assetWin "\xff" 1) 0
      , mk "stage 3 asset_count == maxLeafCount refused" c3 {cAssetCount = maxLeafCount, cAssetPeaks = maxFrontierPeaks} 500 (assetWin "a" 1) 0
      , mk "stage 3 cardano_value_size exact 5000" c3 {cCardanoValueSize = 4_997} 500 (assetWin "a" 1) 0
      , mk "stage 3 cardano_value_size 5001 refused" c3 {cCardanoValueSize = 4_998} 500 (assetWin "a" 1) 0
      , mk "stage 3 runs past total_length" c3 (c3.cCursor + 2) (assetWin "a" 1) 0
      ]

    stage4Guards =
      [ mk (costFor 4 "stage 4 complete (2 entries)") c4Done2 500 "\x00" 0
      , mk (costFor 4 "stage 4 datum header (key 2)") c4Need1 500 "\x02\x59\x01\x00" 0
      , mk (costFor 4 "stage 4 ref script header (key 3, lang 3)") c4Need1 500 "\x03\x82\x03\x59\x01\x00" 0
      , mk "stage 4 complete with cursor < total" c4Done2 (c4Done2.cCursor + 10) "\xff" 0
      , mk "stage 4 4-entry first optional key 2 accepted" c4Need2 500 "\x02\x45" 0
      , mk "stage 4 4-entry first optional key 3 refused" c4Need2 500 "\x03\x82\x03\x41" 0
      , mk "stage 4 4-entry second optional key 3 accepted" c4SecondOf4 500 "\x03\x82\x18\x80\x45" 0
      , mk "stage 4 3rd optional datum refused (count==2)" c4Full2Of0 100 "\x02\x41\x00" 0
      , mk "stage 4 3rd optional ref script refused (count==2)" c4Full2Of0 100 "\x03\x82\x00\x41\x00" 0
      , mk "stage 4 empty inline datum refused" c4Need1 500 "\x02\x40" 0
      , mk "stage 4 empty inline datum in 4-entry refused" c4Need2 500 "\x02\x40" 0
      , mk "stage 4 non-minimal datum head" c4Need1 500 "\x02\x58\x01" 0
      , mk "stage 4 non-bytes datum value" c4Need1 500 "\x02\x01" 0
      , mk "stage 4 wrong key 1" c4Need1 500 "\x01\x41" 0
      , mk "stage 4 wrong key 4" c4Need1 500 "\x04\x41" 0
      , mk "stage 4 non-minimal key 2" c4Need1 500 "\x18\x02\x41" 0
      , mk "stage 4 ref script lang 0 non-empty -> stage 6" c4Need1 500 "\x03\x82\x00\x45" 0
      , mk "stage 4 ref script lang 0 empty -> terminal" c4Need1 500 "\x03\x82\x00\x40" 0
      , mk "stage 4 ref script lang 3 non-empty -> stage 6" c4Need1 500 "\x03\x82\x03\x45" 0
      , mk "stage 4 ref script lang 128" c4Need1 500 "\x03\x82\x18\x80\x45" 0
      , mk "stage 4 ref script lang 128 empty -> terminal" c4Need1 500 "\x03\x82\x18\x80\x40" 0
      , mk "stage 4 ref script bad lang 1" c4Need1 500 "\x03\x82\x01\x45" 0
      , mk "stage 4 ref script bad lang 2" c4Need1 500 "\x03\x82\x02\x45" 0
      , mk "stage 4 ref script non-minimal lang 3" c4Need1 500 "\x03\x82\x18\x03\x45" 0
      , mk "stage 4 ref script array len 1" c4Need1 500 "\x03\x81\x03" 0
      , mk "stage 4 ref script array len 3" c4Need1 500 "\x03\x83\x03\x41\x00" 0
      , mk "stage 4 ref script non-minimal array 2" c4Need1 500 "\x03\x98\x02\x03\x41" 0
      , mk "stage 4 ref script truncated after key 3" c4Need1 500 "\x03" 0
      , mk "stage 4 ref script non-bytes payload" c4Need1 500 "\x03\x82\x03\x01" 0
      , mk "stage 4 datum header past total_length" c4Need1 (c4Need1.cCursor + 1) "\x02\x45" 0
      , mk "stage 4 ref script header past total_length" c4Need1 (c4Need1.cCursor + 3) "\x03\x82\x03\x45" 0
      ]

    stage56Guards =
      [ mk (costFor 5 "stage 5 partial chunk") c5Datum 5_045 "\x00" 0
      , mk (costFor 5 "stage 5 final chunk") c5Datum {cCursor = 4_095, cPayloadRemaining = 950} 5_045 "\x00" 0
      , mk (costFor 6 "stage 6 ref script payload") c6Script 150 "\x00" 0
      , mk "stage 5 cursor at 4094 (1 byte to boundary)" c5Datum {cCursor = 4_094, cPayloadRemaining = 10} 5_045 "\x00" 0
      , mk "stage 5 remaining == exact chunk remaining" c5Datum {cCursor = 45, cPayloadRemaining = 4_050} 4_095 "\x00" 0
      , mk "stage 5 remaining == chunk remaining + 1" c5Datum {cCursor = 45, cPayloadRemaining = 4_051} 4_096 "\x00" 0
      , mk "stage 5 cursor at 0" c5Datum {cCursor = 0, cPayloadRemaining = 4_095} 4_095 "\x00" 0
      , mk "stage 5 payload_remaining == 0 refused" c5Datum {cPayloadRemaining = 0} 5_045 "\x00" 0
      , mk "stage 5 consumed > output_remaining refused" c5Datum {cCursor = 4_095, cPayloadRemaining = 950} 5_044 "\x00" 0
      , mk "stage 6 payload_remaining == 0 refused" c6Script {cPayloadRemaining = 0} 150 "\x00" 0
      , mk "stage 6 partial across chunk boundary" c6Script {cCursor = 3_000, cPayloadRemaining = 2_000} 5_000 "\x00" 0
      , mk "stage 6 consumed > output_remaining refused" c6Script 149 "\x00" 0
      ]

    stage7Guards =
      [ mk "stage 7 terminal refuses step" terminalControl 11_249 "\x00" 0
      ]

malformedStepCases :: (String -> Control -> Integer -> ByteString -> Integer -> ProbeCase) -> [ProbeCase]
malformedStepCases mk =
  [ mk ("malformed: " <> l) c 500 outputSimple 0
  | (l, c) <-
      [ ("asset_count 1 with no peaks", initialControlM {cAssetCount = 1})
      , ("version 2", initialControlM {cVersion = 2})
      , ("stage -1", initialControlM {cStage = -1})
      , ("stage 8", initialControlM {cStage = 8})
      , ("cursor -1", initialControlM {cCursor = -1})
      , ("cardano_value_size 5001", initialControlM {cCardanoValueSize = 5_001})
      ]
  ]

-- Finish & terminal cases ---------------------------------------------------------

finishCases :: Bool -> [ProbeCase]
finishCases checkWf =
  [ ProbeCase l [controlD c, I total] (Returns (optionData (controlD <$> (if checkWf then finishM else finishWellFormedM) c total)))
  | (l, c, total) <- baseCases <> [m | checkWf, m <- badWfCases]
  ]
  where
    lenSimple = toInteger (BS.length outputSimple)
    ready2 = fromJust (stepM (fromJust (stepM initialControlM lenSimple outputSimple 0)) lenSimple outputSimple 33)
    ready3 = ready2 {cMapEntryCount = 3, cOptionalFieldCount = 1, cCursor = 100}
    ready4 = ready2 {cMapEntryCount = 4, cOptionalFieldCount = 2, cCursor = 200}
    baseCases =
      [ ("cost: ready 2-entry", ready2, lenSimple)
      , ("cost: ready 4-entry", ready4, 200)
      , ("ready 3-entry", ready3, 100)
      , ("wrong stage 0", ready2 {cStage = 0}, lenSimple)
      , ("wrong stage 3", ready2 {cStage = 3}, lenSimple)
      , ("wrong stage 5", ready2 {cStage = 5}, lenSimple)
      , ("wrong stage 7", ready2 {cStage = 7}, lenSimple)
      , ("optional incomplete (3, 0)", ready2 {cMapEntryCount = 3, cOptionalFieldCount = 0}, lenSimple)
      , ("optional incomplete (4, 1)", ready2 {cMapEntryCount = 4, cOptionalFieldCount = 1}, lenSimple)
      , ("map entries 0", ready2 {cMapEntryCount = 0, cOptionalFieldCount = 0}, lenSimple)
      , ("trailing byte (cursor < total)", ready2, lenSimple + 1)
      , ("cursor > total", ready2, lenSimple - 1)
      , ("payload_remaining 1", ready2 {cPayloadRemaining = 1}, lenSimple)
      ]
    badWfCases =
      [ ("malformed version 2", ready2 {cVersion = 2}, lenSimple)
      , ("malformed asset_count 1", ready2 {cAssetCount = 1}, lenSimple)
      , ("malformed lovelace -1", ready2 {cLovelace = -1}, lenSimple)
      ]

terminalCases :: Bool -> [ProbeCase]
terminalCases checkWf =
  [ ProbeCase l [controlD c, I total] (Returns (boolData ((if checkWf then terminalIsExactM else terminalIsExactWellFormedM) c total)))
  | (l, c, total) <- baseCases <> [m | checkWf, m <- badWfCases]
  ]
  where
    termSimple = fst (runScan outputSimple)
    termBase = fst (runScan (outputFullFourEntry 3 "\xaa\xbb"))
    termEmptyScript = fst (runScan (outputRefScriptOnly 0 ""))
    -- Synthetic terminal reached only under Aiken's duplicate-key-2 bug; terminal_is_exact agrees on it.
    termDup2 =
      (fst (runScan outputDuplicateKey2))
        { cStage = 7
        , cCursor = toInteger (BS.length outputDuplicateKey2)
        , cOptionalFieldCount = 2
        , cDatumOffset = 42
        , cDatumLength = 1
        , cPayloadRemaining = 0
        }
    baseCases =
      [ ("cost: simple 29B terminal", termSimple, toInteger (BS.length outputSimple))
      , ("cost: cross-language terminal", terminalControl, 11_249)
      , ("cost: 57B base 4-entry terminal", termBase, toInteger (BS.length (outputFullFourEntry 3 "\xaa\xbb")))
      , ("empty ref script at end", termEmptyScript, toInteger (BS.length (outputRefScriptOnly 0 "")))
      , ("duplicate key 2 terminal", termDup2, toInteger (BS.length outputDuplicateKey2))
      , ("cardano_value_size exact 5000", terminalControl {cCardanoValueSize = 5_000}, 11_249)
      , ("stage 4 refused", terminalControl {cStage = 4}, 11_249)
      , ("stage 6 refused", terminalControl {cStage = 6}, 11_249)
      , ("cursor short of total", terminalControl, 11_250)
      , ("cursor past total", terminalControl, 11_248)
      , ("map entries 0 refused", terminalControl {cMapEntryCount = 0, cOptionalFieldCount = 0}, 11_249)
      , ("optional count mismatch", terminalControl {cOptionalFieldCount = 1}, 11_249)
      , ("empty address refused", terminalControl {cAddress = ""}, 11_249)
      , ("cardano_value_size 0 refused", terminalControl {cCardanoValueSize = 0}, 11_249)
      , ("policy_remaining 1 refused", terminalControl {cPolicyRemaining = 1}, 11_249)
      , ("asset_remaining 1 refused", terminalControl {cAssetRemaining = 1}, 11_249)
      , ("policy_asset_cursor 1 refused", terminalControl {cPolicyAssetCursor = 1}, 11_249)
      , ("current_policy non-empty refused", terminalControl {cCurrentPolicy = pol28A}, 11_249)
      , ("previous_asset_name non-empty refused", terminalControl {cPreviousAssetName = "x"}, 11_249)
      , ("payload_remaining 1 refused", terminalControl {cPayloadRemaining = 1}, 11_249)
      , ("datum present with length 0 refused", terminalControl {cDatumLength = 0}, 11_249)
      , ("datum ends exactly at total", termSimple {cMapEntryCount = 3, cOptionalFieldCount = 1, cDatumOffset = 30, cDatumLength = 12}, 42)
      , ("datum runs past total refused", termSimple {cMapEntryCount = 3, cOptionalFieldCount = 1, cDatumOffset = 30, cDatumLength = 13}, 42)
      , ("ref script short of total refused", terminalControl {cRefScriptLength = terminalControl.cRefScriptLength - 1}, 11_249)
      , ("ref script past total refused", terminalControl {cRefScriptLength = terminalControl.cRefScriptLength + 1}, 11_249)
      ]
    badWfCases =
      [ ("malformed lovelace -1", terminalControl {cLovelace = -1}, 11_249)
      , ("malformed cardano_value_size 5001", terminalControl {cCardanoValueSize = 5_001}, 11_249)
      , ("malformed empty asset_peaks", terminalControl {cAssetPeaks = []}, 11_249)
      , ("malformed datum_offset -2", terminalControl {cDatumOffset = -2}, 11_249)
      , ("malformed datum_length 1 without datum", termSimple {cDatumLength = 1}, toInteger (BS.length outputSimple))
      , ("malformed ref_script_language 2", terminalControl {cRefScriptLang = 2}, 11_249)
      , ("malformed ref_script_item_offset -1", terminalControl {cRefScriptItemOffset = -1}, 11_249)
      , ("malformed ref_script_item_offset == offset", terminalControl {cRefScriptItemOffset = 5_249}, 11_249)
      , ("malformed ref_script_language -1 with offsets", terminalControl {cRefScriptLang = -1}, 11_249)
      ]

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

scanControlOf :: Term s PData -> Term s PScanControl
scanControlOf = pfromControlData

scanControlD :: Term s PScanControl -> Term s PData
scanControlD = ptoControlData

-- | Mirrors @written_field@ of @ledger_output_scan_v1.ak@.
writtenFieldPort :: Term s (PBuiltinList PData :--> PData)
writtenFieldPort = plam $ \a ->
  pwithScanControl (pdecodeWrittenControl # strArg 0 a) $ \c ->
    let plus2 d = pasInt # d + 2
        lenB d = plengthBS # (pasByteStr # d)
        listLen = pfix $ \self -> plam $ \xs -> pcaseList xs 0 (\_ rest -> 1 + self # rest)
        firstPeak f = pcaseList c.assetPeaks 0 (\p _ -> f (pconstrFields p))
     in plet (intArg 1 a) $ \field ->
          pI $
            pif
              (field #< 0 #|| 24 #< field)
              0
              ( pcaseInt
                  field
                  [ plus2 c.controlVersion
                  , plus2 c.stage
                  , plus2 c.cursor
                  , plus2 c.mapEntryCount
                  , plus2 c.optionalFieldCount
                  , lenB c.address
                  , plus2 c.lovelace
                  , plus2 c.cardanoValueSize
                  , plus2 c.policyRemaining
                  , plus2 c.assetRemaining
                  , plus2 c.policyAssetCursor
                  , lenB c.previousPolicy
                  , lenB c.currentPolicy
                  , lenB c.previousAssetName
                  , plus2 c.assetCount
                  , listLen # c.assetPeaks
                  , plus2 c.datumOffset
                  , plus2 c.datumLength
                  , plus2 c.payloadRemaining
                  , plus2 c.referenceScriptLanguage
                  , plus2 c.referenceScriptItemOffset
                  , plus2 c.referenceScriptOffset
                  , plus2 c.referenceScriptLength
                  , firstPeak (\fs -> plus2 (pat 0 fs))
                  , firstPeak (\fs -> lenB (pat 1 fs))
                  ]
              )

-- Test tree -----------------------------------------------------------------------

failsOf :: [Family] -> [ProbeCase]
failsOf fams = [c | (_, cs) <- fams, c <- cs, case c.want of Fails -> True; _ -> False]

-- | Duplicate key 2 in a 4-entry output map is cleanly rejected (returns @None@).
dupKey2DefectTests :: TestTree
dupKey2DefectTests =
  testGroup
    "duplicate key 2 in 4-entry output map (rejected as None)"
    [ defectProbe
        "ledger_output_scan_v1.step.mint"
        (\a -> maybeD scanControlD (pstep # scanControlOf (pat 0 a) # intArg 1 a # strArg 2 a # intArg 3 a))
    , defectProbe
        "ledger_output_scan_v1.step_well_formed.mint"
        (\a -> maybeD scanControlD (pstepWellFormed # scanControlOf (pat 0 a) # intArg 1 a # strArg 2 a # intArg 3 a))
    , defectProbe
        "ledger_output_scan_v1.step_optional.mint"
        (\a -> maybeD scanControlD (pstepOptional # scanControlOf (pat 0 a) # intArg 1 a # strArg 2 a # intArg 3 a))
    ]
  where
    policy = CurrencySymbol "\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa"
    dupTotal = toInteger (BS.length outputDuplicateKey2)
    dupStep4 = fst (runScan outputDuplicateKey2)
    dupAikenNext =
      dupStep4
        { cStage = 5
        , cCursor = 42
        , cOptionalFieldCount = 2
        , cDatumOffset = 42
        , cDatumLength = 1
        , cPayloadRemaining = 1
        }
    c1' = fromJust (stepM initialControlM (toInteger (BS.length outputSimple)) outputSimple 0)
    c4Done2' = fromJust (stepM c1' (toInteger (BS.length outputSimple)) outputSimple c1'.cCursor)
    c4SecondOf4' = c4Done2' {cMapEntryCount = 4, cOptionalFieldCount = 1, cDatumOffset = 45, cDatumLength = 10}
    c4SecondOf4AikenNext =
      c4SecondOf4'
        { cStage = 5
        , cCursor = c4SecondOf4'.cCursor + 2
        , cOptionalFieldCount = 2
        , cDatumOffset = c4SecondOf4'.cCursor + 2
        , cDatumLength = 5
        , cPayloadRemaining = 5
        }
    ctxFor expected args =
      toData $
        mintingContext
          emptyTx
            { mint = [(policy, TokenName "t", 1)]
            , redeemers = [(Minting policy, Constr 0 (Constr 0 [expected] : args))]
            }
          policy
    accepts (Just (PLC.Some (PLC.ValueOf PLC.DefaultUniUnit ())), _) = True
    accepts _ = False
    defectProbe :: Text -> (forall s. Term s (PBuiltinList PData) -> Term s PData) -> TestTree
    defectProbe title portOn =
      let port =
            compiled $ plam $ \ctx ->
              pnonEmpty (pconstrFields (pat 1 (pconstrFields ctx))) $ \expected arguments ->
                pconstr expected $ \_ fs ->
                  pcheck (portOn arguments #== pat 0 fs)
          checkOne label args aikenNext = testCase label $ do
            let ctxSome = ctxFor (optionData (Just (controlD aikenNext))) args
                ctxNone = ctxFor (optionData Nothing) args
            assertBool "port expected Reject on duplicate key 2 next state" (not (accepts (evaluated port [ctxSome])))
            assertBool "port expected Accept on None (clean rejection)" (accepts (evaluated port [ctxNone]))
       in testGroup
            (show title)
            [ checkOne "outputDuplicateKey2 step 4: port returns None" [controlD dupStep4, I dupTotal, B outputDuplicateKey2, I dupStep4.cCursor] dupAikenNext
            , checkOne "stage 4 4-entry second optional key 2: port returns None" [controlD c4SecondOf4', I 500, B "\x02\x45", I 0] c4SecondOf4AikenNext
            ]

tests :: Ledger -> TestTree
tests _ =
  testGroup
    "ledger_output_scan_v1"
    [ modelSanityTests
    , dupKey2DefectTests
    , probes
        "ledger_output_scan_v1.initial_control.mint"
        (plam $ \_ -> scanControlD pinitialControl)
        [("initial", [ProbeCase "cost: initial control" [] (Returns (controlD initialControlM))])]
    , probes
        "ledger_output_scan_v1.initial_control_cbor.mint"
        (plam $ \_ -> pB (pconstant initialControlCbor))
        [("constant", [ProbeCase "cost: initial control cbor" [] (Returns (B initialControlCbor))])]
    , probes
        "ledger_output_scan_v1.control_is_well_formed.mint"
        (plam $ \a -> boolD (pcontrolIsWellFormed # scanControlOf (pat 0 a)))
        [ ("cost cases", costWellFormedCases)
        , ("domain bounds", [ProbeCase l [controlD c] (Returns (boolData (controlWfM c))) | (l, c) <- domainVariants])
        ]
    , probes
        "ledger_output_scan_v1.encode_control.mint"
        (plam $ \a -> pB (pencodeControl # scanControlOf (pat 0 a)))
        [ ("goldens", [ProbeCase l [controlD (fromJust (decode Nothing b >>= controlFieldsM))] (Returns (B b)) | (l, b) <- validEncoded])
        , ("domain bounds", [ProbeCase l [controlD c] (expecting B (encodeControlM c)) | (l, c) <- domainVariants])
        ]
    , probes
        "ledger_output_scan_v1.control_from_data.mint"
        (plam $ \a -> scanControlD (pcontrolFromData # pat 0 a))
        fromDataFamilies
    , probes
        "ledger_output_scan_v1.control_from_data.mint"
        (plam $ \a -> pat 0 (pto (pcontrolFromData # pat 0 a)))
        [("refused, read for version alone", failsOf fromDataFamilies)]
    , probes
        "ledger_output_scan_v1.decode_written_control.mint"
        (plam $ \a -> scanControlD (pdecodeWrittenControl # strArg 0 a))
        writtenFamilies
    , probes
        "ledger_output_scan_v1.decode_written_control.mint"
        (plam $ \a -> pat 0 (pto (pdecodeWrittenControl # strArg 0 a)))
        [("refused, read for version alone", failsOf writtenFamilies)]
    , probes
        "ledger_output_scan_v1.decode_written_control_field.mint"
        writtenFieldPort
        writtenFieldFamilies
    , probes
        "ledger_output_scan_v1.decode_written_then_terminal.mint"
        (plam $ \a -> boolD (pterminalIsExact # (pdecodeWrittenControl # strArg 0 a) # intArg 1 a))
        (writtenThenTerminalFamilies terminalRawM)
    , probes
        "ledger_output_scan_v1.decode_written_then_terminal_well_formed.mint"
        (plam $ \a -> boolD (pterminalIsExactWellFormed # (pdecodeWrittenControl # strArg 0 a) # intArg 1 a))
        (writtenThenTerminalFamilies terminalWellFormedRawM)
    , probes
        "ledger_output_scan_v1.step.mint"
        (plam $ \a -> maybeD scanControlD (pstep # scanControlOf (pat 0 a) # intArg 1 a # strArg 2 a # intArg 3 a))
        [ ("full output traces", traceStepCases stepCase)
        , ("5000B/5001B chunk-boundary cap", capBoundarySteps stepCase)
        , ("each guard and stage", wellFormedGuardSteps [0 .. 6] stepCase)
        , ("malformed controls", malformedStepCases stepCase)
        ]
    , probes
        "ledger_output_scan_v1.step_well_formed.mint"
        (plam $ \a -> maybeD scanControlD (pstepWellFormed # scanControlOf (pat 0 a) # intArg 1 a # strArg 2 a # intArg 3 a))
        [ ("full output traces", traceStepCases stepWfCase)
        , ("5000B/5001B chunk-boundary cap", capBoundarySteps stepWfCase)
        , ("each guard and stage", wellFormedGuardSteps [0 .. 6] stepWfCase)
        ]
    , probes
        "ledger_output_scan_v1.step_headers.mint"
        (plam $ \a -> maybeD scanControlD (pstepHeaders # scanControlOf (pat 0 a) # intArg 1 a # strArg 2 a # intArg 3 a))
        [ ("full output traces (parity & wrong stages)", traceStepCases (narrowCase [0, 1]))
        , ("stage 0-7 guards", wellFormedGuardSteps [0, 1] (narrowCase [0, 1]))
        , ("malformed controls", malformedStepCases (narrowCase [0, 1]))
        ]
    , probes
        "ledger_output_scan_v1.step_assets.mint"
        (plam $ \a -> maybeD scanControlD (pstepAssets # scanControlOf (pat 0 a) # intArg 1 a # strArg 2 a # intArg 3 a))
        [ ("full output traces (parity & wrong stages)", traceStepCases (narrowCase [2, 3]))
        , ("5000B/5001B chunk-boundary cap", capBoundarySteps (narrowCase [2, 3]))
        , ("stage 0-7 guards", wellFormedGuardSteps [2, 3] (narrowCase [2, 3]))
        , ("malformed controls", malformedStepCases (narrowCase [2, 3]))
        ]
    , probes
        "ledger_output_scan_v1.step_optional.mint"
        (plam $ \a -> maybeD scanControlD (pstepOptional # scanControlOf (pat 0 a) # intArg 1 a # strArg 2 a # intArg 3 a))
        [ ("full output traces (parity & wrong stages)", traceStepCases (narrowCase [4, 5, 6]))
        , ("stage 0-7 guards", wellFormedGuardSteps [4, 5, 6] (narrowCase [4, 5, 6]))
        , ("malformed controls", malformedStepCases (narrowCase [4, 5, 6]))
        ]
    , probes
        "ledger_output_scan_v1.finish.mint"
        (plam $ \a -> maybeD scanControlD (pfinish # scanControlOf (pat 0 a) # intArg 1 a))
        [("finish cases", finishCases True)]
    , probes
        "ledger_output_scan_v1.finish_well_formed.mint"
        (plam $ \a -> maybeD scanControlD (pfinishWellFormed # scanControlOf (pat 0 a) # intArg 1 a))
        [("finish well-formed cases", finishCases False)]
    , probes
        "ledger_output_scan_v1.terminal_is_exact.mint"
        (plam $ \a -> boolD (pterminalIsExact # scanControlOf (pat 0 a) # intArg 1 a))
        [("terminal cases", terminalCases True)]
    , probes
        "ledger_output_scan_v1.terminal_is_exact_well_formed.mint"
        (plam $ \a -> boolD (pterminalIsExactWellFormed # scanControlOf (pat 0 a) # intArg 1 a))
        [("terminal well-formed cases", terminalCases False)]
    ]
  where
    costWellFormedCases =
      [ ProbeCase "cost: initial control" [controlD initialControlM] (Returns (boolData True))
      , ProbeCase "cost: cross-language terminal" [controlD terminalControl] (Returns (boolData True))
      , ProbeCase "cost: widest fields" [controlD widestControl] (Returns (boolData True))
      , ProbeCase "cost: max 32 peaks" [controlD initialControlM {cAssetCount = maxLeafCount, cAssetPeaks = maxFrontierPeaks}] (Returns (boolData True))
      ]

    fromDataFamilies =
      [ ("cost cases", [ProbeCase ("cost: " <> l) [controlWire c] (Returns (controlD c)) | (l, c) <- [("initial", initialControlM), ("cross-language terminal", terminalControl), ("widest fields", widestControl)]])
      , ("domain bounds", [ProbeCase l [controlWire c] (expecting controlD (if controlWfM c then Just c else Nothing)) | (l, c) <- domainVariants])
      , ("misshapen data", misshapenDataCases)
      ]

    writtenFamilies =
      [ ("valid controls", [ProbeCase l [B b] (Returns (controlD (fromJust (decode Nothing b >>= controlFieldsM)))) | (l, b) <- validEncoded])
      , ("structural failures", [ProbeCase l [B b] Fails | (l, b) <- structuralBadWire])
      ]

    writtenFieldFamilies =
      [ ( "every field of valid controls"
        , [ ProbeCase (l <> ", field " <> show f) [B b, I f] (expecting I (decode Nothing b >>= controlShapeM >>= (`readWrittenFieldM` f)))
          | (l, b) <- [("cost: terminal", crossLanguageTerminalCbor), ("initial", initialControlCbor)]
          , f <- [-1 .. 24]
          ]
        )
      , ( "structural failures with field -1"
        , [ProbeCase (l <> ", field -1") [B b, I (-1)] Fails | (l, b) <- take 25 structuralBadWire]
        )
      , ( "ill-kinded scalar/peak fields: no read, own field, neighbour field"
        , concat
            [ [ ProbeCase (l <> ", field -1") [B b, I (-1)] (expecting I (decode Nothing b >>= controlShapeM >>= (`readWrittenFieldM` (-1))))
              , ProbeCase (l <> ", own field " <> show i) [B b, I (toInteger i)] (expecting I (decode Nothing b >>= controlShapeM >>= (`readWrittenFieldM` toInteger i)))
              , ProbeCase (l <> ", other field " <> show other) [B b, I other] (expecting I (decode Nothing b >>= controlShapeM >>= (`readWrittenFieldM` other)))
              ]
            | (l, i, b) <- illKindedControls
            , let other = if i == 0 then 1 else 0
            ]
        )
      ]

    writtenThenTerminalFamilies evalRaw =
      [ ( "valid controls"
        , [ ProbeCase ("cost: cross-language terminal") [B crossLanguageTerminalCbor, I 11_249] (expecting boolData (decode Nothing crossLanguageTerminalCbor >>= controlShapeM >>= (`evalRaw` 11_249)))
          , ProbeCase "initial control" [B initialControlCbor, I 0] (expecting boolData (decode Nothing initialControlCbor >>= controlShapeM >>= (`evalRaw` 0)))
          ]
        )
      , ( "ill-kinded single fields"
        , [ ProbeCase l [B b, I 11_249] (expecting boolData (decode Nothing b >>= controlShapeM >>= (`evalRaw` 11_249)))
          | (l, _, b) <- illKindedControls
          ]
        )
      , ( "short-circuit ordering on ill-kinded fields"
        , [ ProbeCase l [B b, I tot] (expecting boolData (decode Nothing b >>= controlShapeM >>= (`evalRaw` tot)))
          | (l, b, tot) <- shortCircuitIllKinded
          ]
        )
      ]

    modelSanityTests =
      testGroup
        "independent model against Aiken goldens"
        [ testCase "initial control CBOR golden" $
            encodeControlM initialControlM @?= Just initialControlCbor
        , testCase "cross-language terminal control decode & re-encode" $ do
            terminalControl.cStage @?= 7
            terminalControl.cCursor @?= 11_249
            terminalControl.cMapEntryCount @?= 4
            terminalControl.cOptionalFieldCount @?= 2
            terminalControl.cLovelace @?= 8_000_000
            terminalControl.cCardanoValueSize @?= 46
            terminalControl.cAssetCount @?= 2
            terminalControl.cDatumOffset @?= 84
            terminalControl.cDatumLength @?= 5_159
            terminalControl.cRefScriptLang @?= 3
            terminalControl.cRefScriptItemOffset @?= 5_244
            terminalControl.cRefScriptOffset @?= 5_249
            terminalControl.cRefScriptLength @?= 6_000
            encodeControlM terminalControl @?= Just crossLanguageTerminalCbor
        , testCase "5,000-byte value accepted and 5,001-byte value refused across chunk boundary" $ do
            let (tOk, exactOk) = runScan (longNameOutput 24)
                (tBad, exactBad) = runScan (longNameOutput 256)
            exactOk @?= True
            tOk.cCardanoValueSize @?= 5_000
            tOk.cAssetCount @?= 142
            exactBad @?= False
            tBad.cStage @?= 3
            tBad.cAssetRemaining @?= 1
            tBad.cAssetCount @?= 141
            tBad.cCardanoValueSize @?= 4_974
            assertBool "cursor past first chunk" (tBad.cCursor > 4_095)
        , testCase "multi-asset scan peaks match independent Merkle model" $ do
            let (term, exact) = runScan outputMultiAsset
                pol55 = BS.replicate 28 0x55
                leaves = [fromJust (assetLeafHashM pol55 "\x00\x00" 42), fromJust (assetLeafHashM pol55 "\xff" 7)]
            exact @?= True
            term.cCardanoValueSize @?= 46
            term.cAssetCount @?= 2
            term.cAssetPeaks @?= peaksOf leaves
            term.cAssetPeaks @?= terminalControl.cAssetPeaks
        , testCase "port rejects duplicate key 2 in 4-entry output" $ do
            let (tDup, exactDup) = runScan outputDuplicateKey2
            exactDup @?= False
            tDup.cStage @?= 4
            tDup.cMapEntryCount @?= 4
            tDup.cOptionalFieldCount @?= 1
            tDup.cRefScriptLang @?= -1
        ]
