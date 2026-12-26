{- | The descriptor against @midgard/ledger_output_commitment_v1@, through its
probes. Fixed expectations are the vectors of
@ledger-output-commitment-v1.test.ak@; every other one is the model's.
-}
module Kernels.LedgerOutput.Commitment (tests, fixture, drawnSummary) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Maybe (fromJust)
import Kernels.Cbor.Batch (Family, probes)
import Kernels.LedgerOutput.Goldens (expectedDescriptor, expectedItemCommitment)
import Kernels.LedgerOutput.Model
import Kernels.LedgerOutput.Support
import Midgard.Lib.Data (pat)
import Midgard.Lib.LedgerOutput.Commitment (PCommitment (descriptorVersion), passetLeafHash, pdecodeCanonicalSchema, pdecodeCommitment, pdescriptorIsWellFormed, pencode, poutputItemCommitment, pverifyAssetMembership, pverifyReferenceScriptChunk)
import Midgard.Lib.ScriptDecode.Exec (pI)
import Plutarch.Prelude
import PlutusLedgerApi.V3 (Data (B, Constr, I, List))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Testing.Probe (ProbeCase (..), Want (..))

-- Descriptors ---------------------------------------------------------------------

-- | @descriptor_fixture()@ of the Aiken test.
fixture :: Desc
fixture =
  Desc
    { dVersion = 1
    , dIndex = 7
    , dTotal = 5_000
    , dItem = hx expectedItemCommitment
    , dAddress = "\x60" <> BS.replicate 28 0x11
    , dCoin = 5_000_000
    , dAssetCount = 0
    , dFrontier = hx "b6575c6c81264fc5d6802905bc4cb01d26fcca7c75412712fd4d4b7e5a23d6cd"
    , dValueSize = 5
    , dLanguage = -1
    , dScriptHash = ""
    , dScriptTotal = 0
    , dScriptItem = ""
    , dS1 = Summary (BS.replicate 32 0x22) 101 202
    , dS2 = Summary (BS.replicate 32 0x33) 103 204
    , dS3 = Summary (BS.replicate 32 0x44) 3 4
    }

scripted :: Integer -> Desc
scripted language = fixture {dLanguage = language, dScriptHash = BS.replicate 28 0x55, dScriptTotal = 100, dScriptItem = BS.replicate 32 0x66}

bases :: [(String, Desc)]
bases = [("no script", fixture), ("a native script", scripted 0), ("a Plutus script", scripted 3), ("a Midgard script", scripted 128)]

top64 :: Integer
top64 = 18_446_744_073_709_551_615

summaryTweaks :: [(String, Summary -> Summary)]
summaryTweaks =
  [ ("root of 31 bytes", \s -> s {sRoot = BS.take 31 (sRoot s)})
  , ("root of 33 bytes", \s -> s {sRoot = sRoot s <> "\x00"})
  , ("length -1", \s -> s {sLength = -1})
  , ("length 2^64-1", \s -> s {sLength = top64})
  , ("length 2^64", \s -> s {sLength = top64 + 1})
  , ("memory -1", \s -> s {sMemory = -1})
  , ("memory 2^64-1", \s -> s {sMemory = top64})
  , ("memory 2^64", \s -> s {sMemory = top64 + 1})
  ]

-- | One field of a descriptor moved to each side of each bound of the domain.
tweaks :: [(String, Desc -> Desc)]
tweaks =
  [("unchanged", id)]
    <> [("version " <> show v, \d -> d {dVersion = v}) | v <- [0, 2]]
    <> [("index " <> show v, \d -> d {dIndex = v}) | v <- [-1, 0, 23, 24, 65_535, 65_536]]
    <> [("total " <> show v, \d -> d {dTotal = v}) | v <- [-1, 0, 16_384, 16_385, top64, top64 + 1, 2 ^ (520 :: Integer)]]
    <> [("item of " <> show n <> " bytes", \d -> d {dItem = BS.replicate n 1}) | n <- [0, 31, 33]]
    <> [ ("an address of " <> show n <> " bytes under header " <> show h, \d -> d {dAddress = BS.cons h (BS.replicate (n - 1) 0x11)})
       | (n, hs) <- [(29, [0x00, 0x30, 0x50, 0x5f, 0x60, 0x6f, 0x70, 0x7f, 0x80, 0xff]), (57, [0x00, 0x0f, 0x10, 0x20, 0x30, 0x3f, 0x40, 0x60, 0x70]), (28, [0x60]), (30, [0x60]), (56, [0x00]), (58, [0x00]), (1, [0x60])]
       , h <- hs
       ]
    <> [("no address", \d -> d {dAddress = ""})]
    <> [("coin " <> show v, \d -> d {dCoin = v}) | v <- [-1, 0, top64, top64 + 1]]
    <> [("asset count " <> show v, \d -> d {dAssetCount = v}) | v <- [-1, 1, 4_294_967_295, 4_294_967_296]]
    <> [("frontier of " <> show n <> " bytes", \d -> d {dFrontier = BS.replicate n 1}) | n <- [0, 31, 33]]
    <> [("value size " <> show v, \d -> d {dValueSize = v}) | v <- [-1, 0, 5_000, 5_001]]
    <> [("language " <> show v, \d -> d {dLanguage = v}) | v <- [-2, -1, 0, 1, 2, 3, 4, 127, 128, 129]]
    <> [("script hash of " <> show n <> " bytes", \d -> d {dScriptHash = BS.replicate n 1}) | n <- [0, 27, 28, 29]]
    <> [("script total " <> show v, \d -> d {dScriptTotal = v}) | v <- [-1, 0, 1, 16_384, 16_385, top64, top64 + 1]]
    <> [("script item of " <> show n <> " bytes", \d -> d {dScriptItem = BS.replicate n 1}) | n <- [0, 31, 32, 33]]
    <> [("first summary: " <> l, \d -> d {dS1 = f (dS1 d)}) | (l, f) <- summaryTweaks]
    <> [("second summary: " <> l, \d -> d {dS2 = f (dS2 d)}) | (l, f) <- summaryTweaks]
    <> [("third summary: " <> l, \d -> d {dS3 = f (dS3 d)}) | (l, f) <- summaryTweaks]

variants :: [(String, Desc)]
variants = [(base <> ", " <> label, f d) | (base, d) <- bases, (label, f) <- tweaks]

wellFormedCases, encodeCases :: [ProbeCase]
wellFormedCases = [ProbeCase l [descD d] (Returns (boolData (descWf d))) | (l, d) <- variants]
encodeCases =
  ProbeCase "cost: the Aiken fixture" [descD fixture] (Returns (B (hx expectedDescriptor)))
    : [ProbeCase l [descD d] (expecting B (encodeDesc d)) | (l, d) <- variants]

-- The wire ------------------------------------------------------------------------

-- | What each decoder makes of bytes: @decode@ first, @decode_canonical_schema@ second.
decodeCase, schemaCase :: (String, ByteString) -> ProbeCase
decodeCase (l, b) = ProbeCase l [B b] (expecting descD (decodeDesc b))
schemaCase (l, b) = ProbeCase l [B b] (expecting descD (schemaDesc b))

-- | The encodings of every variant in the domain.
encoded :: [(String, ByteString)]
encoded = [(l, b) | (l, d) <- variants, Just b <- [encodeDesc d]]

-- | Other spellings of the fixture's sixteen items, and bytes that are not sixteen items.
spellings :: [(String, ByteString)]
spellings =
  [ ("an indefinite array", "\x9f" <> mconcat is <> "\xff")
  , ("a head of fifteen with sixteen items", "\x8f" <> mconcat is)
  , ("fifteen items", "\x8f" <> mconcat (take 15 is))
  , ("seventeen items", "\x91" <> mconcat is <> "\x00")
  , ("a head of sixteen in two bytes", "\x98\x10" <> mconcat is)
  , ("a constructor", "\xd8\x79\x9f" <> mconcat is <> "\xff")
  , ("a byte after", whole <> "\x00")
  , ("no bytes", "")
  , ("the head alone", "\x90")
  , ("version 0", with 0 "\x00")
  , ("version 2", with 0 "\x02")
  , ("an index in two bytes", with 1 "\x18\x07")
  , ("an index in three bytes", with 1 "\x19\x00\x07")
  , ("an index as a bignum", with 1 "\xc2\x41\x07")
  , ("a negative index", with 1 "\x20")
  , ("a total of 2^64 as a bignum", with 2 "\xc2\x49\x01\x00\x00\x00\x00\x00\x00\x00\x00")
  , ("a total of 2^64 as a bignum with a leading zero", with 2 "\xc2\x4a\x00\x01\x00\x00\x00\x00\x00\x00\x00\x00")
  , ("a total of 2^64-1", with 2 "\x1b\xff\xff\xff\xff\xff\xff\xff\xff")
  , ("an item under a two-byte length", with 3 ("\x59\x00\x20" <> dItem fixture))
  , ("an item in chunks", with 3 ("\x5f\x58\x20" <> dItem fixture <> "\xff"))
  , ("an item as text", with 3 ("\x78\x20" <> dItem fixture))
  , ("language -1 in two bytes", with 9 "\x38\x00")
  , ("language -2", with 9 "\x21")
  , ("language 0 without a script", with 9 "\x00")
  , ("a script hash for an integer", with 9 "\x40")
  , ("a summary as an indefinite array", with 13 ("\x9f" <> BS.drop 1 (is !! 13) <> "\xff"))
  , ("a summary of two items", with 13 ("\x82" <> BS.take 36 (BS.drop 1 (is !! 13))))
  , ("a summary of four items", with 13 ("\x84" <> BS.drop 1 (is !! 13) <> "\x00"))
  , ("a summary as a constructor", with 13 ("\xd8\x79\x9f" <> BS.drop 1 (is !! 13) <> "\xff"))
  , ("a summary length of 3 in two bytes", with 15 ("\x83\x58\x20" <> sRoot (dS3 fixture) <> "\x18\x03\x04"))
  ]
  where
    is = descItems fixture
    whole = fromJust (encodeDesc fixture)
    with i x = "\x90" <> mconcat (take i is <> [x] <> drop (i + 1) is)

-- | Descriptors in the domain, drawn deterministically.
drawn :: Gen Desc
drawn = do
  index <- pick [0, 23, 24, 255, 256, 65_535]
  total <- pick [0, 1, 255, 5_000, 16_384]
  item <- bytesOf 32
  header <- pick [0x00, 0x18, 0x21, 0x3f, 0x60, 0x78, 0x71]
  rest <- bytesOf (if header < 0x40 then 56 else 28)
  coin <- pick [0, 23, 2_000_000, top64]
  count <- pick [0, 1, 1_592, 4_294_967_295]
  frontier <- bytesOf 32
  size <- pick [0, 1, 24, 5_000]
  language <- pick [-1, 0, 3, 128]
  hash <- bytesOf 28
  scriptTotal <- pick ([1, 255, 16_384] <> if language /= 0 then [70_000, top64] else [])
  scriptItem <- bytesOf 32
  s1 <- drawnSummary
  s2 <- drawnSummary
  s3 <- drawnSummary
  pure $
    if language == -1
      then Desc 1 index total item (BS.cons header rest) coin count frontier size (-1) "" 0 "" s1 s2 s3
      else Desc 1 index total item (BS.cons header rest) coin count frontier size language hash scriptTotal scriptItem s1 s2 s3

drawnSummary :: Gen Summary
drawnSummary = Summary <$> bytesOf 32 <*> pick [0, 23, 24, 5_002, top64] <*> pick [0, 4, 16_027, top64]

drawnEncodings :: [(String, ByteString)]
drawnEncodings = [("drawn " <> show seed, fromJust (encodeDesc (runGen seed drawn))) | seed <- [1 .. 40]]

wire :: ((String, ByteString) -> ProbeCase) -> [Family]
wire toCase =
  [ ("the Aiken fixture", [toCase ("cost: the Aiken fixture", hx expectedDescriptor)])
  , ("every variant in the domain", toCase <$> encoded)
  , ("other spellings", toCase <$> spellings)
  , ("drawn descriptors", toCase <$> drawnEncodings)
  , ("cut at every byte", toCase <$> truncations (hx expectedDescriptor))
  , ("one byte changed", toCase <$> concatMap (mutations 36 [0x01, 0x80, 0xff] . snd) (take 16 drawnEncodings))
  ]

fails :: [Family] -> [ProbeCase]
fails families = [c | (_, cases) <- families, c <- cases, isFailure c.want]
  where
    isFailure = \case Fails -> True; _ -> False

-- Leaves and memberships ----------------------------------------------------------

policy55 :: ByteString
policy55 = BS.replicate 28 0x55

leafCases :: [ProbeCase]
leafCases =
  [ ProbeCase "cost: the longer name of the Aiken vector" [B policy55, B "\x01\x02", I 42] (Returns (B (hx "9ed4bad2bc3c66d009d021f8fa57eb32d6035c71aa6f1c415e8f66bf35c6661c")))
  , ProbeCase "the shorter name of the Aiken vector" [B policy55, B "\x03", I 7] (Returns (B (hx "d4fab6956ed316d6c8094e2f8ba31c07f9b8e11d6b9ed1236541a102187a58ce")))
  ]
    <> [leafCase ("a policy of " <> show n <> " bytes") (BS.replicate n 0x55) "\x01" 1 | n <- [0, 27, 28, 29]]
    <> [leafCase ("a name of " <> show n <> " bytes") policy55 (BS.replicate n 0x01) 1 | n <- [0, 1, 23, 24, 31, 32, 33]]
    <> [leafCase ("quantity " <> show q) policy55 "\x01" q | q <- [-1, 0, 1, 23, 24, 255, 256, 65_535, 65_536, 4_294_967_295, 4_294_967_296, top64, top64 + 1, 2 ^ (520 :: Integer)]]
  where
    leafCase l p n q = ProbeCase l [B p, B n, I q] (expecting B (assetLeaf p n q))

itemCases :: [ProbeCase]
itemCases =
  ProbeCase "cost: 5,000 bytes at index 7, the Aiken vector" [I 7, B (BS.replicate 5_000 0x5a)] (Returns (B (hx expectedItemCommitment)))
    : [ProbeCase (show n <> " bytes at index " <> show i) [I i, B b] (if i < 0 then Fails else Returns (B (itemCommitment 2 i b))) | i <- [-1, 0, 65_535], n <- [0, 1, 4_095, 4_096, 8_191, 16_384], let b = BS.replicate n 0xab]

peaksD :: [(Integer, ByteString)] -> Data
peaksD peaks = List [Constr 0 [I h, B hash] | (h, hash) <- peaks]

type Leaf = (ByteString, ByteString, Integer)

membershipCases :: [ProbeCase]
membershipCases =
  [membership ("leaf " <> show i <> " of " <> show n) (held n) (toInteger i) (leaves !! i) (peaksOf (hashes n)) (pathOf (hashes n) i) | n <- [1, 2, 3, 5, 8], i <- [0 .. n - 1]]
    <> [ membership "cost: leaf 2 of 5" d5 2 leaf2 peaks5 path2
       , membership "another commitment" d5 {dFrontier = BS.replicate 32 0} 2 leaf2 peaks5 path2
       , membership "another commitment and a policy of 27 bytes" d5 {dFrontier = BS.replicate 32 0} 2 (BS.take 27 p2, n2, q2) peaks5 path2
       , membership "a policy of 27 bytes" d5 2 (BS.take 27 p2, n2, q2) peaks5 path2
       , membership "a name of 33 bytes" d5 2 (p2, BS.replicate 33 0, q2) peaks5 path2
       , membership "quantity 0" d5 2 (p2, n2, 0) peaks5 path2
       , membership "another quantity" d5 2 (p2, n2, q2 + 1) peaks5 path2
       , membership "another count" d5 {dAssetCount = 4} 2 leaf2 peaks5 path2
       , membership "peaks of another count" d5 2 leaf2 (peaksOf (hashes 4)) path2
       , membership "a peak of 31 bytes" d5 2 leaf2 [(h, BS.take 31 x) | (h, x) <- peaks5] path2
       , membership "index -1" d5 (-1) leaf2 peaks5 path2
       , membership "index 5" d5 5 leaf2 peaks5 path2
       , membership "index 5 and a policy of 27 bytes" d5 5 (BS.take 27 p2, n2, q2) peaks5 path2
       , membership "another index" d5 3 leaf2 peaks5 path2
       , membership "no sibling" d5 2 leaf2 peaks5 []
       , membership "one sibling more" d5 2 leaf2 peaks5 (path2 <> [BS.replicate 32 0])
       , membership "another sibling" d5 2 leaf2 peaks5 (BS.replicate 32 0 : drop 1 path2)
       , membership "a sibling of 31 bytes" d5 2 leaf2 peaks5 (BS.take 31 (head path2) : drop 1 path2)
       , membership "a sibling of 31 bytes and one sibling more" d5 2 leaf2 peaks5 (BS.take 31 (head path2) : drop 1 path2 <> [BS.replicate 32 0])
       ]
  where
    leaves :: [Leaf]
    leaves = [(BS.replicate 28 (fromIntegral (0x10 + i `div` 3)), BS.replicate i 0xaa, toInteger (i + 1) * 1_000) | i <- [0 .. 7]]
    hashes n = [fromJust (assetLeaf p name q) | (p, name, q) <- take n leaves]
    held n = fixture {dAssetCount = toInteger n, dFrontier = fromJust (frontierCommitment (toInteger n) (peaksOf (hashes n)))}
    d5 = held 5
    peaks5 = peaksOf (hashes 5)
    path2 = pathOf (hashes 5) 2
    leaf2@(p2, n2, q2) = leaves !! 2
    membership l d index (p, name, q) peaks siblings =
      ProbeCase l [descD d, I index, B p, B name, I q, peaksD peaks, List (B <$> siblings)] (expecting boolData (model d index p name q peaks siblings))
    -- @verify_asset_membership@: the commitment first, which fails on a frontier
    -- that is not well formed; then the leaf, which fails on an asset out of range.
    model d index p name q peaks siblings = do
      commitment <- frontierCommitment (dAssetCount d) peaks
      if commitment /= dFrontier d
        then Just False
        else assetLeaf p name q >>= \leaf -> verifyMembership (dAssetCount d) peaks index leaf siblings

chunkCases :: [ProbeCase]
chunkCases =
  [chunk ("chunk " <> show i <> " of " <> show (BS.length s) <> " bytes") (held s) (proof 7 s i) | s <- [small, large], i <- [0 .. chunksOf s - 1]]
    <> [ chunk "cost: the first chunk of 8,191 bytes" (held large) (proof 7 large 0)
       , chunk "a descriptor without a script" (held small) {dLanguage = -1} (proof 7 small 0)
       , chunk "a proof of another field" (held small) (replace 1 (I 1) (proof 7 small 0))
       , chunk "a proof of another item" (held small) (proof 8 small 0)
       , chunk "a descriptor of another index" (held small) {dIndex = 8} (proof 7 small 0)
       , chunk "a proof of another length" (held small) (replace 3 (I 99) (proof 7 small 0))
       , chunk "a descriptor of another length" (held small) {dScriptTotal = 99} (proof 7 small 0)
       , chunk "another commitment" (held small) {dScriptItem = BS.replicate 32 0} (proof 7 small 0)
       , chunk "another chunk" (held large) (replace 5 (B (BS.replicate 4_095 0)) (proof 7 large 0))
       , chunk "a proof of version 2" (held small) (replace 0 (I 2) (proof 7 small 0))
       ]
  where
    small = BS.replicate 100 0x6b
    large = BS.pack (take 8_191 (cycle [0 .. 250]))
    chunksOf s = max 1 ((BS.length s + 4_094) `div` 4_095)
    held s = (scripted 3) {dScriptTotal = toInteger (BS.length s), dScriptItem = itemCommitment 2 7 s}
    pieces s = [BS.take 4_095 (BS.drop (4_095 * i) s) | i <- [0 .. chunksOf s - 1]]
    proof item s i =
      let hashes = zipWith (chunkHash 2 item) [0 ..] (pieces s)
       in [I 1, I 2, I item, I (toInteger (BS.length s)), I (toInteger i), B (pieces s !! i), peaksD (peaksOf hashes), List (B <$> pathOf hashes i)]
    replace i x xs = take i xs <> [x] <> drop (i + 1) xs
    chunk l d fields = ProbeCase l [descD d, Constr 0 fields] (Returns (boolData (model d fields)))
    -- @verify_reference_script_chunk@, with @bounded_item_v1.verify_chunk@ as a recomputation.
    model d = \case
      [I v, I field, I item, I total, I index, B piece, List peaks, List siblings] ->
        dLanguage d /= -1
          && field == 2
          && item == dIndex d
          && total == dScriptTotal d
          && v == 1
          && 0 <= index
          && index < count total
          && toInteger (BS.length piece) == (if index + 1 < count total then 4_095 else total - index * 4_095)
          && verifyMembership (count total) [(h, x) | Constr 0 [I h, B x] <- peaks] index (chunkHash 2 item index piece) [x | B x <- siblings] == Just True
          && Just (dScriptItem d) == (commitmentOver item total <$> frontierCommitment (count total) [(h, x) | Constr 0 [I h, B x] <- peaks])
      _ -> error "proof"
    count total = if total == 0 then 1 else (total + 4_094) `div` 4_095
    commitmentOver item total root = blake ("MidgardBoundedItemCommitmentV1\x85\x01\x02" <> intC item <> intC total <> bytesC root)

-- The ports -----------------------------------------------------------------------

descriptor :: Integer -> Term s (PBuiltinList PData) -> Term s PCommitment
descriptor n a = commitmentOf (pat n a)

tests :: TestTree
tests =
  testGroup
    "ledger_output_commitment_v1"
    [ testCase "the model writes and reads the Aiken fixture" $ do
        encodeDesc fixture @?= Just (hx expectedDescriptor)
        decodeDesc (hx expectedDescriptor) @?= Just fixture
        schemaDesc (hx expectedDescriptor) @?= Just fixture
        itemCommitment 2 7 (BS.replicate 5_000 0x5a) @?= hx expectedItemCommitment
    , probes
        "ledger_output_commitment_v1.descriptor_is_well_formed.mint"
        (plam $ \a -> boolD (pdescriptorIsWellFormed # descriptor 0 a))
        [("each bound of the domain", wellFormedCases), ("the Aiken fixture", [ProbeCase "cost: the Aiken fixture" [descD fixture] (Returns (boolData True))])]
    , probes "ledger_output_commitment_v1.encode.mint" (plam $ \a -> bytesD (pencode # descriptor 0 a)) [("each bound of the domain", encodeCases)]
    , probes "ledger_output_commitment_v1.decode.mint" (plam $ \a -> commitmentD (pdecodeCommitment # str 0 a)) (wire decodeCase)
    , probes
        "ledger_output_commitment_v1.decode.mint"
        (plam $ \a -> pmatch (pdecodeCommitment # str 0 a) $ \c -> pI c.descriptorVersion)
        [("refused, the port read for its version alone", fails (wire decodeCase))]
    , probes "ledger_output_commitment_v1.decode_canonical_schema.mint" (plam $ \a -> commitmentD (pdecodeCanonicalSchema # str 0 a)) (wire schemaCase)
    , probes
        "ledger_output_commitment_v1.decode_canonical_schema.mint"
        (plam $ \a -> pmatch (pdecodeCanonicalSchema # str 0 a) $ \c -> pI c.descriptorVersion)
        [("refused, the port read for its version alone", fails (wire schemaCase))]
    , probes "ledger_output_commitment_v1.output_item_commitment.mint" (plam $ \a -> bytesD (poutputItemCommitment (int 0 a) (str 1 a))) [("sizes and indices", itemCases)]
    , probes "ledger_output_commitment_v1.asset_leaf_hash.mint" (plam $ \a -> bytesD (passetLeafHash # str 0 a # str 1 a # int 2 a)) [("each bound of a leaf", leafCases)]
    , probes
        "ledger_output_commitment_v1.verify_asset_membership.mint"
        (plam $ \a -> pmatch (descriptor 0 a) $ \c -> boolD (pverifyAssetMembership c (int 1 a) (str 2 a) (str 3 a) (int 4 a) (items 5 a) (items 6 a)))
        [("memberships", membershipCases)]
    , probes
        "ledger_output_commitment_v1.verify_reference_script_chunk.mint"
        (plam $ \a -> pmatch (descriptor 0 a) $ \c -> boolD (pverifyReferenceScriptChunk c (pat 1 a)))
        [("chunks", chunkCases)]
    ]
