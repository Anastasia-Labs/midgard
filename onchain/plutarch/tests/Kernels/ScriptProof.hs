{- | "Midgard.Lib.ScriptProof", "Midgard.Lib.ScriptLanguageViews",
"Midgard.Lib.ScriptSourceOrder" and "Midgard.Lib.ScriptDecode.Record" against
@script_proof_v1@, @script_language_views_v1@, @script_source_order_v1@, the
record readers of @script_decode_v1@ and @encode_midgard_tx_input@, through the
probes of @tests/fixtures/aiken-kernel-probes@.

Expected values: the vectors of @script-proof-v1.test.ak@ and
@script-language-views-v1.test.ak@, and otherwise the model below, which
writes each leaf from the Aiken source's description of it: integers by the
@serialiseData@ builtin, byte strings under a head chosen by length. Every
function is called on a base that returns and on each change of one argument
across its boundaries.

@source_descriptor_leaf_hash@ is given the landed
@pdecode # pconstant dataBound@ as its decoder; which keys decode to which
index is a table here.
-}
module Kernels.ScriptProof (tests) where

import Control.Monad (guard)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.ByteString.Char8 qualified as Char8
import Data.List (intercalate)
import Data.Maybe (fromMaybe)
import Data.Text qualified as Text
import Kernels.Cbor.Batch (probes, withCost)
import Kernels.ProbeInputs (RefCase (..), probeWithInputs)
import Midgard.Lib.Cbor.Deserialise (dataBound, pdecode)
import Midgard.Lib.Data (pat, pcaseInt, pconstr, pconstrOf)
import Midgard.Lib.ScriptDecode.Machine (pscriptHash)
import Midgard.Lib.ScriptDecode.Record (pitemRecordClass, precordAt, precordScriptHash)
import Midgard.Lib.ScriptLanguageViews (canonicalCostModelView, emptyScriptIntegrityHash, pexpectedScriptIntegrityHash)
import Midgard.Lib.ScriptProof
import Midgard.Lib.ScriptSourceOrder (pscriptSourcePhysicalIndex)
import Plutarch.Prelude
import PlutusLedgerApi.V3
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)
import Testing.Differential (Ledger)
import Testing.Probe (ProbeCase (..), Want (..))
import Testing.Tx (adaValue, value)

-- The model ----------------------------------------------------------------------

blake256, blake224 :: ByteString -> ByteString
blake256 = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin
blake224 = Builtins.fromBuiltin . Builtins.blake2b_224 . Builtins.toBuiltin

hex :: ByteString -> ByteString
hex = either error id . Base16.decode

-- | @cbor.serialise@ of an integer: the builtin itself.
int :: Integer -> ByteString
int = Builtins.fromBuiltin . Builtins.serialiseData . Builtins.mkI

be :: Int -> Int -> ByteString
be width n = BS.pack [fromIntegral (n `div` (256 ^ i)) | i <- [width - 1, width - 2 .. 0]]

-- | @encode_definite_bytes@.
bytes :: ByteString -> ByteString
bytes b
  | n <= 23 = BS.cons (fromIntegral (64 + n)) b
  | n <= 255 = "\x58" <> be 1 n <> b
  | n <= 65_535 = "\x59" <> be 2 n <> b
  | otherwise = "\x5a" <> be 4 n <> b
  where
    n = BS.length b

leaf :: ByteString -> [ByteString] -> Maybe Data
leaf domain parts = Just (B (blake256 (domain <> mconcat parts)))

sized :: Int -> ByteString -> Bool
sized n b = BS.length b == n

knownTag :: Integer -> Bool
knownTag t = t `elem` [0, 3, 128]

type Model = [Data] -> Maybe Data

unexpected :: String -> [Data] -> a
unexpected function args = error (function <> ": arguments of another shape: " <> show args)

encodeInputM :: Model
encodeInputM [Constr 0 [B txId, I index]] = do
  guard (sized 32 txId && 0 <= index && index <= 65_535)
  Just (B ("\x82" <> bytes txId <> "\x19" <> be 2 (fromInteger index)))
encodeInputM args = unexpected "encode_midgard_tx_input" args

-- | As Aiken states it: a 38-byte key that its fixed-offset parts encode to.
canonical :: ByteString -> Bool
canonical key =
  sized 38 key
    && encodeInputM [Constr 0 [B (BS.take 32 (BS.drop 3 key)), I (toInteger (BS.index key 36) * 256 + toInteger (BS.index key 37))]] == Just (B key)

sourceFacts :: Integer -> ByteString -> Integer -> ByteString -> Maybe [ByteString]
sourceFacts tag scriptHash len commitment = do
  guard (knownTag tag && sized 28 scriptHash && len > 0 && sized 32 commitment)
  Just [int tag, bytes scriptHash, int len, bytes commitment]

inlineM :: Model
inlineM [I index, I tag, B scriptHash, I len, B commitment] = do
  guard (index >= 0)
  facts <- sourceFacts tag scriptHash len commitment
  leaf "MidgardInlineScriptSourceLeafV1" (int index : facts)
inlineM args = unexpected "inline_source_leaf_hash" args

referenceM :: Model
referenceM [B key, I tag, B scriptHash, I len, B commitment] = do
  guard (canonical key)
  facts <- sourceFacts tag scriptHash len commitment
  leaf "MidgardScriptSourceLeafV1" (int 1 : bytes key : facts)
referenceM args = unexpected "reference_source_leaf_hash" args

{- | Inline source keys and the index each stands for: the bytes
@expect_deserialise@ reads as an integer that is not negative and that
@cbor.serialise@ writes back the same.
-}
inlineKeys :: [(String, ByteString, Maybe Integer)]
inlineKeys =
  [ ("00", "\x00", Just 0)
  , ("17", "\x17", Just 23)
  , ("18 18", "\x18\x18", Just 24)
  , ("18 ff", "\x18\xff", Just 255)
  , ("19 0100", "\x19\x01\x00", Just 256)
  , ("19 ffff", "\x19\xff\xff", Just 65_535)
  , ("1a 00010000", "\x1a\x00\x01\x00\x00", Just 65_536)
  , ("1b ffffffffffffffff", "\x1b\xff\xff\xff\xff\xff\xff\xff\xff", Just 18_446_744_073_709_551_615)
  , ("the bignum 2^64", "\xc2\x49\x01\x00\x00\x00\x00\x00\x00\x00\x00", Just 18_446_744_073_709_551_616)
  , ("18 17, not minimal", "\x18\x17", Nothing)
  , ("19 0017, not minimal", "\x19\x00\x17", Nothing)
  , ("19 00ff, not minimal", "\x19\x00\xff", Nothing)
  , ("1a 0000ffff, not minimal", "\x1a\x00\x00\xff\xff", Nothing)
  , ("1b 00000000ffffffff, not minimal", "\x1b\x00\x00\x00\x00\xff\xff\xff\xff", Nothing)
  , ("the bignum 1, not minimal", "\xc2\x41\x01", Nothing)
  , ("20, the integer -1", "\x20", Nothing)
  , ("the negative bignum -2^64 - 1", "\xc3\x49\x01\x00\x00\x00\x00\x00\x00\x00\x00", Nothing)
  , ("40, bytes", "\x40", Nothing)
  , ("80, a list", "\x80", Nothing)
  , ("d87980, a constructor", "\xd8\x79\x80", Nothing)
  , ("00 00, a trailing byte", "\x00\x00", Nothing)
  , ("18, a cut head", "\x18", Nothing)
  , ("f6, null", "\xf6", Nothing)
  , ("the empty bytes", "", Nothing)
  , ("a reference key", referenceKey, Nothing)
  ]

descriptorM :: Model
descriptorM (I origin : B key : facts)
  | origin == 0 = do
      index <- fromMaybe (error ("no index recorded for the key " <> show key)) (lookup key [(k, i) | (_, k, i) <- inlineKeys])
      inlineM (I index : facts)
  | origin == 1 = referenceM (B key : facts)
  | otherwise = Nothing
descriptorM args = unexpected "source_descriptor_leaf_hash" args

itemM :: ByteString -> Model
itemM domain [I index, I len, B commitment] = do
  guard (index >= 0 && len >= 0 && sized 32 commitment)
  leaf domain [int index, int len, bytes commitment]
itemM _ args = unexpected "an item leaf" args

redeemerItemUncheckedM :: Model
redeemerItemUncheckedM [I index, I len, B commitment] = leaf "MidgardRedeemerLeafV1" [int index, int len, bytes commitment]
redeemerItemUncheckedM args = unexpected "redeemer_item_leaf_hash_unchecked" args

signerM :: Model
signerM [B signer] = guard (sized 28 signer) >> leaf "MidgardSignerLeafV1" [bytes signer]
signerM args = unexpected "signer_leaf_hash" args

outputDescriptorM :: Model
outputDescriptorM [I index, B descriptor] = guard (index >= 0) >> leaf "MidgardOutputDescriptorLeafV1" [int index, bytes descriptor]
outputDescriptorM args = unexpected "output_descriptor_leaf_hash" args

purposeUncheckedM :: Model
purposeUncheckedM [I kind, I index, B scriptHash, B subject] = leaf "MidgardScriptPurposeLeafV1" [int kind, int index, bytes scriptHash, bytes subject]
purposeUncheckedM args = unexpected "purpose_leaf_hash_unchecked" args

purposeM :: Model
purposeM args@[I kind, I index, B scriptHash, _] = guard (0 <= kind && kind <= 3 && index >= 0 && sized 28 scriptHash) >> purposeUncheckedM args
purposeM args = unexpected "purpose_leaf_hash" args

executionUncheckedM :: Model
executionUncheckedM [I tag, B purpose, B source, B redeemer] = leaf "MidgardScriptExecutionLeafV1" [int tag, bytes purpose, bytes source, bytes redeemer]
executionUncheckedM args = unexpected "execution_leaf_hash_unchecked" args

executionM :: Model
executionM args@[I tag, B purpose, B source, B redeemer] =
  guard (knownTag tag && sized 32 purpose && sized 32 source && (BS.null redeemer || sized 32 redeemer)) >> executionUncheckedM args
executionM args = unexpected "execution_leaf_hash" args

resolvedM :: Model
resolvedM [I kind, I index, B key, B output] = do
  guard ((kind == 0 || kind == 1) && index >= 0)
  leaf "MidgardResolvedContextItemLeafV1" [int kind, int index, bytes key, bytes output]
resolvedM args = unexpected "resolved_context_item_leaf_hash" args

languageTagOf :: Integer -> Integer
languageTagOf constructor = [0, 3, 128] !! fromInteger constructor

versionedHashM :: Model
versionedHashM [Constr 0 [Constr language [], B script]] = Just (B (blake224 (BS.cons (fromInteger (languageTagOf language)) script)))
versionedHashM args = unexpected "versioned_script_hash" args

-- | Canonical Conway/PV11 cost model view CBOR (matches @Midgard.Lib.ScriptProof@).
sourceCostModelView :: ByteString
sourceCostModelView =
  hex
    "99015e1a000189b41901a401011903e818ad00011903e819ea350401192baf18201a000312591920a404193e801864193e801864193e801864193e801864193e801864193e80186418641864193e8018641a000170a718201a00020782182019f016041a0001194a18b2000119568718201a0001643519030104021a00014f581a0001e143191c893903831906b41903c018391a00014f580001011903e819a7a9040219779f197053184b011a000db464196a8f0119ca3f19022e011999101903e819ecb2011a00022a4718201a000144ce1820193bc318201a0001291101193371041956540a197147184a01197147184a0119a9151902280119aecd19021d0119843c18201a00010a9618201a00011aaa1820191c4b1820191cdf1820192d1a18201a00014f581a0001e143191c893903831906b41903c018391a00014f5800011a0001614219020700011a000122c118201a00014f581a0001e143191c893903831906b41903c018391a00014f580001011a00014f581a0001e143191c893903831906b41903c018391a00014f5800011a000e94721a0003414000021a0004213c19583c041a00163cad19fc3604194ff30104001a00022aa818201a000189b41901a401011a00013eff182019e86a1820194eae182019600c1820195108182019654d182019602f18201a0290f1e70a1a032e93af1937fd0a1a0298e40b1966c40a193e801864193e8018641a000eaf1f121a002a6e06061a0006be98011a0321aac7190eac121a00041699121a048e466e1922a4121a0327ec9a121a001e743c18241a0031410f0c1a000dbf9e011a09f2f6d31910d318241a0004578218241a096e44021967b518241a0473cee818241a13e62472011a0f23d40118481a00212c5618481a0022814619fc3b041a00032b00192076041a0013be0419702c183f00011a000f59d919aa6718fb00011a000187551902d61902cf00011a000187551902d61902cf00011a000187551902d61902cf00011a0001a5661902a800011a00017468011a00044a391949a000011a0002bfe2189f01011a00026b371922ee00011a00026e9219226d00011a0001a3e2190ce2011a00019e4919028f011a001df8bb195fc8031a000943b11a0003891119cf9800011a0001c7e71907a5041a000389cb0a1903e819610607011a00038a4a18201a132ed9841a017eceb5121a24d436c71a0402f5a818241a0005723c1947ed182d151a00035b2f1924e4011903e81a0002a0541a0002cb6e061818151a000341231a00096fa11907ce196e62011903e819950f02161903e81a000176bd01010b1903e81a00043c490c15"

integrityM :: Model
integrityM [B redeemers, I bitmap] = do
  guard (sized 32 redeemers && 0 <= bitmap && bitmap <= 3)
  let view = sourceCostModelView
      views = case bitmap of
        1 -> "\xa1\x02" <> view
        2 -> "\xa1\x18\x80" <> view
        _ -> "\xa2\x02" <> view <> "\x18\x80" <> view
  Just . B $ if bitmap == 0 then blake256 "\xf6" else blake256 ("\x82" <> bytes redeemers <> views)
integrityM args = unexpected "expected_script_integrity_hash" args

physicalIndexM :: Model
physicalIndexM [I inline, I sources, I cursor] = do
  guard (inline >= 0 && inline <= sources && cursor >= 0 && cursor < sources)
  let references = sources - inline
  Just (I (if cursor < references then inline + cursor else cursor - references))
physicalIndexM args = unexpected "script_source_physical_index" args

-- | @builtin.slice_bytearray@, which clamps.
slice :: Integer -> Integer -> ByteString -> ByteString
slice start len = BS.take (fromInteger (max 0 len)) . BS.drop (fromInteger (max 0 start))

-- | The script hash of an item's payload from an offset on, under a language tag that is a byte.
payloadHash :: ByteString -> Integer -> Integer -> ByteString
payloadHash item offset tag = blake224 (BS.cons (fromInteger tag) (slice offset (toInteger (BS.length item) - offset) item))

recordHashM :: Model
recordHashM [Constr _ (B scriptHash : _)] = Just (B scriptHash)
recordHashM args = unexpected "record_script_hash_v1" args

itemClassM :: Model
itemClassM [B item, I offset, I tag, Constr 0 [Constr constructor (B scriptHash : fields)]] = do
  guard (0 <= tag && tag <= 255 && scriptHash == payloadHash item offset tag)
  Just (if constructor == 0 then I 0 else fields !! 1)
itemClassM [B _, I _, I _, Constr 1 []] = Nothing
itemClassM args = unexpected "item_record_class_v1" args

-- Inputs -------------------------------------------------------------------------

filled :: Int -> Integer -> ByteString
filled n b = BS.replicate n (fromInteger b)

hash28, commitment32, purpose32, source32, redeemer32, referenceKey :: ByteString
hash28 = filled 28 0x1c
commitment32 = filled 32 0xc3
purpose32 = filled 32 0xa1
source32 = filled 32 0xa2
redeemer32 = filled 32 0xa3
referenceKey = "\x82\x58\x20" <> filled 32 0x44 <> "\x19\x00\x02"

-- | Both sides of every width @cbor.serialise@ gives an integer, and the bignums.
naturals, negatives, integers :: [Data]
naturals = I <$> [0, 1, 23, 24, 255, 256, 65_535, 65_536, 4_294_967_295, 4_294_967_296, 18_446_744_073_709_551_615, 18_446_744_073_709_551_616]
negatives = I <$> [-1, -24, -25, -256, -257, -65_537, -18_446_744_073_709_551_616, -18_446_744_073_709_551_617]
integers = naturals <> negatives

tagsD :: [Data]
tagsD = I <$> [0, 3, 128, 1, 2, 4, 23, 24, 127, 129, 255, 256, -1, -128]

{- | Byte strings at both sides of the head widths of @encode_definite_bytes@
up to two bytes. The evaluator's @appendByteString@ refuses a result past
65,537 bytes, in both builds alike, so the top of the two-byte head and the
four-byte head cannot be reached here; no transaction can carry such bytes.
-}
blobs :: [Data]
blobs = [B (filled n 0x5a) | n <- [0, 1, 23, 24, 255, 256, 60_000]]

-- | Bytes around a required length.
around :: Int -> [Data]
around n = [B (filled m 0x77) | m <- [0, 1, n - 1, n, n + 1, 2 * n]]

{- | Keys beside the canonical one: each head and width that is wrong, a short
and a long tx-id, and other lengths.
-}
keys :: [(String, ByteString)]
keys =
  [ ("the canonical key", referenceKey)
  , ("index ffff", "\x82\x58\x20" <> filled 32 0x00 <> "\x19\xff\xff")
  , ("index 0000", "\x82\x58\x20" <> filled 32 0xff <> "\x19\x00\x00")
  , ("a 31-byte tx-id under 58 1f", "\x82\x58\x1f" <> filled 31 0x44 <> "\x19\x00\x02")
  , ("a 31-byte tx-id under 58 20, padded", "\x82\x58\x20" <> filled 31 0x44 <> "\x00\x19\x00\x02")
  , ("a trailing byte", referenceKey <> "\x00")
  , ("the minimal index 02", "\x82\x58\x20" <> filled 32 0x44 <> "\x02")
  , ("the index 18 02", "\x82\x58\x20" <> filled 32 0x44 <> "\x18\x02")
  , ("38 bytes with the index head 1a", "\x82\x58\x20" <> filled 32 0x44 <> "\x1a\x00\x02")
  , ("the index 1a 00010000", "\x82\x58\x20" <> filled 32 0x44 <> "\x1a\x00\x01\x00\x00")
  , ("38 bytes with the index head 18", "\x82\x58\x20" <> filled 32 0x44 <> "\x18\x00\x02")
  , ("38 bytes under 83", "\x83\x58\x20" <> filled 32 0x44 <> "\x19\x00\x02")
  , ("38 bytes under 58 21", "\x82\x58\x21" <> filled 32 0x44 <> "\x19\x00\x02")
  , ("38 bytes under 59", "\x82\x59\x20" <> filled 32 0x44 <> "\x19\x00\x02")
  , ("39 bytes under 59 0020", "\x82\x59\x00\x20" <> filled 32 0x44 <> "\x19\x00\x02")
  , ("37 bytes", BS.take 37 referenceKey)
  , ("38 zero bytes", filled 38 0)
  , ("the empty bytes", "")
  ]

short :: Data -> String
short = \case
  I n -> show n
  B b
    | BS.length b <= 12 -> "#" <> Char8.unpack (Base16.encode b)
    | otherwise -> "#" <> Char8.unpack (Base16.encode (BS.take 4 b)) <> "..(" <> show (BS.length b) <> ")"
  Constr i fields -> "C" <> show i <> "[" <> intercalate "," (short <$> fields) <> "]"
  other -> show other

-- | A base call, then every call that changes one argument of it.
vary :: [Data] -> [[Data]] -> [[Data]]
vary base alternatives =
  base : [take i base <> [a] <> drop (i + 1) base | (i, as) <- zip [0 ..] alternatives, a <- as, a /= base !! i]

modelled :: Model -> [Data] -> ProbeCase
modelled model args = ProbeCase (unwords (short <$> args)) args (maybe Fails Returns (model args))

golden :: [Data] -> ByteString -> ProbeCase
golden args expected = ProbeCase ("golden: " <> unwords (short <$> args)) args (Returns (B (hex expected)))

-- The ports as the probes call them ----------------------------------------------

type Port = forall s. Term s (PBuiltinList PData :--> PData)

i :: Integer -> Term s (PBuiltinList PData) -> Term s PInteger
i n xs = pasInt # pat n xs

b :: Integer -> Term s (PBuiltinList PData) -> Term s PByteString
b n xs = pasByteStr # pat n xs

bytesD :: Term s PByteString -> Term s PData
bytesD x = pforgetData (pdata x)

intD :: Term s PInteger -> Term s PData
intD x = pforgetData (pdata x)

boolD :: Term s PBool -> Term s PData
boolD x = pif x (pconstrOf 1 []) (pconstrOf 0 [])

run :: String -> String -> Port -> [(String, [ProbeCase])] -> TestTree
run kernel function port families =
  probes (Text.pack (kernel <> "." <> function <> ".mint")) port families

-- Script proof ---------------------------------------------------------------------

scriptProof :: TestTree
scriptProof =
  testGroup
    "script_proof_v1"
    [ sp
        "language_tag"
        (plam $ \a -> intD (planguageTag (pat 0 a)))
        [("each language", withCost 3 [ProbeCase (show l) [Constr l []] (Returns (I (languageTagOf l))) | l <- [0, 1, 2]])]
    , sp
        "versioned_script_hash"
        (plam $ \a -> pconstr (pat 0 a) $ \_ fields -> bytesD (pscriptHash (planguageTag (pat 0 fields)) (b 1 fields)))
        [
          ( "the vectors of script-proof-v1.test.ak"
          , withCost
              2
              [ golden [Constr 0 [Constr 2 [], B "\x01\x02\x03"]] "760b621a49505853e1f4562d126e185f78483932825e0fb077a1ed80"
              , golden [Constr 0 [Constr 1 [], B "\x01\x02\x03"]] "8b8c11dcad0af38c40d742ed155b4c938acc5507a0ecbcfcea36496a"
              ]
          )
        , ("each language over scripts of several lengths", [modelled versionedHashM [Constr 0 [Constr l [], B (filled n 0x07)]] | l <- [0, 1, 2], n <- [0, 1, 64, 5_000]])
        ]
    , sp
        "canonical_reference_source_key"
        (plam $ \a -> boolD (pcanonicalReferenceSourceKey (b 0 a)))
        [("keys", withCost 2 [ProbeCase name [B key] (Returns (Constr (if canonical key then 1 else 0) [])) | (name, key) <- keys])]
    , sp
        "inline_source_leaf_hash"
        (plam $ \a -> bytesD (pinlineSourceLeafHash (i 0 a) (i 1 a) (b 2 a) (i 3 a) (b 4 a)))
        [("one argument at a time", withCost 2 (modelled inlineM <$> vary [I 2, I 3, B hash28, I 300, B commitment32] [integers, tagsD, around 28, integers, around 32]))]
    , sp
        "reference_source_leaf_hash"
        (plam $ \a -> bytesD (preferenceSourceLeafHash (b 0 a) (i 1 a) (b 2 a) (i 3 a) (b 4 a)))
        [("one argument at a time", withCost 2 (modelled referenceM <$> vary [B referenceKey, I 3, B hash28, I 300, B commitment32] [B . snd <$> keys, tagsD, around 28, integers, around 32]))]
    , sp
        "source_descriptor_leaf_hash"
        (plam $ \a -> bytesD (psourceDescriptorLeafHash (pdecode # pconstant dataBound) (i 0 a) (b 1 a) (i 2 a) (b 3 a) (i 4 a) (b 5 a)))
        [
          ( "inline keys"
          , withCost 2 [ProbeCase name args (maybe Fails Returns (descriptorM args)) | (name, key, _) <- inlineKeys, let args = [I 0, B key, I 3, B hash28, I 300, B commitment32]]
          )
        , ("reference keys", withCost 1 [ProbeCase name args (maybe Fails Returns (descriptorM args)) | (name, key) <- keys, let args = [I 1, B key, I 128, B hash28, I 1, B commitment32]])
        ,
          ( "the origin and the facts, one at a time"
          , concat
              [ modelled descriptorM <$> vary [I origin, B key, I 3, B hash28, I 300, B commitment32] [I <$> [0, 1, 2, 3, -1, 256], [], tagsD, around 28, integers, around 32]
              | (origin, key) <- [(0, "\x00"), (1, referenceKey)]
              ]
          )
        ,
          ( "a key of the other origin"
          , [ ProbeCase "an inline key under the reference origin" [I 1, B "\x00", I 3, B hash28, I 300, B commitment32] Fails
            , ProbeCase "a reference key under the inline origin" [I 0, B referenceKey, I 3, B hash28, I 300, B commitment32] Fails
            ]
          )
        ]
    , sp
        "redeemer_item_leaf_hash"
        (plam $ \a -> bytesD (predeemerItemLeafHash (i 0 a) (i 1 a) (b 2 a)))
        [
          ( "the vectors of script-proof-v1.test.ak"
          , [ golden [I 1, I 11, B (filled 32 0x22)] "cd34746a5753b1bb6482027b62bcfbae878dd36d844c2a8f32bc1c7f8578ae76"
            , golden [I 1, I 12, B (filled 32 0x22)] "6e4216c9dfc27679570eac18d26b1c4a846df21cd63a9292a87addebc7784fa0"
            , golden [I 1, I 13, B (filled 32 0x22)] "bcf77738b9539c6f1e1d46400d1a3deff04afc7b58e213c60b0b12cdce2d6cd4"
            ]
          )
        , ("one argument at a time", withCost 2 (modelled (itemM "MidgardRedeemerLeafV1") <$> vary [I 1, I 300, B commitment32] [integers, integers, around 32]))
        ]
    , sp
        "redeemer_item_leaf_hash_unchecked"
        (plam $ \a -> bytesD (predeemerItemLeafHashUnchecked (i 0 a) (i 1 a) (b 2 a)))
        [("one argument at a time", withCost 2 (modelled redeemerItemUncheckedM <$> vary [I 1, I 300, B commitment32] [integers, integers, around 32 <> blobs]))]
    , sp
        "signer_leaf_hash"
        (plam $ \a -> bytesD (psignerLeafHash (b 0 a)))
        [ ("the vector of script-proof-v1.test.ak", withCost 1 [golden [B (filled 28 0x11)] "9e4bab3a1b4ca49640fe5c54486aac6a1183fb7da45eec6b30d46382d8f3418b"])
        , ("lengths", modelled signerM . pure <$> around 28 <> around 32)
        ]
    , sp
        "output_item_leaf_hash"
        (plam $ \a -> bytesD (poutputItemLeafHash (i 0 a) (i 1 a) (b 2 a)))
        [
          ( "the vectors of script-proof-v1.test.ak"
          , [ golden [I 2, I 1, B (filled 32 0x33)] "1dcdc9af06d505101bcc33b05aba13b76fa3ba7c325cf424ccfb111f2f5a264b"
            , golden [I 2, I 2, B (filled 32 0x33)] "316409222864a51a6e1c1c122de63724bcf0c4f00ddedd1799688721d99e4509"
            , golden [I 2, I 3, B (filled 32 0x33)] "016116d6ca052045fb1f8fa7d2fd2bc9745401cd6bdad8443f5769169b50517b"
            ]
          )
        , ("one argument at a time", withCost 2 (modelled (itemM "MidgardOutputItemLeafV1") <$> vary [I 1, I 300, B commitment32] [integers, integers, around 32]))
        ]
    , sp
        "output_descriptor_leaf_hash"
        (plam $ \a -> bytesD (poutputDescriptorLeafHash (i 0 a) (b 1 a)))
        [ ("the vector of script-proof-v1.test.ak", withCost 1 [golden [I 2, B "\x82\x01\x02"] "7d1979d9a1af11ab5b13ceeb3ae750046f31ea6ed7776f99cb2d41b253e87fd4"])
        , ("one argument at a time", withCost 1 (modelled outputDescriptorM <$> vary [I 1, B (filled 300 0x5a)] [integers, blobs]))
        ]
    , sp
        "purpose_leaf_hash"
        (plam $ \a -> bytesD (ppurposeLeafHash (i 0 a) (i 1 a) (b 2 a) (b 3 a)))
        [
          ( "the vector of script-proof-v1.test.ak"
          , [golden [I 0, I 2, B (hex "8b8c11dcad0af38c40d742ed155b4c938acc5507a0ecbcfcea36496a"), B "\x01\x02"] purposeGolden]
          )
        , ("one argument at a time", withCost 2 (modelled purposeM <$> vary [I 3, I 1, B hash28, B hash28] [kinds, integers, around 28, blobs <> [B referenceKey]]))
        ]
    , sp
        "purpose_leaf_hash_unchecked"
        (plam $ \a -> bytesD (ppurposeLeafHashUnchecked (i 0 a) (i 1 a) (b 2 a) (b 3 a)))
        [("one argument at a time", withCost 2 (modelled purposeUncheckedM <$> vary [I 3, I 1, B hash28, B hash28] [integers, integers, around 28 <> blobs, blobs]))]
    , sp
        "execution_leaf_hash"
        (plam $ \a -> bytesD (pexecutionLeafHash (i 0 a) (b 1 a) (b 2 a) (b 3 a)))
        [
          ( "the vector of script-proof-v1.test.ak"
          , [ golden
                [ I 3
                , B (hex purposeGolden)
                , B (hex "6b4984caceb70e0446b5d02a9b01068b7f409c76a54cf4e3b2b78f965b9eecc6")
                , B (hex "3ae5544f769176293c232c45b277a34a09282970ee41c72da05dbb16396465e0")
                ]
                "2f4efb890c54da51efb472d74357445cd896f0488bd5eba1b67767defdf8706f"
            ]
          )
        , ("one argument at a time", withCost 2 (modelled executionM <$> vary [I 3, B purpose32, B source32, B redeemer32] [tagsD, around 32, around 32, around 32]))
        , ("a native execution, one argument at a time", withCost 1 (modelled executionM <$> vary [I 0, B purpose32, B source32, B ""] [tagsD, around 32, around 32, []]))
        ]
    , sp
        "execution_leaf_hash_unchecked"
        (plam $ \a -> bytesD (pexecutionLeafHashUnchecked (i 0 a) (b 1 a) (b 2 a) (b 3 a)))
        [("one argument at a time", withCost 2 (modelled executionUncheckedM <$> vary [I 3, B purpose32, B source32, B redeemer32] [integers <> tagsD, around 32 <> blobs, around 32, around 32]))]
    , sp
        "resolved_context_item_leaf_hash"
        (plam $ \a -> bytesD (presolvedContextItemLeafHash (i 0 a) (i 1 a) (b 2 a) (b 3 a)))
        [("one argument at a time", withCost 2 (modelled resolvedM <$> vary [I 1, I 1, B referenceKey, B (filled 300 0x5a)] [kinds, integers, blobs, blobs]))]
    ]
  where
    sp = run "script_proof_v1"
    kinds = I <$> [0, 1, 2, 3, 4, 23, 24, -1, 256]
    purposeGolden = "24c90c22834ab9ec656bee1db27d5421515010ec4c6b8928a63f65aecb5e367b"

-- The input encoder ----------------------------------------------------------------

inputEncoder :: TestTree
inputEncoder =
  run
    "native_tx_input_encode"
    "encode_midgard_tx_input"
    (plam $ \a -> pconstr (pat 0 a) $ \_ fields -> bytesD (pencodeMidgardTxInput (b 0 fields) (i 1 fields)))
    [
      ( "tx-ids and indices"
      , withCost
          2
          ( ProbeCase "the key of script-proof-v1.test.ak" [Constr 0 [B (filled 32 0x44), I 2]] (Returns (B referenceKey))
              : [ modelled encodeInputM [Constr 0 [txId, index]]
                | [txId, index] <- vary [B (filled 32 0x44), I 2] [around 32, I <$> [0, 1, 255, 256, 65_535, 65_536, -1, -256, -65_536, 4_294_967_296]]
                ]
          )
      )
    ]

-- Language views and source order ----------------------------------------------------

languageViews :: TestTree
languageViews =
  testGroup
    "script_language_views_v1 and script_source_order_v1"
    [ testCase "the cost model view is the Aiken source's" $ assertEqual "canonical_cost_model_view" sourceCostModelView canonicalCostModelView
    , testCase "the empty hash is blake2b_256 of f6" $ assertEqual "empty_script_integrity_hash" (blake256 "\xf6") emptyScriptIntegrityHash
    , run
        "script_language_views_v1"
        "expected_script_integrity_hash"
        (plam $ \a -> bytesD (pexpectedScriptIntegrityHash (b 0 a) (i 1 a)))
        [
          ( "the vectors of script-language-views-v1.test.ak"
          , withCost
              4
              [ golden [B ones, I 0] "01f4b788593d4f70de2a45c2e1e87088bfbdfa29577ae1b62aba60e095e3ab53"
              , golden [B ones, I 1] "b37aff1034628d20a78418d2c2cf20796ac08c83467b6f8558e6cea542de4c26"
              , golden [B ones, I 2] "74c606847a40bed5f147cd6cca208fa1b0db6a130f7d86d7c478fd5838d6d878"
              , golden [B ones, I 3] "ceab70e09654e1f35ddf1566b15861055566fda429e056107de070c58c8b3991"
              ]
          )
        , ("every bitmap under every length", [modelled integrityM [h, I bitmap] | bitmap <- [-1, 0, 1, 2, 3, 4, 5, 256], h <- around 32])
        ]
    , run
        "script_language_views_v1"
        "script_source_physical_index"
        (plam $ \a -> intD (pscriptSourcePhysicalIndex (i 0 a) (i 1 a) (i 2 a)))
        [
          ( "every count and cursor from -1 to 4"
          , withCost 2 (modelled physicalIndexM [I 1, I 3, I 0] : modelled physicalIndexM [I 1, I 3, I 2] : [modelled physicalIndexM [I inline, I sources, I cursor] | inline <- [-1 .. 4], sources <- [-1 .. 4], cursor <- [-1 .. 4]])
          )
        , ("large counts", [modelled physicalIndexM [I inline, I 65_536, I cursor] | inline <- [0, 1, 65_535, 65_536, 65_537], cursor <- [0, 1, 65_534, 65_535, 65_536]])
        ]
    ]
  where
    ones = filled 32 0x11

-- Records --------------------------------------------------------------------------

decoded, refused :: ByteString -> Data
decoded scriptHash = Constr 0 [B scriptHash, I 3, I 0x010100, B (filled 32 0x7e), I 0]
refused scriptHash = Constr 1 [B scriptHash, I 128, I 6, I 4_097]

decodePolicy, otherPolicy :: ByteString
decodePolicy = filled 28 0x5d
otherPolicy = filled 28 0x5e

-- | Reference input @n@ of transaction @44..@: an output at the decode script with these assets and this datum.
refIn :: Integer -> [(ByteString, ByteString, Integer)] -> OutputDatum -> TxInInfo
refIn n assets datum =
  TxInInfo
    (TxOutRef (TxId (toBuiltin (filled 32 0x44))) n)
    ( TxOut
        (Address (ScriptCredential (ScriptHash (toBuiltin decodePolicy))) Nothing)
        (if null assets then adaValue 2_000_000 else value 2_000_000 [(CurrencySymbol (toBuiltin p), TokenName (toBuiltin t), q) | (p, t, q) <- assets])
        datum
        Nothing
    )

inlineOf :: Data -> OutputDatum
inlineOf d = OutputDatum (Datum (dataToBuiltinData d))

-- | A record output: the record inline, under one token named by its script hash.
recordIn :: Integer -> Data -> TxInInfo
recordIn n record = case record of
  Constr _ (B scriptHash : _) -> refIn n [(decodePolicy, scriptHash, 1)] (inlineOf record)
  _ -> error "a record starts with its script hash"

records :: Ledger -> TestTree
records ledger =
  testGroup
    "script_decode_v1 records"
    [ probeWithInputs
        ledger
        "script_decode_records_v1.record_at_v1.mint"
        (plam $ \a refs -> precordAt refs (i 0 a) (b 1 a) (pconstrOf 1 []) (\record -> pconstrOf 0 [record]))
        [ at "a Decoded record" 0 [recordIn 0 (decoded hash28)] (some (decoded hash28))
        , at "a Refused record" 0 [recordIn 0 (refused hash28)] (some (refused hash28))
        , at "the second of three reference inputs" 1 [refIn 0 [] (inlineOf (I 5)), recordIn 1 (refused hash28), recordIn 2 (decoded other28)] (some (refused hash28))
        , at "the last of three reference inputs" 2 [refIn 0 [] (inlineOf (I 5)), recordIn 1 (refused hash28), recordIn 2 (decoded other28)] (some (decoded other28))
        , at
            "the record token among other tokens of the policy and of others"
            0
            [refIn 0 [(filled 28 0x01, "x", 5), (decodePolicy, "R" <> hash28, 1), (decodePolicy, hash28, 1), (decodePolicy, other28, 3), (otherPolicy, hash28, 1)] (inlineOf (decoded hash28))]
            (some (decoded hash28))
        , at "index -1 beside a record" (-1) [recordIn 0 (decoded hash28)] none
        , at "index -1 with no reference input" (-1) [] none
        , at "index -2^64 beside an output that holds no record" (-18_446_744_073_709_551_616) [refIn 0 [] NoOutputDatum] none
        , at "index 1 past one reference input" 1 [recordIn 0 (decoded hash28)] Fails
        , at "index 0 with no reference input" 0 [] Fails
        , at "index 2^64 past the reference inputs" 18_446_744_073_709_551_616 [recordIn 0 (decoded hash28)] Fails
        , at "a record without its token" 0 [refIn 0 [] (inlineOf (decoded hash28))] Fails
        , at "two of the record token" 0 [refIn 0 [(decodePolicy, hash28, 2)] (inlineOf (decoded hash28))] Fails
        , at "the token of another script hash" 0 [refIn 0 [(decodePolicy, other28, 1)] (inlineOf (decoded hash28))] Fails
        , at "the run token of the script hash" 0 [refIn 0 [(decodePolicy, "R" <> hash28, 1)] (inlineOf (decoded hash28))] Fails
        , at "the token name under another policy" 0 [refIn 0 [(otherPolicy, hash28, 1)] (inlineOf (decoded hash28))] Fails
        , RefCase "a record under its token, asked under another policy" [I 0, B otherPolicy] [recordIn 0 (decoded hash28)] Fails
        , at "a record by datum hash under its token" 0 [refIn 0 [(decodePolicy, hash28, 1)] (OutputDatumHash (DatumHash (toBuiltin (filled 32 0xdd))))] Fails
        , at "no datum under the token" 0 [refIn 0 [(decodePolicy, hash28, 1)] NoOutputDatum] Fails
        , at "a datum that is an integer" 0 [refIn 0 [(decodePolicy, hash28, 1)] (inlineOf (I 5))] Fails
        ]
    , run
        "script_decode_records_v1"
        "record_script_hash_v1"
        (plam $ \a -> bytesD (precordScriptHash (pat 0 a)))
        [("both constructors", withCost 2 [modelled recordHashM [record h] | record <- [decoded, refused], h <- [hash28, "", filled 64 0x01]])]
    , run
        "script_decode_records_v1"
        "item_record_class_v1"
        ( plam $ \a ->
            pconstr (pat 3 a) $ \option fields ->
              pcaseInt option [intD (pitemRecordClass (b 0 a) (i 1 a) (i 2 a) (pat 0 fields)), perror]
        )
        [
          ( "a record for the payload at each offset, under each tag"
          , withCost
              2
              [ modelled itemClassM [B item, I offset, I tag, Constr 0 [record (payloadHash item offset tag)]]
              | offset <- [3, 0, 1, toInteger (BS.length item) - 1, toInteger (BS.length item), toInteger (BS.length item) + 5, -1, -100]
              , tag <- [3, 128, 0, 255]
              , record <- [decoded, refused, \h -> Constr 1 [B h, I 3, I 17, I 0], \h -> Constr 1 [B h, I 3, I 0, I 0]]
              ]
          )
        ,
          ( "a record for another payload, tag or item"
          , [ modelled itemClassM [B item, I offset, I tag, Constr 0 [record recordedHash]]
            | (offset, tag, recordedHash) <-
                [ (3, 3, payloadHash item 3 128)
                , (3, 128, payloadHash item 3 3)
                , (3, 3, payloadHash item 2 3)
                , (3, 3, payloadHash item 4 3)
                , (3, 3, payloadHash (item <> "\x00") 3 3)
                , (3, 3, BS.take 27 (payloadHash item 3 3))
                , (3, 3, blake256 (BS.cons 3 (BS.drop 3 item)))
                , (3, 3, "")
                ]
            , record <- [decoded, refused]
            ]
          )
        ,
          ( "no record, and a tag that is no byte"
          , [ ProbeCase "None" [B item, I 3, I 3, Constr 1 []] Fails
            , modelled itemClassM [B item, I 3, I 256, Constr 0 [decoded (payloadHash item 3 0)]]
            , modelled itemClassM [B item, I 3, I (-1), Constr 0 [decoded (payloadHash item 3 255)]]
            ]
          )
        ]
    ]
  where
    at name index refs = RefCase name [I index, B decodePolicy] refs
    some record = Returns (Constr 0 [record])
    none = Returns (Constr 1 [])
    other28 = filled 28 0x2d
    item = "\x82\x03\x58\x40" <> filled 64 0x99

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "script proof kernel"
    [ scriptProof
    , inputEncoder
    , languageViews
    , records ledger
    ]
