module Validators.FaultProofs.CommittedFieldShape (tests) where

import Data.ByteString qualified as BS
import Data.List (elemIndex, findIndex)
import Data.Word (Word8)
import Kernels.NativeTxSupport (Source (..), arrayHeader, certDatum, certIn, encItem, fieldOf, fpH, split)
import Midgard.Env (Env (..), preprodTesting)
import Midgard.Scripts (compiled)
import Midgard.Validators.FaultProofs.CommittedFieldShape (committedFieldShapeStep01)
import PlutusLedgerApi.V3
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase)
import Testing.Capture (capturedCases)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort, evaluated, units)
import Testing.Tx
import Validators.FaultProofs.StepCases (Roles (..), bytes, cancelCases, continueCases, inline, none, ownRef, prover, purposeCases, refAt, roles, some, stepDatum, wallet)

-- Independent rule model, from committed-field-shape/rule.ak and canonical-decodability/rule.ak

data Walk = Verdict Integer | Items Integer Integer
  deriving stock (Eq, Show)

stoppedBase :: Integer
stoppedBase = 4_294_967_296

maxFieldBytes :: Integer
maxFieldBytes = 32_768

strides :: [Integer]
strides = [40, 40, 0, 30, 30, 0, 0, 103, 0]

sliced :: Integer -> Int -> BS.ByteString -> Integer
sliced offset n p
  | offset >= toInteger (BS.length p) = 0
  | otherwise = BS.foldl' (\acc b -> acc * 256 + toInteger b) 0 (BS.take n (BS.drop (fromInteger (max 0 offset)) p))

itemHead :: BS.ByteString -> Integer -> Integer
itemHead p offset
  | hd < 0x5800 = if hd >= 0x4000 then offset + hd `quot` 256 - 63 else atEnd
  | hd < 0x5900 = if hd < 0x5818 then stoppedBase + 7 else offset + hd - 0x57fe
  | hd < 0x5a00 = if wide < 0x590100 then (if wide < 0x10000 then stoppedBase + 8 else stoppedBase + 7) else offset + wide - 0x58fffd
  | otherwise = atEnd
  where
    total = toInteger (BS.length p)
    hd = sliced offset 2 p
    wide = sliced offset 3 p
    atEnd
      | offset + 1 == total =
          let tag = toInteger (BS.index p (fromInteger offset))
           in if tag < 64 then stoppedBase + 6 else if tag < 88 then offset + tag - 63 else if tag < 90 then stoppedBase + 8 else stoppedBase + 6
      | offset < total = stoppedBase + 6
      | offset == total = stoppedBase + 5
      | offset < stoppedBase = stoppedBase + 9
      | otherwise = offset

itemHeads :: BS.ByteString -> Integer -> Integer -> Integer
itemHeads p offset count
  | count >= 8 = continue (iterate (itemHead p) offset !! 8) 8
  | count == 0 = offset
  | otherwise = continue (itemHead p offset) 1
  where
    continue reached n = if reached > toInteger (BS.length p) then reached else itemHeads p reached (count - n)

stoppedVerdict :: Integer -> Integer
stoppedVerdict reached = if reached >= stoppedBase then reached - stoppedBase else 9

envelopeItemsBatch :: BS.ByteString -> Integer -> Integer -> Walk
envelopeItemsBatch p remaining offset
  | remaining > 1000 =
      let reached = itemHeads p offset 1000
       in if reached < total then Items (remaining - 1000) reached else if reached == total then Verdict 5 else Verdict (stoppedVerdict reached)
  | otherwise =
      let reached = itemHeads p offset remaining
       in if reached == total then Verdict 0 else if reached < total then Verdict 10 else Verdict (stoppedVerdict reached)
  where
    total = toInteger (BS.length p)

envelopeFirstBatch :: BS.ByteString -> Walk
envelopeFirstBatch p
  | total == 0 = Verdict 1
  | tag >= 128 && tag <= 151 = envelopeItemsBatch p (tag - 128) 1
  | tag == 152 = if total < 2 then Verdict 4 else if at 1 < 24 then Verdict 3 else envelopeItemsBatch p (at 1) 2
  | tag == 153 = if total < 3 then Verdict 4 else let count = at 1 * 256 + at 2 in if count <= 0xff then Verdict 3 else envelopeItemsBatch p count 3
  | otherwise = Verdict 2
  where
    total = toInteger (BS.length p)
    at = toInteger . BS.index p
    tag = at 0

minimalArrayHeader :: BS.ByteString -> Maybe (Integer, Integer)
minimalArrayHeader p
  | total == 0 = Nothing
  | tag >= 128 && tag <= 151 = Just (1, tag - 128)
  | tag == 152 = if total < 2 || at 1 < 24 then Nothing else Just (2, at 1)
  | tag == 153 = if total < 3 then Nothing else let count = at 1 * 256 + at 2 in if count <= 0xff then Nothing else Just (3, count)
  | otherwise = Nothing
  where
    total = toInteger (BS.length p)
    at = toInteger . BS.index p
    tag = at 0

shapeVerdictAfterWalk :: Integer -> BS.ByteString -> Integer -> Integer
shapeVerdictAfterWalk fieldIndex p envVerdict
  | envVerdict /= 0 = 1
  | otherwise = case minimalArrayHeader p of
      Nothing -> 1
      Just (headerLen, count)
        | total > maxFieldBytes -> 2
        | stride == 0 -> 0
        | headerLen + stride * count == total -> 0
        | otherwise -> 3
  where
    total = toInteger (BS.length p)
    stride = strides !! fromInteger fieldIndex

shapeWalk :: Integer -> BS.ByteString -> Walk -> Walk
shapeWalk fieldIndex p = \case
  Verdict v -> Verdict (shapeVerdictAfterWalk fieldIndex p v)
  items -> items

-- Bytes & parameters ----------------------------------------------------------

hash28 :: Word8 -> BS.ByteString
hash28 = bytes 28

blake :: BS.ByteString -> BS.ByteString
blake = fromBuiltin . Builtins.blake2b_256 . toBuiltin

serialise :: Data -> BS.ByteString
serialise = fromBuiltin . Builtins.serialiseData . dataToBuiltinData

step02Hash, hubHash, sqHash, ownScript :: BS.ByteString
step02Hash = hash28 0x52
hubHash = hash28 0x11
sqHash = hash28 0x22
ownScript = hash28 0x5c

threadCs :: CurrencySymbol
threadCs = roles.threadPolicy

stepParams :: CurrencySymbol -> [Data]
stepParams (CurrencySymbol thread) = [B step02Hash, B (fromBuiltin thread), B hubHash, B fpH]

cs :: BS.ByteString -> CurrencySymbol
cs = CurrencySymbol . toBuiltin

tn :: BS.ByteString -> TokenName
tn = TokenName . toBuiltin

scriptCredential :: BS.ByteString -> Credential
scriptCredential = ScriptCredential . ScriptHash . toBuiltin

scriptAddress :: BS.ByteString -> Address
scriptAddress h = Address (scriptCredential h) Nothing

phasCredential :: Credential
phasCredential = scriptCredential preprodTesting.phasValidatorHash

-- Leaf, block, thread ---------------------------------------------------------

h32 :: BS.ByteString -> BS.ByteString
h32 b = "\x58\x20" <> b

data Leaf = Leaf {leafId :: BS.ByteString, compact :: BS.ByteString, commitments :: Integer -> BS.ByteString}

leafOf :: [(Integer, BS.ByteString)] -> Word8 -> Leaf
leafOf fields code = Leaf (blake ("MidgardNativeTxBodyV1\x01" <> body)) ("\x84\x01" <> body <> h32 (blake (witnessOf commitment)) <> BS.singleton code) commitment
  where
    commitment i = maybe (bytes 32 (0x30 + fromInteger i)) blake (lookup i fields)
    body =
      "\x8c" <> foldMap (h32 . commitment) [0, 1, 2] <> "\x18\xc8\x20\x20" <> foldMap (h32 . commitment) [3, 4, 5] <> foldMap (h32 . bytes 32) [0x3a, 0x3b] <> "\x00"

witnessOf :: (Integer -> BS.ByteString) -> BS.ByteString
witnessOf commitment = "\x83" <> foldMap (h32 . commitment) [7, 6, 8]

sourceOf :: Leaf -> BS.ByteString
sourceOf l = serialise (Constr 0 [B l.leafId, Constr 0 [B l.compact, B (witnessOf l.commitments), B ("\x89" <> BS.replicate 9 0)]])

phasRoot, headerHash, threadName :: BS.ByteString
phasRoot = bytes 32 0x7a
headerHash = bytes 28 0x5a
threadName = BS.pack [0, 0, 0, 0x12] <> headerHash

t0 :: Integer
t0 = 1_700_000_000_000

header :: [Data]
header =
  replicate 4 r31
    <> [B (blake ("MidgardRootCountV1" <> serialise (Constr 2 []) <> phasRoot <> serialise (I 3)))]
    <> replicate 4 r31
    <> fmap I [1, 0, 3, 0, 1, 2, 0, t0 - 1000, t0, 7, 0, 44, 155_381, 0]
    <> [B (hash28 0x0a), B (hash28 0x0c), I 1]
  where
    r31 = B (bytes 32 0x31)

hubRef, blockRef, rawRef, certRef :: TxOutRef
hubRef = refAt 0x02 0
blockRef = refAt 0x03 0
rawRef = refAt 0x45 0
certRef = refAt 0x40 0

hubIn, blockIn :: TxInInfo
hubIn = TxInInfo hubRef (TxOut (scriptAddress hubHash) (value 2_000_000 [(cs hubHash, tn "MIDGARD_HUB_ORACLE", 1)]) (inline (Constr 0 fields)) Nothing)
  where
    misc = hash28 0x58
    fields = fmap B [misc, misc, misc, misc, sqHash, misc, misc, misc, misc, misc] <> replicate 11 (toData (scriptAddress misc)) <> [B misc, B misc, toData (scriptAddress misc)]
blockIn =
  TxInInfo blockRef $
    TxOut
      (scriptAddress sqHash)
      (value 2_000_000 [(cs sqHash, tn ("MBLC" <> headerHash), 1)])
      (inline (Constr 0 [Constr 1 [Constr 0 [Constr 0 header, I t0, B (bytes 32 0xdc), none, none]], none]))
      Nothing

rawIn :: TxOutRef -> Data -> TxInInfo
rawIn ref d = TxInInfo ref (TxOut wallet (adaValue 2_000_000) (inline d) Nothing)

token :: [(CurrencySymbol, TokenName, Integer)]
token = [(threadCs, tn threadName, 1)]

threadAt :: BS.ByteString -> Data -> TxOut
threadAt at d = TxOut (scriptAddress at) (value 5_000_000 token) (inline d) Nothing

walkState :: BS.ByteString -> Integer -> Integer -> Integer -> Data
walkState txId index remaining offset = Constr 0 [B txId, I index, I remaining, I offset]

verdictState :: BS.ByteString -> Integer -> Integer -> Data
verdictState txId index verdict = Constr 0 [B txId, I index, I verdict]

successor :: BS.ByteString -> Integer -> Walk -> TxOut
successor txId index = \case
  Verdict v -> threadAt step02Hash (stepDatum (some (verdictState txId index v)))
  Items remaining offset -> threadAt ownScript (stepDatum (some (walkState txId index remaining offset)))

-- Scenarios -------------------------------------------------------------------

proof :: Data
proof = List [Constr 0 [I 0, B (bytes 128 0x0b)]]

data Setup = Setup
  { leaf :: Leaf
  , claim :: Tx -> Data
  , carriageRefs :: [TxInInfo]
  , spent :: Data
  , next :: TxOut
  }

inlineC :: BS.ByteString -> Tx -> Data
inlineC b _ = Constr 0 [B b]

position :: Eq a => a -> [a] -> Integer
position x xs = maybe (error "not in the list") toInteger (elemIndex x xs)

refPosition :: Tx -> TxOutRef -> Integer
refPosition tx ref = position ref (txInInfoOutRef <$> txInfoReferenceInputs (txInfo tx))

rawC :: Tx -> Data
rawC tx = Constr 1 [I (refPosition tx rawRef)]

chunkRefs :: BS.ByteString -> [TxOutRef]
chunkRefs p = [refAt 0x45 n | (n, _) <- zip [1 ..] (split p)]

certifiedC :: BS.ByteString -> Tx -> Data
certifiedC p tx = Constr 2 [I (refPosition tx certRef), List (I . refPosition tx <$> chunkRefs p)]

certifiedRefs :: Leaf -> Integer -> BS.ByteString -> [TxInInfo]
certifiedRefs l index p = certIn 1 (certDatum (Source [(index, p)] Nothing l.leafId) index) : zipWith (\ref c -> rawIn ref (B c)) (chunkRefs p) (split p)

witnessSetOf :: Leaf -> Data
witnessSetOf l = Constr 0 (B . l.commitments <$> [7, 6, 8])

claimOf :: Leaf -> Integer -> (Tx -> Data) -> Tx -> Data
claimOf l index carriage tx
  | index < 6 = Constr 0 [I index, carriage tx]
  | otherwise = Constr 1 [I index, witnessSetOf l, carriage tx]

setup :: Integer -> BS.ByteString -> Setup
setup index p =
  Setup
    { leaf = l
    , claim = claimOf l index (inlineC p)
    , carriageRefs = []
    , spent = none
    , next = successor l.leafId index (shapeWalk index p (envelopeFirstBatch p))
    }
  where
    l = leafOf [(index, p)] 0

resumed :: Integer -> BS.ByteString -> Integer -> Integer -> Setup
resumed index p remaining offset =
  (setup index p)
    { spent = some (walkState l.leafId index remaining offset)
    , next = successor l.leafId index (shapeWalk index p (envelopeItemsBatch p remaining offset))
    }
  where
    l = leafOf [(index, p)] 0

txOf :: Setup -> Tx
txOf s =
  emptyTx
    { inputs = [TxInInfo ownRef (threadAt ownScript (stepDatum s.spent))]
    , referenceInputs = [hubIn, blockIn] <> s.carriageRefs
    , outputs = [s.next]
    , signatories = [prover]
    , withdrawals = [(phasCredential, 0)]
    , redeemers = [(Rewarding phasCredential, List [B phasRoot, B s.leaf.leafId, B (sourceOf s.leaf), proof])]
    }

inputIndexOf :: Tx -> Integer
inputIndexOf tx = position ownRef (txInInfoOutRef <$> txInfoInputs (txInfo tx))

outputIndexOf :: Address -> Tx -> Integer
outputIndexOf at tx = maybe 0 toInteger (findIndex (\o -> txOutAddress o == at) tx.outputs)

inclusionOf :: Setup -> ((Integer, Integer) -> (Integer, Integer)) -> Tx -> Data
inclusionOf s editIndexes tx =
  Constr
    0
    [ Constr
        0
        [ I i
        , I o
        , I (refPosition tx hubRef)
        , I (refPosition tx blockRef)
        , B s.leaf.leafId
        , B (sourceOf s.leaf)
        , B phasRoot
        , proof
        ]
    ]
  where
    (i, o) = editIndexes (inputIndexOf tx, outputIndexOf (txOutAddress s.next) tx)

redeemerOf :: Setup -> ((Integer, Integer) -> (Integer, Integer)) -> Tx -> Data
redeemerOf s editIndexes tx = Constr 1 [Constr 0 [inclusionOf s editIndexes tx, s.claim tx]]

raw :: String -> Expect -> Tx -> Data -> Case
raw label expect tx redeemer =
  Case
    { name = label
    , params = stepParams threadCs
    , scriptContext = spendingContext tx {redeemers = (Spending ownRef, redeemer) : tx.redeemers} ownRef
    , expect
    }

on :: String -> Expect -> Setup -> Case
on label expect s = let tx = txOf s in raw ("continue: " <> label) expect tx (redeemerOf s id tx)

redeemed :: String -> Expect -> Setup -> (Tx -> Data) -> Case
redeemed label expect s mk = let tx = txOf s in raw ("continue: " <> label) expect tx (mk tx)

-- Preimage fixtures -----------------------------------------------------------

-- | @N@ identical empty byte-string items (@40@) behind a minimal array header.
empties :: Int -> BS.ByteString
empties n = BS.replicate n 0x40

oneByteItems :: Int -> BS.ByteString
oneByteItems n = arrayHeader n <> empties n

-- | An envelope of @n@ items, each of payload length @payloadLen@.
itemsOf :: Int -> Int -> BS.ByteString
itemsOf n payloadLen = fieldOf (replicate n (bytes payloadLen 0xaa))

-- | A §5.1 envelope of exact total byte length @total@ (>= 5) carrying one item.
singleItemOfTotal :: Int -> BS.ByteString
singleItemOfTotal total
  | payloadLen <= 23 = "\x81" <> encItem (bytes payloadLen 0xaa)
  | payloadLen <= 255 = "\x81" <> encItem (bytes (total - 3) 0xaa)
  | otherwise = "\x81" <> encItem (bytes (total - 4) 0xaa)
  where
    payloadLen = total - 2

wrongStrideBody :: BS.ByteString
wrongStrideBody = itemsOf 1 37 -- 39 bytes vs stride 40

base :: Setup
base = setup 0 wrongStrideBody

-- Cases -----------------------------------------------------------------------

fabricated :: Walk -> Walk
fabricated = \case
  Verdict 0 -> Verdict 3
  Verdict 1 -> Verdict 3
  Verdict 2 -> Verdict 3
  Verdict 3 -> Verdict 0
  Verdict _ -> Verdict 0
  Items _ _ -> Verdict 3

-- | Shape verdicts across all 9 slots, boundary lengths, strides and non-envelopes.
shapeCases :: [Case]
shapeCases =
  concat
    [ [ on (label <> " -> " <> show w) Accept s
      , on (label <> " written as " <> show (fabricated w)) Reject s {next = successor s.leaf.leafId idx (fabricated w)}
      ]
    | (label, idx, p) <- vectors
    , let s = setup idx p
          w = shapeWalk idx p (envelopeFirstBatch p)
    ]
    <> [ -- Reject the raw envelope verdict (e.g. 10 trailing bytes) in place of shape verdict 1.
         let s = setup 0 "\x80\x00"
          in on "raw envelope verdict 10 refused in place of shape verdict 1" Reject s {next = successor s.leaf.leafId 0 (Verdict 10)}
       , -- Oversize + wrong stride at field 0 must yield 2 (byte bound), not 3 (wrong stride).
         let p = singleItemOfTotal (fromInteger maxFieldBytes + 1)
             s = setup 0 p
          in on "oversize fixed-stride field refused as wrong_stride (3)" Reject s {next = successor s.leaf.leafId 0 (Verdict 3)}
       ]
  where
    vectors :: [(String, Integer, BS.ByteString)]
    vectors =
      [ -- All 5 fixed-stride slots: right stride (0), wrong stride (3), empty (0).
        ("field 0 (spend inputs): right stride 40", 0, itemsOf 2 38)
      , ("field 0: wrong stride 39", 0, itemsOf 1 37)
      , ("field 0: wrong stride 41", 0, itemsOf 1 39)
      , ("field 0: empty array admissible", 0, "\x80")
      , ("field 0: 24 right-stride items (98 18)", 0, itemsOf 24 38)
      , ("field 0: 24 wrong-stride items (98 18)", 0, itemsOf 24 37)
      , ("field 0: 256 right-stride items (99 01 00)", 0, itemsOf 256 38)
      , ("field 0: 256 wrong-stride items (99 01 00)", 0, itemsOf 256 37)
      , ("field 0: two items of lengths summing to 80 are stride-admissible", 0, fieldOf [bytes 37 0xaa, bytes 39 0xbb])
      , ("field 1 (ref inputs): right stride 40", 1, itemsOf 3 38)
      , ("field 1: wrong stride", 1, itemsOf 1 1)
      , ("field 3 (observers): right stride 30", 3, itemsOf 2 28)
      , ("field 3: wrong stride 29", 3, itemsOf 2 27)
      , ("field 4 (signers): right stride 30", 4, itemsOf 1 28)
      , ("field 4: wrong stride 31", 4, itemsOf 1 29)
      , ("field 7 (addr wits): right stride 103", 7, itemsOf 2 101)
      , ("field 7 (addr wits): wrong stride 102", 7, itemsOf 2 100)
      , -- All 4 walk-derived slots: admissible for any grammatical envelope.
        ("field 2 (outputs): arbitrary item width admissible", 2, itemsOf 2 5)
      , ("field 5 (mint): arbitrary item width admissible", 5, itemsOf 3 17)
      , ("field 6 (script wits): arbitrary item width admissible", 6, itemsOf 1 9)
      , ("field 8 (redeemer wits): arbitrary item width admissible", 8, itemsOf 2 12)
      , -- Byte bound boundary: 32768 vs 32769 bytes.
        ("field 2: exactly 32768 bytes admissible", 2, singleItemOfTotal (fromInteger maxFieldBytes))
      , ("field 2: 32769 bytes -> field_byte_bound (2)", 2, singleItemOfTotal (fromInteger maxFieldBytes + 1))
      , ("field 0: exactly 32768 bytes (wrong stride -> 3)", 0, singleItemOfTotal (fromInteger maxFieldBytes))
      , ("field 0: 32769 bytes (oversize beats wrong stride -> 2)", 0, singleItemOfTotal (fromInteger maxFieldBytes + 1))
      , ("field 7: 32769 bytes witness slot -> field_byte_bound (2)", 7, singleItemOfTotal (fromInteger maxFieldBytes + 1))
      , -- Non-envelopes deferred as code 1 (never convicted, even when oversize).
        ("field 0: empty bytes -> not_an_envelope (1)", 0, "")
      , ("field 0: non-array head 00 -> not_an_envelope (1)", 0, "\x00")
      , ("field 0: non-minimal array head 98 17 -> not_an_envelope (1)", 0, "\x98\x17" <> empties 23)
      , ("field 0: truncated array head 98 -> not_an_envelope (1)", 0, "\x98")
      , ("field 0: missing item -> not_an_envelope (1)", 0, "\x82\x40")
      , ("field 0: bad item head -> not_an_envelope (1)", 0, "\x81\x00")
      , ("field 0: non-minimal item head -> not_an_envelope (1)", 0, "\x81\x58\x00")
      , ("field 0: truncated item head -> not_an_envelope (1)", 0, "\x81\x58")
      , ("field 0: truncated item payload -> not_an_envelope (1)", 0, "\x81\x42\xaa")
      , ("field 0: trailing bytes -> not_an_envelope (1)", 0, "\x80\x00")
      , ("field 2: 32769 bytes with trailing byte -> not_an_envelope (1)", 2, singleItemOfTotal (fromInteger maxFieldBytes) <> "\x00")
      ]

-- | Multi-batch walks and resumes (across 1000-item batches).
walkCases :: [Case]
walkCases =
  concat
    [ [ on ("walk first: " <> label <> " -> " <> show w) Accept s
      , on ("walk first: " <> label <> " fabricated") Reject s {next = successor s.leaf.leafId idx (fabricated w)}
      ]
    | (label, idx, p) <-
        [ ("999 items at field 0 (wrong stride)", 0, oneByteItems 999)
        , ("1000 items at field 0 (wrong stride)", 0, oneByteItems 1000)
        , ("1000 items at field 2 (admissible)", 2, oneByteItems 1000)
        , ("1001 items at field 0 (continues)", 0, oneByteItems 1001)
        , ("1001 items at field 7 witness (continues)", 7, oneByteItems 1001)
        , ("2001 items at field 2 (continues)", 2, oneByteItems 2001)
        , ("1001 declared, 1000 present (ends at once -> 1)", 0, arrayHeader 1001 <> empties 1000)
        ]
    , let s = setup idx p
          w = shapeWalk idx p (envelopeFirstBatch p)
    ]
    <> concat
      [ [ on ("walk resume: " <> label <> " -> " <> show w) Accept s
        , on ("walk resume: " <> label <> " fabricated") Reject s {next = successor s.leaf.leafId idx (fabricated w)}
        ]
      | (label, idx, p, rem', off) <-
          [ ("last item of 1001 at field 0 -> wrong_stride (3)", 0, oneByteItems 1001, 1, 1003)
          , ("last item of 1001 at field 2 -> admissible (0)", 2, oneByteItems 1001, 1, 1003)
          , ("last item of 1001 at field 7 witness -> wrong_stride (3)", 7, oneByteItems 1001, 1, 1003)
          , ("second 1000 of 2001 -> continues", 2, oneByteItems 2001, 1001, 1003)
          , ("trailing byte after resume -> not_an_envelope (1)", 0, oneByteItems 1001 <> "\x40", 1, 1003)
          , ("bad item in resumed batch -> not_an_envelope (1)", 0, arrayHeader 1001 <> empties 1000 <> "\x00", 1, 1003)
          , ("exact 32768-byte max item count (32765 items) last batch at field 0 -> 3", 0, oneByteItems 32765, 765, 32003)
          , ("exact 32768-byte max item count (32765 items) last batch at field 2 -> 0", 2, oneByteItems 32765, 765, 32003)
          , ("32769-byte oversize (32766 items) last batch at field 2 -> 2", 2, oneByteItems 32766, 766, 32003)
          , ("32769-byte oversize (32766 items) last batch at field 0 -> 2", 0, oneByteItems 32766, 766, 32003)
          , -- Unreachable resumed cursors where envelope_items_batch returns 0 on a non-envelope preimage:
            -- minimal_array_header_v1 returns None -> shape verdict 1 in both builds.
            ("resumed (0, 0) on empty preimage -> 1", 0, "", 0, 0)
          , ("resumed (0, 2) on non-minimal 98 17 -> 1", 0, "\x98\x17", 0, 2)
          , ("resumed (0, 3) on non-minimal 99 00 ff -> 1", 0, "\x99\x00\xff", 0, 3)
          , ("resumed at cursor 2^63 - 1 -> 1", 0, wrongStrideBody, 1, 2 ^ (63 :: Int) - 1)
          ]
      , let s = resumed idx p rem' off
            w = shapeWalk idx p (envelopeItemsBatch p rem' off)
      ]
    <> [ let s = resumed 0 wrongStrideBody 1 (2 ^ (63 :: Int))
          in on
              "resumed at cursor 2^63"
              (ProvenRedundant "S5: a step's spent state was written under the thread token, and no batch writes an offset outside the preimage")
              s {next = successor s.leaf.leafId 0 (Verdict 1)}
       , -- Mismatched resume state and wrong successor script.
         let s = resumed 0 (oneByteItems 1001) 1 1003
          in on "resume naming another tx" Reject s {spent = some (walkState (bytes 32 0xee) 0 1 1003)}
       , let s = resumed 0 (oneByteItems 1001) 1 1003
          in on "resume naming another field" Reject s {spent = some (walkState s.leaf.leafId 1 1 1003)}
       , let s = setup 0 (oneByteItems 1001)
          in on "cursor sent to step 2" Reject s {next = threadAt step02Hash (stepDatum (some (walkState s.leaf.leafId 0 1 1003)))}
       , let s = base
          in on "verdict kept at step 1" Reject s {next = threadAt ownScript (stepDatum (some (verdictState s.leaf.leafId 0 3)))}
       , let s = setup 0 (oneByteItems 1001)
          in on "forged remaining in cursor" Reject s {next = successor s.leaf.leafId 0 (Items 2 1003)}
       , let s = setup 0 (oneByteItems 1001)
          in on "forged offset in cursor" Reject s {next = successor s.leaf.leafId 0 (Items 1 1004)}
       ]

-- | Carriage tiers, claim half bounds, leaf checks and written state shape.
carriageAndChecks :: [Case]
carriageAndChecks =
  [ -- Tier 2 (RawUtxo) and Tier 3 (Certified, > 15148 and <= 32768 bytes).
    on "raw UTxO carriage" Accept base {claim = claimOf base.leaf 0 rawC, carriageRefs = [rawIn rawRef (B wrongStrideBody)]}
  , on "raw UTxO carrying another preimage" Reject base {claim = claimOf base.leaf 0 rawC, carriageRefs = [rawIn rawRef (B "\x80")]}
  , let big = singleItemOfTotal 20_000
        s = setup 0 big
     in on "certified carriage (2 chunks, 20000 bytes -> wrong_stride 3)" Accept s {claim = claimOf s.leaf 0 (certifiedC big), carriageRefs = certifiedRefs s.leaf 0 big}
  , -- Claim half bounds and uncommitted bytes.
    let w = setup 7 (itemsOf 1 100)
     in on "body claim at witness field 7" Reject w {claim = \tx -> Constr 0 [I 7, inlineC (itemsOf 1 100) tx]}
  , on "witness claim at body field 0" Reject base {claim = \tx -> Constr 1 [I 0, witnessSetOf base.leaf, inlineC wrongStrideBody tx]}
  , let w = setup 7 (itemsOf 1 100)
     in on "witness claim with wrong witness set" Reject w {claim = \tx -> Constr 1 [I 7, Constr 0 (replicate 3 (B (bytes 32 0xee))), inlineC (itemsOf 1 100) tx]}
  , on "uncommitted preimage" Reject base {claim = claimOf base.leaf 0 (inlineC "\x80")}
  , -- Leaf validity code 1 refused.
    let bad = leafOf [(0, wrongStrideBody)] 1
     in on "leaf with validity code 1" Reject base {leaf = bad, next = successor bad.leafId 0 (Verdict 3)}
  , -- Written state shape checks.
    on "written state under constructor 1" Reject base {next = threadAt step02Hash (stepDatum (some (Constr 1 [B base.leaf.leafId, I 0, I 3])))}
  , on "written state with fourth field" Reject base {next = threadAt step02Hash (stepDatum (some (Constr 0 [B base.leaf.leafId, I 0, I 3, I 9])))}
  , on "written state missing verdict" Reject base {next = threadAt step02Hash (stepDatum (some (Constr 0 [B base.leaf.leafId, I 0])))}
  , on "written state with bytes verdict" Reject base {next = threadAt step02Hash (stepDatum (some (Constr 0 [B base.leaf.leafId, I 0, B "\x03"])))}
  , on "written state naming another field" Reject base {next = threadAt step02Hash (stepDatum (some (verdictState base.leaf.leafId 1 3)))}
  , on "written state naming another tx" Reject base {next = threadAt step02Hash (stepDatum (some (verdictState (bytes 32 0xee) 0 3)))}
  ]

skeleton :: [Case]
skeleton =
  continueCases "verdict" (stepParams threadCs) threadCs threadName (txOf base) (redeemerOf base)
    <> [c | c <- continueCases "walk" (stepParams threadCs) threadCs threadName (txOf walking) (redeemerOf walking), c.name /= "walk: the output is at this step's script"]
  where
    walking = setup 0 (oneByteItems 1001)

shapes :: [Case]
shapes =
  [ redeemed
      "Args has a third field"
      (ShapeOnly "the inclusion and the claim are read and checked as before; the third field is not read and reaches no output")
      base
      (\tx -> Constr 1 [Constr 0 [inclusionOf base id tx, base.claim tx, I 9]])
  , redeemed
      "Args under constructor 1"
      (ShapeOnly "a one-constructor record has no arm to select; its two fields are read and checked as before")
      base
      (\tx -> Constr 1 [Constr 1 [inclusionOf base id tx, base.claim tx]])
  , on
      "a body claim with a third field"
      (ShapeOnly "the index and the carriage are read and checked as before; the third field is not read")
      base {claim = \tx -> Constr 0 [I 0, inlineC wrongStrideBody tx, I 9]}
  , on
      "a witness claim with a fourth field"
      (ShapeOnly "the index, the witness set and the carriage are read and checked as before; the fourth field is not read")
      witness {claim = \tx -> Constr 1 [I 7, witnessSetOf witness.leaf, inlineC (itemsOf 1 100) tx, I 9]}
  ]
  where
    witness = setup 7 (itemsOf 1 100)

cancels :: [Case]
cancels = cancelCases stepParams threadName (some (walkState (bytes 32 0x70) 0 1 1003))

negativeCursor :: TestTree
negativeCursor =
  testCase "a resumed cursor below zero: the Plutarch validator refuses" $ do
    let s = resumed 0 wrongStrideBody 1 (-1)
        tx = txOf s
        ctx = spendingContext tx {redeemers = (Spending ownRef, redeemerOf s id tx) : tx.redeemers} ownRef
        accepts script = fst (evaluated script (stepParams threadCs <> [toData ctx])) /= Nothing
    assertBool "the port refuses" (not (accepts (compiled (committedFieldShapeStep01 preprodTesting))))

oversizedCertifiedTests :: TestTree
oversizedCertifiedTests =
  testGroup
    "Phase 6 Item 5b: Tier-3 certified > 32,768 B -> Verdict 2 (field_byte_bound)"
    [ testCase "field 2 (outputs): 32,769 B certified (3 chunks) -> Verdict 2 under L1 caps" $
        assertStepAccept (certSetup 2 env32769)
    , testCase "field 0 (spend inputs): 32,769 B certified (3 chunks) -> Verdict 2 beats wrong stride" $
        assertStepAccept (certSetup 0 env32769)
    , testCase "field 6 (script witnesses): 32,769 B certified (3 chunks) -> Verdict 2 under L1 caps" $
        assertStepAccept (certSetup 6 env32769)
    , testCase "field 2 (outputs): 45,444 B certified (3 full chunks) -> Verdict 2 under L1 caps" $
        assertStepAccept (certSetup 2 env45444)
    , testCase "field 2 (outputs): 32,768 B certified (3 chunks, 32,765 1-byte items, 1,000-item batch) under L1 caps" $
        assertStepAccept (certWalkSetup 2 (oneByteItems 32_765))
    , testCase "field 2 (outputs): 32,769 B certified (3 chunks, 32,766 1-byte items, 1,000-item batch) under L1 caps" $
        assertStepAccept (certWalkSetup 2 (oneByteItems 32_766))
    , testCase "field 2 (outputs): 32,769 B certified (3 chunks, 32,766 1-byte items, final 766-item batch -> Verdict 2) under L1 caps" $
        assertStepAccept (certResumedSetup 2 (oneByteItems 32_766) 766 32_003)
    , testCase "field 2: fabricated Verdict 0 on 32,769 B certified rejected" $ do
        let s = certSetup 2 env32769
            sBad = s {next = successor s.leaf.leafId 2 (Verdict 0)}
        assertStepReject sBad
    ]
  where
    script = compiled (committedFieldShapeStep01 preprodTesting)
    env32769 = singleItemOfTotal 32_769
    env45444 = singleItemOfTotal 45_444
    certWalkSetup idx p =
      let s = setup idx p
       in s
            { claim = claimOf s.leaf idx (certifiedC p)
            , carriageRefs = certifiedRefs s.leaf idx p
            }
    certResumedSetup idx p rem' off =
      let s = resumed idx p rem' off
       in s
            { claim = claimOf s.leaf idx (certifiedC p)
            , carriageRefs = certifiedRefs s.leaf idx p
            }
    certSetup idx p =
      let s = setup idx p
       in s
            { claim = claimOf s.leaf idx (certifiedC p)
            , carriageRefs = certifiedRefs s.leaf idx p
            , next = successor s.leaf.leafId idx (Verdict 2)
            }
    assertStepAccept s = do
      let tx = txOf s
          red = redeemerOf s id tx
          ctx = spendingContext tx {redeemers = (Spending ownRef, red) : tx.redeemers} ownRef
      case evaluated script (stepParams threadCs <> [toData ctx]) of
        (Just _, ExBudget cpu mem) -> do
          assertBool ("CPU " <> show (units cpu) <> " exceeds L1 10B cap") (units cpu < 10_000_000_000)
          assertBool ("MEM " <> show (units mem) <> " exceeds L1 14M cap") (units mem < 14_000_000)
          assertBool "redeemer fits well under 16 KB L1 tx cap" (BS.length (serialise red) < 4_000)
        (Nothing, _) -> assertFailure "expected committed_field_shape/step_01 to accept Tier-3 > 32,768 B envelope"
    assertStepReject s = do
      let tx = txOf s
          red = redeemerOf s id tx
          ctx = spendingContext tx {redeemers = (Spending ownRef, red) : tx.redeemers} ownRef
      case evaluated script (stepParams threadCs <> [toData ctx]) of
        (Nothing, _) -> pure ()
        (Just _, _) -> assertFailure "expected committed_field_shape/step_01 to reject fabricated verdict"

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "committed-field-shape step 1"
    [ differentialPort
        ledger
        "fraud_proofs/committed_field_shape/step_01.main.spend"
        (cancels <> capturedCases "fraud_proofs/committed_field_shape/step_01.main.spend" <> shapeCases <> walkCases <> carriageAndChecks <> skeleton <> shapes)
    , differentialPort ledger "fraud_proofs/committed_field_shape/step_01.main.else" (purposeCases (stepParams threadCs))
    , negativeCursor
    , oversizedCertifiedTests
    ]
