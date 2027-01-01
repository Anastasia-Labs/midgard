module Validators.FaultProofs.CommittedFieldShape (tests) where

import Data.ByteString qualified as BS
import Data.List (elemIndex, findIndex)
import Kernels.NativeTxSupport (Source (..), arrayHeader, blake, certDatum, certIn, encItem, fieldOf, fpH, split)
import Midgard.Env (Env (..), preprodTesting)
import Midgard.Scripts (compiled)
import Midgard.Validators.FaultProofs.CommittedFieldShape (committedFieldShapeStep01)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase)
import Testing.Differential (Case (..), Expect (..), differentialPort, evaluated, units)
import Testing.Tx
import Validators.FaultProofs.FieldWalkFixture (Leaf (..), Walk (..), blockInOf, blockRef, certRef, firstBatch, headerHash, hubHash, hubIn, hubRef, itemsBatch, leafOf, ownScript, phasRoot, rawIn, rawRef, sourceOf, step02Hash, successorNamed, t0, threadAtNamed, verdictState, walkState)
import Validators.FaultProofs.StepCases (Roles (..), bytes, cancelCases, continueCases, none, ownRef, prover, purposeCases, refAt, roles, some, stepDatum)
import Validators.FaultProofs.SubjectFixture (hash28, serialise)

-- Independent rule model, from committed-field-shape/rule.ak and canonical-decodability/rule.ak

maxFieldBytes :: Integer
maxFieldBytes = 32_768

strides :: [Integer]
strides = [40, 40, 0, 30, 30, 0, 0, 103, 0]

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

-- Parameters and scripts ------------------------------------------------------

threadCs :: CurrencySymbol
threadCs = roles.threadPolicy

stepParams :: CurrencySymbol -> [Data]
stepParams (CurrencySymbol thread) = [B step02Hash, B (fromBuiltin thread), B hubHash, B fpH]

scriptCredential :: BS.ByteString -> Credential
scriptCredential = ScriptCredential . ScriptHash . toBuiltin

phasCredential :: Credential
phasCredential = scriptCredential preprodTesting.phasValidatorHash

-- Thread ----------------------------------------------------------------------

-- | This family's category id, then the disputed header's hash.
threadName :: BS.ByteString
threadName = BS.pack [0, 0, 0, 0x12] <> headerHash

header :: [Data]
header =
  replicate 4 r31
    <> [B (blake ("MidgardRootCountV1" <> serialise (Constr 2 []) <> phasRoot <> serialise (I 3)))]
    <> replicate 3 r31
    <> fmap I [1, 0, 3, 0, t0 - 1000, t0, 0]
    <> [B (hash28 0x0a), B (hash28 0x0c)]
  where
    r31 = B (bytes 32 0x31)

threadAt :: BS.ByteString -> Data -> TxOut
threadAt = threadAtNamed threadName

successor :: BS.ByteString -> Integer -> Walk -> TxOut
successor = successorNamed threadName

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
    , next = successor l.leafId index (shapeWalk index p (firstBatch p))
    }
  where
    l = leafOf [(index, p)] 0

resumed :: Integer -> BS.ByteString -> Integer -> Integer -> Setup
resumed index p remaining offset =
  (setup index p)
    { spent = some (walkState l.leafId index remaining offset)
    , next = successor l.leafId index (shapeWalk index p (itemsBatch p remaining offset))
    }
  where
    l = leafOf [(index, p)] 0

txOf :: Setup -> Tx
txOf s =
  emptyTx
    { inputs = [TxInInfo ownRef (threadAt ownScript (stepDatum s.spent))]
    , referenceInputs = [hubIn, blockInOf header] <> s.carriageRefs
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
          w = shapeWalk idx p (firstBatch p)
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
          w = shapeWalk idx p (firstBatch p)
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
            w = shapeWalk idx p (itemsBatch p rem' off)
      ]
    <> [ -- Mismatched resume state and wrong successor script.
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
    [ testCase "field 0 (spend inputs): 32,769 B certified (3 chunks) -> Verdict 2 beats wrong stride" $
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
    certify idx p s = s {claim = claimOf s.leaf idx (certifiedC p), carriageRefs = certifiedRefs s.leaf idx p}
    certWalkSetup idx p = certify idx p (setup idx p)
    certResumedSetup idx p rem' off = certify idx p (resumed idx p rem' off)
    certSetup idx p =
      let s = certWalkSetup idx p
       in s {next = successor s.leaf.leafId idx (Verdict 2)}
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

tests :: TestTree
tests =
  testGroup
    "committed-field-shape step 1"
    [ differentialPort
        "fraud_proofs/committed_field_shape/step_01.main.spend"
        (cancels <> shapeCases <> walkCases <> carriageAndChecks <> skeleton)
    , differentialPort "fraud_proofs/committed_field_shape/step_01.main.else" (purposeCases (stepParams threadCs))
    , negativeCursor
    , oversizedCertifiedTests
    ]
