{- | What the two walk-based step-1 suites (canonical decodability and
committed field shape) share: a model of the envelope walk, and the leaf,
block, hub and thread builders.
-}
module Validators.FaultProofs.FieldWalkFixture (
  -- * The walk, by the Aiken source
  Walk (..),
  stoppedBase,
  itemsBatch,
  firstBatch,

  -- * Scripts
  step02Hash,
  hubHash,
  ownScript,

  -- * Leaf and block
  Leaf (..),
  leafOf,
  sourceOf,
  phasRoot,
  headerHash,
  t0,
  hubRef,
  blockRef,
  rawRef,
  certRef,
  hubIn,
  blockInOf,
  rawIn,

  -- * Thread
  threadAtNamed,
  walkState,
  verdictState,
  successorNamed,
) where

import Data.ByteString qualified as BS
import Data.Word (Word8)
import Kernels.NativeTxSupport (blake)
import PlutusLedgerApi.V3
import Testing.Tx
import Validators.FaultProofs.StepCases (Roles (..), bytes, none, refAt, roles, some, stepDatum, wallet)
import Validators.FaultProofs.SubjectFixture (cs, h32, hash28, scriptAddress, serialise, tn)

-- The rule, by the Aiken source ---------------------------------------------------
--
-- `rule.ak` line by line, with its two-byte reads through a clamping slice.
-- The port reads single bytes behind bounds, so this is not its formulation.

data Walk = Verdict Integer | Items Integer Integer
  deriving stock (Eq, Show)

stoppedBase :: Integer
stoppedBase = 4_294_967_296

-- | @bytearray_to_integer(True, slice_bytearray(offset, n, bytes))@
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

itemsBatch :: BS.ByteString -> Integer -> Integer -> Walk
itemsBatch p remaining offset
  | remaining > 1000 =
      let reached = itemHeads p offset 1000
       in if reached < total then Items (remaining - 1000) reached else if reached == total then Verdict 5 else Verdict (stoppedVerdict reached)
  | otherwise =
      let reached = itemHeads p offset remaining
       in if reached == total then Verdict 0 else if reached < total then Verdict 10 else Verdict (stoppedVerdict reached)
  where
    total = toInteger (BS.length p)

firstBatch :: BS.ByteString -> Walk
firstBatch p
  | total == 0 = Verdict 1
  | tag >= 128 && tag <= 151 = itemsBatch p (tag - 128) 1
  | tag == 152 = if total < 2 then Verdict 4 else if at 1 < 24 then Verdict 3 else itemsBatch p (at 1) 2
  | tag == 153 = if total < 3 then Verdict 4 else let count = at 1 * 256 + at 2 in if count <= 0xff then Verdict 3 else itemsBatch p count 3
  | otherwise = Verdict 2
  where
    total = toInteger (BS.length p)
    at = toInteger . BS.index p
    tag = at 0

-- Scripts ---------------------------------------------------------------------

step02Hash, hubHash, sqHash, ownScript :: BS.ByteString
step02Hash = hash28 0x52
hubHash = hash28 0x11
sqHash = hash28 0x22
ownScript = hash28 0x5c

-- Leaf and block ---------------------------------------------------------------

{- | A leaf by the preimages its fields commit to (a field not named commits
to bytes that are no preimage's hash) and its validity code.
-}
data Leaf = Leaf {leafId :: BS.ByteString, compact :: BS.ByteString, commitments :: Integer -> BS.ByteString}

leafOf :: [(Integer, BS.ByteString)] -> Word8 -> Leaf
leafOf fields code = Leaf (blake ("MidgardNativeTxBodyV1\x01" <> body)) ("\x84\x01" <> body <> h32 (blake (witnessOf commitment)) <> BS.singleton code) commitment
  where
    commitment i = maybe (bytes 32 (0x30 + fromInteger i)) blake (lookup i fields)
    body =
      "\x8c" <> foldMap (h32 . commitment) [0, 1, 2] <> "\x18\xc8\x20\x20" <> foldMap (h32 . commitment) [3, 4, 5] <> foldMap (h32 . bytes 32) [0x3a, 0x3b] <> "\x00"

-- | The witness set's encoding: address (field 7), script (6) and redeemer (8) witnesses.
witnessOf :: (Integer -> BS.ByteString) -> BS.ByteString
witnessOf commitment = "\x83" <> foldMap (h32 . commitment) [7, 6, 8]

-- | The leaf value: the canonical CBOR of `L2TransactionSourceV1`.
sourceOf :: Leaf -> BS.ByteString
sourceOf l = serialise (Constr 0 [B l.leafId, Constr 0 [B l.compact, B (witnessOf l.commitments), B ("\x89" <> BS.replicate 9 0)]])

phasRoot, headerHash :: BS.ByteString
phasRoot = bytes 32 0x7a
headerHash = bytes 28 0x5a

t0 :: Integer
t0 = 1_700_000_000_000

hubRef, blockRef, rawRef, certRef :: TxOutRef
hubRef = refAt 0x02 0
blockRef = refAt 0x03 0
rawRef = refAt 0x45 0
certRef = refAt 0x40 0

hubIn :: TxInInfo
hubIn = TxInInfo hubRef (TxOut (scriptAddress hubHash) (value 2_000_000 [(cs hubHash, tn "MIDGARD_HUB_ORACLE", 1)]) (inline (Constr 0 fields)) Nothing)
  where
    misc = hash28 0x58
    fields = fmap B [misc, misc, misc, misc, sqHash, misc, misc, misc, misc, misc] <> replicate 11 (toData (scriptAddress misc)) <> [B misc, B misc, toData (scriptAddress misc)]

-- | The disputed block over a suite's own HeaderV1 fields.
blockInOf :: [Data] -> TxInInfo
blockInOf header =
  TxInInfo blockRef $
    TxOut
      (scriptAddress sqHash)
      (value 2_000_000 [(cs sqHash, tn ("MBLC" <> headerHash), 1)])
      (inline (Constr 0 [Constr 1 [Constr 0 [Constr 0 header, I t0, B (bytes 32 0xdc), none, none]], none]))
      Nothing

-- | A carriage UTxO: bytes inline at a key address.
rawIn :: TxOutRef -> Data -> TxInInfo
rawIn ref d = TxInInfo ref (TxOut wallet (adaValue 2_000_000) (inline d) Nothing)

-- The thread --------------------------------------------------------------------

threadToken :: BS.ByteString -> [(CurrencySymbol, TokenName, Integer)]
threadToken name = [(roles.threadPolicy, tn name, 1)]

threadAtNamed :: BS.ByteString -> BS.ByteString -> Data -> TxOut
threadAtNamed name at d = TxOut (scriptAddress at) (value 5_000_000 (threadToken name)) (inline d) Nothing

-- | @WalkState { bad_tx_id, field_index, remaining, offset }@
walkState :: BS.ByteString -> Integer -> Integer -> Integer -> Data
walkState txId index remaining offset = Constr 0 [B txId, I index, I remaining, I offset]

-- | Step 2's @State { bad_tx_id, field_index, verdict }@
verdictState :: BS.ByteString -> Integer -> Integer -> Data
verdictState txId index verdict = Constr 0 [B txId, I index, I verdict]

-- | The successor a walk result asks for: this script again, or step 2.
successorNamed :: BS.ByteString -> BS.ByteString -> Integer -> Walk -> TxOut
successorNamed name txId index = \case
  Verdict v -> threadAtNamed name step02Hash (stepDatum (some (verdictState txId index v)))
  Items remaining offset -> threadAtNamed name ownScript (stepDatum (some (walkState txId index remaining offset)))
