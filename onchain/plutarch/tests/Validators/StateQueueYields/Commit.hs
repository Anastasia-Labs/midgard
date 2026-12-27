{- | Cases for @state_queue_yields.commit.withdraw@, mirroring the fixtures of
@onchain/aiken/validators/state-queue-commit.test.ak@.

Shared layout: inputs @[anchor]@; reference inputs @[0] commit yield
script, [1] scheduler, [2] Idle correction lock, [3] active-operator node@;
outputs @[0] continued anchor, [1..] new blocks@; withdrawals of the DA
verifier and of the commit yield; redeemers for the state-queue mint, the
anchor spend and both withdrawals.
-}
module Validators.StateQueueYields.Commit (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.Word (Word8)
import Midgard.Env (compiled, mainnet)
import Midgard.Validators.StateQueueYields.Commit (stateQueueYieldsCommit)
import PlutusLedgerApi.V3
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differential, differentialPort)
import Testing.Tx

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "state_queue_yields.commit"
    [ differentialPort ledger "state_queue_yields.commit.withdraw" cases
    , differentialPort ledger "state_queue_yields.commit.else" purposeCases
    , differential ledger "state_queue_yields.commit.withdraw (mainnet)" (compiled (stateQueueYieldsCommit mainnet)) mainnetNetworkCases
    ]

-- Identities ------------------------------------------------------------------

bytes :: Int -> Word8 -> ByteString
bytes = BS.replicate

hash28 :: Word8 -> ByteString
hash28 = bytes 28

fromHex :: ByteString -> ByteString
fromHex h = either error id (Base16.decode h)

sqHash, spendHash, hubHash, lockHash, aoHash, schedHash, dvHash, authHash, yieldHash, otherHash, probeHash :: ByteString
sqHash = hash28 0xa1
spendHash = hash28 0xa2
hubHash = hash28 0xa3
lockHash = hash28 0xa4
aoHash = hash28 0xa5
schedHash = hash28 0xa7
dvHash = hash28 0xb1
authHash = hash28 0xb3
yieldHash = hash28 0xb4
otherHash = hash28 0x44
probeHash = hash28 0xf3

cs :: ByteString -> CurrencySymbol
cs = CurrencySymbol . toBuiltin

tn :: ByteString -> TokenName
tn = TokenName . toBuiltin

scriptCred :: ByteString -> Credential
scriptCred = ScriptCredential . ScriptHash . toBuiltin

scriptAddress :: ByteString -> Address
scriptAddress h = Address (scriptCred h) Nothing

operator, earlier :: ByteString
operator = hash28 0xc1
earlier = hash28 0xc2

pkh :: ByteString -> PubKeyHash
pkh = PubKeyHash . toBuiltin

wallet :: Address
wallet = Address (PubKeyCredential (pkh (hash28 0x77))) Nothing

validatorParams :: [Data]
validatorParams =
  [ B sqHash
  , B hubHash
  , B lockHash
  , B aoHash
  , B schedHash
  , B dvHash
  , -- L1SlotConfigV1: one-second slots, slot s ends at 1_000 * (s + 1).
    Constr 0 [I 1, I 0, I 1_000]
  ]

-- | Both bounds finite and inclusive, as Aiken's `interval.between`.
interval :: POSIXTime -> POSIXTime -> POSIXTimeRange
interval lo hi = Interval (LowerBound (Finite lo) True) (UpperBound (Finite hi) True)

slotEndingAt :: Integer -> Integer
slotEndingAt t = t `div` 1_000 - 1

-- Values ----------------------------------------------------------------------

emptyRoot, confirmedHeaderHash, confirmedPrevHash, confirmedUtxo, headUtxo, tailUtxo, newUtxo, oneRoot, commitment :: ByteString
emptyRoot = fromHex "0e5751c026e543b2e8ab2eb06099daa1d1e5df47778f7787faab45cdf12fe3a8"
confirmedHeaderHash = hash28 0xd1
confirmedPrevHash = hash28 0xd2
confirmedUtxo = bytes 32 0xe1
headUtxo = bytes 32 0xe2
tailUtxo = bytes 32 0xe3
newUtxo = bytes 32 0xe4
oneRoot = bytes 32 0xd5
commitment = bytes 32 0xf1

challengeName :: ByteString
challengeName = "DACH" <> bytes 28 0xf2

wordBound :: Integer
wordBound = 18_446_744_073_709_551_616

-- Headers ---------------------------------------------------------------------

data H = H
  { prevUtxosRoot :: ByteString
  , utxosRoot :: ByteString
  , withdrawalsRoot :: ByteString
  , forcedRoot :: ByteString
  , transactionsRoot :: ByteString
  , depositsRoot :: ByteString
  , traceRoot :: ByteString
  , eventToStepRoot :: ByteString
  , validationTracesRoot :: ByteString
  , withdrawalCount :: Integer
  , forcedCount :: Integer
  , l2Count :: Integer
  , depositCount :: Integer
  , totalEventCount :: Integer
  , stepCount :: Integer
  , validationTraceCount :: Integer
  , startTime :: Integer
  , endTime :: Integer
  , blockSlot :: Integer
  , networkId :: Integer
  , minFeeA :: Integer
  , minFeeB :: Integer
  , totalFees :: Integer
  , prevHeaderHash :: ByteString
  , operatorVkey :: ByteString
  , protocolVersion :: Integer
  }

headerData :: H -> Data
headerData h =
  Constr 0 $
    fmap
      B
      [ h.prevUtxosRoot
      , h.utxosRoot
      , h.withdrawalsRoot
      , h.forcedRoot
      , h.transactionsRoot
      , h.depositsRoot
      , h.traceRoot
      , h.eventToStepRoot
      , h.validationTracesRoot
      ]
      <> fmap
        I
        [ h.withdrawalCount
        , h.forcedCount
        , h.l2Count
        , h.depositCount
        , h.totalEventCount
        , h.stepCount
        , h.validationTraceCount
        , h.startTime
        , h.endTime
        , h.blockSlot
        , h.networkId
        , h.minFeeA
        , h.minFeeB
        , h.totalFees
        ]
      <> [B h.prevHeaderHash, B h.operatorVkey, I h.protocolVersion]

hashData :: Data -> ByteString
hashData = Builtins.fromBuiltin . Builtins.blake2b_224 . Builtins.serialiseData . dataToBuiltinData

headerHash :: H -> ByteString
headerHash = hashData . headerData

-- | A one-deposit V1 block (`block_header` of the Aiken fixtures).
blockHeader :: ByteString -> ByteString -> ByteString -> ByteString -> Integer -> Integer -> H
blockHeader op prevHash prevUtxos utxos start end =
  H
    { prevUtxosRoot = prevUtxos
    , utxosRoot = utxos
    , withdrawalsRoot = emptyRoot
    , forcedRoot = emptyRoot
    , transactionsRoot = emptyRoot
    , depositsRoot = oneRoot
    , traceRoot = oneRoot
    , eventToStepRoot = oneRoot
    , validationTracesRoot = emptyRoot
    , withdrawalCount = 0
    , forcedCount = 0
    , l2Count = 0
    , depositCount = 1
    , totalEventCount = 1
    , stepCount = 1
    , validationTraceCount = 0
    , startTime = start
    , endTime = end
    , blockSlot = slotEndingAt end
    , networkId = 0
    , minFeeA = 0
    , minFeeB = 0
    , totalFees = 0
    , prevHeaderHash = prevHash
    , operatorVkey = op
    , protocolVersion = 1
    }

-- | The new block on the confirmed state, committed at 2_000.
rootHeader :: H
rootHeader = blockHeader operator confirmedHeaderHash confirmedUtxo newUtxo 1_000 2_000

headHeader, tailHeader :: H
headHeader = blockHeader earlier confirmedHeaderHash confirmedUtxo headUtxo 1_000 2_000
tailHeader = blockHeader earlier (headerHash headHeader) headUtxo tailUtxo 2_000 3_000

headerAfter :: H -> H
headerAfter a = blockHeader operator (headerHash a) a.utxosRoot newUtxo a.endTime (a.endTime + 1_000)

-- | One L2 transaction, no deposit.
l2Header :: Integer -> H
l2Header fees =
  rootHeader
    { depositsRoot = emptyRoot
    , depositCount = 0
    , transactionsRoot = oneRoot
    , l2Count = 1
    , totalFees = fees
    }

continuation :: H -> H
continuation previous =
  (l2Header 0)
    { prevHeaderHash = headerHash previous
    , prevUtxosRoot = previous.utxosRoot
    , startTime = previous.endTime
    }

children :: Int -> [H]
children n = take n (iterate continuation rootHeader)

-- | Event-only block on the confirmed state ending at 1_500, committed at 3_000.
catchUpHeader :: H
catchUpHeader = (blockHeader operator confirmedHeaderHash confirmedUtxo newUtxo 1_000 1_500) {blockSlot = slotEndingAt 3_000}

-- Data ------------------------------------------------------------------------

none :: Data
none = Constr 1 []

some :: Data -> Data
some x = Constr 0 [x]

element :: Data -> Data -> Data
element d link = Constr 0 [d, link]

rootData :: Data -> Data
rootData d = Constr 0 [d]

nodeData :: Data -> Data
nodeData d = Constr 1 [d]

confirmedState :: Data
confirmedState =
  Constr
    0
    [B confirmedHeaderHash, B confirmedPrevHash, B confirmedUtxo, I 0, I 1_000, I 1, I 0, B (bytes 32 0)]

stateQueueNode :: Data -> Integer -> Data -> Data -> Data
stateQueueNode hdr blockTime challenge fraud = Constr 0 [hdr, I blockTime, B commitment, challenge, fraud]

inline :: Data -> OutputDatum
inline = OutputDatum . Datum . dataToBuiltinData

blockName :: ByteString -> ByteString
blockName key = "MBLC" <> key

confirmedName :: ByteString
confirmedName = "MIDGARD_CONFIRMED_STATE"

elementOut :: ByteString -> Data -> TxOut
elementOut name d = TxOut (scriptAddress spendHash) (value 2_000_000 [(cs sqHash, tn name, 1)]) (inline d) Nothing

-- Transactions ----------------------------------------------------------------

-- | An anchor: its asset name and its element data.
data Anchor = Anchor ByteString Data

rootAnchor :: Anchor
rootAnchor = Anchor confirmedName (rootData confirmedState)

nodeAnchor :: H -> Data -> Data -> Anchor
nodeAnchor h challenge fraud = Anchor (blockName (headerHash h)) (nodeData (stateQueueNode (headerData h) h.endTime challenge fraud))

data Block = Block
  { header :: H
  , blockTime :: Integer
  , headerEdit :: Data -> Data
  -- ^ applied to the header's Data before it is hashed and stored
  , nodeEdit :: Data -> Data
  -- ^ applied to the stored StateQueueNode
  }

block :: Integer -> H -> Block
block t h = Block h t id id

blockKey :: Block -> ByteString
blockKey b = hashData (b.headerEdit (headerData b.header))

refAt :: Word8 -> Integer -> TxOutRef
refAt w = TxOutRef (TxId (toBuiltin (bytes 32 w)))

anchorRef :: TxOutRef
anchorRef = refAt 0x01 0

yieldRef, schedulerRef, lockRef, activeRef :: TxInInfo
yieldRef =
  TxInInfo
    (refAt 0x02 0)
    (TxOut (scriptAddress authHash) (value 2_000_000 [(cs authHash, tn "StateQueueCommitYield", 1)]) NoOutputDatum (Just (ScriptHash (toBuiltin yieldHash))))
schedulerRef = schedulerWith (value 2_000_000 [(cs schedHash, tn "MIDGARD_SCHEDULER", 1)]) (inline (Constr 1 [B operator, I 0]))
lockRef = lockWith (scriptAddress lockHash) (value 2_000_000 [(cs hubHash, tn "MIDGARD_CORRECTION_LOCK", 1)]) (inline (Constr 0 [])) Nothing
activeRef = activeWith operator 1

schedulerWith :: Value -> OutputDatum -> TxInInfo
schedulerWith v d = TxInInfo (refAt 0x02 1) (TxOut (scriptAddress schedHash) v d Nothing)

lockWith :: Address -> Value -> OutputDatum -> Maybe ScriptHash -> TxInInfo
lockWith a v d s = TxInInfo (refAt 0x02 2) (TxOut a v d s)

activeWith :: ByteString -> Integer -> TxInInfo
activeWith op q =
  TxInInfo
    (refAt 0x02 3)
    (TxOut (scriptAddress aoHash) (value 2_000_000 [(cs aoHash, tn ("MACT" <> op), q)]) (inline (element (nodeData (Constr 0 [I 0])) none)) Nothing)

dvCred, yieldCred :: Credential
dvCred = scriptCred dvHash
yieldCred = scriptCred yieldHash

-- | `CommitBlockHeader` with the shared layout's indices.
commitRedeemer :: Data
commitRedeemer = Constr 2 [I 0, I 1, I 0, B operator, I 1, I 3]

proofOf :: ByteString -> Data
proofOf key = Constr 0 [B key, B commitment, I 0]

commitTxBlocks :: Anchor -> [Block] -> Integer -> Tx
commitTxBlocks (Anchor name d) blocks upper =
  let keys = blockKey <$> blocks
      links = (some . B <$> drop 1 keys) <> [none]
      nodes =
        zipWith3
          ( \b key link ->
              elementOut
                (blockName key)
                (element (nodeData (b.nodeEdit (stateQueueNode (b.headerEdit (headerData b.header)) b.blockTime none none))) link)
          )
          blocks
          keys
          links
      firstLink = case keys of
        key : _ -> some (B key)
        [] -> none
   in emptyTx
        { inputs = [TxInInfo anchorRef (elementOut name (element d none))]
        , referenceInputs = [yieldRef, schedulerRef, lockRef, activeRef]
        , outputs = elementOut name (element d firstLink) : nodes
        , mint = [(cs sqHash, tn (blockName key), 1) | key <- keys]
        , withdrawals = [(dvCred, 0), (yieldCred, 0)]
        , validRange = interval (POSIXTime (upper - 500)) (POSIXTime upper)
        , signatories = [pkh operator]
        , redeemers =
            [ (Minting (cs sqHash), commitRedeemer)
            , (Spending anchorRef, Constr 0 [])
            , (Rewarding dvCred, List (proofOf <$> keys))
            , (Rewarding yieldCred, Constr 0 [])
            ]
        }

commitTx :: Anchor -> [H] -> Integer -> Tx
commitTx anchor hs t = commitTxBlocks anchor (block t <$> hs) t

honestRoot, honestNode, honestDeep :: Tx
honestRoot = commitTx rootAnchor [rootHeader] 2_000
honestNode = commitTx (nodeAnchor headHeader none none) [headerAfter headHeader] 3_000
honestDeep = commitTx (nodeAnchor tailHeader none none) [headerAfter tailHeader] 4_000

-- | Four linked blocks on the confirmed state at one slot.
fourBlocks :: Tx
fourBlocks = commitTx rootAnchor (children 4) 2_000

rootWith :: (H -> H) -> Tx
rootWith f = commitTx rootAnchor [f rootHeader] 2_000

nodeWith :: (H -> H) -> Tx
nodeWith f = commitTx (nodeAnchor headHeader none none) [f (headerAfter headHeader)] 3_000

-- Mutators --------------------------------------------------------------------

withOutput :: Int -> (TxOut -> TxOut) -> Tx -> Tx
withOutput i f tx = tx {outputs = [if j == i then f o else o | (j, o) <- zip [0 ..] tx.outputs]}

withRef :: Int -> TxInInfo -> Tx -> Tx
withRef i r tx = tx {referenceInputs = [if j == i then r else o | (j, o) <- zip [0 ..] tx.referenceInputs]}

withRedeemer :: ScriptPurpose -> Data -> Tx -> Tx
withRedeemer p r tx = tx {redeemers = [(q, if q == p then r else d) | (q, d) <- tx.redeemers]}

withoutRedeemer :: ScriptPurpose -> Tx -> Tx
withoutRedeemer p tx = tx {redeemers = [(q, d) | (q, d) <- tx.redeemers, q /= p]}

withDatum :: Data -> TxOut -> TxOut
withDatum d o = o {txOutDatum = inline d}

withValue :: Value -> TxOut -> TxOut
withValue v o = o {txOutValue = v}

withAddress :: Address -> TxOut -> TxOut
withAddress a o = o {txOutAddress = a}

withReferenceScript :: TxOut -> TxOut
withReferenceScript o = o {txOutReferenceScript = Just (ScriptHash (toBuiltin probeHash))}

-- | The commit redeemer with one field replaced.
commitRedeemerWith :: Int -> Data -> Data
commitRedeemerWith i x = case commitRedeemer of
  Constr t fs -> Constr t [if j == i then x else f | (j, f) <- zip [0 ..] fs]
  other -> other

withCommitField :: Int -> Data -> Tx -> Tx
withCommitField i x = withRedeemer (Minting (cs sqHash)) (commitRedeemerWith i x)

proofsOf :: Tx -> [Data]
proofsOf tx = case lookup (Rewarding dvCred) tx.redeemers of
  Just (List ps) -> ps
  _ -> []

withProofs :: ([Data] -> [Data]) -> Tx -> Tx
withProofs f tx = withRedeemer (Rewarding dvCred) (List (f (proofsOf tx))) tx

stakedAt :: ByteString -> Address
stakedAt h = Address (scriptCred h) (Just (StakingHash (PubKeyCredential (pkh (hash28 0x31)))))

walletIn :: Word8 -> Value -> TxInInfo
walletIn w v = TxInInfo (refAt w 0) (TxOut wallet v NoOutputDatum Nothing)

walletOut :: TxOut
walletOut = TxOut wallet (adaValue 3_000_000) NoOutputDatum Nothing

-- | The element datum of an output, rewritten.
elementDatumOf :: TxOut -> Data
elementDatumOf o = case txOutDatum o of
  OutputDatum (Datum d) -> Builtins.builtinDataToData d
  _ -> error "not an inline datum"

-- Cases -----------------------------------------------------------------------

commitCase :: String -> Expect -> Tx -> Case
commitCase label verdict tx =
  Case {name = label, params = validatorParams, scriptContext = rewardingContext tx yieldCred, expect = verdict}

cases :: [Case]
cases =
  acceptCases
    <> redeemerCases
    <> referenceCases
    <> verifierCases
    <> rangeCases
    <> anchorCases
    <> blockCases
    <> headerCases
    <> timeCases
    <> continuationCases
    <> shapeCases

acceptCases :: [Case]
acceptCases =
  [ commitCase "root anchor, one block" Accept honestRoot
  , commitCase "node anchor, one block" Accept honestNode
  , commitCase "tail anchor of a two-block queue" Accept honestDeep
  , commitCase "twenty linked blocks at one slot" Accept (commitTx rootAnchor (children 20) 2_000)
  , commitCase "four blocks among unrelated inputs, outputs and withdrawals" Accept busyFourBlocks
  , commitCase
      "node anchor that is challenged"
      Accept
      (commitTx (nodeAnchor headHeader (some (Constr 0 [B challengeName])) none) [headerAfter headHeader] 3_000)
  , commitCase
      "node anchor with a published challenge and a fraud marker"
      Accept
      (commitTx (nodeAnchor headHeader (some (Constr 1 [B commitment])) (some (B (bytes 32 0x07)))) [headerAfter headHeader] 3_000)
  , commitCase "event-only catch-up block" Accept (commitTx rootAnchor [catchUpHeader] 3_000)
  , commitCase "L2 block with fees" Accept (commitTx rootAnchor [l2Header 500_000] 2_000)
  , commitCase "forced-only block with fees" Accept (rootWith forcedOnly)
  , commitCase
      "fee coefficients at the largest bounded value"
      Accept
      (rootWith (\h -> h {minFeeA = wordBound - 1, minFeeB = wordBound - 1}))
  , commitCase "total fees just below the bound" Accept (commitTx rootAnchor [l2Header (wordBound - 1)] 2_000)
  , commitCase "L2 count at the V1 maximum" Accept (commitTx rootAnchor [l2Count' 150_000] 2_000)
  , commitCase "every event count at its V1 maximum" Accept (rootWith maxCounts)
  , commitCase
      "new block with more lovelace"
      Accept
      (withOutput 1 (\o -> o {txOutValue = value 2_500_000 [(cs sqHash, tn (blockName (headerHash (headerAfter headHeader))), 1)]}) honestNode)
  , commitCase
      "continued anchor with less lovelace"
      Accept
      (withOutput 0 (withValue (value 1_500_000 [(cs sqHash, tn (blockName (headerHash tailHeader)), 1)])) honestDeep)
  , commitCase
      "new block with a stake credential on the queue's payment credential"
      Accept
      (withOutput 1 (withAddress (stakedAt spendHash)) honestRoot)
  , commitCase
      "validity range with an exclusive upper bound one past the commit time"
      Accept
      honestRoot {validRange = Interval (LowerBound (Finite 1_500) True) (UpperBound (Finite 2_001) False)}
  ]

forcedOnly :: H -> H
forcedOnly h = h {depositsRoot = emptyRoot, depositCount = 0, forcedRoot = oneRoot, forcedCount = 1, totalFees = 250_000}

l2Count' :: Integer -> H
l2Count' n = (l2Header 0) {l2Count = n, totalEventCount = n, stepCount = n}

maxCounts :: H -> H
maxCounts h =
  h
    { withdrawalsRoot = oneRoot
    , withdrawalCount = 10_000
    , forcedRoot = oneRoot
    , forcedCount = 10_000
    , depositCount = 10_000
    , totalEventCount = 30_000
    , stepCount = 30_000
    }

{- | Four blocks with the anchor between wallet inputs, other reference
inputs around the shared ones, the blocks after a wallet output and the
continued anchor after them, another policy minted, and a script and a key
withdrawal besides the two.
-}
busyFourBlocks :: Tx
busyFourBlocks =
  let tx = fourBlocks
      (continued, blocks) = case tx.outputs of
        o : os -> (o, os)
        [] -> error "no outputs"
      otherIn = TxInInfo (refAt 0x00 7) (TxOut wallet (value 2_000_000 [(cs otherHash, tn "x", 1)]) NoOutputDatum Nothing)
   in tx
        { inputs = walletIn 0x00 (value 4_000_000 [(cs otherHash, tn "y", 3), (cs probeHash, tn "z", 1)]) : otherIn : tx.inputs <> [walletIn 0xf0 (adaValue 9_000_000)]
        , referenceInputs =
            TxInInfo (refAt 0x00 1) (TxOut wallet (adaValue 2_000_000) NoOutputDatum Nothing)
              : tx.referenceInputs
                <> [TxInInfo (refAt 0x03 0) (TxOut wallet (value 2_000_000 [(cs hubHash, tn "MIDGARD_HUB_ORACLE", 1)]) NoOutputDatum Nothing)]
        , outputs = walletOut : blocks <> [continued, walletOut]
        , mint = tx.mint <> [(cs otherHash, tn "w", -1)]
        , withdrawals = (scriptCred (hash28 0x10), 0) : (PubKeyCredential (pkh (hash28 0x12)), 5) : tx.withdrawals
        , redeemers =
            (Minting (cs otherHash), I 9)
              : (Rewarding (scriptCred (hash28 0x10)), I 8)
              : [(p, if p == Minting (cs sqHash) then Constr 2 [I 0, I 1, I 5, B operator, I 2, I 4] else d) | (p, d) <- tx.redeemers]
        }

purposeCases :: [Case]
purposeCases =
  [ Case {name = "run as a minting script", params = validatorParams, scriptContext = mintingContext honestRoot (cs sqHash), expect = Reject}
  , Case {name = "run as a spending script", params = validatorParams, scriptContext = spendingContext honestRoot anchorRef, expect = Reject}
  , Case
      { name = "run as a certifying script"
      , params = validatorParams
      , scriptContext =
          let cert = TxCertRegStaking yieldCred Nothing
           in certifyingContext honestRoot {certs = [cert], redeemers = (Certifying 0 cert, I 0) : honestRoot.redeemers} 0
      , expect = Reject
      }
  ]

redeemerCases :: [Case]
redeemerCases =
  [ commitCase "no state-queue mint redeemer" Reject (withoutRedeemer (Minting (cs sqHash)) honestRoot)
  , commitCase "mint redeemer Deinit" Reject (withRedeemer (Minting (cs sqHash)) (Constr 1 []) honestRoot)
  , commitCase
      "mint redeemer of constructor 3 with the commit's fields"
      Reject
      (withRedeemer (Minting (cs sqHash)) (Constr 3 [I 0, I 1, I 0, B operator, I 1, I 3]) honestRoot)
  , commitCase "operator has not signed" Reject honestRoot {signatories = []}
  , commitCase "only another key has signed" Reject honestRoot {signatories = [pkh earlier]}
  ]

referenceCases :: [Case]
referenceCases =
  [ commitCase "scheduler names another operator" Reject (withRef 1 (schedulerWith schedulerValue (inline (Constr 1 [B earlier, I 0]))) honestRoot)
  , commitCase "scheduler has no active operator" Reject (withRef 1 (schedulerWith schedulerValue (inline (Constr 0 []))) honestRoot)
  , commitCase "scheduler index -1" Reject (withCommitField 4 (I (-1)) honestRoot)
  , commitCase "scheduler index past the end" Reject (withCommitField 4 (I 9) honestRoot)
  , commitCase "scheduler index names the lock" Reject (withCommitField 4 (I 2) honestRoot)
  , commitCase
      "scheduler NFT under another name"
      Reject
      (withRef 1 (schedulerWith (value 2_000_000 [(cs schedHash, tn "MIDGARD_SCHEDULES", 1)]) schedulerDatum) honestRoot)
  , commitCase
      "scheduler holds another token too"
      Reject
      (withRef 1 (schedulerWith (value 2_000_000 [(cs schedHash, tn "MIDGARD_SCHEDULER", 1), (cs otherHash, tn "x", 1)]) schedulerDatum) honestRoot)
  , commitCase
      "scheduler datum by hash"
      Reject
      (withRef 1 (schedulerWith schedulerValue (OutputDatumHash schedulerHash)) honestRoot) {datums = [(schedulerHash, Datum (dataToBuiltinData (Constr 1 [B operator, I 0])))]}
  , commitCase "scheduler datum with an extra field" (ShapeOnly "the scheduler datum sits under the scheduler's token; only its constructor and operator are read, and nothing is written from it") (withRef 1 (schedulerWith schedulerValue (inline (Constr 1 [B operator, I 0, I 0]))) honestRoot)
  , commitCase "scheduler start time of the wrong kind" (ShapeOnly "the scheduler datum sits under the scheduler's token; only its constructor and operator are read, and nothing is written from it") (withRef 1 (schedulerWith schedulerValue (inline (Constr 1 [B operator, B "0"]))) honestRoot)
  , commitCase "active-operator node of another operator" Reject (withRef 3 (activeWith earlier 1) honestRoot)
  , commitCase "active-operator node with quantity 2" Reject (withRef 3 (activeWith operator 2) honestRoot)
  , commitCase "active-operator index past the end" Reject (withCommitField 5 (I 4) honestRoot)
  , commitCase "active-operator index -1" Reject (withCommitField 5 (I (-1)) honestRoot)
  , commitCase
      "correction lock is Locked"
      Reject
      (withRef 2 (lockWith (scriptAddress lockHash) lockValue (inline (Constr 1 [B (headerHash headHeader), Constr 1 [B challengeName]])) Nothing) honestDeep)
  , commitCase
      "no correction lock"
      Reject
      (withCommitField 5 (I 2) honestRoot {referenceInputs = [yieldRef, schedulerRef, activeRef]})
  , commitCase
      "a second correction-lock token in another reference input"
      Reject
      honestRoot {referenceInputs = honestRoot.referenceInputs <> [TxInInfo (refAt 0x03 0) (TxOut wallet lockValue NoOutputDatum Nothing)]}
  , commitCase
      "correction-lock token quantity 2"
      Reject
      (withRef 2 (lockWith (scriptAddress lockHash) (value 2_000_000 [(cs hubHash, tn "MIDGARD_CORRECTION_LOCK", 2)]) idle Nothing) honestRoot)
  , commitCase "correction lock at another script" Reject (withRef 2 (lockWith (scriptAddress otherHash) lockValue idle Nothing) honestRoot)
  , commitCase "correction lock with a stake credential" Reject (withRef 2 (lockWith (stakedAt lockHash) lockValue idle Nothing) honestRoot)
  , commitCase
      "correction lock holds another token too"
      Reject
      (withRef 2 (lockWith (scriptAddress lockHash) (value 2_000_000 [(cs hubHash, tn "MIDGARD_CORRECTION_LOCK", 1), (cs otherHash, tn "x", 1)]) idle Nothing) honestRoot)
  , commitCase
      "correction lock with a reference script"
      Reject
      (withRef 2 (lockWith (scriptAddress lockHash) lockValue idle (Just (ScriptHash (toBuiltin probeHash)))) honestRoot)
  , commitCase "correction-lock Idle with a field" Reject (withRef 2 (lockWith (scriptAddress lockHash) lockValue (inline (Constr 0 [I 0])) Nothing) honestRoot)
  , commitCase
      "correction-lock datum by hash"
      Reject
      (withRef 2 (lockWith (scriptAddress lockHash) lockValue (OutputDatumHash idleHash) Nothing) honestRoot) {datums = [(idleHash, Datum (dataToBuiltinData (Constr 0 [])))]}
  ]
  where
    schedulerValue = value 2_000_000 [(cs schedHash, tn "MIDGARD_SCHEDULER", 1)]
    schedulerDatum = inline (Constr 1 [B operator, I 0])
    schedulerHash = DatumHash (toBuiltin (bytes 32 0x5c))
    lockValue = value 2_000_000 [(cs hubHash, tn "MIDGARD_CORRECTION_LOCK", 1)]
    idle = inline (Constr 0 [])
    idleHash = DatumHash (toBuiltin (bytes 32 0x1d))

verifierCases :: [Case]
verifierCases =
  [ commitCase
      "no DA verifier withdrawal"
      Reject
      (withoutRedeemer (Rewarding dvCred) honestRoot {withdrawals = [(yieldCred, 0)]})
  , commitCase "DA verifier withdrawal of one lovelace" Reject honestRoot {withdrawals = [(dvCred, 1), (yieldCred, 0)]}
  , commitCase
      "DA proof names another commitment"
      Reject
      (withProofs (const [Constr 0 [B (headerHash rootHeader), B (bytes 32 0), I 0]]) honestRoot)
  , commitCase
      "DA proof names another header"
      Reject
      (withProofs (const [Constr 0 [B (headerHash headHeader), B commitment, I 0]]) honestRoot)
  , commitCase "DA proofs miss the last block" Reject (withProofs (take 3) fourBlocks)
  , commitCase "DA proofs reordered" Reject (withProofs reverse fourBlocks)
  , commitCase "DA proofs with one too many" Reject (withProofs (<> [proofOf (headerHash headHeader)]) fourBlocks)
  , commitCase "no DA proofs" Reject (withProofs (const []) honestRoot)
  , commitCase "DA verifier redeemer not a list" Reject (withRedeemer (Rewarding dvCred) (I 0) honestRoot)
  ]

rangeCases :: [Case]
rangeCases =
  [ commitCase "validity range with no upper bound" Reject honestRoot {validRange = Interval (LowerBound (Finite 1_500) True) (UpperBound PosInf True)}
  , commitCase "validity range longer than allowed" Reject honestRoot {validRange = interval (POSIXTime (2_000 - 480_001)) (POSIXTime 2_000)}
  , commitCase
      "commit lands one slot after the block's time"
      Reject
      (commitTx rootAnchor [catchUpHeader] 3_000) {validRange = interval (POSIXTime 3_500) (POSIXTime 4_000)}
  ]

anchorCases :: [Case]
anchorCases =
  [ commitCase "no anchor input" Reject (withoutRedeemer (Spending anchorRef) honestRoot {inputs = [walletIn 0x00 (adaValue 5_000_000)]})
  , commitCase
      "a second queue element among the inputs"
      Reject
      honestNode {inputs = honestNode.inputs <> [TxInInfo (refAt 0x09 0) (elementOut (blockName (hash28 0x09)) (element (nodeData (I 0)) none))]}
  , commitCase
      "anchor is not the last element"
      Reject
      honestRoot {inputs = [TxInInfo anchorRef (elementOut confirmedName (element (rootData confirmedState) (some (B (hash28 0x09)))))]}
  , commitCase
      "anchor datum by hash"
      Reject
      honestRoot
        { inputs = [TxInInfo anchorRef ((elementOut confirmedName (I 0)) {txOutDatum = OutputDatumHash anchorHash})]
        , datums = [(anchorHash, Datum (dataToBuiltinData (element (rootData confirmedState) none)))]
        }
  , commitCase
      "anchor holds two queue tokens"
      Reject
      honestRoot
        { inputs =
            [ TxInInfo
                anchorRef
                ((elementOut confirmedName (element (rootData confirmedState) none)) {txOutValue = value 2_000_000 [(cs sqHash, tn confirmedName, 1), (cs sqHash, tn "MBLCx", 1)]})
            ]
        }
  , commitCase
      "anchor element with an extra field"
      Reject
      honestRoot {inputs = [TxInInfo anchorRef (elementOut confirmedName (Constr 0 [rootData confirmedState, none, I 0]))]}
  , commitCase "continued anchor at another script" Reject (withOutput 0 (withAddress (scriptAddress otherHash)) honestRoot)
  , commitCase "continued anchor with a stake credential" Reject (withOutput 0 (withAddress (stakedAt spendHash)) honestRoot)
  , commitCase
      "continued anchor data changed"
      Reject
      (withOutput 0 (withDatum (element (rootData (Constr 0 [B confirmedHeaderHash, B confirmedPrevHash, B confirmedUtxo, I 0, I 1_001, I 1, I 0, B (bytes 32 0)])) (some (B (headerHash rootHeader))))) honestRoot)
  , commitCase
      "continued anchor under another name"
      Reject
      (withOutput 0 (withValue (value 2_000_000 [(cs sqHash, tn "MIDGARD_CONFIRMED_STATF", 1)])) honestRoot)
  , commitCase "continued anchor with a reference script" Reject (withOutput 0 withReferenceScript honestRoot)
  , commitCase "continued tail anchor with a reference script" Reject (withOutput 0 withReferenceScript honestDeep)
  , commitCase "continued index -1" Reject (withCommitField 2 (I (-1)) honestRoot)
  , commitCase "continued index past the end" Reject (withCommitField 2 (I 2) honestRoot)
  , commitCase "continued index names the new block" Reject (withCommitField 2 (I 1) honestRoot)
  , commitCase
      "continued anchor element with an extra field"
      Reject
      (withOutput 0 (withDatum (Constr 0 [rootData confirmedState, some (B (headerHash rootHeader)), I 0])) honestRoot)
  , commitCase
      "continued anchor links to another key"
      Reject
      (withOutput 0 (withDatum (element (rootData confirmedState) (some (B (hash28 0x09))))) honestRoot)
  , commitCase "root data under a block name" Reject (commitTx (Anchor (blockName confirmedHeaderHash) (rootData confirmedState)) [rootHeader] 2_000)
  , -- Kept: Aiken's cast of the anchor's ConfirmedState (see the report's proposals).
    commitCase
      "confirmed state with an extra field"
      (ShapeOnly "the anchor's datum sits under the queue's token and is continued unchanged; only the values the first block carries over are read")
      (commitTx (Anchor confirmedName (rootData (Constr 0 [B confirmedHeaderHash, B confirmedPrevHash, B confirmedUtxo, I 0, I 1_000, I 1, I 0, B (bytes 32 0), I 0]))) [rootHeader] 2_000)
  , commitCase
      "confirmed state mmr root of the wrong kind"
      (ShapeOnly "the anchor's datum sits under the queue's token and is continued unchanged; only the values the first block carries over are read")
      (commitTx (Anchor confirmedName (rootData (Constr 0 [B confirmedHeaderHash, B confirmedPrevHash, B confirmedUtxo, I 0, I 1_000, I 1, I 0, I 0]))) [rootHeader] 2_000)
  , commitCase "first block names another previous header" Reject (rootWith (\h -> h {prevHeaderHash = confirmedPrevHash}))
  , commitCase "first block names another previous ledger root" Reject (rootWith (\h -> h {prevUtxosRoot = headUtxo}))
  , commitCase "first block starts after the confirmed state's end" Reject (rootWith (\h -> h {startTime = 1_001}))
  , commitCase
      "node data under the confirmed-state name"
      Reject
      (commitTx (Anchor confirmedName (nodeData (stateQueueNode (headerData headHeader) 2_000 none none))) [headerAfter headHeader] 3_000)
  , -- Kept: Aiken's cast of the anchor's StateQueueNode (see the report's proposals).
    commitCase
      "previous header with a count of the wrong kind"
      (ShapeOnly "the anchor's datum sits under the queue's token and is continued unchanged; only the values the first block carries over are read")
      (commitTx (Anchor (blockName (hashData badHead)) (nodeData (stateQueueNode badHead 2_000 none none))) [(headerAfter headHeader) {prevHeaderHash = hashData badHead}] 3_000)
  , commitCase
      "previous node with an extra field"
      (ShapeOnly "the anchor's datum sits under the queue's token and is continued unchanged; only the values the first block carries over are read")
      (commitTx (Anchor (blockName (headerHash headHeader)) (nodeData (Constr 0 [headerData headHeader, I 2_000, B commitment, none, none, I 0]))) [headerAfter headHeader] 3_000)
  , commitCase
      "previous node challenge status of the wrong shape"
      (ShapeOnly "the anchor's datum sits under the queue's token and is continued unchanged; only the values the first block carries over are read")
      (commitTx (nodeAnchor headHeader (some (Constr 0 [I 0])) none) [headerAfter headHeader] 3_000)
  , commitCase "block names another previous header after a node" Reject (nodeWith (\h -> h {prevHeaderHash = confirmedHeaderHash}))
  , commitCase "block names another previous ledger root after a node" Reject (nodeWith (\h -> h {prevUtxosRoot = confirmedUtxo}))
  , commitCase "block starts before the previous block's end" Reject (nodeWith (\h -> h {startTime = 1_999}))
  ]
  where
    anchorHash = DatumHash (toBuiltin (bytes 32 0xab))
    badHead = case headerData headHeader of
      Constr 0 fs -> Constr 0 [if j == (9 :: Int) then B "0" else f | (j, f) <- zip [0 ..] fs]
      other -> other

blockCases :: [Case]
blockCases =
  [ commitCase "new block with a reference script (root anchor)" Reject (withOutput 1 withReferenceScript honestRoot)
  , commitCase "new block with a reference script (node anchor)" Reject (withOutput 1 withReferenceScript honestNode)
  , commitCase "new block at another payment credential" Reject (withOutput 1 (withAddress (scriptAddress otherHash)) honestRoot)
  , commitCase
      "new block holds another token too"
      Reject
      (withOutput 1 (withValue (value 2_000_000 [(cs sqHash, tn (blockName (headerHash rootHeader)), 1), (cs otherHash, tn "x", 1)])) honestRoot)
  , commitCase "new block with root data" Reject (withBlockElement (\d -> case d of Constr 0 [Constr 1 [x], l] -> Constr 0 [Constr 0 [x], l]; other -> other) honestRoot)
  , commitCase "new block marked fraudulent" Reject (editNode (setField 4 (some (B (bytes 32 7)))))
  , commitCase "new block challenged" Reject (editNode (setField 3 (some (Constr 0 [B challengeName]))))
  , -- Kept: written by this transaction (see the validator).
    commitCase "new block node with an extra field" Reject (editNode (\d -> case d of Constr 0 fs -> Constr 0 (fs <> [I 0]); other -> other))
  , commitCase "new block time of the wrong kind" Reject (editNode (setField 1 (B "2000")))
  , commitCase "new header with an extra field" Reject (editHeader (\d -> case d of Constr 0 fs -> Constr 0 (fs <> [I 0]); other -> other))
  , commitCase "new header of constructor 1" Reject (editHeader (\d -> case d of Constr 0 fs -> Constr 1 fs; other -> other))
  , commitCase "new header ledger root of the wrong kind" Reject (editHeader (setField 1 (I 0)))
  , commitCase "new block keyed by another hash (root anchor)" Reject (rekeyed honestRoot)
  , commitCase "new block keyed by another hash (node anchor)" Reject (rekeyed honestNode)
  , commitCase "a middle block links nowhere" Reject (withOutput 2 (relink none) fourBlocks)
  , commitCase "the last block links on" Reject (withOutput 4 (relink (some (B (hash28 0x09)))) fourBlocks)
  , commitCase
      "an extra block token minted"
      Reject
      fourBlocks {mint = fourBlocks.mint <> [(cs sqHash, tn (blockName (hash28 0xe9)), 1)]}
  , commitCase "block token minted twice" Reject honestRoot {mint = [(cs sqHash, tn (blockName (headerHash rootHeader)), 2)]}
  , commitCase "block token not minted" Reject honestRoot {mint = [(cs sqHash, tn (blockName (hash28 0xe9)), 1)]}
  , commitCase "twenty-one blocks accepted without arbitrary batch cap" Accept (commitTx rootAnchor (children 21) 2_000)
  , commitCase "new-block index -1" Reject (withCommitField 1 (I (-1)) honestRoot)
  , commitCase "new-block index past the end" Reject (withCommitField 1 (I 9) honestRoot)
  , commitCase "new-block index names the continued anchor" Reject (withCommitField 1 (I 0) honestRoot)
  ]
  where
    relink link o = withDatum (case elementDatumOf o of Constr 0 [d, _] -> Constr 0 [d, link]; other -> other) o
    withBlockElement f = withOutput 1 (\o -> withDatum (f (elementDatumOf o)) o)
    editNode f = commitTxBlocks rootAnchor [(block 2_000 rootHeader) {nodeEdit = f}] 2_000
    editHeader f = commitTxBlocks rootAnchor [(block 2_000 rootHeader) {headerEdit = f}] 2_000
    -- The block's NFT, the mint and the anchor's link name another key; the
    -- DA proof still names the header's hash.
    rekeyed tx =
      let key = hash28 0xe9
       in withOutput 0 (relink (some (B key))) $
            withOutput 1 (withValue (value 2_000_000 [(cs sqHash, tn (blockName key), 1)])) tx {mint = [(cs sqHash, tn (blockName key), 1)]}

setField :: Int -> Data -> Data -> Data
setField i x = \case
  Constr t fs -> Constr t [if j == i then x else f | (j, f) <- zip [0 ..] fs]
  other -> other

headerCases :: [Case]
headerCases =
  [ commitCase "protocol version 2 (root anchor)" Reject (rootWith (\h -> h {protocolVersion = 2}))
  , commitCase "protocol version 2 (node anchor)" Reject (nodeWith (\h -> h {protocolVersion = 2}))
  , commitCase "network id 1 rejected on preprod (expected 0)" Reject (rootWith (\h -> h {networkId = 1}))
  , commitCase "network id 2" Reject (rootWith (\h -> h {networkId = 2}))
  , commitCase "min_fee_a negative" Reject (rootWith (\h -> h {minFeeA = -1}))
  , commitCase "min_fee_b negative" Reject (rootWith (\h -> h {minFeeB = -1}))
  , commitCase "total fees negative" Reject (commitTx rootAnchor [l2Header (-1)] 2_000)
  , commitCase "fees on a deposit-only block" Reject (rootWith (\h -> h {totalFees = 1}))
  , commitCase "fees on a withdrawal-only block" Reject (rootWith (\h -> h {depositsRoot = emptyRoot, depositCount = 0, withdrawalsRoot = oneRoot, withdrawalCount = 1, totalFees = 1}))
  , commitCase "withdrawal root with no withdrawal" Reject (rootWith (\h -> h {withdrawalsRoot = oneRoot}))
  , commitCase "a withdrawal with the empty root" Reject (rootWith (\h -> h {withdrawalCount = 1, totalEventCount = 2, stepCount = 2}))
  , commitCase "transactions root of 31 bytes" Reject (commitTx rootAnchor [(l2Header 0) {transactionsRoot = bytes 31 0xd5}] 2_000)
  , commitCase "forced count with the empty root" Reject (rootWith (\h -> h {forcedCount = 1, totalEventCount = 2, stepCount = 2}))
  , commitCase "withdrawal count above 10,000 accepted (uint64 bounded)" Accept (rootWith (maxCounts' (\h -> h {withdrawalCount = 10_001})))
  , commitCase "forced count above 10,000 accepted (uint64 bounded)" Accept (rootWith (maxCounts' (\h -> h {forcedCount = 10_001})))
  , commitCase "deposit count above 10,000 accepted (uint64 bounded)" Accept (rootWith (maxCounts' (\h -> h {depositCount = 10_001})))
  , commitCase "L2 count above 150,000 accepted (uint64 bounded)" Accept (commitTx rootAnchor [l2Count' 150_001] 2_000)
  , commitCase "L2 count at uint64 bound rejected" Reject (commitTx rootAnchor [l2Count' wordBound] 2_000)
  , commitCase "sum of event counts at uint64 bound rejected" Reject (rootWith (maxCounts' (\h -> h {withdrawalCount = wordBound - 1, forcedCount = 1, depositCount = 0})))
  , commitCase "total event count disagrees (root anchor)" Reject (rootWith (\h -> h {totalEventCount = 2, stepCount = 2}))
  , commitCase "total event count disagrees (node anchor)" Reject (nodeWith (\h -> h {totalEventCount = 2, stepCount = 2}))
  , commitCase "step count disagrees" Reject (rootWith (\h -> h {stepCount = 2}))
  , commitCase "transition-trace root empty" Reject (rootWith (\h -> h {traceRoot = emptyRoot}))
  , commitCase "event-to-step root of 31 bytes" Reject (rootWith (\h -> h {eventToStepRoot = bytes 31 0xd5}))
  , commitCase "validation-traces root not empty" Reject (rootWith (\h -> h {validationTracesRoot = oneRoot}))
  , commitCase "validation-trace count 1" Reject (rootWith (\h -> h {validationTraceCount = 1}))
  , commitCase
      "no event"
      Reject
      (rootWith (\h -> h {depositsRoot = emptyRoot, traceRoot = emptyRoot, eventToStepRoot = emptyRoot, depositCount = 0, totalEventCount = 0, stepCount = 0}))
  , commitCase "ledger root of 33 bytes" Reject (rootWith (\h -> h {utxosRoot = newUtxo <> "\0"}))
  , commitCase "ledger root of 31 bytes" Reject (rootWith (\h -> h {utxosRoot = BS.drop 1 newUtxo}))
  , commitCase "min_fee_a at the bound" Reject (rootWith (\h -> h {minFeeA = wordBound}))
  , commitCase "min_fee_b at the bound" Reject (rootWith (\h -> h {minFeeB = wordBound}))
  , commitCase "total fees at the bound" Reject (commitTx rootAnchor [l2Header wordBound] 2_000)
  ]
  where
    maxCounts' f h = let m = f (maxCounts h) in m {totalEventCount = m.withdrawalCount + m.forcedCount + m.l2Count + m.depositCount, stepCount = m.withdrawalCount + m.forcedCount + m.l2Count + m.depositCount}

mainnetNetworkCases :: [Case]
mainnetNetworkCases =
  [ commitCase "mainnet: network id 1 accepted" Accept (rootWith (\h -> h {networkId = 1}))
  , commitCase "mainnet: network id 0 rejected" Reject honestRoot
  , commitCase "mainnet: network id 2 rejected" Reject (rootWith (\h -> h {networkId = 2}))
  ]

timeCases :: [Case]
timeCases =
  [ commitCase "block covers no time" Reject (rootWith (\h -> h {endTime = 1_000}))
  , commitCase "block ends after its commit time" Reject (rootWith (\h -> h {endTime = 2_500, blockSlot = slotEndingAt 2_000}))
  , commitCase
      "L2 block ends before its commit time"
      Reject
      (commitTx rootAnchor [catchUpHeader {depositsRoot = emptyRoot, depositCount = 0, transactionsRoot = oneRoot, l2Count = 1}] 3_000)
  , commitCase "block slot disagrees with the commit time" Reject (commitTx rootAnchor [catchUpHeader {blockSlot = slotEndingAt 3_000 + 1}] 3_000)
  , commitCase "header recommitted at a later time" Reject (commitTx rootAnchor [rootHeader] 3_000)
  , commitCase "block time is not the commit time" Reject (commitTxBlocks rootAnchor [block 1_999 rootHeader] 2_000)
  , commitCase
      "header operator is not the redeemer's"
      Reject
      (rootWith (\h -> h {operatorVkey = earlier}))
  ]

continuationCases :: [Case]
continuationCases =
  [ commitCase
      "a continuation with user events"
      Reject
      (commitTx rootAnchor [rootHeader, blockHeader operator (headerHash rootHeader) newUtxo newUtxo 2_000 2_000] 2_000)
  , commitCase
      "a continuation after a catch-up block"
      Reject
      (let a = rootHeader {endTime = 1_500} in commitTx rootAnchor [a, continuation a] 2_000)
  , commitCase
      "a continuation at another slot"
      Reject
      (commitTx rootAnchor [rootHeader, (continuation rootHeader) {blockSlot = rootHeader.blockSlot + 1}] 2_000)
  , commitCase
      "a continuation by another operator"
      Reject
      (commitTx rootAnchor [rootHeader, (continuation rootHeader) {operatorVkey = earlier}] 2_000)
  , commitCase
      "a continuation with another parent"
      Reject
      (commitTx rootAnchor [rootHeader, (continuation rootHeader) {prevHeaderHash = confirmedHeaderHash}] 2_000)
  , commitCase
      "a continuation with another ledger root before it"
      Reject
      (commitTx rootAnchor [rootHeader, (continuation rootHeader) {prevUtxosRoot = confirmedUtxo}] 2_000)
  , commitCase
      "a continuation with another block time"
      Reject
      (commitTxBlocks rootAnchor [block 2_000 rootHeader, block 2_001 (continuation rootHeader)] 2_000)
  ]

shapeCases :: [Case]
shapeCases =
  [ commitCase
      "own redeemer of constructor 1"
      (ShapeOnly "the yield's redeemer carries nothing and is not read")
      (withRedeemer (Rewarding yieldCred) (Constr 1 []) honestRoot)
  , commitCase
      "own redeemer with a field"
      (ShapeOnly "the yield's redeemer carries nothing and is not read")
      (withRedeemer (Rewarding yieldCred) (Constr 0 [I 0]) honestRoot)
  , commitCase
      "commit redeemer with an extra field"
      Reject
      (withRedeemer (Minting (cs sqHash)) (Constr 2 [I 0, I 1, I 0, B operator, I 1, I 3, I 0]) honestRoot)
  , commitCase "commit redeemer with a field too few" Reject (withRedeemer (Minting (cs sqHash)) (Constr 2 [I 0, I 1, I 0, B operator, I 1]) honestRoot)
  , commitCase
      "commit redeemer yield index of the wrong kind"
      (ProvenRedundant "C3: the state-queue mint policy runs beside this yield and reads field 0 as an integer")
      (withCommitField 0 (B "0") honestRoot)
  ]
    <> [ commitCase ("commit redeemer field " <> show i <> " of the wrong kind") Reject (withCommitField i (otherKind f) honestRoot)
       | (i, f) <- zip [1 ..] (drop 1 (constrFieldsOf commitRedeemer))
       ]
    <> [ commitCase
      "DA proof with an extra field"
      (ShapeOnly "the yield reads fields 0 and 1 of each entry (header hash and commitment) by position, checks them against the new block and requires the DA verifier's withdrawal; the committee verifier keeps the entry's exact shape because the watchers decode it (PORT-STATE, Shape checks kept), and the Celestia verifier reads the same two fields, its redeemer decoded by nothing off chain")
      (withProofs (fmap (\case Constr 0 fs -> Constr 0 (fs <> [I 0]); other -> other)) honestRoot)
  , commitCase
      "DA proof of constructor 1"
      (ShapeOnly "the yield reads fields 0 and 1 of each entry (header hash and commitment) by position, checks them against the new block and requires the DA verifier's withdrawal; the committee verifier keeps the entry's exact shape because the watchers decode it (PORT-STATE, Shape checks kept), and the Celestia verifier reads the same two fields, its redeemer decoded by nothing off chain")
      (withProofs (fmap (\case Constr 0 fs -> Constr 1 fs; other -> other)) honestRoot)
  ]

-- | A value of another kind than the given one.
otherKind :: Data -> Data
otherKind = \case
  I _ -> B ""
  _ -> I 0

constrFieldsOf :: Data -> [Data]
constrFieldsOf = \case
  Constr _ fs -> fs
  _ -> []
