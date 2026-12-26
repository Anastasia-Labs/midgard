module Validators.StateQueueYields.Merge (tests) where

import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.List (elemIndex, sort)
import Data.Maybe (fromMaybe)
import Data.Word (Word8)
import PlutusLedgerApi.V3
import PlutusTx.AssocMap qualified as AssocMap
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "state_queue_yields.merge"
    [ differentialPort ledger "state_queue_yields.merge.withdraw" cases
    , differentialPort ledger "state_queue_yields.merge.else" purposes
    ]

-- Identities -------------------------------------------------------------------

bytes :: Int -> Word8 -> BuiltinByteString
bytes n w = toBuiltin (BS.replicate n w)

h28 :: Word8 -> BuiltinByteString
h28 = bytes 28

bData :: BuiltinByteString -> Data
bData = B . fromBuiltin

sqHash, hubHash, feeHash, lockHash, mergeHash, lowHash :: BuiltinByteString
sqHash = h28 0x33
hubHash = h28 0x44
feeHash = h28 0x54
lockHash = h28 0x55
mergeHash = h28 0x66
-- Sorts before the queue policy.
lowHash = h28 0x11

sqCs, hubCs, feeCs, lowCs :: CurrencySymbol
sqCs = CurrencySymbol sqHash
hubCs = CurrencySymbol hubHash
feeCs = CurrencySymbol feeHash
lowCs = CurrencySymbol lowHash

mergeCred :: Credential
mergeCred = ScriptCredential (ScriptHash mergeHash)

parameters :: [Data]
parameters = [bData sqHash, bData hubHash, bData lockHash, bData feeHash]

opA, opB, stranger :: BuiltinByteString
opA = h28 0xbb
opB = h28 0xdd
stranger = h28 0xee

keyA, keyB, keyC, confirmedHash :: BuiltinByteString
keyA = h28 0xa1
keyB = h28 0xb2
keyC = h28 0xc3
confirmedHash = h28 0x77

canonicalRoot, secondRoot, zeroRoot, emptyRoot :: BuiltinByteString
canonicalRoot = bytes 32 0xaa
secondRoot = bytes 32 0xe1
zeroRoot = bytes 32 0x00
-- env.empty_merkle_tree_root
emptyRoot =
  toBuiltin . either error id . Base16.decode $
    "0e5751c026e543b2e8ab2eb06099daa1d1e5df47778f7787faab45cdf12fe3a8"

ascii :: BS.ByteString -> BuiltinByteString
ascii = toBuiltin

blockName, feeName :: BuiltinByteString -> TokenName
blockName k = TokenName (Builtins.appendByteString (ascii "MBLC") k)
feeName k = TokenName (Builtins.appendByteString (ascii "MFEE") k)

csName, lockName :: TokenName
csName = TokenName (ascii "MIDGARD_CONFIRMED_STATE")
lockName = TokenName (ascii "MIDGARD_CORRECTION_LOCK")

refAt :: Word8 -> Integer -> TxOutRef
refAt w = TxOutRef (TxId (bytes 32 w))

rootRef, nodeRefA, nodeRefB, nodeRefC, lockRef, feeRefA, feeRefB, walletRef :: TxOutRef
nodeRefB = refAt 0x18 0
nodeRefA = refAt 0x19 0
rootRef = refAt 0x20 0
nodeRefC = refAt 0xf0 0
lockRef = refAt 0x40 0
feeRefA = refAt 0x50 0
feeRefB = refAt 0x51 0
walletRef = refAt 0x05 0

scriptAddress :: BuiltinByteString -> Address
scriptAddress h = Address (ScriptCredential (ScriptHash h)) Nothing

sqAddress, wallet :: Address
sqAddress = scriptAddress sqHash
wallet = Address (PubKeyCredential (PubKeyHash (h28 0x07))) Nothing

inline :: Data -> OutputDatum
inline d = OutputDatum (Datum (dataToBuiltinData d))

-- MMR (lib/midgard/common/mmr.ak) ------------------------------------------------

tagged :: Integer -> BuiltinByteString -> BuiltinByteString -> BuiltinByteString
tagged t a b =
  Builtins.blake2b_256 (Builtins.consByteString t (Builtins.appendByteString a b))

leafHash, nodeHash, bagStep :: BuiltinByteString -> BuiltinByteString -> BuiltinByteString
leafHash = tagged 0
nodeHash = tagged 1
bagStep = tagged 2

-- Data ---------------------------------------------------------------------------

none :: Data
none = Constr 1 []

some :: Data -> Data
some x = Constr 0 [x]

linkData :: Maybe BuiltinByteString -> Data
linkData = maybe none (some . bData)

published, challenged :: Data
published = some (Constr 1 [bData (bytes 32 0xd0)])
challenged = some (Constr 0 [bData (bytes 32 0xe0)])

-- | The header fields the merge reads, the others fixed.
data Hdr = Hdr
  { hUtxos :: BuiltinByteString
  , hWithdrawals :: BuiltinByteString
  , hForced :: BuiltinByteString
  , hEnd :: Integer
  , hFees :: Integer
  , hOperator :: BuiltinByteString
  }

emptyHdr, withdrawalHdr :: Hdr
emptyHdr =
  Hdr
    { hUtxos = canonicalRoot
    , hWithdrawals = emptyRoot
    , hForced = emptyRoot
    , hEnd = 2_000
    , hFees = 0
    , hOperator = opA
    }
withdrawalHdr = emptyHdr {hWithdrawals = canonicalRoot}

headerData :: Hdr -> Data
headerData h =
  Constr 0 $
    [bData canonicalRoot, bData h.hUtxos, bData h.hWithdrawals, bData h.hForced]
      <> replicate 5 (bData emptyRoot)
      <> fmap I [0, 0, 1, 0, 1, 1, 1]
      <> [I 1_000, I h.hEnd, I 0, I 0, I 0, I 0, I h.hFees, bData confirmedHash, bData h.hOperator, I 1]

data NodeSpec = NodeSpec
  { key :: BuiltinByteString
  , hdr :: Hdr
  , blockTime :: Integer
  , challenge :: Data
  , proven :: Data
  , ref :: TxOutRef
  }

headBlockTime, maturity, permissionless :: Integer
headBlockTime = 2_000 + 3_600_000
maturity = headBlockTime + 900_000
permissionless = maturity + 300_000

nodeA, nodeB :: NodeSpec
nodeA = NodeSpec {key = keyA, hdr = emptyHdr, blockTime = headBlockTime, challenge = none, proven = none, ref = nodeRefA}
nodeB =
  NodeSpec
    { key = keyB
    , hdr = emptyHdr {hUtxos = secondRoot, hEnd = 3_000, hOperator = opB}
    , blockTime = headBlockTime
    , challenge = none
    , proven = none
    , ref = nodeRefB
    }

nodeDatum :: NodeSpec -> Maybe BuiltinByteString -> Data
nodeDatum n link =
  Constr 0 [Constr 1 [Constr 0 [headerData n.hdr, I n.blockTime, bData (bytes 32 0xc0), n.challenge, n.proven]], linkData link]

nodeOut :: NodeSpec -> Maybe BuiltinByteString -> TxOut
nodeOut n link = TxOut sqAddress (value 2_000_000 [(sqCs, blockName n.key, 1)]) (inline (nodeDatum n link)) Nothing

data CS = CS
  { hash :: BuiltinByteString
  , previous :: BuiltinByteString
  , utxo :: BuiltinByteString
  , start :: Integer
  , end :: Integer
  , version :: Integer
  , count :: Integer
  , mmr :: BuiltinByteString
  }

csData :: CS -> Data
csData c = Constr 0 [bData c.hash, bData c.previous, bData c.utxo, I c.start, I c.end, I c.version, I c.count, bData c.mmr]

state0 :: CS
state0 = CS {hash = confirmedHash, previous = opA, utxo = canonicalRoot, start = 0, end = 1_000, version = 1, count = 0, mmr = zeroRoot}

rootDatumWith :: Data -> Maybe BuiltinByteString -> Data
rootDatumWith state link = Constr 0 [Constr 0 [state], linkData link]

rootOutAt :: Address -> Data -> TxOut
rootOutAt address datum = TxOut address (value 2_000_000 [(sqCs, csName, 1)]) (inline datum) Nothing

idle, locked :: Data
idle = Constr 0 []
locked = Constr 1 [bData keyA, Constr 1 [B "DACH"]]

lockOut :: Data -> TxOut
lockOut d = TxOut (scriptAddress lockHash) (value 2_000_000 [(hubCs, lockName, 1)]) (inline d) Nothing

feeIn :: BuiltinByteString -> TxOutRef -> TxInInfo
feeIn op r =
  TxInInfo
    r
    (TxOut (scriptAddress feeHash) (value 2_000_000 [(feeCs, feeName op, 1)]) (inline (Constr 0 [Constr 1 [Constr 0 [I 1_000_000]], none])) Nothing)

walletIn :: TxOutRef -> TxInInfo
walletIn r = TxInInfo r (TxOut wallet (adaValue 5_000_000) NoOutputDatum Nothing)

creditFees :: Integer -> Data
creditFees amount = Constr 1 [I amount, I 1, I 0]

createAndCredit :: BuiltinByteString -> Integer -> Data
createAndCredit op amount = Constr 2 [bData op, I amount, I 1, I 2, I 0]

creditExisting :: Integer -> Integer -> Data
creditExisting i r = Constr 0 [I i, I r]

createCredit :: Integer -> Data
createCredit m = Constr 1 [I m]

witnessOf :: [BuiltinByteString] -> BuiltinByteString -> Data
witnessOf peaks tailBag = some (Constr 0 [List (bData <$> peaks), bData tailBag])

mergeRedeemer :: BS.ByteString -> Integer -> Integer -> Data -> [Data] -> Data
mergeRedeemer indices rootIn rootOut witness credits =
  Constr 5 [I 0, B indices, I rootIn, I rootOut, witness, List credits]

yieldRedeemer :: Data
yieldRedeemer = Constr 0 []

closedRange :: Integer -> Integer -> POSIXTimeRange
closedRange lo hi = Interval (LowerBound (Finite (POSIXTime lo)) True) (UpperBound (Finite (POSIXTime hi)) True)

-- Positions in the context the ledger builds ---------------------------------------

inputIx :: Tx -> TxOutRef -> Integer
inputIx tx r =
  toInteger . fromMaybe (error "no such input") . elemIndex r . sort $ txInInfoOutRef <$> tx.inputs

redeemerIx :: Tx -> ScriptPurpose -> Integer
redeemerIx tx p =
  toInteger . fromMaybe (error "no such redeemer") . elemIndex p . fmap fst . AssocMap.toList $
    txInfoRedeemers (txInfo tx)

-- A merge transaction ----------------------------------------------------------------

data Merge = Merge
  { nodes :: [NodeSpec]
  -- ^ queue order, head first
  , suffix :: Maybe BuiltinByteString
  -- ^ the last merged node's link
  , state :: CS
  , next :: CS
  , witness :: Data
  , lower :: Integer
  , signers :: [BuiltinByteString]
  , credits :: Tx -> [Data]
  , rootAt :: TxOutRef
  , rootAddress :: Address
  , extraInputs :: [TxInInfo]
  , extraRedeemers :: [(ScriptPurpose, Data)]
  , extraMint :: [(CurrencySymbol, TokenName, Integer)]
  }

-- | The continued state after merging the nodes.
nextOf :: CS -> [NodeSpec] -> Integer -> BuiltinByteString -> CS
nextOf s ns n root =
  s
    { hash = (last ns).key
    , previous = case reverse ns of
        _ : p : _ -> p.key
        _ -> s.hash
    , utxo = (last ns).hdr.hUtxos
    , end = (last ns).hdr.hEnd
    , version = 1
    , count = n
    , mmr = root
    }

single :: NodeSpec -> Merge
single n =
  Merge
    { nodes = [n]
    , suffix = Nothing
    , state = state0
    , next = nextOf state0 [n] 0 zeroRoot
    , witness = none
    , lower = maturity
    , signers = [opA]
    , credits = const []
    , rootAt = rootRef
    , rootAddress = sqAddress
    , extraInputs = []
    , extraRedeemers = []
    , extraMint = []
    }

base :: Merge
base = single nodeA

buildWith :: (Tx -> Data) -> Merge -> Tx
buildWith redeemer m =
  let links = fmap (Just . (.key)) (drop 1 m.nodes) <> [m.suffix]
      nodeIns = zipWith (\n l -> TxInInfo n.ref (nodeOut n l)) m.nodes links
      tx0 =
        emptyTx
          { inputs = TxInInfo m.rootAt (rootOutAt m.rootAddress (rootDatumWith (csData m.state) (Just (head m.nodes).key))) : nodeIns <> m.extraInputs
          , referenceInputs = [TxInInfo lockRef (lockOut idle)]
          , outputs = [rootOutAt m.rootAddress (rootDatumWith (csData m.next) m.suffix)]
          , mint = [(sqCs, blockName n.key, -1) | n <- m.nodes] <> m.extraMint
          , withdrawals = [(mergeCred, 0)]
          , validRange = closedRange m.lower (m.lower + 1_000)
          , signatories = PubKeyHash <$> m.signers
          , redeemers = [(Rewarding mergeCred, yieldRedeemer), (Minting sqCs, I 0)] <> m.extraRedeemers
          }
   in withMintRedeemer (redeemer tx0) tx0

-- | The merge redeemer the merge describes, with every index read off the
-- context.
build :: Merge -> Tx
build m = buildWith (standardRedeemer m) m

standardRedeemer :: Merge -> Tx -> Data
standardRedeemer m tx0 =
  mergeRedeemer
    (BS.pack [fromInteger (inputIx tx0 n.ref) | n <- m.nodes])
    (inputIx tx0 m.rootAt)
    0
    m.witness
    (m.credits tx0)

withMintRedeemer :: Data -> Tx -> Tx
withMintRedeemer r tx = tx {redeemers = [(p, if p == Minting sqCs then r else d) | (p, d) <- tx.redeemers]}

withRedeemer :: ScriptPurpose -> Data -> Tx -> Tx
withRedeemer purpose r tx = tx {redeemers = [(p, if p == purpose then r else d) | (p, d) <- tx.redeemers]}

-- | Rebuilds the merge redeemer with one field changed.
redeemerField :: Int -> Data -> Merge -> Tx
redeemerField i d m =
  buildWith
    ( \tx0 -> case standardRedeemer m tx0 of
        Constr tag fields -> Constr tag (take i fields <> [d] <> drop (i + 1) fields)
        other -> other
    )
    m

mergeCase :: String -> Expect -> Tx -> Case
mergeCase label verdict tx =
  Case {name = label, params = parameters, scriptContext = rewardingContext tx mergeCred, expect = verdict}

withRefs :: [TxInInfo] -> Tx -> Tx
withRefs refs tx = tx {referenceInputs = refs}

withOutput :: TxOut -> Tx -> Tx
withOutput o tx = tx {outputs = [o]}

-- | Replaces the input with the given reference.
replaceInput :: TxOutRef -> TxOut -> Tx -> Tx
replaceInput r o tx = tx {inputs = [if i.txInInfoOutRef == r then TxInInfo r o else i | i <- tx.inputs]}

nextDatum :: Merge -> Data
nextDatum m = rootDatumWith (csData m.next) m.suffix

-- Fee-bearing merges ---------------------------------------------------------------

feeNode :: Integer -> NodeSpec
feeNode f = nodeA {hdr = emptyHdr {hFees = f}}

creditMerge :: Integer -> Integer -> Merge
creditMerge f credited =
  (single (feeNode f))
    { extraInputs = [feeIn opA feeRefA]
    , extraRedeemers = [(Spending feeRefA, creditFees credited)]
    , credits = \tx -> [creditExisting (inputIx tx feeRefA) (redeemerIx tx (Spending feeRefA))]
    }

createMerge :: BuiltinByteString -> Integer -> Integer -> Merge
createMerge op f credited =
  (single (feeNode f))
    { extraRedeemers = [(Minting feeCs, createAndCredit op credited)]
    , extraMint = [(feeCs, feeName op, 1)]
    , credits = \tx -> [createCredit (redeemerIx tx (Minting feeCs))]
    }

-- | Two nodes, inputs in reverse queue order, two producers, each with its
-- own fee account, and a live suffix after the merged prefix.
batch :: NodeSpec -> NodeSpec -> Integer -> Integer -> Merge
batch first second creditFirst creditSecond =
  let ns = [first, second]
      sfx = Just keyC
   in Merge
        { nodes = ns
        , suffix = sfx
        , state = state0
        , next = nextOf state0 ns 0 zeroRoot
        , witness = none
        , lower = maturity
        , signers = [opA, opB]
        , credits = \tx ->
            [ creditExisting (inputIx tx feeRefA) (redeemerIx tx (Spending feeRefA))
            , creditExisting (inputIx tx feeRefB) (redeemerIx tx (Spending feeRefB))
            ]
        , rootAt = rootRef
        , rootAddress = sqAddress
        , extraInputs = [feeIn first.hdr.hOperator feeRefA, feeIn second.hdr.hOperator feeRefB]
        , extraRedeemers = [(Spending feeRefA, creditFees creditFirst), (Spending feeRefB, creditFees creditSecond)]
        , extraMint = []
        }

batchA, batchB :: NodeSpec
batchA = nodeA {hdr = emptyHdr {hFees = 12}}
batchB = nodeB {hdr = (nodeB.hdr) {hFees = 17}}

batchMerge :: Merge
batchMerge = batch batchA batchB 12 17

-- MMR merges ------------------------------------------------------------------------

-- | A first withdrawal block appended to an empty MMR.
firstAppend :: Merge
firstAppend =
  let n = nodeA {hdr = withdrawalHdr}
      root = bagStep (leafHash canonicalRoot emptyRoot) zeroRoot
   in (single n)
        { next = nextOf state0 [n] 1 root
        , witness = witnessOf [] zeroRoot
        }

-- | A second event block, carrying the first leaf as a peak.
secondAppend :: Merge
secondAppend =
  let firstLeaf = leafHash canonicalRoot emptyRoot
      firstRoot = bagStep firstLeaf zeroRoot
      s = state0 {count = 1, mmr = firstRoot}
      n = nodeA {hdr = withdrawalHdr {hWithdrawals = secondRoot}}
      root = bagStep (nodeHash firstLeaf (leafHash secondRoot emptyRoot)) zeroRoot
   in (single n)
        { state = s
        , next = nextOf s [n] 2 root
        , witness = witnessOf [firstLeaf] zeroRoot
        }

-- | Two event blocks appended in one merge, from an empty MMR.
twoAppends :: Merge
twoAppends =
  let a = nodeA {hdr = withdrawalHdr}
      b = nodeB {hdr = (nodeB.hdr) {hForced = canonicalRoot}}
      root = bagStep (nodeHash (leafHash canonicalRoot emptyRoot) (leafHash emptyRoot canonicalRoot)) zeroRoot
   in (batch a b 0 0)
        { next = nextOf state0 [a, b] 2 root
        , witness = witnessOf [] zeroRoot
        , extraInputs = []
        , extraRedeemers = []
        , credits = const []
        }

-- Cases ------------------------------------------------------------------------------

cases :: [Case]
cases = accepting <> lockCases <> structureCases <> rootCases <> outputCases <> nodeCases <> timeCases <> mmrCases <> creditCases <> batchCases <> shapeCases

accepting :: [Case]
accepting =
  [ mergeCase "merges the head, producer signs at maturity" Accept (build base)
  , mergeCase "merges a head whose challenge was published" Accept (build (single nodeA {challenge = published}))
  , mergeCase
      "merges permissionlessly at the end of the priority window"
      Accept
      (build base {lower = permissionless, signers = [stranger]})
  , mergeCase "appends a withdrawal block to the MMR, permissionless" Accept (build firstAppend {lower = permissionless, signers = []})
  , mergeCase "appends a second event block with a carry peak" Accept (build secondAppend)
  , mergeCase "appends two event blocks in one merge" Accept (build twoAppends)
  , mergeCase "credits an existing fee account" Accept (build (creditMerge 2_500_000 2_500_000))
  , mergeCase "creates and credits a fee account" Accept (build (createMerge opA 2_500_000 2_500_000))
  , mergeCase "batch credits two producers, inputs in reverse queue order, suffix kept" Accept (build batchMerge)
  , mergeCase
      "batch of one producer credits the sum once"
      Accept
      ( build
          (batch batchA (batchB {hdr = (batchB.hdr) {hOperator = opA}}) 29 0)
            { credits = \tx -> [creditExisting (inputIx tx feeRefA) (redeemerIx tx (Spending feeRefA))]
            , extraInputs = [feeIn opA feeRefA]
            , extraRedeemers = [(Spending feeRefA, creditFees 29)]
            , signers = [opA]
            }
      )
  , mergeCase
      "batch with a fee-free node credits the other only"
      Accept
      ( build
          (batch (batchA {hdr = emptyHdr}) batchB 0 17)
            { credits = \tx -> [creditExisting (inputIx tx feeRefB) (redeemerIx tx (Spending feeRefB))]
            , extraInputs = [feeIn opB feeRefB]
            , extraRedeemers = [(Spending feeRefB, creditFees 17)]
            }
      )
  , mergeCase
      "root first among inputs, wallet input, other reference inputs"
      Accept
      ( withRefs
          [TxInInfo (refAt 0x3f 0) (TxOut wallet (adaValue 2_000_000) NoOutputDatum Nothing), TxInInfo lockRef (lockOut idle), TxInInfo (refAt 0x41 0) (TxOut wallet (value 2_000_000 [(hubCs, TokenName "other", 1)]) NoOutputDatum Nothing)]
          (build base {rootAt = refAt 0x01 0, extraInputs = [walletIn walletRef]})
      )
  , mergeCase
      "root at a staked script address"
      Accept
      (build base {rootAddress = Address (ScriptCredential (ScriptHash sqHash)) (Just (StakingHash (PubKeyCredential (PubKeyHash opA))))})
  , mergeCase
      "a negative fee input index reads the first input, as drop_list does"
      Accept
      ( build
          (creditMerge 2_500_000 2_500_000)
            { extraInputs = [feeIn opA (refAt 0x01 0)]
            , extraRedeemers = [(Spending (refAt 0x01 0), creditFees 2_500_000)]
            , credits = \tx -> [creditExisting (-1) (redeemerIx tx (Spending (refAt 0x01 0)))]
            }
      )
  ]

purposes :: [Case]
purposes =
  let tx = build base
      cert = TxCertRegStaking mergeCred Nothing
   in [ Case {name = "minting purpose", params = parameters, scriptContext = mintingContext tx sqCs, expect = Reject}
      , Case
          { name = "spending purpose"
          , params = parameters
          , scriptContext = spendingContext tx {redeemers = (Spending rootRef, I 0) : tx.redeemers} rootRef
          , expect = Reject
          }
      , Case
          { name = "certifying purpose"
          , params = parameters
          , scriptContext = certifyingContext tx {certs = [cert], redeemers = (Certifying 0 cert, I 0) : tx.redeemers} 0
          , expect = Reject
          }
      ]

lockCases :: [Case]
lockCases =
  let tx = build base
      lockWith o = withRefs [TxInInfo lockRef o] tx
   in [ mergeCase "no correction lock" Reject (withRefs [] tx)
      , mergeCase "two correction locks" Reject (withRefs [TxInInfo lockRef (lockOut idle), TxInInfo (refAt 0x41 0) (lockOut idle)] tx)
      , mergeCase "correction lock Locked" Reject (lockWith (lockOut locked))
      , mergeCase "correction lock Idle with a field" Reject (lockWith (lockOut (Constr 0 [I 0])))
      , mergeCase "correction lock at another script" Reject (lockWith (lockOut idle) {txOutAddress = scriptAddress lowHash})
      , mergeCase
          "correction lock with a stake credential"
          Reject
          (lockWith (lockOut idle) {txOutAddress = Address (ScriptCredential (ScriptHash lockHash)) (Just (StakingHash (PubKeyCredential (PubKeyHash opA))))})
      , mergeCase
          "correction lock holds another token"
          Reject
          (lockWith (lockOut idle) {txOutValue = value 2_000_000 [(hubCs, lockName, 1), (lowCs, TokenName "x", 1)]})
      , mergeCase "correction lock with a reference script" Reject (lockWith (lockOut idle) {txOutReferenceScript = Just (ScriptHash lowHash)})
      , mergeCase
          "correction lock token held twice is no lock"
          Reject
          (lockWith (lockOut idle) {txOutValue = value 2_000_000 [(hubCs, lockName, 2)]})
      , mergeCase
          "correction lock beside a second holder of two tokens"
          Accept
          (withRefs [TxInInfo lockRef (lockOut idle), TxInInfo (refAt 0x41 0) (lockOut idle) {txOutValue = value 2_000_000 [(hubCs, lockName, 2)]}] tx)
      ]

structureCases :: [Case]
structureCases =
  let tx = build base
   in [ mergeCase "mint redeemer of another arm" Reject (withMintRedeemer (Constr 2 [I 0, I 0, I 0, B "", I 0, I 0]) tx)
      , mergeCase "no state-queue mint redeemer" Reject tx {redeemers = [(Rewarding mergeCred, yieldRedeemer)]}
      , mergeCase "an extra mint under the queue policy" Reject (build base {extraMint = [(sqCs, TokenName "extra", 1)]})
      , mergeCase
          "an unaccounted queue input"
          Reject
          (build base {extraInputs = [TxInInfo nodeRefC (nodeOut nodeA {key = keyC} Nothing)]})
      , mergeCase "no header index" Reject (redeemerField 1 (B "") base)
      , mergeCase "a repeated header index" Reject (redeemerField 1 (B (BS.pack [0, 0])) base)
      ]

rootCases :: [Case]
rootCases =
  let firstRoot = base {rootAt = refAt 0x01 0}
      tx = build base
      rootDatum = rootDatumWith (csData state0) (Just keyA)
   in [ mergeCase "root index -1 with the root first" Reject (redeemerField 2 (I (-1)) firstRoot)
      , mergeCase "root index at the node" Reject (redeemerField 2 (I (inputIx tx nodeRefA)) base)
      , mergeCase "root index past the end" Reject (redeemerField 2 (I 9) base)
      , mergeCase
          "root input without the confirmed-state token"
          Reject
          (replaceInput rootRef (TxOut sqAddress (value 2_000_000 [(sqCs, TokenName "other", 1)]) (inline rootDatum) Nothing) tx)
      , mergeCase
          "root datum by hash"
          Reject
          ( (replaceInput rootRef (rootOutAt sqAddress rootDatum) {txOutDatum = OutputDatumHash (DatumHash (bytes 32 0x0d))} tx)
              {datums = [(DatumHash (bytes 32 0x0d), Datum (dataToBuiltinData rootDatum))]}
          )
      , mergeCase
          "root datum a Node element"
          Reject
          (replaceInput rootRef (rootOutAt sqAddress (Constr 0 [Constr 1 [csData state0], linkData (Just keyA)])) tx)
      , mergeCase
          "root state with an extra field"
          (ShapeOnly "the spent root sits under the confirmed-state token, and the continued root is rebuilt field by field, so nothing of the spent shape survives")
          (replaceInput rootRef (rootOutAt sqAddress (rootDatumWith (Constr 0 [bData confirmedHash, bData opA, bData canonicalRoot, I 0, I 1_000, I 1, I 0, bData zeroRoot, I 0]) (Just keyA))) tx)
      , mergeCase
          "root state prev_header_hash an integer"
          (ShapeOnly "the spent root sits under the confirmed-state token, and the continued root is rebuilt field by field, so nothing of the spent shape survives")
          (replaceInput rootRef (rootOutAt sqAddress (rootDatumWith (Constr 0 [bData confirmedHash, I 0, bData canonicalRoot, I 0, I 1_000, I 1, I 0, bData zeroRoot]) (Just keyA))) tx)
      , mergeCase
          "root element with an extra field"
          (ShapeOnly "the spent root sits under the confirmed-state token, and the continued root is rebuilt field by field, so nothing of the spent shape survives")
          (replaceInput rootRef (rootOutAt sqAddress (Constr 0 [Constr 0 [csData state0], linkData (Just keyA), I 0])) tx)
      , mergeCase
          "root link with an extra field"
          (ShapeOnly "the spent root sits under the confirmed-state token, and the continued root is rebuilt field by field, so nothing of the spent shape survives")
          (replaceInput rootRef (rootOutAt sqAddress (Constr 0 [Constr 0 [csData state0], Constr 0 [bData keyA, I 0]])) tx)
      , mergeCase
          "root links to no node"
          Reject
          (replaceInput rootRef (rootOutAt sqAddress (rootDatumWith (csData state0) Nothing)) tx)
      ]

outputCases :: [Case]
outputCases =
  let tx = build base
      out = rootOutAt sqAddress (nextDatum base)
      nextWith f = withOutput (rootOutAt sqAddress (rootDatumWith (csData (f base.next)) Nothing)) tx
   in [ mergeCase "output index -1" Reject (redeemerField 3 (I (-1)) base)
      , mergeCase "output index past the end" Reject (redeemerField 3 (I 1) base)
      , mergeCase
          "continued root second of two outputs"
          Accept
          (redeemerField 3 (I 1) base) {outputs = [TxOut wallet (adaValue 2_000_000) NoOutputDatum Nothing, out]}
      , mergeCase "continued root under another name" Reject (withOutput out {txOutValue = value 2_000_000 [(sqCs, TokenName "MIDGARD_CONFIRMED_STATF", 1)]} tx)
      , mergeCase "continued root holds another token" Reject (withOutput out {txOutValue = value 2_000_000 [(sqCs, csName, 1), (feeCs, TokenName "x", 1)]} tx)
      , mergeCase "continued root holds the token twice" Reject (withOutput out {txOutValue = value 2_000_000 [(sqCs, csName, 2)]} tx)
      , mergeCase "continued root at another script" Reject (withOutput out {txOutAddress = scriptAddress lowHash} tx)
      , mergeCase
          "continued root with a stake credential"
          Reject
          (withOutput out {txOutAddress = Address (ScriptCredential (ScriptHash sqHash)) (Just (StakingHash (PubKeyCredential (PubKeyHash opA))))} tx)
      , mergeCase "continued root with a reference script" Reject (withOutput out {txOutReferenceScript = Just (ScriptHash lowHash)} tx)
      , mergeCase "continued root without a datum" Reject (withOutput out {txOutDatum = NoOutputDatum} tx)
      , mergeCase "continued root a Node element" Reject (withOutput (rootOutAt sqAddress (Constr 0 [Constr 1 [csData base.next], none])) tx)
      , mergeCase "continued root element with an extra field" Reject (withOutput (rootOutAt sqAddress (Constr 0 [Constr 0 [csData base.next], none, I 0])) tx)
      , mergeCase "continued Root with an extra field" Reject (withOutput (rootOutAt sqAddress (Constr 0 [Constr 0 [csData base.next, I 0], none])) tx)
      , mergeCase "continued root links on" Reject (withOutput (rootOutAt sqAddress (rootDatumWith (csData base.next) (Just keyC))) tx)
      , mergeCase "continued root link None with a field" Reject (withOutput (rootOutAt sqAddress (Constr 0 [Constr 0 [csData base.next], Constr 1 [I 0]])) tx)
      , mergeCase "continued state header_hash" Reject (nextWith (\c -> c {hash = keyC}))
      , mergeCase "continued state prev_header_hash" Reject (nextWith (\c -> c {previous = keyC}))
      , mergeCase "continued state utxo_root" Reject (nextWith (\c -> c {utxo = secondRoot}))
      , mergeCase "continued state start_time" Reject (nextWith (\c -> c {start = 1}))
      , mergeCase "continued state end_time" Reject (nextWith (\c -> c {end = 1_999}))
      , mergeCase "continued state protocol_version" Reject (nextWith (\c -> c {version = 0}))
      , mergeCase "continued state event_blocks_count" Reject (nextWith (\c -> c {count = 1}))
      , mergeCase "continued state mmr_root" Reject (nextWith (\c -> c {mmr = canonicalRoot}))
      , mergeCase
          "continued state with an extra field"
          Reject
          (withOutput (rootOutAt sqAddress (rootDatumWith (Constr 0 [bData keyA, bData confirmedHash, bData canonicalRoot, I 0, I 2_000, I 1, I 0, bData zeroRoot, I 0]) Nothing)) tx)
      ]

nodeCases :: [Case]
nodeCases =
  let tx = build base
      nodeWith n = replaceInput nodeRefA (nodeOut n Nothing) tx
      plainOut = nodeOut nodeA Nothing
   in [ mergeCase
          "node holds a token of a lower policy"
          Reject
          (replaceInput nodeRefA plainOut {txOutValue = value 2_000_000 [(lowCs, TokenName "x", 1), (sqCs, blockName keyA, 1)]} tx)
      , mergeCase "node token named by another key" Reject (replaceInput nodeRefA plainOut {txOutValue = value 2_000_000 [(sqCs, blockName keyC, 1)]} tx)
      , mergeCase "node token held twice" Reject (replaceInput nodeRefA plainOut {txOutValue = value 2_000_000 [(sqCs, blockName keyA, 2)]} tx)
      , mergeCase "node burned twice" Reject tx {mint = [(sqCs, blockName keyA, -2)]}
      , mergeCase "node datum by hash" Reject ((replaceInput nodeRefA plainOut {txOutDatum = OutputDatumHash (DatumHash (bytes 32 0x0e))} tx) {datums = [(DatumHash (bytes 32 0x0e), Datum (dataToBuiltinData (nodeDatum nodeA Nothing)))]})
      , mergeCase "node marked with proven fraud" Reject (nodeWith nodeA {proven = some (B "fraud")})
      , mergeCase "node under a live challenge" Reject (nodeWith nodeA {challenge = challenged})
      , mergeCase "node challenge None with a field" Reject (nodeWith nodeA {challenge = Constr 1 [I 0]})
      , mergeCase "node challenge Published with an extra field" (ShapeOnly "the node is burned here; of its challenge only whether it is Published is read") (nodeWith nodeA {challenge = some (Constr 1 [bData (bytes 32 0xd0), I 0])})
      , mergeCase "node challenge Some with an extra field" Reject (nodeWith nodeA {challenge = Constr 0 [Constr 1 [bData (bytes 32 0xd0)], I 0]})
      ]

timeCases :: [Case]
timeCases =
  [ mergeCase "one millisecond before maturity" Reject (build base {lower = maturity - 1})
  , mergeCase "maturity measured from end_time" Reject (build base {lower = 2_000 + 900_000})
  , mergeCase "in the priority window, unsigned by the producer" Reject (build base {signers = [stranger]})
  , mergeCase
      "permissionless one millisecond before the window ends"
      Reject
      (build base {lower = permissionless - 1, signers = [stranger]})
  , mergeCase
      "validity range without a lower bound"
      Reject
      (build base) {validRange = Interval (LowerBound NegInf True) (UpperBound (Finite (POSIXTime maturity)) True)}
  ]

mmrCases :: [Case]
mmrCases =
  [ mergeCase "witness for a block with no MMR entry" Reject (build base {witness = witnessOf [] zeroRoot})
  , mergeCase "no witness for a withdrawal block" Reject (build firstAppend {witness = none})
  , mergeCase
      "forged witness tail bag"
      Reject
      ( let n = nodeA {hdr = withdrawalHdr}
         in build
              (single n)
                { next = nextOf state0 [n] 1 (bagStep (leafHash canonicalRoot emptyRoot) canonicalRoot)
                , witness = witnessOf [] canonicalRoot
                }
      )
  , mergeCase
      "tail bag of 31 bytes"
      Reject
      ( let n = nodeA {hdr = withdrawalHdr}
            short = bytes 31 0
         in build
              (single n)
                { state = state0 {mmr = short}
                , next = nextOf (state0 {mmr = short}) [n] 1 (bagStep (leafHash canonicalRoot emptyRoot) short)
                , witness = witnessOf [] short
                }
      )
  , mergeCase "witness carries a wrong peak" Reject (build secondAppend {witness = witnessOf [secondRoot] zeroRoot})
  , mergeCase "witness misses the carry peak" Reject (build secondAppend {witness = witnessOf [] zeroRoot})
  ]

creditCases :: [Case]
creditCases =
  [ mergeCase "no credit for positive fees" Reject (build (creditMerge 2_500_000 2_500_000) {credits = const []})
  , mergeCase "a credit for zero fees" Reject (build (createMerge opA 0 0))
  , mergeCase "CreditFees amount differs" Reject (build (creditMerge 2_500_000 2_500_001))
  , mergeCase "CreateAndCredit amount differs" Reject (build (createMerge opA 2_500_000 2_499_999))
  , mergeCase "CreateAndCredit operator differs" Reject (build (createMerge opB 2_500_000 2_500_000))
  , mergeCase
      "fee mint redeemer CloseEmptyAccount"
      Reject
      (withRedeemer (Minting feeCs) (Constr 3 [toData rootRef, I 1]) (build (createMerge opA 2_500_000 2_500_000)))
  , mergeCase
      "fee spend redeemer ListStateTransition"
      Reject
      (withRedeemer (Spending feeRefA) (Constr 0 []) (build (creditMerge 2_500_000 2_500_000)))
  , mergeCase
      "fee spend redeemer ClaimFees"
      Reject
      (withRedeemer (Spending feeRefA) (Constr 2 [I 2_500_000]) (build (creditMerge 2_500_000 2_500_000)))
  , mergeCase
      "fee input of another operator"
      Reject
      (build (creditMerge 2_500_000 2_500_000) {extraInputs = [feeIn opB feeRefA]})
  , mergeCase
      "fee input without a fee token"
      Reject
      (build (creditMerge 2_500_000 2_500_000) {extraInputs = [walletIn feeRefA]})
  , mergeCase
      "credit redeemer index names another spend"
      Reject
      ( build
          (creditMerge 2_500_000 2_500_000)
            { extraInputs = [feeIn opA feeRefA, walletIn walletRef]
            , extraRedeemers = [(Spending feeRefA, creditFees 2_500_000), (Spending walletRef, creditFees 2_500_000)]
            , credits = \t -> [creditExisting (inputIx t feeRefA) (redeemerIx t (Spending walletRef))]
            }
      )
  , mergeCase
      "credit redeemer index -1"
      Reject
      ((build (creditMerge 2_500_000 2_500_000)) `withCredits` [creditExisting 2 (-1)])
  , mergeCase
      "create redeemer index names the queue's mint redeemer"
      Reject
      ( build
          (createMerge opA 2_500_000 2_500_000)
            {credits = \t -> [createCredit (redeemerIx t (Minting sqCs))]}
      )
  , mergeCase
      "a credit beyond the totals"
      Reject
      ( build
          (creditMerge 2_500_000 2_500_000)
            { credits = \t ->
                [ creditExisting (inputIx t feeRefA) (redeemerIx t (Spending feeRefA))
                , creditExisting (inputIx t feeRefA) (redeemerIx t (Spending feeRefA))
                ]
            }
      )
  , mergeCase "credit approach of another constructor" Reject ((build (creditMerge 2_500_000 2_500_000)) `withCredits` [Constr 2 [I 2, I 0]])
  ]

-- | Replaces the fee credits of the merge redeemer.
withCredits :: Tx -> [Data] -> Tx
withCredits tx cs =
  tx
    { redeemers =
        [ (p, if p == Minting sqCs then replaceCredits d else d)
        | (p, d) <- tx.redeemers
        ]
    }
  where
    replaceCredits (Constr tag fields) = Constr tag (take 5 fields <> [List cs])
    replaceCredits other = other

batchCases :: [Case]
batchCases =
  [ mergeCase "batch without the second producer's signature" Reject (build batchMerge {signers = [opA]})
  , mergeCase "batch undercredits the second producer" Reject (build (batch batchA batchB 12 16))
  , mergeCase "batch with a challenged successor" Reject (build (batch batchA batchB {challenge = challenged} 12 17))
  , mergeCase "batch with a marked successor" Reject (build (batch batchA batchB {proven = some (B "fraud")} 12 17))
  , mergeCase "batch with an immature successor" Reject (build (batch batchA batchB {blockTime = headBlockTime + 1} 12 17))
  , mergeCase "batch names the head twice" Reject (redeemerField 1 (B (BS.pack [1, 1])) batchMerge)
  , mergeCase "batch indices in reverse order" Reject (redeemerField 1 (B (BS.pack [0, 1])) batchMerge)
  , mergeCase "batch credits in descending producer order" Reject (build batchMerge {credits = \t -> reverse (batchMerge.credits t)})
  , mergeCase "batch stops before the last burned node" Reject (redeemerField 1 (B (BS.pack [1])) batchMerge)
  ]

shapeCases :: [Case]
shapeCases =
  let tx = build base
   in [ mergeCase
          "own redeemer with a field"
          (ShapeOnly "the yield's own redeemer carries nothing and no script reads it")
          (withRedeemer (Rewarding mergeCred) (Constr 0 [I 0]) tx)
      , mergeCase
          "own redeemer an integer"
          (ShapeOnly "the yield's own redeemer carries nothing and no script reads it")
          (withRedeemer (Rewarding mergeCred) (I 0) tx)
      , mergeCase "mint redeemer with an extra field" Reject (onMergeFields (<> [I 9]) tx)
      , mergeCase "mint redeemer with a field too few" Reject (onMergeFields (take 5) tx)
      , mergeCase
          "mint redeemer yield index of the wrong kind"
          (ProvenRedundant "C3: the state-queue mint policy runs beside this yield and reads field 0 as an integer")
          (redeemerField 0 (B "") base)
      , mergeCase "MMR witness None with a field" Reject (redeemerField 4 (Constr 1 [I 0]) base)
      , mergeCase "MMR witness of constructor 2" Reject (redeemerField 4 (Constr 2 []) base)
      , mergeCase "MMR witness Some with an extra field" Reject (redeemerField 4 (Constr 0 [appendWitness [] zeroRoot, I 0]) firstAppend)
      , mergeCase "MMR witness record of constructor 1" Reject (redeemerField 4 (some (Constr 1 [List [], bData zeroRoot])) firstAppend)
      , mergeCase "MMR witness record with an extra field" Reject (redeemerField 4 (some (Constr 0 [List [], bData zeroRoot, I 0])) firstAppend)
      , mergeCase "MMR witness record with a field too few" Reject (redeemerField 4 (some (Constr 0 [List []])) firstAppend)
      , mergeCase "MMR carry peaks not a list" Reject (redeemerField 4 (some (Constr 0 [I 0, bData zeroRoot])) firstAppend)
      , mergeCase "MMR carry peak of the wrong kind" Reject (redeemerField 4 (some (Constr 0 [List [I 0], bData zeroRoot])) secondAppend)
      , mergeCase "MMR tail bag of the wrong kind" Reject (redeemerField 4 (some (Constr 0 [List [], I 0])) firstAppend)
      , mergeCase
          "credit approach with an extra field"
          Reject
          ( let m = creditMerge 2_500_000 2_500_000
                t = build m
             in t `withCredits` [Constr 0 [I (inputIx t feeRefA), I (redeemerIx t (Spending feeRefA)), I 0]]
          )
      , mergeCase
          "credit approach with a field too few"
          Reject
          (let t = build (creditMerge 2_500_000 2_500_000) in t `withCredits` [Constr 0 [I (inputIx t feeRefA)]])
      , mergeCase
          "credit input index of the wrong kind"
          Reject
          (let t = build (creditMerge 2_500_000 2_500_000) in t `withCredits` [Constr 0 [B "", I (redeemerIx t (Spending feeRefA))]])
      , mergeCase
          "credit redeemer index of the wrong kind"
          Reject
          (let t = build (creditMerge 2_500_000 2_500_000) in t `withCredits` [Constr 0 [I (inputIx t feeRefA), B ""]])
      , mergeCase
          "create credit with an extra field"
          Reject
          (let t = build (createMerge opA 2_500_000 2_500_000) in t `withCredits` [Constr 1 [I (redeemerIx t (Minting feeCs)), I 0]])
      , mergeCase "create credit with no field" Reject (build (createMerge opA 2_500_000 2_500_000) `withCredits` [Constr 1 []])
      , mergeCase "create credit index of the wrong kind" Reject (build (createMerge opA 2_500_000 2_500_000) `withCredits` [Constr 1 [B ""]])
      , mergeCase "a credit that is not a constructor" Reject (build (creditMerge 2_500_000 2_500_000) `withCredits` [I 0])
      , mergeCase "credits not a list" Reject (redeemerField 5 (I 0) base)
      , mergeCase "header indices of the wrong kind" Reject (redeemerField 1 (I 0) base)
      , mergeCase "root input index of the wrong kind" Reject (redeemerField 2 (B "") base)
      , mergeCase "root output index of the wrong kind" Reject (redeemerField 3 (B "") base)
      , mergeCase "MMR witness not a constructor" Reject (redeemerField 4 (I 0) base)
      , mergeCase
          "CreditFees with an extra field"
          (ShapeOnly "the yield reads the constructor index and the credited amount, the fee-accounts spend validator the first three fields; no script reads a fourth field, it reaches no output, and nothing decodes this redeemer off chain")
          (withRedeemer (Spending feeRefA) (Constr 1 [I 2_500_000, I 1, I 0, I 0]) (build (creditMerge 2_500_000 2_500_000)))
      , mergeCase
          "CreateAndCredit with an unread field of the wrong kind"
          (ShapeOnly "the yield reads the constructor index, the operator and the credited amount (fields 0 and 1); field 2 is the fee-accounts mint policy's anchor output index, which that policy reads as an integer, and nothing the yield checks or writes comes from it")
          (withRedeemer (Minting feeCs) (Constr 2 [bData opA, I 2_500_000, B "", I 2, I 0]) (build (createMerge opA 2_500_000 2_500_000)))
      ]

-- | The merge transaction with the fields of its mint redeemer edited.
onMergeFields :: ([Data] -> [Data]) -> Tx -> Tx
onMergeFields f tx = tx {redeemers = [(p, case d of Constr t fs | p == Minting sqCs -> Constr t (f fs); _ -> d) | (p, d) <- tx.redeemers]}

appendWitness :: [BuiltinByteString] -> BuiltinByteString -> Data
appendWitness peaks tailBag = Constr 0 [List (bData <$> peaks), bData tailBag]
