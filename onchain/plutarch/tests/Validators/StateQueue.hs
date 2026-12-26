module Validators.StateQueue (tests) where

import Data.ByteString qualified as BS
import Data.Word (Word8)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx

bytes :: Int -> Word8 -> BuiltinByteString
bytes n w = toBuiltin (BS.replicate n w)

hash28 :: Word8 -> BuiltinByteString
hash28 = bytes 28

bData :: BuiltinByteString -> Data
bData = B . fromBuiltin

hubHash, lockHash, sqHash, spendHash, authHash, availHash, fraudHash, otherHash :: BuiltinByteString
hubHash = hash28 0xbb
lockHash = hash28 0xee
sqHash = hash28 0xdd
spendHash = hash28 0x5a
authHash = hash28 0xa1
availHash = hash28 0xa7
fraudHash = hash28 0xf1
otherHash = hash28 0x44

commitHash, fraudYieldHash, unavailableHash, mergeHash :: BuiltinByteString
commitHash = hash28 0xc1
fraudYieldHash = hash28 0xc2
unavailableHash = hash28 0xc3
mergeHash = hash28 0xc4

hubCs, sqCs, authCs, availCs, fraudCs, otherCs :: CurrencySymbol
hubCs = CurrencySymbol hubHash
sqCs = CurrencySymbol sqHash
authCs = CurrencySymbol authHash
availCs = CurrencySymbol availHash
fraudCs = CurrencySymbol fraudHash
otherCs = CurrencySymbol otherHash

hubName, lockName, rootName :: TokenName
hubName = TokenName "MIDGARD_HUB_ORACLE"
lockName = TokenName "MIDGARD_CORRECTION_LOCK"
rootName = TokenName "MIDGARD_CONFIRMED_STATE"

refAt :: Word8 -> Integer -> TxOutRef
refAt w = TxOutRef (TxId (bytes 32 w))

walletRef, laterRef, initRef, rootRef, lockRef, hubRef, nodeRef, yieldRef, proofRef, earlyRef :: TxOutRef
walletRef = refAt 0x22 0
laterRef = refAt 0xf0 3
initRef = refAt 0x55 1
rootRef = refAt 0x60 0
lockRef = refAt 0x88 0
hubRef = refAt 0x77 0
nodeRef = refAt 0x99 0
yieldRef = refAt 0x30 0
proofRef = refAt 0x40 0
earlyRef = refAt 0x10 0

scriptAddress :: BuiltinByteString -> Address
scriptAddress h = Address (ScriptCredential (ScriptHash h)) Nothing

sqAddress, lockAddress, hubAddress, wallet :: Address
sqAddress = scriptAddress spendHash
lockAddress = scriptAddress lockHash
hubAddress = scriptAddress hubHash
wallet = Address (PubKeyCredential (PubKeyHash (hash28 0x77))) Nothing

inline :: Data -> OutputDatum
inline d = OutputDatum (Datum (dataToBuiltinData d))

walletOut :: TxOut
walletOut = TxOut wallet (adaValue 3_000_000) NoOutputDatum Nothing

walletIn :: TxOutRef -> TxInInfo
walletIn ref = TxInInfo ref (TxOut wallet (adaValue 5_000_000) NoOutputDatum Nothing)

t0 :: Integer
t0 = 1_700_000_000_000

closedRange :: Integer -> Integer -> POSIXTimeRange
closedRange lo hi = Interval (LowerBound (Finite (POSIXTime lo)) True) (UpperBound (Finite (POSIXTime hi)) False)

-- Linked-list datums --------------------------------------------------------

none :: Data
none = Constr 1 []

some :: BuiltinByteString -> Data
some b = Constr 0 [bData b]

rootDatum :: Data -> Data
rootDatum d = Constr 0 [Constr 0 [d], none]

nodeDatumWith :: Data -> Data -> Data
nodeDatumWith d link = Constr 0 [Constr 1 [d], link]

genesisHash, emptyRoot, emptyMmr :: BuiltinByteString
genesisHash = bytes 28 0
emptyRoot = toBuiltin (BS.pack [0x0e, 0x57, 0x51, 0xc0, 0x26, 0xe5, 0x43, 0xb2, 0xe8, 0xab, 0x2e, 0xb0, 0x60, 0x99, 0xda, 0xa1, 0xd1, 0xe5, 0xdf, 0x47, 0x77, 0x8f, 0x77, 0x87, 0xfa, 0xab, 0x45, 0xcd, 0xf1, 0x2f, 0xe3, 0xa8])
emptyMmr = bytes 32 0

genesisFields :: Integer -> [Data]
genesisFields t = [bData genesisHash, bData genesisHash, bData emptyRoot, I t, I t, I 0, I 0, bData emptyMmr]

genesis :: Integer -> Data
genesis t = Constr 0 (genesisFields t)

-- | A well-formed HeaderV1: nine roots, fourteen counts and amounts, two hashes, the version.
header :: Word8 -> Data
header w =
  Constr 0 $
    replicate 9 (bData (bytes 32 w))
      <> fmap I [1, 0, 1, 0, 1, 2, 0, t0 - 1000, t0, 7, 0, 44, 155_381, 0]
      <> [bData (hash28 0x0a), bData (hash28 0x0c), I 1]

-- | A StateQueueNode with the given header, block time, challenge status and fraud marker.
node :: Data -> Integer -> Data -> Data -> Data
node h blockTime challenge fraud = Constr 0 [h, I blockTime, bData (bytes 32 0xdc), challenge, fraud]

-- Mint --------------------------------------------------------------------------

mintParams :: [Data]
mintParams = [bData hubHash, bData lockHash, bData authHash]

mintCase :: String -> Expect -> Tx -> Case
mintCase label verdict tx =
  Case {name = label, params = mintParams, scriptContext = mintingContext tx sqCs, expect = verdict}

withSqRedeemer :: Data -> Tx -> Tx
withSqRedeemer r tx = tx {redeemers = (Minting sqCs, r) : [p | p@(purpose, _) <- tx.redeemers, purpose /= Minting sqCs]}

valueWith :: [(CurrencySymbol, TokenName, Integer)] -> Value
valueWith = value 2_000_000

rootOutWith :: Data -> TxOut
rootOutWith d = TxOut sqAddress (valueWith [(sqCs, rootName, 1)]) (inline d) Nothing

lockOutWith :: Data -> TxOut
lockOutWith d = TxOut lockAddress (valueWith [(hubCs, lockName, 1)]) (inline d) Nothing

idle :: Data
idle = Constr 0 []

hubOut :: TxOut
hubOut = TxOut hubAddress (valueWith [(hubCs, hubName, 1)]) (inline (I 0)) Nothing

-- | A range of 300 seconds from t0, exclusive at the top: genesis at t0 + 299,999.
initUpper :: Integer
initUpper = t0 + 299_999

initTx :: Tx
initTx =
  emptyTx
    { inputs = [walletIn initRef]
    , outputs = [rootOutWith (rootDatum (genesis initUpper)), lockOutWith idle, hubOut]
    , mint = [(sqCs, rootName, 1), (hubCs, lockName, 1), (hubCs, hubName, 1)]
    , validRange = closedRange t0 (t0 + 300_000)
    , redeemers = [(Minting sqCs, initV1 0), (Minting hubCs, I 0)]
    }

initV1 :: Integer -> Data
initV1 i = Constr 0 [I i]

-- | Replaces the root output of 'initTx'.
withRoot :: TxOut -> Tx -> Tx
withRoot r tx = tx {outputs = r : drop 1 tx.outputs}

-- | Replaces the lock output of 'initTx'.
withLock :: TxOut -> Tx
withLock l = initTx {outputs = [rootOutWith (rootDatum (genesis initUpper)), l, hubOut]}

rootDeinitIn :: Data -> TxInInfo
rootDeinitIn d = TxInInfo rootRef (rootOutWith d)

lockIn :: Data -> TxInInfo
lockIn d = TxInInfo lockRef (lockOutWith d)

hubIn :: TxInInfo
hubIn = TxInInfo hubRef hubOut

deinitTx :: Tx
deinitTx =
  emptyTx
    { inputs = [walletIn walletRef, rootDeinitIn (rootDatum (genesis 5)), lockIn idle, hubIn]
    , outputs = [walletOut]
    , mint = [(sqCs, rootName, -1), (hubCs, lockName, -1), (hubCs, hubName, -1)]
    , redeemers = [(Minting sqCs, Constr 1 []), (Minting hubCs, I 0)]
    }

withInputs :: [TxInInfo] -> Tx -> Tx
withInputs is tx = tx {inputs = is}

blockName :: BuiltinByteString -> TokenName
blockName h = TokenName ("MBLC" <> h)

nodeIn :: TxOutRef -> BuiltinByteString -> Data -> TxInInfo
nodeIn ref h d = TxInInfo ref (TxOut sqAddress (valueWith [(sqCs, blockName h, 1)]) (inline d) Nothing)

-- Operational arms: redeemers well-formed for Aiken's cast, each naming the
-- yield reference input at the given index.
commitR, fraudR, unavailableR, mergeR :: Integer -> Data
commitR i = Constr 2 [I i, I 0, I 1, bData (hash28 0x0c), I 1, I 2]
fraudR i =
  Constr 3 [I i, bData (hash28 0x0c), bData (hash28 0x0d), Constr 0 [I 0], I 0, Constr 0 [toData nodeRef, I 0]]
unavailableR i = Constr 4 [I i, bData (hash28 0x0d), B "DACH", Constr 1 [toData nodeRef, I 0]]
mergeR i = Constr 5 [I i, B "\x01", I 0, I 0, none, List []]

yieldRefIn :: TxOutRef -> BuiltinByteString -> TokenName -> TxInInfo
yieldRefIn ref h role = TxInInfo ref (TxOut (scriptAddress h) (valueWith [(authCs, role, 1)]) NoOutputDatum (Just (ScriptHash h)))

yieldTx :: BuiltinByteString -> TokenName -> Data -> Tx
yieldTx h role r =
  emptyTx
    { inputs = [walletIn walletRef]
    , referenceInputs = [yieldRefIn yieldRef h role]
    , outputs = [walletOut]
    , mint = [(sqCs, blockName (hash28 0x0d), 1)]
    , withdrawals = [(ScriptCredential (ScriptHash h), 0)]
    , redeemers = [(Minting sqCs, r), (Rewarding (ScriptCredential (ScriptHash h)), Constr 0 [])]
    }

commitTx :: Tx
commitTx = yieldTx commitHash (TokenName "StateQueueCommitYield") (commitR 0)

withRefs :: [TxInInfo] -> Tx -> Tx
withRefs rs tx = tx {referenceInputs = rs}

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "state_queue"
    [ differentialPort ledger "state_queue.mint.mint" mintCases
    , differentialPort ledger "state_queue.mint.else" purposeCases
    , differentialPort ledger "state_queue.spend.spend" spendCases
    , differentialPort ledger "state_queue.spend.else" spendPurposeCases
    ]

mintCases :: [Case]
mintCases = initCases <> deinitCases <> yieldCases

initCases :: [Case]
initCases =
  [ mintCase "InitV1 root first" Accept initTx
  , mintCase
      "InitV1 root last, lock first, inclusive bounds, among other inputs"
      Accept
      initTx
        { inputs = [walletIn walletRef, walletIn initRef, walletIn laterRef]
        , outputs = [lockOutWith idle, walletOut, hubOut, rootOutWith (rootDatum (genesis (t0 + 300_000)))]
        , mint = [(sqCs, rootName, 1), (hubCs, lockName, 1), (hubCs, hubName, 1), (otherCs, TokenName "x", 5)]
        , validRange = Interval (LowerBound (Finite (POSIXTime t0)) True) (UpperBound (Finite (POSIXTime (t0 + 300_000))) True)
        , redeemers = [(Minting sqCs, initV1 3), (Minting hubCs, I 0)]
        }
  , mintCase "InitV1 at genesis time 0" Accept initTx {validRange = closedRange (-100) 1, outputs = [rootOutWith (rootDatum (genesis 0)), lockOutWith idle, hubOut]}
  , mintCase "InitV1 output index -1" Reject (withSqRedeemer (initV1 (-1)) initTx)
  , mintCase "InitV1 output index past the end" Reject (withSqRedeemer (initV1 3) initTx)
  , mintCase "InitV1 names the lock output" Reject (withSqRedeemer (initV1 1) initTx)
  , mintCase
      "InitV1 root output with a reference script"
      Reject
      (withRoot (TxOut sqAddress (valueWith [(sqCs, rootName, 1)]) (inline (rootDatum (genesis initUpper))) (Just (ScriptHash otherHash))) initTx)
  , mintCase "InitV1 lock token in a wallet output beside another token" Reject initTx {outputs = [rootOutWith (rootDatum (genesis initUpper)), TxOut wallet (valueWith [(hubCs, lockName, 1), (otherCs, TokenName "x", 1)]) NoOutputDatum Nothing, hubOut]}
  , mintCase
      "InitV1 two outputs with one lock token each"
      Reject
      initTx
        { inputs = [walletIn initRef, TxInInfo laterRef (TxOut wallet (valueWith [(hubCs, lockName, 1)]) NoOutputDatum Nothing)]
        , outputs = [rootOutWith (rootDatum (genesis initUpper)), lockOutWith idle, hubOut, lockOutWith idle]
        }
  , mintCase "InitV1 lock at another script" Reject (withLock (TxOut (scriptAddress otherHash) (valueWith [(hubCs, lockName, 1)]) (inline idle) Nothing))
  , mintCase
      "InitV1 lock with a stake credential"
      Reject
      (withLock (TxOut (Address (ScriptCredential (ScriptHash lockHash)) (Just (StakingHash (PubKeyCredential (PubKeyHash otherHash))))) (valueWith [(hubCs, lockName, 1)]) (inline idle) Nothing))
  , mintCase "InitV1 lock holds another token" Reject (withLock (TxOut lockAddress (valueWith [(hubCs, lockName, 1), (otherCs, TokenName "x", 1)]) (inline idle) Nothing))
  , mintCase "InitV1 lock with a reference script" Reject (withLock (TxOut lockAddress (valueWith [(hubCs, lockName, 1)]) (inline idle) (Just (ScriptHash otherHash))))
  , mintCase "InitV1 lock Locked" Reject (withLock (lockOutWith (Constr 1 [bData (hash28 0x0d), Constr 1 [B "DACH"]])))
  , mintCase "InitV1 lock Idle with a field" Reject (withLock (lockOutWith (Constr 0 [I 0])))
  , mintCase
      "InitV1 lock with a datum hash"
      Reject
      (withLock (TxOut lockAddress (valueWith [(hubCs, lockName, 1)]) (OutputDatumHash idleHash) Nothing)) {datums = [(idleHash, Datum (dataToBuiltinData idle))]}
  , mintCase
      "InitV1 mints three lock tokens"
      (ProvenRedundant "C1: the hub oracle policy runs in this transaction and mints as many lock tokens as hub tokens")
      initTx
        { outputs = [rootOutWith (rootDatum (genesis initUpper)), lockOutWith idle, hubOut, TxOut wallet (valueWith [(hubCs, lockName, 2)]) NoOutputDatum Nothing]
        , mint = [(sqCs, rootName, 1), (hubCs, lockName, 3), (hubCs, hubName, 1)]
        }
  , mintCase
      "InitV1 mints two hub tokens"
      Reject
      initTx
        { outputs = [rootOutWith (rootDatum (genesis initUpper)), lockOutWith idle, TxOut hubAddress (valueWith [(hubCs, hubName, 2)]) (inline (I 0)) Nothing]
        , mint = [(sqCs, rootName, 1), (hubCs, lockName, 1), (hubCs, hubName, 2)]
        }
  , mintCase "InitV1 range to infinity" Reject initTx {validRange = Interval (LowerBound (Finite (POSIXTime t0)) True) (UpperBound PosInf True)}
  , mintCase
      "InitV1 range of the maximum length"
      Accept
      (withRoot (rootOutWith (rootDatum (genesis (t0 + 480_000)))) initTx {validRange = closedRange t0 (t0 + 480_001)})
  , mintCase
      "InitV1 range one millisecond too long"
      Reject
      (withRoot (rootOutWith (rootDatum (genesis (t0 + 480_001)))) initTx {validRange = closedRange t0 (t0 + 480_002)})
  , mintCase "InitV1 genesis time before 0" Reject initTx {validRange = closedRange (-100) 0, outputs = [rootOutWith (rootDatum (genesis (-1))), lockOutWith idle, hubOut]}
  , mintCase "InitV1 genesis time off by one" Reject (withRoot (rootOutWith (rootDatum (genesis (initUpper + 1)))) initTx)
  , mintCase "InitV1 root start time differs" Reject (withRoot (rootOutWith (rootDatum (Constr 0 (take 3 (genesisFields initUpper) <> [I 0] <> drop 4 (genesisFields initUpper))))) initTx)
  , mintCase "InitV1 root protocol version 1" Reject (withRoot (rootOutWith (rootDatum (Constr 0 (take 5 (genesisFields initUpper) <> [I 1] <> drop 6 (genesisFields initUpper))))) initTx)
  , mintCase "InitV1 root MMR root differs" Reject (withRoot (rootOutWith (rootDatum (Constr 0 (take 7 (genesisFields initUpper) <> [bData (bytes 32 1)])))) initTx)
  , mintCase "InitV1 root state with a ninth field" Reject (withRoot (rootOutWith (rootDatum (Constr 0 (genesisFields initUpper <> [I 0])))) initTx)
  , mintCase "InitV1 root state under constructor 1" Reject (withRoot (rootOutWith (rootDatum (Constr 1 (genesisFields initUpper)))) initTx)
  , mintCase "InitV1 root datum is a node" Reject (withRoot (rootOutWith (nodeDatumWith (genesis initUpper) none)) initTx)
  , mintCase "InitV1 root links to a node" Reject (withRoot (rootOutWith (Constr 0 [Constr 0 [genesis initUpper], some (hash28 1)])) initTx)
  , mintCase "InitV1 root link None with a field" Reject (withRoot (rootOutWith (Constr 0 [Constr 0 [genesis initUpper], Constr 1 [I 0]])) initTx)
  , mintCase "InitV1 root element with a third field" Reject (withRoot (rootOutWith (Constr 0 [Constr 0 [genesis initUpper], none, I 0])) initTx)
  , mintCase "InitV1 root element under constructor 1" Reject (withRoot (rootOutWith (Constr 1 [Constr 0 [genesis initUpper], none])) initTx)
  , mintCase "InitV1 root data with a second field" Reject (withRoot (rootOutWith (Constr 0 [Constr 0 [genesis initUpper, I 0], none])) initTx)
  , mintCase
      "InitV1 root with a datum hash"
      Reject
      (withRoot (TxOut sqAddress (valueWith [(sqCs, rootName, 1)]) (OutputDatumHash idleHash) Nothing) initTx) {datums = [(idleHash, Datum (dataToBuiltinData (rootDatum (genesis initUpper))))]}
  , mintCase
      "InitV1 root under another name"
      Reject
      initTx
        { outputs = [TxOut sqAddress (valueWith [(sqCs, TokenName "MIDGARD_CONFIRMED_STATF", 1)]) (inline (rootDatum (genesis initUpper))) Nothing, lockOutWith idle, hubOut]
        , mint = [(sqCs, TokenName "MIDGARD_CONFIRMED_STATF", 1), (hubCs, lockName, 1), (hubCs, hubName, 1)]
        }
  , mintCase
      "InitV1 root holds another token"
      Reject
      (withRoot (TxOut sqAddress (valueWith [(sqCs, rootName, 1), (otherCs, TokenName "x", 1)]) (inline (rootDatum (genesis initUpper))) Nothing) initTx) {mint = [(sqCs, rootName, 1), (hubCs, lockName, 1), (hubCs, hubName, 1), (otherCs, TokenName "x", 1)]}
  , mintCase
      "InitV1 mints a second state-queue token"
      Reject
      initTx
        { outputs = [rootOutWith (rootDatum (genesis initUpper)), lockOutWith idle, hubOut, TxOut wallet (valueWith [(sqCs, TokenName "MBLC", 1)]) NoOutputDatum Nothing]
        , mint = [(sqCs, TokenName "MBLC", 1), (sqCs, rootName, 1), (hubCs, lockName, 1), (hubCs, hubName, 1)]
        }
  , mintCase
      "InitV1 root NFT quantity 2"
      Reject
      (withRoot (TxOut sqAddress (valueWith [(sqCs, rootName, 2)]) (inline (rootDatum (genesis initUpper))) Nothing) initTx) {mint = [(sqCs, rootName, 2), (hubCs, lockName, 1), (hubCs, hubName, 1)]}
  , mintCase "InitV1 output index of the wrong kind" Reject (withSqRedeemer (Constr 0 [B "0"]) initTx)
  , mintCase
      "InitV1 with an extra field"
      (ShapeOnly "the extra field is never read; the output index is still read and checked. The replica decodes this redeemer strictly, but only the deployer can submit InitV1 (it mints the one-shot hub token), so no check is kept for it")
      (withSqRedeemer (Constr 0 [I 0, I 9]) initTx)
  , mintCase
      "InitV1 root at a key address"
      Accept
      (withRoot (TxOut wallet (valueWith [(sqCs, rootName, 1)]) (inline (rootDatum (genesis initUpper))) Nothing) initTx)
  ]

idleHash :: DatumHash
idleHash = DatumHash (bytes 32 0x0b)

deinitCases :: [Case]
deinitCases =
  [ mintCase "Deinit" Accept deinitTx
  , mintCase
      "Deinit root last, beside an input with a state-queue token and another policy"
      Accept
      deinitTx
        { inputs =
            [ walletIn earlyRef
            , lockIn idle
            , hubIn
            , TxInInfo laterRef (TxOut wallet (valueWith [(sqCs, TokenName "MBLC", 1), (otherCs, TokenName "x", 1)]) NoOutputDatum Nothing)
            , TxInInfo (refAt 0xf8 0) (rootOutWith (rootDatum (I 0)))
            ]
        }
  , mintCase "Deinit hub token not burned" Reject deinitTx {mint = [(sqCs, rootName, -1), (hubCs, lockName, -1)], outputs = [walletOut, hubOut]}
  , mintCase "Deinit lock not burned" Reject deinitTx {mint = [(sqCs, rootName, -1), (hubCs, hubName, -1)], outputs = [walletOut, lockOutWith idle]}
  , mintCase "Deinit lock Locked" Reject (withInputs [walletIn walletRef, rootDeinitIn (rootDatum (genesis 5)), lockIn (Constr 1 [bData (hash28 0x0d), Constr 0 [B "x"]]), hubIn] deinitTx)
  , mintCase
      "Deinit lock in a wallet input"
      Reject
      (withInputs [walletIn walletRef, rootDeinitIn (rootDatum (genesis 5)), TxInInfo lockRef (TxOut wallet (valueWith [(hubCs, lockName, 1)]) (inline idle) Nothing), hubIn] deinitTx)
  , mintCase
      "Deinit lock re-created"
      Reject
      deinitTx
        { inputs = [walletIn walletRef, rootDeinitIn (rootDatum (genesis 5)), lockIn idle, hubIn, TxInInfo laterRef (TxOut wallet (valueWith [(hubCs, lockName, 2)]) NoOutputDatum Nothing)]
        , outputs = [walletOut, lockOutWith idle, TxOut wallet (valueWith [(hubCs, lockName, 1)]) NoOutputDatum Nothing]
        }
  , mintCase "Deinit root has a successor" Reject (withInputs [walletIn walletRef, rootDeinitIn (Constr 0 [Constr 0 [I 0], some (hash28 1)]), lockIn idle, hubIn] deinitTx)
  , mintCase "Deinit spends a node, not the root" Reject (withInputs [walletIn walletRef, rootDeinitIn (nodeDatumWith (I 0) none), lockIn idle, hubIn] deinitTx)
  , mintCase
      "Deinit root under another name"
      Reject
      deinitTx
        { inputs = [walletIn walletRef, TxInInfo rootRef (TxOut sqAddress (valueWith [(sqCs, TokenName "OTHER", 1)]) (inline (rootDatum (I 0))) Nothing), lockIn idle, hubIn]
        , mint = [(sqCs, TokenName "OTHER", -1), (hubCs, lockName, -1), (hubCs, hubName, -1)]
        }
  , mintCase
      "Deinit with a block node also spent"
      Reject
      deinitTx
        { inputs = [walletIn walletRef, rootDeinitIn (rootDatum (I 0)), lockIn idle, hubIn, nodeIn nodeRef (hash28 1) (nodeDatumWith (I 0) none)]
        , outputs = [walletOut, TxOut wallet (valueWith [(sqCs, blockName (hash28 1), 1)]) NoOutputDatum Nothing]
        }
  , mintCase
      "Deinit burns a second state-queue token"
      Reject
      deinitTx
        { inputs = [walletIn walletRef, rootDeinitIn (rootDatum (I 0)), lockIn idle, hubIn, TxInInfo laterRef (TxOut wallet (valueWith [(sqCs, TokenName "MBLC", 1), (otherCs, TokenName "x", 1)]) NoOutputDatum Nothing)]
        , mint = [(sqCs, TokenName "MBLC", -1), (sqCs, rootName, -1), (hubCs, lockName, -1), (hubCs, hubName, -1)]
        }
  , mintCase "Deinit with no list input" Reject (withInputs [walletIn walletRef, lockIn idle, hubIn] deinitTx)
  , mintCase
      "Deinit root with a datum hash"
      Reject
      deinitTx
        { inputs = [walletIn walletRef, TxInInfo rootRef (TxOut sqAddress (valueWith [(sqCs, rootName, 1)]) (OutputDatumHash idleHash) Nothing), lockIn idle, hubIn]
        , datums = [(idleHash, Datum (dataToBuiltinData (rootDatum (I 0))))]
        }
  , mintCase
      "Deinit spent root's link None carries a field"
      (ShapeOnly "a spent root's datum is read by position (D1): the link's constructor is None; deinit closes the list")
      (withInputs [walletIn walletRef, rootDeinitIn (Constr 0 [Constr 0 [I 0], Constr 1 [I 0]]), lockIn idle, hubIn] deinitTx)
  , mintCase
      "Deinit with a field"
      (ShapeOnly "Deinit has no field to read; the constructor index still selects the arm. The replica decodes this redeemer strictly, but Deinit cannot run on a real chain (PORT-STATE, Observations), so no check is kept for it")
      (withSqRedeemer (Constr 1 [I 0]) deinitTx)
  ]

yieldCases :: [Case]
yieldCases =
  [ mintCase "CommitBlockHeader" Accept commitTx
  , mintCase
      "CommitBlockHeader, yield reference second, among other withdrawals and redeemers"
      Accept
      commitTx
        { inputs = [walletIn walletRef, nodeIn nodeRef (hash28 1) (rootDatum (I 0))]
        , referenceInputs = [walletIn earlyRef, yieldRefIn yieldRef commitHash (TokenName "StateQueueCommitYield"), walletIn laterRef]
        , withdrawals =
            [ (ScriptCredential (ScriptHash (hash28 0x01)), 0)
            , (ScriptCredential (ScriptHash commitHash), 0)
            , (ScriptCredential (ScriptHash (hash28 0xfe)), 3)
            , (PubKeyCredential (PubKeyHash (hash28 0x02)), 9)
            ]
        , redeemers =
            [ (Spending nodeRef, Constr 0 [])
            , (Minting sqCs, commitR 1)
            , (Rewarding (ScriptCredential (ScriptHash (hash28 0x01))), I 0)
            , (Rewarding (ScriptCredential (ScriptHash commitHash)), Constr 0 [])
            , (Rewarding (ScriptCredential (ScriptHash (hash28 0xfe))), I 0)
            ]
        }
  , mintCase "RemoveFraudulentBlockHeader" Accept (yieldTx fraudYieldHash (TokenName "StateQueueFraudRemovalYield") (fraudR 0))
  , mintCase "RemoveUnavailableBlockAfterTimeout" Accept (yieldTx unavailableHash (TokenName "StateQueueUnavailableYield") (unavailableR 0))
  , mintCase "MergeToConfirmedStateV1" Accept (yieldTx mergeHash (TokenName "StateQueueMergeYield") (mergeR 0))
  , mintCase "CommitBlockHeader names the merge yield" Reject (yieldTx mergeHash (TokenName "StateQueueMergeYield") (commitR 0))
  , mintCase "MergeToConfirmedStateV1 names the commit yield" Reject (yieldTx commitHash (TokenName "StateQueueCommitYield") (mergeR 0))
  , mintCase "RemoveFraudulentBlockHeader names the unavailable yield" Reject (yieldTx unavailableHash (TokenName "StateQueueUnavailableYield") (fraudR 0))
  , mintCase "RemoveUnavailableBlockAfterTimeout names the fraud yield" Reject (yieldTx fraudYieldHash (TokenName "StateQueueFraudRemovalYield") (unavailableR 0))
  , mintCase "CommitBlockHeader yield index -1" Reject (withSqRedeemer (commitR (-1)) commitTx)
  , mintCase "CommitBlockHeader yield index past the end" Reject (withSqRedeemer (commitR 1) commitTx)
  , mintCase
      "CommitBlockHeader yield reference without a reference script"
      Reject
      (withRefs [TxInInfo yieldRef (TxOut (scriptAddress commitHash) (valueWith [(authCs, TokenName "StateQueueCommitYield", 1)]) NoOutputDatum Nothing)] commitTx)
  , mintCase
      "CommitBlockHeader role token quantity 2"
      Reject
      (withRefs [TxInInfo yieldRef (TxOut (scriptAddress commitHash) (valueWith [(authCs, TokenName "StateQueueCommitYield", 2)]) NoOutputDatum (Just (ScriptHash commitHash)))] commitTx)
  , mintCase
      "CommitBlockHeader second token under the auth policy"
      Reject
      (withRefs [TxInInfo yieldRef (TxOut (scriptAddress commitHash) (valueWith [(authCs, TokenName "StateQueueCommitYield", 1), (authCs, TokenName "StateQueueCommitYielf", 1)]) NoOutputDatum (Just (ScriptHash commitHash)))] commitTx)
  , mintCase
      "CommitBlockHeader role token under another policy"
      Reject
      (withRefs [TxInInfo yieldRef (TxOut (scriptAddress commitHash) (valueWith [(otherCs, TokenName "StateQueueCommitYield", 1)]) NoOutputDatum (Just (ScriptHash commitHash)))] commitTx)
  , mintCase
      "CommitBlockHeader role token and another policy's token"
      Accept
      (withRefs [TxInInfo yieldRef (TxOut (scriptAddress commitHash) (valueWith [(authCs, TokenName "StateQueueCommitYield", 1), (otherCs, TokenName "x", 1)]) NoOutputDatum (Just (ScriptHash commitHash)))] commitTx)
  , mintCase
      "CommitBlockHeader no withdrawal of the yield"
      Reject
      commitTx {withdrawals = [], redeemers = [(Minting sqCs, commitR 0)]}
  , mintCase
      "CommitBlockHeader only a key withdrawal"
      Reject
      commitTx {withdrawals = [(PubKeyCredential (PubKeyHash commitHash), 0)], redeemers = [(Minting sqCs, commitR 0)]}
  , mintCase "CommitBlockHeader withdraws one lovelace" Reject commitTx {withdrawals = [(ScriptCredential (ScriptHash commitHash), 1)]}
  , mintCase
      "CommitBlockHeader withdraws by another script"
      Reject
      commitTx
        { withdrawals = [(ScriptCredential (ScriptHash otherHash), 0)]
        , redeemers = [(Minting sqCs, commitR 0), (Rewarding (ScriptCredential (ScriptHash otherHash)), Constr 0 [])]
        }
  , mintCase
      "CommitBlockHeader yield withdrawal without its redeemer"
      (ProvenRedundant "L17: a withdrawal from a Plutus script has a redeemer")
      commitTx {redeemers = [(Minting sqCs, commitR 0)]}
  , mintCase "unknown constructor 6" Reject (withSqRedeemer (Constr 6 [I 0]) commitTx)
  , mintCase
      "CommitBlockHeader with an extra field"
      (ProvenRedundant "C3: the arm's yield runs beside this policy and keeps the rest of the redeemer's exact shape")
      (withSqRedeemer (Constr 2 [I 0, I 0, I 1, bData (hash28 0x0c), I 1, I 2, I 7]) commitTx)
  , mintCase
      "CommitBlockHeader operator of the wrong kind"
      (ProvenRedundant "C3: the arm's yield runs beside this policy and keeps the rest of the redeemer's exact shape")
      (withSqRedeemer (Constr 2 [I 0, I 0, I 1, I 12, I 1, I 2]) commitTx)
  , mintCase
      "MergeToConfirmedStateV1 with only the yield index"
      (ProvenRedundant "C3: the arm's yield runs beside this policy and keeps the rest of the redeemer's exact shape")
      (yieldTx mergeHash (TokenName "StateQueueMergeYield") (Constr 5 [I 0]))
  ]

purposeCases :: [Case]
purposeCases =
  [ Case
      { name = "spending purpose"
      , params = mintParams
      , scriptContext =
          spendingContext
            commitTx {inputs = [nodeIn nodeRef (hash28 1) (rootDatum (I 0))], redeemers = (Spending nodeRef, commitR 0) : commitTx.redeemers}
            nodeRef
      , expect = Reject
      }
  , Case
      { name = "rewarding purpose"
      , params = mintParams
      , scriptContext =
          rewardingContext commitTx {redeemers = [(Minting sqCs, commitR 0), (Rewarding (ScriptCredential (ScriptHash commitHash)), commitR 0)]} (ScriptCredential (ScriptHash commitHash))
      , expect = Reject
      }
  , Case {name = "certifying purpose", params = mintParams, scriptContext = certifyingFor commitTx, expect = Reject}
  ]

-- | The transaction registering a script credential, run as that
-- certificate's script.
certifyingFor :: Tx -> ScriptContext
certifyingFor tx =
  let cert = TxCertRegStaking (ScriptCredential (ScriptHash commitHash)) Nothing
   in certifyingContext tx {certs = [cert], redeemers = (Certifying 0 cert, I 0) : tx.redeemers} 0

-- Spend -------------------------------------------------------------------------

spendParams :: [Data]
spendParams = [bData sqHash, Constr 0 [bData availHash], bData fraudHash]

spendCaseWith :: [Data] -> String -> Expect -> Tx -> Case
spendCaseWith ps label verdict tx =
  Case {name = label, params = ps, scriptContext = spendingContext tx nodeRef, expect = verdict}

spendCase :: String -> Expect -> Tx -> Case
spendCase = spendCaseWith spendParams

withNodeRedeemer :: Data -> Tx -> Tx
withNodeRedeemer r tx = tx {redeemers = (Spending nodeRef, r) : [p | p@(purpose, _) <- tx.redeemers, purpose /= Spending nodeRef]}

blockHash :: BuiltinByteString
blockHash = hash28 0x0d

plainNode :: Data
plainNode = nodeDatumWith (node (header 0x31) t0 none none) none

mutationTx :: Tx
mutationTx =
  emptyTx
    { inputs = [nodeIn nodeRef blockHash plainNode]
    , outputs = [walletOut]
    , mint = [(sqCs, blockName blockHash, -1)]
    , redeemers = [(Spending nodeRef, Constr 0 []), (Minting sqCs, Constr 3 [])]
    }

openChallenge :: Integer -> Integer -> Data
openChallenge i o = Constr 0 [I 0, I 0, I 0, I 0, I i, I o, I 2, I 3, bData (hash28 0x0c)]

closeChallenge :: Integer -> Integer -> Data
closeChallenge i o = Constr 2 [I 0, I 0, I 0, I 0, I i, I o, I 2]

statusUpdate :: Integer -> Integer -> Integer -> Data
statusUpdate i o r = Constr 1 [I i, I o, I r]

-- | The node is input 1 and output 1; the availability redeemer is redeemer 1.
statusTx :: Data -> Tx
statusTx availabilityRedeemer =
  emptyTx
    { inputs = [walletIn walletRef, nodeIn nodeRef blockHash plainNode]
    , outputs = [walletOut, TxOut sqAddress (valueWith [(sqCs, blockName blockHash, 1)]) (inline plainNode) Nothing]
    , mint = [(availCs, TokenName "DACH", 1)]
    , redeemers = [(Spending nodeRef, statusUpdate 1 1 1), (Minting availCs, availabilityRedeemer)]
    }

proofName :: BuiltinByteString
proofName = "\x00\x00\x00\x02" <> blockHash

unmarked, marked :: Data
unmarked = nodeDatumWith (node (header 0x31) t0 none none) (some (hash28 0x0e))
marked = nodeDatumWith (node (header 0x31) t0 none (some proofName)) (some (hash28 0x0e))

recordR :: Integer -> Integer -> BuiltinByteString -> Data -> Data
recordR i o p m = Constr 2 [I i, I o, bData p, m]

nodeOutWith :: Data -> TxOut
nodeOutWith d = TxOut sqAddress (valueWith [(sqCs, blockName blockHash, 1)]) (inline d) Nothing

{- | The node is input 1, its continuation output 0; the proof token is minted
here. The range starts a second after the block time.
-}
recordTx :: Tx
recordTx =
  emptyTx
    { inputs = [walletIn walletRef, nodeIn nodeRef blockHash unmarked]
    , outputs = [nodeOutWith marked, walletOut]
    , mint = [(fraudCs, TokenName proofName, 1)]
    , validRange = closedRange (t0 + 1_000) (t0 + 300_000)
    , redeemers = [(Spending nodeRef, recordR 1 0 proofName none), (Minting fraudCs, Constr 0 [B "thread", I 0])]
    }

proofRefIn :: TxInInfo
proofRefIn = TxInInfo proofRef (TxOut (scriptAddress fraudHash) (valueWith [(fraudCs, TokenName proofName, 1)]) (inline (Constr 0 [bData (hash28 0x0f)])) Nothing)

recordRefTx :: Tx
recordRefTx =
  recordTx
    { referenceInputs = [walletIn earlyRef, proofRefIn]
    , mint = []
    , redeemers = [(Spending nodeRef, recordR 1 0 proofName (Constr 0 [I 1]))]
    }

withRecordOutput :: TxOut -> Tx -> Tx
withRecordOutput o tx = tx {outputs = o : drop 1 tx.outputs}

markedWith :: Data -> Data
markedWith n = nodeDatumWith n (some (hash28 0x0e))

spendCases :: [Case]
spendCases = mutationCases <> statusCases <> recordCases

mutationCases :: [Case]
mutationCases =
  [ spendCase "LinkedListMutation" Accept mutationTx
  , spendCase
      "LinkedListMutation, state-queue policy between others"
      Accept
      mutationTx {mint = [(availCs, TokenName "a", 1), (sqCs, blockName blockHash, -1), (otherCs, TokenName "b", 1)]}
  , spendCase "LinkedListMutation with no state-queue mint" Reject mutationTx {mint = [(availCs, TokenName "a", 1), (otherCs, TokenName "b", 1)], redeemers = [(Spending nodeRef, Constr 0 [])]}
  , spendCase
      "LinkedListMutation with a field"
      (ShapeOnly "LinkedListMutation has no field to read; the constructor index still selects the arm")
      (withNodeRedeemer (Constr 0 [I 0]) mutationTx)
  , spendCase "unknown constructor 3" Reject (withNodeRedeemer (Constr 3 []) mutationTx)
  ]

statusCases :: [Case]
statusCases =
  [ spendCase "AvailabilityStatusUpdate OpenChallenge" Accept (statusTx (openChallenge 1 1))
  , spendCase "AvailabilityStatusUpdate CloseChallenge" Accept (statusTx (closeChallenge 1 1))
  , spendCase
      "AvailabilityStatusUpdate node first, redeemer after another mint"
      Accept
      (statusTx (openChallenge 0 2))
        { inputs = [nodeIn nodeRef blockHash plainNode, walletIn laterRef]
        , outputs = [walletOut, walletOut, TxOut sqAddress (valueWith [(sqCs, blockName blockHash, 1)]) (inline plainNode) Nothing]
        , mint = [(availCs, TokenName "DACH", 1), (fraudCs, TokenName "x", 1)]
        , redeemers = [(Spending nodeRef, statusUpdate 0 2 1), (Minting availCs, openChallenge 0 2), (Minting fraudCs, I 0)]
        }
  , spendCaseWith [bData sqHash, Constr 1 [], bData fraudHash] "AvailabilityStatusUpdate with no availability policy" Reject (statusTx (openChallenge 1 1))
  , spendCase "AvailabilityStatusUpdate names another input" Reject (withNodeRedeemer (statusUpdate 0 1 1) (statusTx (openChallenge 0 1)))
  , spendCase
      "AvailabilityStatusUpdate input index -1"
      Reject
      (withNodeRedeemer (statusUpdate (-1) 1 1) (statusTx (openChallenge (-1) 1))) {inputs = [nodeIn nodeRef blockHash plainNode, walletIn laterRef]}
  , spendCase "AvailabilityStatusUpdate names its own spend redeemer" Reject (withNodeRedeemer (statusUpdate 1 1 0) (statusTx (openChallenge 1 1)))
  , spendCase
      "AvailabilityStatusUpdate names another policy's redeemer"
      Reject
      (withNodeRedeemer (statusUpdate 1 1 1) (statusTx (openChallenge 1 1)))
        { mint = [(availCs, TokenName "DACH", 1), (CurrencySymbol (hash28 0x01), TokenName "x", 1)]
        , redeemers = [(Spending nodeRef, statusUpdate 1 1 1), (Minting (CurrencySymbol (hash28 0x01)), openChallenge 1 1), (Minting availCs, openChallenge 1 1)]
        }
  , spendCase "AvailabilityStatusUpdate redeemer index -1" Reject (withNodeRedeemer (statusUpdate 1 1 (-1)) (statusTx (openChallenge 1 1)))
  , spendCase "AvailabilityStatusUpdate redeemer index past the end" Reject (withNodeRedeemer (statusUpdate 1 1 2) (statusTx (openChallenge 1 1)))
  , spendCase "AvailabilityStatusUpdate OpenChallenge bound to another input" Reject (statusTx (openChallenge 0 1))
  , spendCase "AvailabilityStatusUpdate OpenChallenge bound to another output" Reject (statusTx (openChallenge 1 0))
  , spendCase "AvailabilityStatusUpdate CloseChallenge bound to another output" Reject (statusTx (closeChallenge 1 2))
  , spendCase "AvailabilityStatusUpdate SettleTranche" Reject (statusTx (Constr 1 [I 0, I 0, I 1, I 1, I 0, none]))
  , spendCase "AvailabilityStatusUpdate TimeoutChallenge" Reject (statusTx (Constr 3 [I 0, I 0, I 0, I 0, I 1, I 1, I 1, I 1]))
  , spendCase "AvailabilityStatusUpdate availability constructor 4" Reject (statusTx (Constr 4 [I 0, I 0, I 0, I 0, I 1, I 1, I 1, I 1, I 1]))
  , spendCase
      "AvailabilityStatusUpdate with an extra field"
      (ShapeOnly "the extra field is never read; the three indices are still read and checked")
      (withNodeRedeemer (Constr 1 [I 1, I 1, I 1, I 0]) (statusTx (openChallenge 1 1)))
  , spendCase
      "AvailabilityStatusUpdate OpenChallenge with an extra field"
      (ShapeOnly "the availability policy, which runs because its redeemer is in the transaction, reads the same redeemer; here only the bound indices are read")
      (statusTx (Constr 0 [I 0, I 0, I 0, I 0, I 1, I 1, I 2, I 3, bData (hash28 0x0c), I 9]))
  , spendCase
      "AvailabilityStatusUpdate CloseChallenge with an unread field of the wrong kind"
      (ShapeOnly "the availability policy, which runs because its redeemer is in the transaction, reads the same redeemer; here only the bound indices are read")
      (statusTx (Constr 2 [B "x", I 0, I 0, I 0, I 1, I 1, I 2]))
  ]

recordCases :: [Case]
recordCases =
  [ spendCase "RecordCompletedFraud, proof minted" Accept recordTx
  , spendCase "RecordCompletedFraud, proof referenced" Accept recordRefTx
  , spendCase
      "RecordCompletedFraud, node first and output last, challenged terminal node"
      Accept
      recordTx
        { inputs = [nodeIn nodeRef blockHash (nodeDatumWith (node (header 0x32) t0 (Constr 0 [Constr 0 [B "DACH"]]) none) none), walletIn laterRef]
        , outputs = [walletOut, walletOut, TxOut sqAddress (valueWith [(sqCs, blockName blockHash, 1)]) (inline (nodeDatumWith (node (header 0x32) t0 (Constr 0 [Constr 0 [B "DACH"]]) (some proofName)) none)) Nothing]
        , mint = [(availCs, TokenName "a", 1), (fraudCs, TokenName proofName, 1)]
        , validRange = closedRange (t0 + 420_001) (t0 + 900_000)
        , redeemers = [(Spending nodeRef, recordR 0 2 proofName none), (Minting availCs, I 0), (Minting fraudCs, I 0)]
        }
  , spendCase "RecordCompletedFraud names another input" Reject (withNodeRedeemer (recordR 0 0 proofName none) recordTx)
  , spendCase
      "RecordCompletedFraud input index -1"
      Reject
      (withNodeRedeemer (recordR (-1) 0 proofName none) recordTx) {inputs = [nodeIn nodeRef blockHash unmarked, walletIn laterRef]}
  , spendCase "RecordCompletedFraud output index -1" Reject (withNodeRedeemer (recordR 1 (-1) proofName none) recordTx)
  , spendCase "RecordCompletedFraud names a wallet output" Reject (withNodeRedeemer (recordR 1 1 proofName none) recordTx)
  , spendCase
      "RecordCompletedFraud node already marked"
      Reject
      recordTx {inputs = [walletIn walletRef, nodeIn nodeRef blockHash marked]}
  , spendCase
      "RecordCompletedFraud proof for another header"
      Reject
      ( withNodeRedeemer
          (recordR 1 0 otherProof none)
          recordTx
            { outputs = [nodeOutWith (markedWith (node (header 0x31) t0 none (some otherProof))), walletOut]
            , mint = [(fraudCs, TokenName otherProof, 1)]
            }
      )
  , spendCase
      "RecordCompletedFraud proof name of 31 bytes"
      Reject
      ( withNodeRedeemer
          (recordR 1 0 shortProof none)
          recordTx
            { inputs = [walletIn walletRef, TxInInfo nodeRef (TxOut sqAddress (valueWith [(sqCs, TokenName ("MBLC" <> bytes 27 0x0d), 1)]) (inline unmarked) Nothing)]
            , outputs = [TxOut sqAddress (valueWith [(sqCs, TokenName ("MBLC" <> bytes 27 0x0d), 1)]) (inline (markedWith (node (header 0x31) t0 none (some shortProof)))) Nothing, walletOut]
            , mint = [(fraudCs, TokenName shortProof, 1)]
            }
      )
  , spendCase "RecordCompletedFraud range starts at the block time" Reject recordTx {validRange = closedRange t0 (t0 + 300_000)}
  , spendCase "RecordCompletedFraud range ends at maturity" Reject recordTx {validRange = closedRange (t0 + 500_000) (t0 + 900_001)}
  , spendCase "RecordCompletedFraud range to infinity" Reject recordTx {validRange = Interval (LowerBound (Finite (POSIXTime (t0 + 1_000))) True) (UpperBound PosInf True)}
  , spendCase "RecordCompletedFraud range too long" Reject recordTx {validRange = closedRange (t0 + 1_000) (t0 + 482_000)}
  , spendCase "RecordCompletedFraud proof not minted" Reject recordTx {mint = [(fraudCs, TokenName otherProof, 1)]}
  , spendCase "RecordCompletedFraud proof minted twice" Reject recordTx {mint = [(fraudCs, TokenName proofName, 2)]}
  , spendCase "RecordCompletedFraud also mints a state-queue token" Reject recordTx {mint = [(fraudCs, TokenName proofName, 1), (sqCs, TokenName "x", 1)]}
  , spendCase
      "RecordCompletedFraud referenced proof of another policy"
      Reject
      (withRefs [walletIn earlyRef, TxInInfo proofRef (TxOut (scriptAddress fraudHash) (valueWith [(otherCs, TokenName proofName, 1)]) (inline (Constr 0 [bData (hash28 0x0f)])) Nothing)] recordRefTx)
  , spendCase
      "RecordCompletedFraud referenced proof of another name"
      Reject
      (withRefs [walletIn earlyRef, TxInInfo proofRef (TxOut (scriptAddress fraudHash) (valueWith [(fraudCs, TokenName otherProof, 1)]) (inline (Constr 0 [bData (hash28 0x0f)])) Nothing)] recordRefTx)
  , spendCase
      "RecordCompletedFraud referenced proof beside another token"
      Reject
      (withRefs [walletIn earlyRef, TxInInfo proofRef (TxOut (scriptAddress fraudHash) (valueWith [(fraudCs, TokenName proofName, 1), (otherCs, TokenName "x", 1)]) (inline (Constr 0 [bData (hash28 0x0f)])) Nothing)] recordRefTx)
  , spendCase "RecordCompletedFraud referenced index -1" Reject (withNodeRedeemer (recordR 1 0 proofName (Constr 0 [I (-1)])) recordRefTx)
  , spendCase "RecordCompletedFraud referenced index of a wallet" Reject (withNodeRedeemer (recordR 1 0 proofName (Constr 0 [I 0])) recordRefTx)
  , spendCase
      "RecordCompletedFraud referenced proof without a datum"
      (ShapeOnly "the proof UTxO's datum is not used, so it is not read (D1); the token still authenticates the proof")
      (withRefs [walletIn earlyRef, TxInInfo proofRef (TxOut (scriptAddress fraudHash) (valueWith [(fraudCs, TokenName proofName, 1)]) NoOutputDatum Nothing)] recordRefTx)
  , spendCase "RecordCompletedFraud continued at another address" Reject (withRecordOutput (TxOut wallet (valueWith [(sqCs, blockName blockHash, 1)]) (inline marked) Nothing) recordTx)
  , spendCase
      "RecordCompletedFraud spent node with a reference script"
      Reject
      recordTx {inputs = [walletIn walletRef, TxInInfo nodeRef (TxOut sqAddress (valueWith [(sqCs, blockName blockHash, 1)]) (inline unmarked) (Just (ScriptHash otherHash)))]}
  , spendCase
      "RecordCompletedFraud continued with a reference script"
      Reject
      (withRecordOutput (TxOut sqAddress (valueWith [(sqCs, blockName blockHash, 1)]) (inline marked) (Just (ScriptHash otherHash))) recordTx)
  , spendCase
      "RecordCompletedFraud continued under another node NFT"
      Reject
      (withRecordOutput (TxOut sqAddress (valueWith [(sqCs, blockName (hash28 0x0e), 1)]) (inline marked) Nothing) recordTx)
  , spendCase
      "RecordCompletedFraud continued holding another token"
      Reject
      (withRecordOutput (TxOut sqAddress (valueWith [(sqCs, blockName blockHash, 1), (otherCs, TokenName "x", 1)]) (inline marked) Nothing) recordTx)
  , spendCase
      "RecordCompletedFraud continued with a datum hash"
      Reject
      (withRecordOutput (TxOut sqAddress (valueWith [(sqCs, blockName blockHash, 1)]) (OutputDatumHash idleHash) Nothing) recordTx) {datums = [(idleHash, Datum (dataToBuiltinData marked))]}
  , spendCase "RecordCompletedFraud continued link changed" Reject (withRecordOutput (nodeOutWith (nodeDatumWith (node (header 0x31) t0 none (some proofName)) none)) recordTx)
  , spendCase "RecordCompletedFraud continued link key changed" Reject (withRecordOutput (nodeOutWith (nodeDatumWith (node (header 0x31) t0 none (some proofName)) (some (hash28 0x0f)))) recordTx)
  , spendCase "RecordCompletedFraud continued header changed" Reject (withRecordOutput (nodeOutWith (markedWith (node (header 0x32) t0 none (some proofName)))) recordTx)
  , spendCase "RecordCompletedFraud continued block time changed" Reject (withRecordOutput (nodeOutWith (markedWith (node (header 0x31) (t0 + 1) none (some proofName)))) recordTx)
  , spendCase
      "RecordCompletedFraud continued commitment changed"
      Reject
      (withRecordOutput (nodeOutWith (markedWith (Constr 0 [header 0x31, I t0, bData (bytes 32 0xdd), none, some proofName]))) recordTx)
  , spendCase
      "RecordCompletedFraud continued challenge changed"
      Reject
      (withRecordOutput (nodeOutWith (markedWith (node (header 0x31) t0 (Constr 0 [Constr 0 [B "DACH"]]) (some proofName)))) recordTx)
  , spendCase "RecordCompletedFraud continued unmarked" Reject (withRecordOutput (nodeOutWith unmarked) recordTx)
  , spendCase "RecordCompletedFraud continued marker with a second field" Reject (withRecordOutput (nodeOutWith (markedWith (node (header 0x31) t0 none (Constr 0 [bData proofName, I 0])))) recordTx)
  , spendCase
      "RecordCompletedFraud continued node with a sixth field"
      Reject
      (withRecordOutput (nodeOutWith (markedWith (Constr 0 [header 0x31, I t0, bData (bytes 32 0xdc), none, some proofName, I 0]))) recordTx)
  , spendCase
      "RecordCompletedFraud continued node under constructor 1"
      Reject
      (withRecordOutput (nodeOutWith (markedWith (Constr 1 [header 0x31, I t0, bData (bytes 32 0xdc), none, some proofName]))) recordTx)
  , spendCase
      "RecordCompletedFraud continued element with a third field"
      Reject
      (withRecordOutput (nodeOutWith (Constr 0 [Constr 1 [node (header 0x31) t0 none (some proofName)], some (hash28 0x0e), I 0])) recordTx)
  , spendCase
      "RecordCompletedFraud continued as a root"
      Reject
      (withRecordOutput (nodeOutWith (Constr 0 [Constr 0 [node (header 0x31) t0 none (some proofName)], some (hash28 0x0e)])) recordTx)
  , spendCase
      "RecordCompletedFraud spent root"
      Reject
      recordTx
        { inputs = [walletIn walletRef, TxInInfo nodeRef (rootOutWith (rootDatum (node (header 0x31) t0 none none)))]
        , outputs = [rootOutWith (rootDatum (node (header 0x31) t0 none (some proofName))), walletOut]
        }
  , spendCase
      "RecordCompletedFraud with an extra field"
      (ShapeOnly "the extra field is never read; the four fields are still read and checked")
      (withNodeRedeemer (Constr 2 [I 1, I 0, bData proofName, none, I 0]) recordTx)
  , spendCase
      "RecordCompletedFraud spent node with a sixth field"
      (ShapeOnly "a spent node's datum is read by position (D1); the continued datum is still checked to be exactly a marked StateQueueNode")
      ( recordTx
          { inputs =
              [ walletIn walletRef
              , nodeIn nodeRef blockHash (markedWith (Constr 0 [header 0x31, I t0, bData (bytes 32 0xdc), none, none, I 0]))
              ]
          }
      )
  ]

otherProof, shortProof :: BuiltinByteString
otherProof = "\x00\x00\x00\x02" <> hash28 0x0e
shortProof = "\x00\x00\x00\x02" <> bytes 27 0x0d

spendPurposeCases :: [Case]
spendPurposeCases =
  [ Case
      { name = "minting purpose"
      , params = spendParams
      , scriptContext = mintingContext mutationTx sqCs
      , expect = Reject
      }
  , Case
      { name = "rewarding purpose"
      , params = spendParams
      , scriptContext = rewardingContext mutationTx {withdrawals = [(ScriptCredential (ScriptHash spendHash), 0)], redeemers = (Rewarding (ScriptCredential (ScriptHash spendHash)), Constr 0 []) : mutationTx.redeemers} (ScriptCredential (ScriptHash spendHash))
      , expect = Reject
      }
  , Case {name = "certifying purpose", params = spendParams, scriptContext = certifyingFor mutationTx, expect = Reject}
  ]
