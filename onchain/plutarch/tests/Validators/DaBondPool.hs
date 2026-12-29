module Validators.DaBondPool (tests) where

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

poolHash, hubHash, paramsHash, stateQueueHash, lockHash, otherHash :: BuiltinByteString
poolHash = hash28 0xaa
hubHash = hash28 0xbb
paramsHash = hash28 0xcc
stateQueueHash = hash28 0xdd
lockHash = hash28 0xee
otherHash = hash28 0x44

poolCs, hubCs, paramsCs, stateQueueCs, otherCs :: CurrencySymbol
poolCs = CurrencySymbol poolHash
hubCs = CurrencySymbol hubHash
paramsCs = CurrencySymbol paramsHash
stateQueueCs = CurrencySymbol stateQueueHash
otherCs = CurrencySymbol otherHash

poolName, hubName, lockName, paramsName :: TokenName
poolName = TokenName "MIDGARD_DA_BOND_POOL"
hubName = TokenName "MIDGARD_HUB_ORACLE"
lockName = TokenName "MIDGARD_CORRECTION_LOCK"
paramsName = TokenName "MIDGARD_DA_PARAMS"

owner1, owner2, owner3, stranger :: PubKeyHash
owner1 = PubKeyHash (hash28 0x31)
owner2 = PubKeyHash (hash28 0x32)
owner3 = PubKeyHash (hash28 0x33)
stranger = PubKeyHash (hash28 0x39)

refAt :: Word8 -> Integer -> TxOutRef
refAt w = TxOutRef (TxId (bytes 32 w))

initRef, walletRef, laterRef, poolRef, strayRef, hubRef, lockRef, nodeRef, paramsRef, earlyRef :: TxOutRef
initRef = refAt 0x55 1
walletRef = refAt 0x22 0
laterRef = refAt 0xf0 3
poolRef = refAt 0x66 0
strayRef = refAt 0x67 0
hubRef = refAt 0x77 0
lockRef = refAt 0x88 0
nodeRef = refAt 0x99 0
paramsRef = refAt 0x48 0
earlyRef = refAt 0x10 0

scriptAddress :: BuiltinByteString -> Address
scriptAddress h = Address (ScriptCredential (ScriptHash h)) Nothing

poolAddress, stakedPoolAddress, wallet :: Address
poolAddress = scriptAddress poolHash
stakedPoolAddress = Address (ScriptCredential (ScriptHash poolHash)) (Just (StakingHash (PubKeyCredential owner1)))
wallet = Address (PubKeyCredential (PubKeyHash (hash28 0x77))) Nothing

inline :: Data -> OutputDatum
inline d = OutputDatum (Datum (dataToBuiltinData d))

walletOut :: TxOut
walletOut = TxOut wallet (adaValue 3_000_000) NoOutputDatum Nothing

walletIn :: TxOutRef -> TxInInfo
walletIn ref = TxInInfo ref (TxOut wallet (adaValue 5_000_000) NoOutputDatum Nothing)

-- ParametersV1, with the fields the pool reads set apart.
daBond, minTopUp, poolFloor :: Integer
daBond = 100_000_000
minTopUp = 1_000_000
poolFloor = 5_000_000

parametersData :: Data
parametersData =
  Constr 0 $
    [Constr 0 [I 1024, I 65536, I 64], I daBond]
      <> fmap I [2, 3, 4, 5, 6, 7, 8]
      <> [I minTopUp, I poolFloor, I 27_000_000]

parameters :: [Data]
parameters = [toData initRef, toData hubCs, toData paramsCs, parametersData]

bonded :: Data
bonded = Constr 0 []

withdrawing :: Integer -> Data
withdrawing t = Constr 1 [I t]

poolValue :: Integer -> Value
poolValue lovelace = value lovelace [(poolCs, poolName, 1)]

poolOutAt :: Address -> Integer -> Data -> TxOut
poolOutAt address lovelace datum = TxOut address (poolValue lovelace) (inline datum) Nothing

poolOut :: Integer -> Data -> TxOut
poolOut = poolOutAt poolAddress

poolIn :: Integer -> Data -> TxInInfo
poolIn lovelace datum = TxInInfo poolRef (poolOut lovelace datum)

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "da_bond_pool"
    [ differentialPort ledger "da_bond_pool.da_bond_pool.mint" mintCases
    , differentialPort ledger "da_bond_pool.da_bond_pool.spend" spendCases
    , differentialPort ledger "da_bond_pool.da_bond_pool.else" purposeCases
    ]

-- Mint ------------------------------------------------------------------------

initPool :: Integer -> Data
initPool i = Constr 0 [I i]

mintTx :: Tx
mintTx =
  emptyTx
    { inputs = [walletIn initRef]
    , outputs = [poolOut poolFloor bonded]
    , mint = [(poolCs, poolName, 1)]
    , redeemers = [(Minting poolCs, initPool 0)]
    }

mintCase :: String -> Expect -> Tx -> Case
mintCase label verdict tx =
  Case {name = label, params = parameters, scriptContext = mintingContext tx poolCs, expect = verdict}

withMintRedeemer :: Data -> Tx -> Tx
withMintRedeemer r tx = tx {redeemers = [(Minting poolCs, r)]}

withOutput :: TxOut -> Tx -> Tx
withOutput o tx = tx {outputs = [o]}

mintCases :: [Case]
mintCases =
  [ mintCase "mints the pool at the floor" Accept mintTx
  , mintCase
      "mints the pool second of two outputs, init input among others"
      Accept
      mintTx
        { inputs = [walletIn walletRef, walletIn initRef, walletIn laterRef]
        , outputs = [walletOut, poolOut 40_000_000 bonded]
        , mint = [(stateQueueCs, TokenName "a", 2), (poolCs, poolName, 1), (otherCs, TokenName "b", -1)]
        , redeemers = [(Minting poolCs, initPool 1)]
        }
  , mintCase
      "mints two pool NFTs"
      Reject
      mintTx
        { outputs = [poolOut poolFloor bonded, TxOut wallet (value 2_000_000 [(poolCs, poolName, 1)]) NoOutputDatum Nothing]
        , mint = [(poolCs, poolName, 2)]
        }
  , mintCase
      "mints a second asset name"
      Reject
      mintTx
        { outputs = [poolOut poolFloor bonded, TxOut wallet (value 2_000_000 [(poolCs, TokenName "OTHER", 1)]) NoOutputDatum Nothing]
        , mint = [(poolCs, TokenName "OTHER", 1), (poolCs, poolName, 1)]
        }
  , mintCase
      "mints under another asset name"
      Reject
      mintTx
        { outputs = [TxOut poolAddress (value poolFloor [(poolCs, TokenName "MIDGARD_DA_BOND_POOM", 1)]) (inline bonded) Nothing]
        , mint = [(poolCs, TokenName "MIDGARD_DA_BOND_POOM", 1)]
        }
  , mintCase "mints without spending init_ref" Reject mintTx {inputs = [walletIn walletRef]}
  , mintCase
      "mints spending init_ref's transaction at another index"
      Reject
      mintTx {inputs = [walletIn (TxOutRef (txOutRefId initRef) 0)]}
  , mintCase
      "names output index -1 with the pool output first"
      Reject
      (withMintRedeemer (initPool (-1)) mintTx)
  , mintCase "names an output index past the end" Reject (withMintRedeemer (initPool 1) mintTx)
  , mintCase
      "names a wallet output"
      Reject
      (withMintRedeemer (initPool 1) mintTx {outputs = [poolOut poolFloor bonded, walletOut]})
  , mintCase
      "pool output with a datum hash"
      Reject
      mintTx
        { outputs = [TxOut poolAddress (poolValue poolFloor) (OutputDatumHash bondedHash) Nothing]
        , datums = [(bondedHash, Datum (dataToBuiltinData bonded))]
        }
  , mintCase
      "pool output with no datum"
      Reject
      (withOutput (TxOut poolAddress (poolValue poolFloor) NoOutputDatum Nothing) mintTx)
  , mintCase
      "pool output with a reference script"
      Reject
      (withOutput (TxOut poolAddress (poolValue poolFloor) (inline bonded) (Just (ScriptHash otherHash))) mintTx)
  , mintCase "pool output with a stake credential" Reject (withOutput (poolOutAt stakedPoolAddress poolFloor bonded) mintTx)
  , mintCase "pool output at another script" Reject (withOutput (poolOutAt (scriptAddress otherHash) poolFloor bonded) mintTx)
  , mintCase "pool output at a key address" Reject (withOutput (poolOutAt wallet poolFloor bonded) mintTx)
  , mintCase "pool output Withdrawing" Reject (withOutput (poolOut poolFloor (withdrawing 5)) mintTx)
  , mintCase "pool output Bonded with an extra field" Reject (withOutput (poolOut poolFloor (Constr 0 [I 0])) mintTx)
  , mintCase
      "pool output holds another token"
      Reject
      ( withOutput
          (TxOut poolAddress (value poolFloor [(poolCs, poolName, 1), (otherCs, TokenName "x", 1)]) (inline bonded) Nothing)
          mintTx
      )
  , mintCase "pool output below the floor" Reject (withOutput (poolOut (poolFloor - 1) bonded) mintTx)
  , mintCase "output index of the wrong kind" Reject (withMintRedeemer (Constr 0 [B "0"]) mintTx)
  , mintCase
      "InitPool with an extra field"
      (ShapeOnly "the extra field is never read; the output index is still read and checked")
      (withMintRedeemer (Constr 0 [I 0, I 9]) mintTx)
  , mintCase
      "InitPool under constructor index 1"
      (ShapeOnly "MintRedeemer has one constructor, so the index selects nothing; the output index is still read")
      (withMintRedeemer (Constr 1 [I 0]) mintTx)
  ]

bondedHash :: DatumHash
bondedHash = DatumHash (bytes 32 0x0b)

-- Spend -----------------------------------------------------------------------

spendCase :: String -> Expect -> Tx -> Case
spendCase label verdict tx =
  Case {name = label, params = parameters, scriptContext = spendingContext tx poolRef, expect = verdict}

-- | Replaces the pool's own spend redeemer.
withPoolRedeemer :: Data -> Tx -> Tx
withPoolRedeemer r tx = tx {redeemers = (Spending poolRef, r) : [p | p@(purpose, _) <- tx.redeemers, purpose /= Spending poolRef]}

topUp :: Integer -> Data
topUp i = Constr 0 [I i]

topUpTx :: Tx
topUpTx =
  emptyTx
    { inputs = [poolIn 50_000_000 bonded, walletIn walletRef]
    , outputs = [poolOut (50_000_000 + minTopUp) bonded]
    , redeemers = [(Spending poolRef, topUp 0)]
    }

slash :: Integer -> Integer -> Integer -> Integer -> Data
slash h r l o = Constr 1 [I h, I r, I l, I o]

hubDatumWith :: BuiltinByteString -> Data
hubDatumWith stateQueue = Constr 0 [B "a", B "b", B "c", B "d", bData stateQueue, B "f"]

hubIn :: TxInInfo
hubIn = TxInInfo hubRef (TxOut (scriptAddress hubHash) (value 2_000_000 [(hubCs, hubName, 1)]) (inline (hubDatumWith stateQueueHash)) Nothing)

withHub :: TxOut -> TxInInfo
withHub = TxInInfo hubRef

lockOut :: Data -> TxOut
lockOut d = TxOut (scriptAddress lockHash) (value 2_000_000 [(hubCs, lockName, 1)]) (inline d) Nothing

idle, locked :: Data
idle = Constr 0 []
locked = Constr 1 [bData (bytes 32 0x01), Constr 1 [B "DACH"]]

removeUnavailable :: Data
removeUnavailable = Constr 4 [I 0, bData (bytes 32 0x01), B "DACH", Constr 0 []]

{- | Inputs: wallet (0), pool (1), lock (2), state-queue node (3). Redeemers:
pool (0), lock (1), node (2), state-queue mint (3). Reference inputs: hub (0).
-}
slashTx :: Integer -> Data -> Integer -> Tx
slashTx poolLovelace datum taken =
  emptyTx
    { inputs =
        [ walletIn walletRef
        , poolIn poolLovelace datum
        , TxInInfo lockRef (lockOut idle)
        , TxInInfo nodeRef (TxOut (scriptAddress stateQueueHash) (value 2_000_000 [(stateQueueCs, TokenName "node", 1)]) (inline (I 0)) Nothing)
        ]
    , referenceInputs = [hubIn]
    , outputs = [poolOut (poolLovelace - taken) datum, lockOut locked]
    , mint = [(stateQueueCs, TokenName "node", -1)]
    , redeemers =
        [ (Spending poolRef, slash 0 3 2 0)
        , (Spending lockRef, Constr 0 [I 0])
        , (Spending nodeRef, Constr 0 [])
        , (Minting stateQueueCs, removeUnavailable)
        ]
    }

replaceInput :: TxOutRef -> TxInInfo -> Tx -> Tx
replaceInput ref new tx = tx {inputs = new : [i | i <- tx.inputs, txInInfoOutRef i /= ref]}

begin, cancel :: Integer -> Integer -> Data
begin p o = Constr 2 [I p, I o]
cancel p o = Constr 3 [I p, I o]

complete :: Integer -> Integer -> Integer -> Data
complete a p o = Constr 4 [I a, I p, I o]

paramsDatum :: [PubKeyHash] -> Integer -> Data
paramsDatum owners threshold =
  Constr 0 [bData (bytes 32 0x01), bData (bytes 32 0x02), I 1, List [bData h | PubKeyHash h <- owners], I threshold]

paramsOut :: Data -> TxOut
paramsOut d = TxOut (scriptAddress paramsHash) (value 2_000_000 [(paramsCs, paramsName, 1)]) (inline d) Nothing

paramsIn :: Data -> TxInInfo
paramsIn d = TxInInfo paramsRef (paramsOut d)

defaultParams :: Data
defaultParams = paramsDatum [owner1, owner2, owner3] 2

t0 :: Integer
t0 = 1_700_000_000_000

closedRange :: Integer -> Integer -> POSIXTimeRange
closedRange lo hi = Interval (LowerBound (Finite (POSIXTime lo)) True) (UpperBound (Finite (POSIXTime hi)) False)

fromRange :: Integer -> Bool -> POSIXTimeRange
fromRange lo inclusive = Interval (LowerBound (Finite (POSIXTime lo)) inclusive) (UpperBound PosInf True)

delay :: Integer
delay = 2_380_000

-- | Begins a withdrawal in a 300-second range from t0.
beginTx :: Tx
beginTx =
  emptyTx
    { inputs = [poolIn 50_000_000 bonded]
    , referenceInputs = [paramsIn defaultParams]
    , outputs = [poolOut 50_000_000 (withdrawing (t0 + 299_999 + delay))]
    , validRange = closedRange t0 (t0 + 300_000)
    , signatories = [owner1, owner3]
    , redeemers = [(Spending poolRef, begin 0 0)]
    }

withParams :: Data -> Tx -> Tx
withParams d tx = tx {referenceInputs = [paramsIn d]}

cancelTx :: Tx
cancelTx =
  emptyTx
    { inputs = [poolIn 50_000_000 (withdrawing 999)]
    , referenceInputs = [paramsIn defaultParams]
    , outputs = [poolOut 50_000_000 bonded]
    , signatories = [owner1, owner2]
    , redeemers = [(Spending poolRef, cancel 0 0)]
    }

-- | Completes a withdrawal unlocked at t0 from a 50 ADA pool (45 ADA backing).
completeTx :: Integer -> Tx
completeTx amount =
  emptyTx
    { inputs = [poolIn 50_000_000 (withdrawing t0)]
    , referenceInputs = [paramsIn defaultParams]
    , outputs = [poolOut (50_000_000 - amount) bonded]
    , validRange = fromRange t0 True
    , signatories = [owner2, owner3]
    , redeemers = [(Spending poolRef, complete amount 0 0)]
    }

spendCases :: [Case]
spendCases =
  -- TopUp
  [ spendCase "top-up by the minimum" Accept topUpTx
  , spendCase
      "top-up of a Withdrawing pool, pool output second"
      Accept
      topUpTx
        { inputs = [walletIn walletRef, poolIn 50_000_000 (withdrawing 7), walletIn laterRef]
        , outputs = [walletOut, poolOut 80_000_000 (withdrawing 7)]
        , redeemers = [(Spending poolRef, topUp 1)]
        }
  , spendCase "top-up one lovelace short of the minimum" Reject topUpTx {outputs = [poolOut (50_000_000 + minTopUp - 1) bonded]}
  , spendCase "top-up changes Bonded to Withdrawing" Reject topUpTx {outputs = [poolOut 60_000_000 (withdrawing 7)]}
  , spendCase
      "top-up changes the unlock time"
      Reject
      topUpTx {inputs = [poolIn 50_000_000 (withdrawing 7)], outputs = [poolOut 60_000_000 (withdrawing 8)]}
  , spendCase "top-up output datum gains a field" Reject topUpTx {outputs = [poolOut 60_000_000 (Constr 0 [I 0])]}
  , spendCase "top-up output gains a stake credential" Reject topUpTx {outputs = [poolOutAt stakedPoolAddress 60_000_000 bonded]}
  , spendCase "top-up output at another script" Reject topUpTx {outputs = [poolOutAt (scriptAddress otherHash) 60_000_000 bonded]}
  , spendCase
      "top-up output with a reference script"
      Reject
      topUpTx {outputs = [TxOut poolAddress (poolValue 60_000_000) (inline bonded) (Just (ScriptHash otherHash))]}
  , spendCase
      "top-up output holds another token"
      Reject
      topUpTx {outputs = [TxOut poolAddress (value 60_000_000 [(poolCs, poolName, 1), (otherCs, TokenName "x", 1)]) (inline bonded) Nothing]}
  , spendCase
      "top-up output with a datum hash"
      Reject
      topUpTx
        { outputs = [TxOut poolAddress (poolValue 60_000_000) (OutputDatumHash bondedHash) Nothing]
        , datums = [(bondedHash, Datum (dataToBuiltinData bonded))]
        }
  , spendCase
      "top-up names output index -1 with the pool output first"
      Reject
      (withPoolRedeemer (topUp (-1)) topUpTx)
  , spendCase "top-up names an output index past the end" Reject (withPoolRedeemer (topUp 1) topUpTx)
  , spendCase
      "spent pool input lacks the NFT"
      Reject
      topUpTx
        { inputs = [TxInInfo poolRef (TxOut poolAddress (adaValue 50_000_000) (inline bonded) Nothing), walletIn walletRef]
        , outputs = [TxOut poolAddress (adaValue 60_000_000) (inline bonded) Nothing]
        }
  , spendCase
      "a stray input at the pool credential rides along"
      (ProvenRedundant "S2: one pool NFT exists, and the stray input runs this same script, which refuses an input without it")
      topUpTx {inputs = TxInInfo strayRef (TxOut stakedPoolAddress (adaValue 2_000_000) (inline bonded) Nothing) : topUpTx.inputs}
  , spendCase
      "spent pool datum of an unknown constructor"
      Reject
      topUpTx {inputs = [poolIn 50_000_000 (Constr 2 []), walletIn walletRef], outputs = [poolOut 60_000_000 (Constr 2 [])]}
  , spendCase
      "spent pool datum Bonded with a field"
      Reject
      topUpTx {inputs = [poolIn 50_000_000 (Constr 0 [I 0]), walletIn walletRef], outputs = [poolOut 60_000_000 (Constr 0 [I 0])]}
  , spendCase
      "spent pool datum by hash"
      Reject
      topUpTx
        { inputs = [TxInInfo poolRef (TxOut poolAddress (poolValue 50_000_000) (OutputDatumHash bondedHash) Nothing), walletIn walletRef]
        , datums = [(bondedHash, Datum (dataToBuiltinData bonded))]
        }
  , spendCase "redeemer constructor 5" Reject (withPoolRedeemer (Constr 5 [I 0]) topUpTx)
  , spendCase
      "TopUp with an extra field"
      (ShapeOnly "the extra field is never read; the output index is still read and checked")
      (withPoolRedeemer (Constr 0 [I 0, I 1]) topUpTx)
  ]
    -- Slash
    <> [ spendCase "slash takes the full bond" Accept (slashTx 150_000_000 bonded daBond)
       , spendCase
          "slash takes the backing of a Withdrawing pool, hub second, pool output second"
          Accept
          (withPoolRedeemer (slash 1 3 2 1) (slashTx 60_000_000 (withdrawing 7) 55_000_000))
            { referenceInputs = [walletIn earlyRef, hubIn]
            , outputs = [walletOut, poolOut 5_000_000 (withdrawing 7), lockOut locked]
            }
       , spendCase "slash of a pool at the floor takes nothing" Accept (slashTx poolFloor bonded 0)
       , spendCase "slash takes one lovelace too little" Reject (slashTx 150_000_000 bonded (daBond - 1))
       , spendCase "slash takes one lovelace too much" Reject (slashTx 150_000_000 bonded (daBond + 1))
       , spendCase
          "slash names another reference input as the hub"
          Reject
          (withPoolRedeemer (slash 0 3 2 0) (slashTx 150_000_000 bonded daBond) {referenceInputs = [walletIn earlyRef, hubIn]})
       , spendCase
          "slash names hub index -1 with the hub first"
          Reject
          (withPoolRedeemer (slash (-1) 3 2 0) (slashTx 150_000_000 bonded daBond))
       , spendCase
          "slash hub at a key address"
          Reject
          (slashTx 150_000_000 bonded daBond) {referenceInputs = [withHub (TxOut wallet (value 2_000_000 [(hubCs, hubName, 1)]) (inline (hubDatumWith stateQueueHash)) Nothing)]}
       , spendCase
          "slash hub at another script"
          Reject
          (slashTx 150_000_000 bonded daBond) {referenceInputs = [withHub (TxOut (scriptAddress otherHash) (value 2_000_000 [(hubCs, hubName, 1)]) (inline (hubDatumWith stateQueueHash)) Nothing)]}
       , spendCase
          "slash hub holds another token"
          Reject
          (slashTx 150_000_000 bonded daBond) {referenceInputs = [withHub (TxOut (scriptAddress hubHash) (value 2_000_000 [(hubCs, hubName, 1), (otherCs, TokenName "x", 1)]) (inline (hubDatumWith stateQueueHash)) Nothing)]}
       , spendCase
          "slash hub holds two hub tokens"
          Reject
          (slashTx 150_000_000 bonded daBond) {referenceInputs = [withHub (TxOut (scriptAddress hubHash) (value 2_000_000 [(hubCs, hubName, 2)]) (inline (hubDatumWith stateQueueHash)) Nothing)]}
       , spendCase
          "slash hub datum of constructor 1"
          (ShapeOnly "the hub oracle UTxO is authenticated by its token and field 4 is read by position via phubStateQueue (D1); the hub datum is written once at InitV1 with Constr 0")
          (slashTx 150_000_000 bonded daBond) {referenceInputs = [withHub (TxOut (scriptAddress hubHash) (value 2_000_000 [(hubCs, hubName, 1)]) (inline (Constr 1 [B "a", B "b", B "c", B "d", bData stateQueueHash])) Nothing)]}
       , spendCase
          "slash hub datum of four fields"
          Reject
          (slashTx 150_000_000 bonded daBond) {referenceInputs = [withHub (TxOut (scriptAddress hubHash) (value 2_000_000 [(hubCs, hubName, 1)]) (inline (Constr 0 [B "a", B "b", B "c", B "d"])) Nothing)]}
       , spendCase
          "slash hub names another state-queue policy"
          Reject
          (slashTx 150_000_000 bonded daBond) {referenceInputs = [withHub (TxOut (scriptAddress hubHash) (value 2_000_000 [(hubCs, hubName, 1)]) (inline (hubDatumWith otherHash)) Nothing)]}
       , spendCase
          "slash state-queue redeemer index names the pool's redeemer"
          Reject
          (withPoolRedeemer (slash 0 0 2 0) (slashTx 150_000_000 bonded daBond))
       , spendCase
          "slash state-queue redeemer index -1"
          Reject
          (withPoolRedeemer (slash 0 (-1) 2 0) (slashTx 150_000_000 bonded daBond))
       , spendCase
          "slash state-queue redeemer of constructor 3"
          Reject
          (slashTx 150_000_000 bonded daBond)
            { redeemers =
                [ (Spending poolRef, slash 0 3 2 0)
                , (Spending lockRef, Constr 0 [I 0])
                , (Spending nodeRef, Constr 0 [])
                , (Minting stateQueueCs, Constr 3 [I 0, B "x", B "y", Constr 0 [], I 0, Constr 0 []])
                ]
            }
       , spendCase "slash lock index names the wallet input" Reject (withPoolRedeemer (slash 0 3 0 0) (slashTx 150_000_000 bonded daBond))
       , spendCase
          "slash names lock index -1 with the lock first"
          Reject
          ( withPoolRedeemer
              (slash 0 3 (-1) 0)
              ( replaceInput
                  lockRef
                  (TxInInfo earlyRef (lockOut idle))
                  (slashTx 150_000_000 bonded daBond)
                    { redeemers =
                        [ (Spending poolRef, slash 0 3 (-1) 0)
                        , (Spending earlyRef, Constr 0 [I 0])
                        , (Spending nodeRef, Constr 0 [])
                        , (Minting stateQueueCs, removeUnavailable)
                        ]
                    }
              )
          )
       , spendCase "slash lock is Locked" Reject (replaceInput lockRef (TxInInfo lockRef (lockOut locked)) (slashTx 150_000_000 bonded daBond))
       , spendCase
          "slash lock datum Idle with a field"
          Reject
          (replaceInput lockRef (TxInInfo lockRef (lockOut (Constr 0 [I 0]))) (slashTx 150_000_000 bonded daBond))
       , spendCase
          "slash lock datum by hash"
          Reject
          ( replaceInput
              lockRef
              (TxInInfo lockRef (TxOut (scriptAddress lockHash) (value 2_000_000 [(hubCs, lockName, 1)]) (OutputDatumHash bondedHash) Nothing))
              (slashTx 150_000_000 bonded daBond)
          )
            { datums = [(bondedHash, Datum (dataToBuiltinData idle))]
            }
       , spendCase
          "slash lock holds two lock tokens"
          Reject
          ( replaceInput
              lockRef
              (TxInInfo lockRef (TxOut (scriptAddress lockHash) (value 2_000_000 [(hubCs, lockName, 2)]) (inline idle) Nothing))
              (slashTx 150_000_000 bonded daBond)
          )
       , spendCase
          "slash changes the pool datum"
          Reject
          (slashTx 150_000_000 bonded daBond) {outputs = [poolOut 50_000_000 (withdrawing 1), lockOut locked]}
       , spendCase
          "slash output gains a stake credential"
          Reject
          (slashTx 150_000_000 bonded daBond) {outputs = [poolOutAt stakedPoolAddress 50_000_000 bonded, lockOut locked]}
       , spendCase
          "Slash with an extra field"
          (ShapeOnly "the extra field is never read; every index is still read and checked")
          (withPoolRedeemer (Constr 1 [I 0, I 3, I 2, I 0, I 9]) (slashTx 150_000_000 bonded daBond))
       ]
    -- BeginWithdraw
    <> [ spendCase "begin withdraw, two of three owners" Accept beginTx
       , spendCase
          "begin withdraw, params second, a stranger signs too, pool output second, longest range"
          Accept
          beginTx
            { referenceInputs = [walletIn earlyRef, paramsIn defaultParams]
            , outputs = [walletOut, poolOut 50_000_000 (withdrawing (t0 + 480_000 + delay))]
            , validRange = closedRange t0 (t0 + 480_001)
            , signatories = [owner2, owner3, stranger]
            , redeemers = [(Spending poolRef, begin 1 1)]
            }
       , spendCase
          "begin withdraw, an owner listed twice counts twice"
          Accept
          (withParams (paramsDatum [owner1, owner1, owner2] 2) beginTx) {signatories = [owner1]}
       , spendCase
          "begin withdraw, threshold zero and no signer"
          Accept
          (withParams (paramsDatum [owner1] 0) beginTx) {signatories = []}
       , spendCase
          "begin withdraw, no owners and threshold zero"
          Accept
          (withParams (paramsDatum [] 0) beginTx) {signatories = []}
       , spendCase "begin withdraw, one of two signers" Reject beginTx {signatories = [owner1]}
       , spendCase "begin withdraw, only a stranger signs" Reject beginTx {signatories = [stranger]}
       , spendCase "begin withdraw, no owners and threshold one" Reject (withParams (paramsDatum [] 1) beginTx)
       , spendCase "begin withdraw, threshold three" Reject (withParams (paramsDatum [owner1, owner2, owner3] 3) beginTx)
       , spendCase "begin withdraw from a Withdrawing pool" Reject beginTx {inputs = [poolIn 50_000_000 (withdrawing 1)]}
       , spendCase
          "begin withdraw, unlock one millisecond late"
          Reject
          beginTx {outputs = [poolOut 50_000_000 (withdrawing (t0 + 299_999 + delay + 1))]}
       , spendCase
          "begin withdraw, unlock one millisecond early"
          Reject
          beginTx {outputs = [poolOut 50_000_000 (withdrawing (t0 + 299_999 + delay - 1))]}
       , spendCase "begin withdraw, output Bonded" Reject beginTx {outputs = [poolOut 50_000_000 bonded]}
       , spendCase
          "begin withdraw changes the lovelace"
          Reject
          beginTx {outputs = [poolOut 50_000_001 (withdrawing (t0 + 299_999 + delay))]}
       , spendCase
          "begin withdraw, range one millisecond too long"
          Reject
          beginTx {outputs = [poolOut 50_000_000 (withdrawing (t0 + 480_001 + delay))], validRange = closedRange t0 (t0 + 480_002)}
       , spendCase "begin withdraw, range without an upper bound" Reject beginTx {validRange = fromRange t0 True}
       , spendCase
          "begin withdraw, range without a lower bound"
          Reject
          beginTx {validRange = Interval (LowerBound NegInf True) (UpperBound (Finite (POSIXTime (t0 + 300_000))) False)}
       , spendCase
          "begin withdraw names params index -1 with the params first"
          Reject
          (withPoolRedeemer (begin (-1) 0) beginTx)
       , spendCase
          "begin withdraw, params with a reference script"
          (ProvenRedundant "S1: the params NFT sits only at the governor script, with no reference script and a datum the governor checked in full")
          beginTx {referenceInputs = [TxInInfo paramsRef (paramsOut defaultParams) {txOutReferenceScript = Just (ScriptHash otherHash)}]}
       , spendCase
          "begin withdraw, params at another script"
          (ProvenRedundant "S1: the params NFT sits only at the governor script, with no reference script and a datum the governor checked in full")
          beginTx {referenceInputs = [TxInInfo paramsRef (paramsOut defaultParams) {txOutAddress = scriptAddress otherHash}]}
       , spendCase
          "begin withdraw, params without the NFT"
          Reject
          beginTx {referenceInputs = [TxInInfo paramsRef (paramsOut defaultParams) {txOutValue = adaValue 2_000_000}]}
       , spendCase
          "begin withdraw, params datum with an extra field"
          (ProvenRedundant "S1: the params NFT sits only at the governor script, with no reference script and a datum the governor checked in full")
          ( withParams
              (Constr 0 [bData (bytes 32 0x01), bData (bytes 32 0x02), I 1, List [bData h | PubKeyHash h <- [owner1, owner2, owner3]], I 2, I 0])
              beginTx
          )
       , spendCase
          "begin withdraw, params datum with an owner of the wrong kind past the quorum"
          (ProvenRedundant "S1: the params NFT sits only at the governor script, with no reference script and a datum the governor checked in full")
          ( withParams
              (Constr 0 [bData (bytes 32 0x01), bData (bytes 32 0x02), I 1, List [bData (getPubKeyHash owner1), bData (getPubKeyHash owner3), I 7], I 2])
              beginTx
          )
       , spendCase
          "begin withdraw, params datum by hash"
          Reject
          beginTx
            { referenceInputs = [TxInInfo paramsRef (paramsOut defaultParams) {txOutDatum = OutputDatumHash bondedHash}]
            , datums = [(bondedHash, Datum (dataToBuiltinData defaultParams))]
            }
       , spendCase
          "BeginWithdraw with an extra field"
          (ShapeOnly "the extra field is never read; both indices are still read and checked")
          (withPoolRedeemer (Constr 2 [I 0, I 0, I 9]) beginTx)
       ]
    -- CancelWithdraw
    <> [ spendCase "cancel withdraw" Accept cancelTx
       , spendCase
          "cancel withdraw, pool output second, params second"
          Accept
          cancelTx
            { referenceInputs = [walletIn earlyRef, paramsIn defaultParams]
            , outputs = [walletOut, poolOut 50_000_000 bonded]
            , signatories = [owner1, owner2, owner3]
            , redeemers = [(Spending poolRef, cancel 1 1)]
            }
       , spendCase "cancel withdraw of a Bonded pool" Reject cancelTx {inputs = [poolIn 50_000_000 bonded]}
       , spendCase "cancel withdraw keeps Withdrawing" Reject cancelTx {outputs = [poolOut 50_000_000 (withdrawing 999)]}
       , spendCase "cancel withdraw changes the lovelace" Reject cancelTx {outputs = [poolOut 49_999_999 bonded]}
       , spendCase "cancel withdraw, no signer" Reject cancelTx {signatories = []}
       , spendCase
          "CancelWithdraw with an extra field"
          (ShapeOnly "the extra field is never read; both indices are still read and checked")
          (withPoolRedeemer (Constr 3 [I 0, I 0, I 9]) cancelTx)
       ]
    -- CompleteWithdraw
    <> [ spendCase "complete withdraw from an open-ended range" Accept (completeTx 10_000_000)
       , spendCase
          "complete withdraw of the whole backing, closed range, pool output second"
          Accept
          (completeTx 45_000_000)
            { referenceInputs = [walletIn earlyRef, paramsIn defaultParams]
            , outputs = [walletOut, poolOut 5_000_000 bonded]
            , validRange = closedRange (t0 + 5) (t0 + 100_000)
            , redeemers = [(Spending poolRef, complete 45_000_000 1 1)]
            }
       , spendCase
          "complete withdraw, exclusive lower bound one before unlock"
          Accept
          (completeTx 10_000_000) {validRange = fromRange (t0 - 1) False}
       , spendCase "complete withdraw one millisecond early" Reject (completeTx 10_000_000) {validRange = fromRange (t0 - 1) True}
       , spendCase "complete withdraw of zero" Reject (completeTx 0)
       , spendCase "complete withdraw of minus one" Reject (completeTx (-1))
       , spendCase "complete withdraw past the backing" Reject (completeTx 45_000_001)
       , spendCase
          "complete withdraw pays out one lovelace too much"
          Reject
          (completeTx 10_000_000) {outputs = [poolOut 39_999_999 bonded]}
       , spendCase
          "complete withdraw keeps Withdrawing"
          Reject
          (completeTx 10_000_000) {outputs = [poolOut 40_000_000 (withdrawing t0)]}
       , spendCase "complete withdraw of a Bonded pool" Reject (completeTx 10_000_000) {inputs = [poolIn 50_000_000 bonded]}
       , spendCase
          "complete withdraw, range without a lower bound"
          Reject
          (completeTx 10_000_000) {validRange = Interval (LowerBound NegInf True) (UpperBound PosInf True)}
       , spendCase
          "complete withdraw, closed range ending at its start"
          Reject
          (completeTx 10_000_000) {validRange = closedRange t0 (t0 + 1)}
       , spendCase "complete withdraw, one owner signs" Reject (completeTx 10_000_000) {signatories = [owner2]}
       , spendCase
          "CompleteWithdraw with an extra field"
          (ShapeOnly "the extra field is never read; the amount and both indices are still read and checked")
          (withPoolRedeemer (Constr 4 [I 10_000_000, I 0, I 0, I 9]) (completeTx 10_000_000))
       ]

-- Purposes the validator does not handle ---------------------------------------

{- | The accepting mint and the accepting top-up, each with, beside it, a
withdrawal or a certificate of this script's credential under the handler's
redeemer: the purpose alone differs.
-}
purposeCases :: [Case]
purposeCases =
  [ Case "rewarding purpose, beside the mint" parameters (rewardingContext (rewardTx mintTx (initPool 0)) credential) Reject
  , Case "rewarding purpose, beside the top-up" parameters (rewardingContext (rewardTx topUpTx (topUp 0)) credential) Reject
  , Case "certifying purpose, beside the mint" parameters (certifyingContext (certTx mintTx (initPool 0)) 0) Reject
  , Case "certifying purpose, beside the top-up" parameters (certifyingContext (certTx topUpTx (topUp 0)) 0) Reject
  ]
  where
    credential = ScriptCredential (ScriptHash poolHash)
    cert = TxCertRegStaking credential Nothing
    rewardTx, certTx :: Tx -> Data -> Tx
    rewardTx tx r = tx {withdrawals = [(credential, 0)], redeemers = (Rewarding credential, r) : tx.redeemers}
    certTx tx r = tx {certs = [cert], redeemers = (Certifying 0 cert, r) : tx.redeemers}
