module Validators.CorrectionLock (tests) where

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

hubHash, sqHash, otherSqHash, fraudHash, lockHash, availHash, foreignHash, miscHash :: BuiltinByteString
hubHash = hash28 0x11
sqHash = hash28 0x22
otherSqHash = hash28 0x23
fraudHash = hash28 0x33
lockHash = hash28 0x44
availHash = hash28 0x55
foreignHash = hash28 0x77
miscHash = hash28 0x58

hubCs, sqCs, fraudCs, availCs, miscCs :: CurrencySymbol
hubCs = CurrencySymbol hubHash
sqCs = CurrencySymbol sqHash
fraudCs = CurrencySymbol fraudHash
availCs = CurrencySymbol availHash
miscCs = CurrencySymbol miscHash

hubName, lockName :: TokenName
hubName = TokenName "MIDGARD_HUB_ORACLE"
lockName = TokenName "MIDGARD_CORRECTION_LOCK"

operator :: BuiltinByteString
operator = hash28 0x66

target, otherTarget :: BuiltinByteString
target = hash28 0xaa
otherTarget = hash28 0xbb

proofName, otherProofName :: BuiltinByteString
proofName = toBuiltin (BS.pack [0, 0, 0, 1]) <> target
otherProofName = toBuiltin (BS.pack [0, 0, 0, 2]) <> target

challengeName, otherChallengeName :: BuiltinByteString
challengeName = toBuiltin (BS.pack [0x44, 0x41, 0x43, 0x48]) <> bytes 28 0x88
otherChallengeName = toBuiltin (BS.pack [0x44, 0x41, 0x43, 0x48]) <> bytes 28 0x99

refAt :: Word8 -> Integer -> TxOutRef
refAt w = TxOutRef (TxId (bytes 32 w))

earlyRef, hubRef, lockRef, fraudRef, challengeRef, laterRef, otherLockRef :: TxOutRef
earlyRef = refAt 0x00 0
hubRef = refAt 0x01 0
lockRef = refAt 0x02 0
fraudRef = refAt 0x07 0
challengeRef = refAt 0x08 0
laterRef = refAt 0xf0 3
otherLockRef = refAt 0xf1 0

scriptAddress :: BuiltinByteString -> Address
scriptAddress h = Address (ScriptCredential (ScriptHash h)) Nothing

stakedAddress :: BuiltinByteString -> Address
stakedAddress h = Address (ScriptCredential (ScriptHash h)) (Just (StakingHash (PubKeyCredential (PubKeyHash operator))))

wallet :: Address
wallet = Address (PubKeyCredential (PubKeyHash (hash28 0x99))) Nothing

lockAddress :: Address
lockAddress = scriptAddress lockHash

inline :: Data -> OutputDatum
inline d = OutputDatum (Datum (dataToBuiltinData d))

someHash :: DatumHash
someHash = DatumHash (bytes 32 0x5d)

walletIn :: TxOutRef -> TxInInfo
walletIn ref = TxInInfo ref (TxOut wallet (adaValue 5_000_000) NoOutputDatum Nothing)

walletOut :: TxOut
walletOut = TxOut wallet (adaValue 3_000_000) NoOutputDatum Nothing

-- Datums ----------------------------------------------------------------------

idle :: Data
idle = Constr 0 []

fraudLocked :: BuiltinByteString -> BuiltinByteString -> Data
fraudLocked t n = Constr 1 [bData t, Constr 0 [bData n]]

availLocked :: BuiltinByteString -> BuiltinByteString -> Data
availLocked t n = Constr 1 [bData t, Constr 1 [bData n]]

-- | The 24 hub oracle fields, with `state_queue` (4) and `fraud_proof` (6) set.
hubFields :: BuiltinByteString -> [Data]
hubFields sq =
  fmap bData [miscHash, miscHash, miscHash, miscHash, sq, miscHash, fraudHash, miscHash, miscHash, miscHash]
    <> replicate 11 (toData (scriptAddress miscHash))
    <> [bData miscHash, bData miscHash, toData (scriptAddress miscHash)]

hubDatum :: BuiltinByteString -> Data
hubDatum sq = Constr 0 (hubFields sq)

hubOut :: Data -> TxOut
hubOut d = TxOut (scriptAddress hubHash) (value 2_000_000 [(hubCs, hubName, 1)]) (inline d) Nothing

hubIn :: TxInInfo
hubIn = TxInInfo hubRef (hubOut (hubDatum sqHash))

lockValue :: Integer -> Value
lockValue lovelace = value lovelace [(hubCs, lockName, 1)]

lockOut :: Data -> TxOut
lockOut d = TxOut lockAddress (lockValue 2_000_000) (inline d) Nothing

lockIn :: Data -> TxInInfo
lockIn d = TxInInfo lockRef (lockOut d)

fraudProofOut :: [(CurrencySymbol, TokenName, Integer)] -> OutputDatum -> TxOut
fraudProofOut assets = \d -> TxOut (scriptAddress fraudHash) (value 2_000_000 assets) d Nothing

fraudProofIn :: BuiltinByteString -> TxInInfo
fraudProofIn n = TxInInfo fraudRef (fraudProofOut [(fraudCs, TokenName n, 1)] (inline (Constr 0 [bData operator])))

deadline :: Integer
deadline = 100

commitment :: BuiltinByteString -> Data
commitment header =
  Constr 0 [I 1, bData hubHash, bData header, I 1, Constr 0 [I 4096, I 4_194_304, I 16], List []]

challengeRecord :: BuiltinByteString -> BuiltinByteString -> Data
challengeRecord header n = Constr 0 [commitment header, bData n, bData operator, I 0, I deadline]

challengeAt :: Address -> [(CurrencySymbol, TokenName, Integer)] -> Data -> TxInInfo
challengeAt address assets record = TxInInfo challengeRef (TxOut address (value 2_000_000 assets) (inline record) Nothing)

challengeIn :: TxInInfo
challengeIn = challengeAt (scriptAddress availHash) [(availCs, TokenName challengeName, 1)] (challengeRecord target challengeName)

-- Redeemers -------------------------------------------------------------------

correct :: Integer -> Data
correct i = Constr 0 [I i]

deinit :: Integer -> Data
deinit i = Constr 1 [I i]

outRef :: Word8 -> Data
outRef w = toData (refAt w 0)

-- | RemoveFraudulentBlockHeader, the fraud proof at reference input 1.
fraudRemoval :: Bool -> Data
fraudRemoval terminal = fraudRemovalWith terminal (bData target) 1

fraudRemovalWith :: Bool -> Data -> Integer -> Data
fraudRemovalWith terminal header proofIndex =
  Constr
    3
    [ I 0
    , bData operator
    , header
    , Constr 2 [I 0, I 0]
    , I proofIndex
    , if terminal then Constr 0 [outRef 0x05, I 0] else Constr 1 [outRef 0x06, I 0]
    ]

-- | RemoveUnavailableBlockAfterTimeout.
unavailableRemoval :: BuiltinByteString -> Bool -> Data
unavailableRemoval n terminal =
  Constr
    4
    [ I 0
    , bData target
    , bData n
    , if terminal then Constr 1 [outRef 0x03, I 0] else Constr 0 [outRef 0x04, I 0]
    ]

-- Transactions ----------------------------------------------------------------

blockToken :: (CurrencySymbol, TokenName, Integer)
blockToken = (sqCs, TokenName ("MBLC" <> target), -1)

-- | A correction step from `current` to `next`, the hub oracle at reference
-- input 0 and the fraud proof at 1.
correctionTx :: Data -> Data -> Data -> Tx
correctionTx current next sqRedeemer =
  emptyTx
    { inputs = [lockIn current]
    , referenceInputs = [TxInInfo hubRef (hubOut (hubDatum sqHash)), fraudProofIn proofName]
    , outputs = [lockOut next]
    , mint = [blockToken]
    , redeemers = [(Spending lockRef, correct 0), (Minting sqCs, sqRedeemer)]
    }

availabilityTx :: Data -> Data -> Data -> Tx
availabilityTx current next sqRedeemer = (correctionTx current next sqRedeemer) {referenceInputs = [TxInInfo hubRef (hubOut (hubDatum sqHash))]}

-- | The Idle acquire of an availability correction, the lower bound exactly
-- at the response deadline.
acquireTx :: Tx
acquireTx =
  (availabilityTx idle (availLocked target challengeName) (unavailableRemoval challengeName False))
    { inputs = [lockIn idle, challengeIn]
    , mint = [blockToken, (availCs, TokenName challengeName, -1)]
    , validRange = Interval (LowerBound (Finite (POSIXTime deadline)) True) (UpperBound (Finite (POSIXTime (deadline + 1))) True)
    }

deinitTx :: Tx
deinitTx =
  emptyTx
    { inputs = [hubIn, lockIn idle]
    , outputs = [walletOut]
    , mint = [(hubCs, lockName, -1), (hubCs, hubName, -1), (sqCs, TokenName "MIDGARD_CONFIRMED_STATE", -1)]
    , redeemers = [(Spending lockRef, deinit 0), (Minting sqCs, Constr 1 [])]
    }

withLockRedeemer :: Data -> Tx -> Tx
withLockRedeemer r tx = tx {redeemers = [(p, if p == Spending lockRef then r else d) | (p, d) <- tx.redeemers]}

withSqRedeemer :: Data -> Tx -> Tx
withSqRedeemer r tx = tx {redeemers = [(p, if p == Minting sqCs then r else d) | (p, d) <- tx.redeemers]}

withOutputs :: [TxOut] -> Tx -> Tx
withOutputs os tx = tx {outputs = os}

withLockOutput :: TxOut -> Tx -> Tx
withLockOutput o = withOutputs [o]

withHub :: TxOut -> Tx -> Tx
withHub o tx = tx {referenceInputs = TxInInfo hubRef o : drop 1 tx.referenceInputs}

withProof :: TxOut -> Tx -> Tx
withProof o tx = tx {referenceInputs = take 1 tx.referenceInputs <> [TxInInfo fraudRef o]}

withChallenge :: TxInInfo -> Tx -> Tx
withChallenge c tx = tx {inputs = [lockIn idle, c]}

-- Cases -----------------------------------------------------------------------

lockParams :: [Data]
lockParams = [bData hubHash, Constr 0 [bData availHash]]

noAvailability :: [Data]
noAvailability = [bData hubHash, Constr 1 []]

spendCase :: String -> Expect -> Tx -> Case
spendCase label verdict tx = Case {name = label, params = lockParams, scriptContext = spendingContext tx lockRef, expect = verdict}

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "correction_lock"
    [ differentialPort ledger "correction_lock.spend.spend" allCases
    , differentialPort ledger "correction_lock.spend.else" purposeCases
    ]

allCases :: [Case]
allCases = commonCases <> fraudCases <> availabilityCases <> deinitCases <> shapeCases

{- | The fraud acquire with, beside it, what another purpose needs of this
script (a mint under its hash, a withdrawal or a certificate of its
credential) under the spend's redeemer: the purpose alone differs.
-}
purposeCases :: [Case]
purposeCases =
  [ Case "minting purpose" lockParams (mintingContext mintTx lockCs) Reject
  , Case "rewarding purpose" lockParams (rewardingContext rewardTx credential) Reject
  , Case "certifying purpose" lockParams (certifyingContext certTx 0) Reject
  ]
  where
    lockCs = CurrencySymbol lockHash
    credential = ScriptCredential (ScriptHash lockHash)
    mintTx = acquire {mint = acquire.mint <> [(lockCs, TokenName "x", 1)], redeemers = (Minting lockCs, correct 0) : acquire.redeemers}
    rewardTx = acquire {withdrawals = [(credential, 0)], redeemers = (Rewarding credential, correct 0) : acquire.redeemers}
    cert = TxCertRegStaking credential Nothing
    certTx = acquire {certs = [cert], redeemers = (Certifying 0 cert, correct 0) : acquire.redeemers}

acquire :: Tx
acquire = correctionTx idle (fraudLocked target proofName) (fraudRemoval False)

commonCases :: [Case]
commonCases =
  [ spendCase "spent lock has no datum" Reject acquire {inputs = [TxInInfo lockRef (TxOut lockAddress (lockValue 2_000_000) NoOutputDatum Nothing)]}
  , spendCase
      "another input holds a lock token"
      (ProvenRedundant "C1: hub_oracle.mint mints supply 1 via one-shot init_utxo, so no second input can hold a lock token")
      acquire {inputs = [lockIn idle, TxInInfo otherLockRef (TxOut wallet (value 2_000_000 [(hubCs, lockName, 1)]) NoOutputDatum Nothing)]}
  , spendCase
      "another input before the lock holds a lock token"
      (ProvenRedundant "C1: hub_oracle.mint mints supply 1 via one-shot init_utxo, so no second input can hold a lock token")
      acquire {inputs = [lockIn idle, TxInInfo earlyRef (TxOut lockAddress (lockValue 2_000_000) (inline idle) Nothing)]}
  , spendCase
      "another input holding two lock tokens is not a lock"
      Accept
      acquire {inputs = [lockIn idle, TxInInfo otherLockRef (TxOut wallet (value 2_000_000 [(hubCs, lockName, 2)]) NoOutputDatum Nothing)]}
  , spendCase
      "spent lock holds another token"
      Reject
      acquire {inputs = [TxInInfo lockRef (TxOut lockAddress (value 2_000_000 [(hubCs, lockName, 1), (miscCs, TokenName "junk", 1)]) (inline idle) Nothing)]}
  , spendCase
      "spent lock holds two lock tokens"
      Reject
      acquire {inputs = [TxInInfo lockRef (TxOut lockAddress (value 2_000_000 [(hubCs, lockName, 2)]) (inline idle) Nothing)]}
  , spendCase
      "spent lock has a reference script"
      Reject
      acquire {inputs = [TxInInfo lockRef (TxOut lockAddress (lockValue 2_000_000) (inline idle) (Just (ScriptHash miscHash)))]}
  , spendCase "lock redeemer constructor 2" Reject (withLockRedeemer (Constr 2 [I 0]) acquire)
  , -- Correct: the hub oracle reference.
    spendCase "hub index names the fraud proof" Reject (withLockRedeemer (correct 1) acquire)
  , spendCase "hub index past the end" Reject (withLockRedeemer (correct 2) acquire)
  , spendCase "hub index negative" Reject (withLockRedeemer (correct (-1)) acquire)
  , spendCase
      "hub oracle at another script"
      Reject
      (withHub (TxOut (scriptAddress miscHash) (value 2_000_000 [(hubCs, hubName, 1)]) (inline (hubDatum sqHash)) Nothing) acquire)
  , spendCase
      "hub oracle at a key address"
      Reject
      (withHub (TxOut wallet (value 2_000_000 [(hubCs, hubName, 1)]) (inline (hubDatum sqHash)) Nothing) acquire)
  , spendCase
      "hub oracle token of a forged policy"
      Reject
      (withHub (TxOut (scriptAddress hubHash) (value 2_000_000 [(miscCs, hubName, 1)]) (inline (hubDatum sqHash)) Nothing) acquire)
  , spendCase
      "hub oracle token of another name"
      Reject
      (withHub (TxOut (scriptAddress hubHash) (value 2_000_000 [(hubCs, TokenName "MIDGARD_HUB_ORACLX", 1)]) (inline (hubDatum sqHash)) Nothing) acquire)
  , spendCase
      "hub oracle holds two hub tokens"
      Reject
      (withHub (TxOut (scriptAddress hubHash) (value 2_000_000 [(hubCs, hubName, 2)]) (inline (hubDatum sqHash)) Nothing) acquire)
  , spendCase
      "hub oracle holds another token"
      Reject
      (withHub (TxOut (scriptAddress hubHash) (value 2_000_000 [(hubCs, hubName, 1), (miscCs, TokenName "x", 1)]) (inline (hubDatum sqHash)) Nothing) acquire)
  , spendCase
      "hub oracle datum by hash"
      Reject
      (withHub (TxOut (scriptAddress hubHash) (value 2_000_000 [(hubCs, hubName, 1)]) (OutputDatumHash someHash) Nothing) acquire)
        { datums = [(someHash, Datum (dataToBuiltinData (hubDatum sqHash)))]
        }
  , spendCase "hub oracle names another state queue" Reject (withHub (hubOut (hubDatum otherSqHash)) acquire)
  , spendCase "state queue redeemer InitV1" Reject (withSqRedeemer (Constr 0 [I 0]) acquire)
  , spendCase "state queue redeemer Deinit" Reject (withSqRedeemer (Constr 1 []) acquire)
  , spendCase "state queue redeemer CommitBlockHeader" Reject (withSqRedeemer (Constr 2 [I 0, I 0, I 0, bData operator, I 0, I 0]) acquire)
  , spendCase "state queue redeemer Merge" Reject (withSqRedeemer (Constr 5 [I 0, bData "", I 0, I 0, Constr 1 [], List []]) acquire)
  , -- The shared tail: mint, lock output.
    spendCase "lock token minted" Reject acquire {mint = [blockToken, (hubCs, lockName, 1)]}
  , spendCase "lock token burned" Reject acquire {mint = [blockToken, (hubCs, lockName, -1)]}
  , spendCase "no lock output" Reject (withOutputs [walletOut] acquire)
  , spendCase
      "two lock outputs"
      (ProvenRedundant "C1 + L5: supply 1 with net mint 0 cannot produce two lock outputs under ledger value conservation")
      (withOutputs [lockOut (fraudLocked target proofName), lockOut (fraudLocked target proofName)] acquire)
  , spendCase
      "lock output at another address"
      Reject
      (withLockOutput (TxOut (scriptAddress miscHash) (lockValue 2_000_000) (inline (fraudLocked target proofName)) Nothing) acquire)
  , spendCase
      "lock output gains a stake credential"
      Reject
      (withLockOutput (TxOut (stakedAddress lockHash) (lockValue 2_000_000) (inline (fraudLocked target proofName)) Nothing) acquire)
  , spendCase
      "lock output holds another token"
      Reject
      (withLockOutput (TxOut lockAddress (value 2_000_000 [(hubCs, lockName, 1), (miscCs, TokenName "junk", 1)]) (inline (fraudLocked target proofName)) Nothing) acquire)
  , spendCase
      "lock output has a reference script"
      Reject
      (withLockOutput (TxOut lockAddress (lockValue 2_000_000) (inline (fraudLocked target proofName)) (Just (ScriptHash miscHash))) acquire)
  , spendCase "lock output with Ada added" Accept (withLockOutput (TxOut lockAddress (lockValue 2_000_001) (inline (fraudLocked target proofName)) Nothing) acquire)
  , spendCase "lock output with Ada removed" Reject (withLockOutput (TxOut lockAddress (lockValue 1_999_999) (inline (fraudLocked target proofName)) Nothing) acquire)
  , spendCase
      "lock output datum by hash"
      Reject
      (withLockOutput (TxOut lockAddress (lockValue 2_000_000) (OutputDatumHash someHash) Nothing) acquire)
        { datums = [(someHash, Datum (dataToBuiltinData (fraudLocked target proofName)))]
        }
  , spendCase "lock output datum Locked with a third field" Reject (withLockOutput (lockOut (Constr 1 [bData target, Constr 0 [bData proofName], I 0])) acquire)
  , spendCase "lock output identity with a second field" Reject (withLockOutput (lockOut (Constr 1 [bData target, Constr 0 [bData proofName, I 0]])) acquire)
  , spendCase "lock output datum names another target" Reject (withLockOutput (lockOut (fraudLocked otherTarget proofName)) acquire)
  , spendCase "lock output datum names another proof" Reject (withLockOutput (lockOut (fraudLocked target otherProofName)) acquire)
  , spendCase "lock output datum has the availability identity" Reject (withLockOutput (lockOut (availLocked target proofName)) acquire)
  , spendCase "lock output datum of another kind" Reject (withLockOutput (lockOut (I 1)) acquire)
  ]

fraudCases :: [Case]
fraudCases =
  [ spendCase "fraud acquire" Accept acquire
  , spendCase "fraud resume" Accept (correctionTx (fraudLocked target proofName) (fraudLocked target proofName) (fraudRemoval False))
  , spendCase "fraud clear" Accept (correctionTx (fraudLocked target proofName) idle (fraudRemoval True))
  , spendCase "fraud single step from Idle to Idle" Accept (correctionTx idle idle (fraudRemoval True))
  , spendCase
      "fraud acquire, lock between other inputs and outputs, proof first"
      Accept
      acquire
        { inputs = [walletIn earlyRef, lockIn idle, walletIn laterRef]
        , referenceInputs = [fraudProofIn proofName, TxInInfo (refAt 0xe0 0) (hubOut (hubDatum sqHash))]
        , outputs = [walletOut, lockOut (fraudLocked target proofName), walletOut]
        , redeemers = [(Spending lockRef, correct 1), (Minting sqCs, fraudRemovalWith False (bData target) 0)]
        }
  , Case
      { name = "fraud acquire with no availability policy"
      , params = noAvailability
      , scriptContext = spendingContext acquire lockRef
      , expect = Accept
      }
  , spendCase "fraud resume of another target" Reject (correctionTx (fraudLocked otherTarget proofName) (fraudLocked target proofName) (fraudRemoval False))
  , spendCase "fraud resume of another proof" Reject (correctionTx (fraudLocked target otherProofName) (fraudLocked target proofName) (fraudRemoval False))
  , spendCase "fraud resume of an availability lock" Reject (correctionTx (availLocked target proofName) (fraudLocked target proofName) (fraudRemoval False))
  , spendCase "fraud acquire from Idle with a field" Reject (correctionTx (Constr 0 [I 0]) (fraudLocked target proofName) (fraudRemoval False))
  , spendCase "fraud acquire from a datum of another kind" Reject (correctionTx (I 0) (fraudLocked target proofName) (fraudRemoval False))
  , spendCase "fraud non-terminal step clears the lock" Reject (correctionTx (fraudLocked target proofName) idle (fraudRemoval False))
  , spendCase "fraud terminal step keeps the lock" Reject (correctionTx (fraudLocked target proofName) (fraudLocked target proofName) (fraudRemoval True))
  , spendCase "fraud clear writes Constr 1 []" Reject (correctionTx (fraudLocked target proofName) (Constr 1 []) (fraudRemoval True))
  , spendCase "fraud clear writes Idle with a field" Reject (correctionTx (fraudLocked target proofName) (Constr 0 [I 0]) (fraudRemoval True))
  , spendCase "fraud acquire writes the lock fields under constructor 0" Reject (correctionTx idle (Constr 0 [bData target, Constr 0 [bData proofName]]) (fraudRemoval False))
  , spendCase "fraud redeemer names another header" Reject (withSqRedeemer (fraudRemovalWith False (bData otherTarget) 1) acquire)
  , spendCase "fraud proof index names the hub oracle" Reject (withSqRedeemer (fraudRemovalWith False (bData target) 0) acquire)
  , spendCase "fraud proof index negative" Reject (withSqRedeemer (fraudRemovalWith False (bData target) (-1)) acquire)
  , spendCase "fraud proof index past the end" Reject (withSqRedeemer (fraudRemovalWith False (bData target) 2) acquire)
  , spendCase "fraud proof for another header" Reject (withProof (fraudProofOut [(fraudCs, TokenName (toBuiltin (BS.pack [0, 0, 0, 1]) <> otherTarget), 1)] (inline (Constr 0 [bData operator]))) acquire)
  , spendCase "fraud proof name shorter than its category" Reject (withProof (fraudProofOut [(fraudCs, TokenName "\0\0", 1)] (inline (Constr 0 [bData operator]))) acquire)
  , spendCase "fraud proof of a forged policy" Reject (withProof (fraudProofOut [(miscCs, TokenName proofName, 1)] (inline (Constr 0 [bData operator]))) acquire)
  , spendCase "fraud proof quantity two" Reject (withProof (fraudProofOut [(fraudCs, TokenName proofName, 2)] (inline (Constr 0 [bData operator]))) acquire)
  , spendCase
      "fraud proof beside another token"
      Reject
      (withProof (fraudProofOut [(fraudCs, TokenName proofName, 1), (fraudCs, TokenName otherProofName, 1)] (inline (Constr 0 [bData operator]))) acquire)
  , spendCase
      "fraud proof beside another policy"
      Reject
      (withProof (fraudProofOut [(fraudCs, TokenName proofName, 1), (miscCs, TokenName "x", 1)] (inline (Constr 0 [bData operator]))) acquire)
  , spendCase
      "fraud removal approach constructor 2"
      Reject
      (withSqRedeemer (Constr 3 [I 0, bData operator, bData target, Constr 2 [I 0, I 0], I 1, Constr 2 [outRef 0x06, I 0]]) acquire)
  ]

availabilityCases :: [Case]
availabilityCases =
  [ spendCase "availability acquire" Accept acquireTx
  , spendCase "availability resume" Accept (availabilityTx (availLocked target challengeName) (availLocked target challengeName) (unavailableRemoval challengeName False))
  , spendCase "availability clear" Accept (availabilityTx (availLocked target challengeName) idle (unavailableRemoval challengeName True))
  , spendCase "availability single step from Idle to Idle" Accept acquireTx {outputs = [lockOut idle], redeemers = [(Spending lockRef, correct 0), (Minting sqCs, unavailableRemoval challengeName True)]}
  , spendCase
      "availability acquire between other inputs, exclusive lower bound past the deadline, no upper bound"
      Accept
      acquireTx
        { inputs = [walletIn earlyRef, lockIn idle, challengeIn, walletIn laterRef]
        , outputs = [walletOut, lockOut (availLocked target challengeName)]
        , validRange = Interval (LowerBound (Finite (POSIXTime (deadline + 5))) False) (UpperBound PosInf True)
        }
  , spendCase
      "availability acquire, another input holds two challenge tokens"
      Accept
      acquireTx {inputs = [lockIn idle, challengeIn, TxInInfo laterRef (TxOut wallet (value 2_000_000 [(availCs, TokenName challengeName, 2)]) NoOutputDatum Nothing)]}
  , Case
      { name = "availability with no availability policy"
      , params = noAvailability
      , scriptContext = spendingContext acquireTx lockRef
      , expect = Reject
      }
  , Case
      { name = "availability resume with no availability policy"
      , params = noAvailability
      , scriptContext = spendingContext (availabilityTx (availLocked target challengeName) (availLocked target challengeName) (unavailableRemoval challengeName False)) lockRef
      , expect = Reject
      }
  , let short = BS.pack [0x44, 0x41, 0x43, 0x48] <> BS.replicate 27 0x88
     in spendCase
          "availability challenge name of 31 bytes"
          Reject
          acquireTx
            { inputs = [lockIn idle, challengeAt (scriptAddress availHash) [(availCs, TokenName (toBuiltin short), 1)] (challengeRecord target (toBuiltin short))]
            , outputs = [lockOut (availLocked target (toBuiltin short))]
            , mint = [blockToken, (availCs, TokenName (toBuiltin short), -1)]
            , redeemers = [(Spending lockRef, correct 0), (Minting sqCs, unavailableRemoval (toBuiltin short) False)]
            }
  , spendCase "availability acquire without a record" Reject acquireTx {inputs = [lockIn idle]}
  , spendCase
      "availability acquire with two records"
      (ProvenRedundant "S6: each challenge's DACH NFT has supply 1 (minted once from a spent OutRef), so two inputs cannot hold it")
      acquireTx {inputs = [lockIn idle, challengeIn, challengeAtRef laterRef]}
  , spendCase
      "availability record at a foreign script"
      Reject
      (withChallenge (challengeAt (scriptAddress foreignHash) [(availCs, TokenName challengeName, 1)] (challengeRecord target challengeName)) acquireTx)
  , spendCase
      "availability record with a stake credential"
      Reject
      (withChallenge (challengeAt (stakedAddress availHash) [(availCs, TokenName challengeName, 1)] (challengeRecord target challengeName)) acquireTx)
  , spendCase
      "availability record for another challenge"
      Reject
      (withChallenge (challengeAt (scriptAddress availHash) [(availCs, TokenName challengeName, 1)] (challengeRecord target otherChallengeName)) acquireTx)
  , spendCase
      "availability record for another header"
      Reject
      (withChallenge (challengeAt (scriptAddress availHash) [(availCs, TokenName challengeName, 1)] (challengeRecord otherTarget challengeName)) acquireTx)
  , spendCase
      "availability record datum by hash"
      Reject
      ( withChallenge
          (TxInInfo challengeRef (TxOut (scriptAddress availHash) (value 2_000_000 [(availCs, TokenName challengeName, 1)]) (OutputDatumHash someHash) Nothing))
          acquireTx
      )
        { datums = [(someHash, Datum (dataToBuiltinData (challengeRecord target challengeName)))]
        }
  , spendCase
      "availability acquire one millisecond before the deadline"
      Reject
      acquireTx {validRange = Interval (LowerBound (Finite (POSIXTime (deadline - 1))) True) (UpperBound (Finite (POSIXTime (deadline + 1))) True)}
  , spendCase
      "availability acquire, exclusive lower bound one before the deadline"
      Accept
      acquireTx {validRange = Interval (LowerBound (Finite (POSIXTime (deadline - 1))) False) (UpperBound (Finite (POSIXTime (deadline + 1))) True)}
  , spendCase
      "availability acquire with no lower bound"
      Reject
      acquireTx {validRange = Interval (LowerBound NegInf True) (UpperBound (Finite (POSIXTime (deadline + 1))) True)}
  , spendCase "availability resume of another challenge" Reject (availabilityTx (availLocked target otherChallengeName) (availLocked target otherChallengeName) (unavailableRemoval otherChallengeName False)) {inputs = [lockIn (availLocked target challengeName)]}
  , spendCase "availability resume switches challenge" Reject (availabilityTx (availLocked target challengeName) (availLocked target otherChallengeName) (unavailableRemoval otherChallengeName False))
  , spendCase "availability resume of a fraud lock" Reject (availabilityTx (fraudLocked target challengeName) (availLocked target challengeName) (unavailableRemoval challengeName False))
  , spendCase "availability resume of another target" Reject (availabilityTx (availLocked otherTarget challengeName) (availLocked target challengeName) (unavailableRemoval challengeName False))
  , spendCase "availability acquire from Idle with a field" Reject acquireTx {inputs = [TxInInfo lockRef (lockOut (Constr 0 [I 0])), challengeIn]}
  , spendCase "availability non-terminal step clears the lock" Reject (availabilityTx (availLocked target challengeName) idle (unavailableRemoval challengeName False))
  , spendCase "availability terminal step keeps the lock" Reject (availabilityTx (availLocked target challengeName) (availLocked target challengeName) (unavailableRemoval challengeName True))
  , spendCase "availability clear writes Constr 1 []" Reject (availabilityTx (availLocked target challengeName) (Constr 1 []) (unavailableRemoval challengeName True))
  , spendCase
      "availability resume writes the lock fields under constructor 0"
      Reject
      (availabilityTx (availLocked target challengeName) (Constr 0 [bData target, Constr 1 [bData challengeName]]) (unavailableRemoval challengeName False))
  , spendCase
      "availability removal approach constructor 2"
      Reject
      (withSqRedeemer (Constr 4 [I 0, bData target, bData challengeName, Constr 2 [outRef 0x04, I 0]]) acquireTx)
  ]
  where
    challengeAtRef ref = TxInInfo ref (TxOut (scriptAddress availHash) (value 2_000_000 [(availCs, TokenName challengeName, 1)]) (inline (challengeRecord target challengeName)) Nothing)

deinitCases :: [Case]
deinitCases =
  [ spendCase "deinit" Accept deinitTx
  , spendCase
      "deinit beside other inputs and outputs"
      Accept
      deinitTx {inputs = [walletIn earlyRef, hubIn, lockIn idle, walletIn laterRef], outputs = [walletOut, walletOut], redeemers = [(Spending lockRef, deinit 1), (Minting sqCs, Constr 1 [])]}
  , spendCase "deinit hub index names the lock" Reject (withLockRedeemer (deinit 1) deinitTx)
  , spendCase "deinit hub index negative" Reject (withLockRedeemer (deinit (-1)) deinitTx)
  , spendCase "deinit hub oracle referenced, not spent" Reject deinitTx {inputs = [lockIn idle], referenceInputs = [hubIn]}
  , spendCase "deinit hub oracle names another state queue" Reject deinitTx {inputs = [TxInInfo hubRef (hubOut (hubDatum otherSqHash)), lockIn idle]}
  , spendCase
      "deinit hub oracle at another script"
      Reject
      deinitTx {inputs = [TxInInfo hubRef (TxOut (scriptAddress miscHash) (value 2_000_000 [(hubCs, hubName, 1)]) (inline (hubDatum sqHash)) Nothing), lockIn idle]}
  , spendCase
      "deinit hub oracle holds another token"
      Reject
      deinitTx {inputs = [TxInInfo hubRef (TxOut (scriptAddress hubHash) (value 2_000_000 [(hubCs, hubName, 1), (miscCs, TokenName "x", 1)]) (inline (hubDatum sqHash)) Nothing), lockIn idle]}
  , spendCase
      "deinit hub oracle datum by hash"
      Reject
      deinitTx
        { inputs = [TxInInfo hubRef (TxOut (scriptAddress hubHash) (value 2_000_000 [(hubCs, hubName, 1)]) (OutputDatumHash someHash) Nothing), lockIn idle]
        , datums = [(someHash, Datum (dataToBuiltinData (hubDatum sqHash)))]
        }
  , spendCase
      "deinit hub oracle at a key address"
      Reject
      deinitTx {inputs = [TxInInfo hubRef (TxOut wallet (value 2_000_000 [(hubCs, hubName, 1)]) (inline (hubDatum sqHash)) Nothing), lockIn idle]}
  , spendCase "deinit state queue redeemer InitV1" Reject (withSqRedeemer (Constr 0 [I 0]) deinitTx)
  , spendCase "deinit state queue redeemer Deinit with a field" Reject (withSqRedeemer (Constr 1 [I 0]) deinitTx)
  , spendCase "deinit of a Locked lock" Reject deinitTx {inputs = [hubIn, lockIn (fraudLocked target proofName)]}
  , spendCase "deinit of Idle with a field" Reject deinitTx {inputs = [hubIn, lockIn (Constr 0 [I 0])]}
  , spendCase "deinit without burning the lock" Reject deinitTx {mint = [(hubCs, hubName, -1), (sqCs, TokenName "MIDGARD_CONFIRMED_STATE", -1)]}
  , spendCase
      "deinit re-creates the lock"
      (ProvenRedundant "C1 + L5: supply 1 burned with mint -1 leaves zero lock tokens for any output under ledger value conservation")
      (withOutputs [lockOut idle] deinitTx)
  , spendCase
      "deinit with an output holding two lock tokens"
      Accept
      (withOutputs [TxOut wallet (value 2_000_000 [(hubCs, lockName, 2)]) NoOutputDatum Nothing] deinitTx)
  ]

shapeCases :: [Case]
shapeCases =
  [ spendCase "Correct with an extra field" (ShapeOnly "the lock's checks depend only on its one field, the hub index, which is read and checked; an extra field never enters them") (withLockRedeemer (Constr 0 [I 0, I 9]) acquire)
  , spendCase "Deinit with an extra field" (ShapeOnly "the lock's checks depend only on its one field, the hub index, which is read and checked; an extra field never enters them") (withLockRedeemer (Constr 1 [I 0, bData ""]) deinitTx)
  , spendCase
      "fraud removal with an unread field of another kind"
      (ShapeOnly "the lock's transition depends only on fields 2, 4 and 5 and the approach's constructor, which are read and checked; field 1 never enters it")
      (withSqRedeemer (Constr 3 [I 0, I 0, bData target, Constr 2 [I 0, I 0], I 1, Constr 1 [outRef 0x06, I 0]]) acquire)
  , spendCase
      "fraud removal with an extra field"
      (ShapeOnly "the lock's transition depends only on fields 2, 4 and 5 and the approach's constructor, which are read and checked; an extra field never enters it")
      (withSqRedeemer (Constr 3 [I 0, bData operator, bData target, Constr 2 [I 0, I 0], I 1, Constr 1 [outRef 0x06, I 0], I 7]) acquire)
  , spendCase
      "fraud removal approach with a malformed field"
      (ShapeOnly "the lock's transition depends only on fields 2, 4 and 5 and the approach's constructor, which are read and checked; the approach's own fields never enter it")
      (withSqRedeemer (Constr 3 [I 0, bData operator, bData target, Constr 2 [I 0, I 0], I 1, Constr 1 [I 0]]) acquire)
  , spendCase
      "unavailable removal with an unread field of another kind"
      (ShapeOnly "the lock's transition depends only on fields 1, 2 and 3 and the approach's constructor, which are read and checked; field 0 never enters it")
      (withSqRedeemer (Constr 4 [bData "", bData target, bData challengeName, Constr 0 [outRef 0x04, I 0]]) acquireTx)
  , spendCase
      "unavailable removal with an extra field"
      (ShapeOnly "the lock's transition depends only on fields 1, 2 and 3 and the approach's constructor, which are read and checked; an extra field never enters it")
      (withSqRedeemer (Constr 4 [I 0, bData target, bData challengeName, Constr 0 [outRef 0x04, I 0], I 7]) acquireTx)
  , spendCase
      "hub datum with an unread field of another kind"
      (ShapeOnly "the hub oracle UTxO is authenticated by its token, and the lock depends only on the state_queue and fraud_proof fields, read and checked as bytes; field 10 never enters it")
      (withHub (hubOut (Constr 0 (take 10 (hubFields sqHash) <> [I 0] <> drop 11 (hubFields sqHash)))) acquire)
  , spendCase
      "hub datum with a 25th field"
      (ShapeOnly "the hub oracle UTxO is authenticated by its token, and the lock depends only on the state_queue and fraud_proof fields, read and checked as bytes; an extra field never enters it")
      (withHub (hubOut (Constr 0 (hubFields sqHash <> [I 0]))) acquire)
  , spendCase
      "hub datum of constructor 1"
      (ShapeOnly "the hub oracle UTxO is authenticated by its token, and the lock depends only on the state_queue and fraud_proof fields, read and checked as bytes; the constructor never enters it")
      (withHub (hubOut (Constr 1 (hubFields sqHash))) acquire)
  , spendCase
      "fraud proof datum of another shape"
      (ShapeOnly "the proof is authenticated by its token, and the lock depends only on the token's name; the datum never enters it")
      (withProof (fraudProofOut [(fraudCs, TokenName proofName, 1)] (inline (Constr 0 [I 0]))) acquire)
  , spendCase
      "fraud proof without a datum"
      (ShapeOnly "the proof is authenticated by its token, and the lock depends only on the token's name; the datum never enters it")
      (withProof (fraudProofOut [(fraudCs, TokenName proofName, 1)] NoOutputDatum) acquire)
  , spendCase
      "challenge record with an unread field of another kind"
      (ShapeOnly "the record is authenticated by its token and address, and the acquire depends only on its challenge name, commitment header hash and response deadline; the challenger never enters it")
      (withChallenge (challengeAt (scriptAddress availHash) [(availCs, TokenName challengeName, 1)] (Constr 0 [commitment target, bData challengeName, I 0, I 0, I deadline])) acquireTx)
  , spendCase
      "challenge record commitment with malformed tranche descriptors"
      (ShapeOnly "the record is authenticated by its token and address, and the acquire depends only on its challenge name, commitment header hash and response deadline; the geometry and tranche descriptors never enter it")
      ( withChallenge
          (challengeAt (scriptAddress availHash) [(availCs, TokenName challengeName, 1)] (Constr 0 [Constr 0 [I 1, bData hubHash, bData target, I 1, Constr 0 [], List [I 0]], bData challengeName, bData operator, I 0, I deadline]))
          acquireTx
      )
  , spendCase
      "deinit hub datum with an unread field of another kind"
      (ShapeOnly "the hub oracle UTxO is authenticated by its token, and Deinit depends only on the state_queue field, read and checked as bytes; field 10 never enters it")
      deinitTx {inputs = [TxInInfo hubRef (hubOut (Constr 0 (take 10 (hubFields sqHash) <> [I 0] <> drop 11 (hubFields sqHash)))), lockIn idle]}
  ]
