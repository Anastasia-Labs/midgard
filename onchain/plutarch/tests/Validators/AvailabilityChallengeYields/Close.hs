module Validators.AvailabilityChallengeYields.Close (
  tests,

  -- * Fixtures the timeout cases share
  bs,
  cs,
  tok,
  scriptAddr,
  txIdOf,
  inline,
  none,
  some,
  false,
  true,
  closedRange,
  onInput,
  onOutput,
  withDatum,
  withValue,
  withAddress,
  withScript,
  byHash,
  extraField,
  setField,
  retag,
  availabilityH,
  hubH,
  sqH,
  otherH,
  challengerKey,
  walletKey,
  availCs,
  hubCs,
  sqCs,
  otherCs,
  availAddr,
  wallet,
  parameters,
  recordLovelace,
  deadline,
  headerHash,
  challengeName,
  terminalName,
  nodeName,
  oneTranche,
  twoTranches,
  commitmentWith,
  descriptor,
  commitmentHash,
  recordDatum,
  recordOut,
  terminalDatum,
  terminalOut,
  nodeDatum,
  nodeOut,
  challenged,
  hubDatum,
  hubRefIn,
  hubRef,
  challengerAddr,
  refundOut,
  coordinate,
  yieldR,
  ref,
  walletIn,
  walletOut,
  withRedeemer,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import PlutusLedgerApi.V3
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "availability_challenge_yields.close"
    [ differentialPort ledger "availability_challenge_yields.close.withdraw" closeCases
    , differentialPort ledger "availability_challenge_yields.close.else" purposeCases
    ]

-- * Bytes, hashes and names

bs :: Int -> Word8 -> ByteString
bs = BS.replicate

blake :: ByteString -> ByteString
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

serialised :: Data -> ByteString
serialised = Builtins.fromBuiltin . Builtins.serialiseData . dataToBuiltinData

availabilityH, hubH, sqH, otherH, challengerKey, walletKey, yieldH :: ByteString
availabilityH = bs 28 0xa1
hubH = bs 28 0x11
sqH = bs 28 0x22
otherH = bs 28 0x44
challengerKey = bs 28 0x66
walletKey = bs 28 0x77
yieldH = bs 28 0xb2

cs :: ByteString -> CurrencySymbol
cs = CurrencySymbol . toBuiltin

tok :: ByteString -> TokenName
tok = TokenName . toBuiltin

availCs, hubCs, sqCs, otherCs :: CurrencySymbol
availCs = cs availabilityH
hubCs = cs hubH
sqCs = cs sqH
otherCs = cs otherH

scriptAddr :: ByteString -> Address
scriptAddr h = Address (ScriptCredential (ScriptHash (toBuiltin h))) Nothing

keyAddr :: ByteString -> Address
keyAddr k = Address (PubKeyCredential (PubKeyHash (toBuiltin k))) Nothing

availAddr, wallet, challengerAddr :: Address
availAddr = scriptAddr availabilityH
wallet = keyAddr walletKey
challengerAddr = keyAddr challengerKey

txIdOf :: Word8 -> TxId
txIdOf = TxId . toBuiltin . bs 32

inline :: Data -> OutputDatum
inline d = OutputDatum (Datum (dataToBuiltinData d))

none :: Data
none = Constr 1 []

some :: Data -> Data
some x = Constr 0 [x]

false, true :: Data
false = Constr 0 []
true = Constr 1 []

closedRange :: Integer -> Integer -> POSIXTimeRange
closedRange lo hi = Interval (LowerBound (Finite (POSIXTime lo)) True) (UpperBound (Finite (POSIXTime hi)) False)

onInput :: TxOutRef -> (TxOut -> TxOut) -> Tx -> Tx
onInput r f tx =
  tx {inputs = [if txInInfoOutRef i == r then i {txInInfoResolved = f (txInInfoResolved i)} else i | i <- tx.inputs]}

onOutput :: Int -> (TxOut -> TxOut) -> Tx -> Tx
onOutput n f tx = tx {outputs = [if k == n then f o else o | (k, o) <- zip [0 ..] tx.outputs]}

withDatum :: Data -> TxOut -> TxOut
withDatum d o = o {txOutDatum = inline d}

withValue :: Value -> TxOut -> TxOut
withValue v o = o {txOutValue = v}

withAddress :: Address -> TxOut -> TxOut
withAddress a o = o {txOutAddress = a}

withScript :: TxOut -> TxOut
withScript o = o {txOutReferenceScript = Just (ScriptHash (toBuiltin otherH))}

byHash :: TxOut -> TxOut
byHash o = o {txOutDatum = OutputDatumHash (DatumHash (toBuiltin (bs 32 0x0d)))}

-- | Appends a field to a constructor.
extraField :: Data -> Data
extraField (Constr i fs) = Constr i (fs <> [I 7])
extraField d = d

-- | Replaces field @n@ of a constructor.
setField :: Int -> Data -> Data -> Data
setField n x (Constr i fs) = Constr i [if k == n then x else f | (k, f) <- zip [0 ..] fs]
setField _ _ d = d

retag :: Integer -> Data -> Data
retag i (Constr _ fs) = Constr i fs
retag _ d = d

-- | Replaces the redeemer of a purpose.
withRedeemer :: ScriptPurpose -> Data -> Tx -> Tx
withRedeemer p r tx = tx {redeemers = [(q, if q == p then r else d) | (q, d) <- tx.redeemers]}

ref :: Integer -> TxOutRef
ref = TxOutRef (txIdOf 0x50)

walletIn :: TxOutRef -> TxInInfo
walletIn r = TxInInfo r (TxOut wallet (adaValue 5_000_000) NoOutputDatum Nothing)

walletOut :: TxOut
walletOut = TxOut wallet (adaValue 3_000_000) NoOutputDatum Nothing

-- * Parameters

recordLovelace, maxCloseFee :: Integer
recordLovelace = 3_000_000
maxCloseFee = 1_000_000

{- | ParametersV1: chunks of 4 bytes, tranches of 16, a bond of 100 ADA, a
penalty of 25 ADA, a pool floor of 5 ADA, a close fee of at most 1 ADA and a
timeout fee of at most 1.2 ADA.
-}
parameters :: Data
parameters =
  Constr 0 $
    [Constr 0 [I 4, I 16, I 4]]
      <> fmap I [100_000_000, 50_000_000, 400_000, 500_000, 300_000, maxCloseFee, 1_200_000, 25_000_000, 1_000_000, 5_000_000, recordLovelace]

closeParams :: [Data]
closeParams = [B availabilityH, B hubH, parameters]

-- * The challenge

headerHash, challengeName, terminalName, nodeName :: ByteString
headerHash = bs 28 0x5c
challengeName = "DACH" <> bs 28 0xc4
terminalName = "DACT" <> BS.drop 4 challengeName
nodeName = "MBLC" <> headerHash

deadline :: Integer
deadline = 1_000_000

-- | A canonical descriptor: chunks of 4 bytes, 32-byte commitments.
descriptor :: Integer -> Integer -> Integer -> Data
descriptor i start l =
  Constr 0 [I i, I start, I l, I ((l + 3) `div` 4), B (bs 32 (0xd0 + fromInteger i)), B (bs 32 (0xe0 + fromInteger i))]

commitmentWith :: Integer -> [Data] -> Data
commitmentWith payload ds = Constr 0 [I 1, B hubH, B headerHash, I payload, Constr 0 [I 4, I 16, I 4], List ds]

-- | Ten bytes in one tranche; twenty-six bytes in two.
oneTranche, twoTranches :: Data
oneTranche = commitmentWith 10 [descriptor 0 0 10]
twoTranches = commitmentWith 26 [descriptor 0 0 16, descriptor 1 16 10]

trancheCount :: Data -> Integer
trancheCount (Constr _ [_, _, _, _, _, List ds]) = toInteger (length ds)
trancheCount _ = 0

commitmentHash, publishedCommitment :: Data -> ByteString
commitmentHash = blake . serialised
publishedCommitment c = blake ("MidgardDaAvailabilityPublishedV1" <> serialised c)

recordDatum :: Data -> Data
recordDatum c = Constr 0 [c, B challengeName, B challengerKey, I 1_000, I deadline]

recordOut :: Data -> TxOut
recordOut c = TxOut availAddr (value recordLovelace [(availCs, tok challengeName, 1)]) (inline (recordDatum c)) Nothing

terminalDatum :: Integer -> Data -> Integer -> Data -> Data
terminalDatum next timedOut remaining detached =
  Constr 0 [B hubH, B headerHash, B challengeName, I next, B (bs 32 0x0f), timedOut, I deadline, B challengerKey, I remaining, detached]

-- | The terminal accumulator holding the remaining lovelace its datum states.
terminalOut :: Data -> TxOut
terminalOut d = TxOut availAddr (value (remainingOf d) [(availCs, tok terminalName, 1)]) (inline d) Nothing
  where
    remainingOf (Constr _ fs) | I r <- fs !! 8 = r
    remainingOf _ = 1

-- | A block node: header, commit time, commitment hash, status, no fraud marker.
nodeDatum :: Data -> Data -> Data -> Data
nodeDatum c status link =
  Constr 0 [Constr 1 [Constr 0 [header, I 500, B (commitmentHash c), status, none]], link]

-- | A @HeaderV1@: nine roots, fourteen counts and times, the previous header,
-- the operator and the protocol version.
header :: Data
header = Constr 0 (replicate 9 (B (bs 32 0x0e)) <> fmap I [0 .. 13] <> [B (bs 28 0x44), B (bs 28 0x55), I 1])

nodeOut :: Data -> TxOut
nodeOut d = TxOut (scriptAddr sqH) (value 3_000_000 [(sqCs, tok nodeName, 1)]) (inline d) Nothing

challenged, published :: Data -> Data
challenged _ = some (Constr 0 [B challengeName])
published c = some (Constr 1 [B (publishedCommitment c)])

hubDatum :: Data
hubDatum =
  Constr 0 $
    (B <$> [bs 28 0x41, bs 28 0x42, bs 28 0x43, otherH, sqH, otherH, otherH, otherH, otherH, otherH])
      <> replicate 10 (toData (scriptAddr otherH))
      <> [toData (scriptAddr otherH), B otherH, B (bs 28 0x54), toData (scriptAddr otherH)]

hubRef :: TxOutRef
hubRef = TxOutRef (txIdOf 0x35) 0

hubRefIn :: Data -> TxInInfo
hubRefIn d = TxInInfo hubRef (TxOut (scriptAddr hubH) (value 2_000_000 [(hubCs, tok "MIDGARD_HUB_ORACLE", 1)]) (inline d) Nothing)

refundOut :: Integer -> TxOut
refundOut amount = TxOut challengerAddr (adaValue amount) NoOutputDatum Nothing

coordinate :: Integer -> Data
coordinate i = Constr 2 [I i]

yieldR :: Data
yieldR = Constr 0 []

-- * CloseChallenge transactions

closeFee, remaining :: Integer
closeFee = 200_000
remaining = 9_000_000

yieldCred :: Credential
yieldCred = ScriptCredential (ScriptHash (toBuiltin yieldH))

closeR :: Integer -> Integer -> Integer -> Integer -> Integer -> Integer -> Data
closeR hubIndex record terminal sqIn sqOut refund = Constr 2 [I 0, I hubIndex, I record, I terminal, I sqIn, I sqOut, I refund]

{- | An honest close: the record (input 0), the node (1) and the terminal (2),
which has settled every tranche; the published node (output 0) and the
challenger's refund (1).
-}
closeTxFor :: Data -> Tx
closeTxFor c =
  emptyTx
    { inputs =
        [ TxInInfo (ref 0) (recordOut c)
        , TxInInfo (ref 1) (nodeOut (nodeDatum c (challenged c) none))
        , TxInInfo (ref 2) (terminalOut (terminalDatum (trancheCount c) false remaining false))
        ]
    , referenceInputs = [hubRefIn hubDatum]
    , outputs = [nodeOut (nodeDatum c (published c) none), refundOut (remaining - closeFee + recordLovelace)]
    , fee = closeFee
    , mint = [(availCs, tok challengeName, -1), (availCs, tok terminalName, -1)]
    , withdrawals = [(yieldCred, 0)]
    , validRange = closedRange 0 1_000
    , redeemers =
        [ (Spending (ref 0), coordinate 3)
        , (Spending (ref 1), Constr 1 [I 1, I 0, I 3])
        , (Spending (ref 2), coordinate 3)
        , (Minting availCs, closeR 0 0 2 1 0 1)
        , (Rewarding yieldCred, yieldR)
        ]
    }

closeTx :: Tx
closeTx = closeTxFor oneTranche

{- | Two tranches; the terminal (input 1) before the node (2), the refund
(output 0) before the node (1), the hub reference between two others.
-}
closeTwo :: Tx
closeTwo =
  emptyTx
    { inputs =
        [ TxInInfo (ref 0) (recordOut twoTranches)
        , TxInInfo (ref 1) (terminalOut (terminalDatum 2 false remaining false))
        , TxInInfo (ref 2) (nodeOut (nodeDatum twoTranches (challenged twoTranches) (some (B (bs 28 0x5d)))))
        ]
    , referenceInputs = [walletIn (TxOutRef (txIdOf 0x20) 0), hubRefIn hubDatum, walletIn (TxOutRef (txIdOf 0xf0) 0)]
    , outputs = [refundOut (remaining - closeFee + recordLovelace), nodeOut (nodeDatum twoTranches (published twoTranches) (some (B (bs 28 0x5d))))]
    , fee = closeFee
    , mint = [(availCs, tok challengeName, -1), (availCs, tok terminalName, -1)]
    , withdrawals = [(ScriptCredential (ScriptHash (toBuiltin otherH)), 0), (yieldCred, 0)]
    , validRange = closedRange 0 1_000
    , redeemers =
        [ (Spending (ref 0), coordinate 3)
        , (Spending (ref 1), coordinate 3)
        , (Spending (ref 2), Constr 1 [I 2, I 1, I 3])
        , (Minting availCs, closeR 1 0 1 2 1 0)
        , (Rewarding (ScriptCredential (ScriptHash (toBuiltin otherH))), Constr 0 [])
        , (Rewarding yieldCred, yieldR)
        ]
    }

-- | The record (input 0) and the detached terminal (1); the refund alone.
detachedTx :: Tx
detachedTx =
  emptyTx
    { inputs =
        [ TxInInfo (ref 0) (recordOut oneTranche)
        , TxInInfo (ref 2) (terminalOut (terminalDatum 1 false remaining true))
        ]
    , referenceInputs = [hubRefIn hubDatum]
    , outputs = [refundOut (remaining - closeFee + recordLovelace)]
    , fee = closeFee
    , mint = [(availCs, tok challengeName, -1), (availCs, tok terminalName, -1)]
    , withdrawals = [(yieldCred, 0)]
    , validRange = closedRange 0 1_000
    , redeemers =
        [ (Spending (ref 0), coordinate 2)
        , (Spending (ref 2), coordinate 2)
        , (Minting availCs, detachedR)
        , (Rewarding yieldCred, yieldR)
        ]
    }

detachedR :: Data
detachedR = Constr 2 [I 0, I 0, I 0, I 1, I (-1), I (-1), I 0]

closeCase :: String -> Expect -> Tx -> Case
closeCase = closeCaseWith closeParams

closeCaseWith :: [Data] -> String -> Expect -> Tx -> Case
closeCaseWith ps label verdict tx = Case {name = label, params = ps, scriptContext = rewardingContext tx yieldCred, expect = verdict}

-- | Chunks and tranches of 128 MiB, so one descriptor covers any payload.
bigGeometry :: Data
bigGeometry = Constr 0 [I 134_217_728, I 134_217_728, I 4]

-- | A commitment of one tranche of the given length under 'bigGeometry'.
bigCommitment :: Integer -> Data
bigCommitment payload =
  Constr 0 [I 1, B hubH, B headerHash, I payload, bigGeometry, List [Constr 0 [I 0, I 0, I payload, I 1, B (bs 32 0xd0), B (bs 32 0xe0)]]]

bigParams :: [Data]
bigParams = [B availabilityH, B hubH, setField 0 bigGeometry parameters]

-- | A hub oracle policy of 27 bytes.
shortHubH :: ByteString
shortHubH = bs 27 0x11

withCloseR :: Data -> Tx -> Tx
withCloseR = withRedeemer (Minting availCs)

-- | The record's commitment and the node's hash of it both changed.
withCommitment :: Data -> Tx
withCommitment = closeTxFor

-- | The fee and the refund that goes with it.
withFee :: Integer -> Tx -> Tx
withFee f tx = onOutput 1 (const (refundOut (remaining - f + recordLovelace))) tx {fee = f}

-- | The spent terminal's datum, its value following the remaining lovelace.
withTerminal :: TxOutRef -> (Data -> Data) -> Data -> Tx -> Tx
withTerminal r f d = onInput r (const (terminalOut (f d)))

honestTerminal :: Data
honestTerminal = terminalDatum 1 false remaining false

closeTerminal :: (Data -> Data) -> Tx
closeTerminal f = withTerminal (ref 2) f honestTerminal closeTx

-- | The spent node's and the published node's datums.
withNodes :: Data -> Data -> Tx -> Tx
withNodes spent written = onInput (ref 1) (withDatum spent) . onOutput 0 (withDatum written)

spentNode, writtenNode :: Data
spentNode = nodeDatum oneTranche (challenged oneTranche) none
writtenNode = nodeDatum oneTranche (published oneTranche) none

-- | Changes the node payload (the @StateQueueNode@) of an element datum.
onNode :: (Data -> Data) -> Data -> Data
onNode f (Constr 0 [Constr 1 [node], link]) = Constr 0 [Constr 1 [f node], link]
onNode _ d = d

-- | Changes the fields of the @Node@ wrapper of an element datum.
onWrapper :: ([Data] -> [Data]) -> Data -> Data
onWrapper f (Constr 0 [Constr 1 fs, link]) = Constr 0 [Constr 1 (f fs), link]
onWrapper _ d = d

-- | The same element with its payload under @Root@ (constructor 0).
asRoot :: Data -> Data
asRoot (Constr 0 [Constr _ fs, link]) = Constr 0 [Constr 0 fs, link]
asRoot d = d

closeCases :: [Case]
closeCases =
  [ closeCase "CloseChallenge publishes the node" Accept closeTx
  , closeCase "CloseChallenge two tranches, refund first, hub among others" Accept closeTwo
  , closeCase "CloseChallenge of a detached terminal" Accept detachedTx
  , closeCase
      "CloseChallenge of a detached terminal with no hub reference"
      -- `hub_datum` is a `let` used only on the queued branch.
      Accept
      (withCloseR (setField 1 (I 5) detachedR) detachedTx {referenceInputs = []})
  , closeCase
      "CloseChallenge of a detached terminal with a timed-out tranche"
      Accept
      (withTerminal (ref 2) (setField 5 true) (terminalDatum 1 false remaining true) detachedTx)
  , closeCase "CloseChallenge fee at the maximum" Accept (withFee maxCloseFee closeTx)
  , -- The mint redeemer
    closeCase "CloseChallenge redeemer is a SettleTranche" Reject (withCloseR (Constr 1 [I 0, I 0, I 2, I 2, I 0, none]) closeTx)
  , closeCase "CloseChallenge redeemer is a TimeoutChallenge" Reject (withCloseR (Constr 3 [I 0, I 0, I 0, I 2, I 1, I 1, I 0, I 1]) closeTx)
  , closeCase
      "CloseChallenge redeemer under another policy, the availability one a SettleTranche"
      Reject
      ( withCloseR
          (Constr 1 [I 0, I 0, I 2, I 2, I 0, none])
          closeTx
            { mint = closeTx.mint <> [(otherCs, tok "x", -1)]
            , redeemers = (Minting otherCs, closeR 0 0 2 1 0 1) : closeTx.redeemers
            }
      )
  , closeCase "CloseChallenge with no availability redeemer" Reject closeTx {redeemers = [(p, d) | (p, d) <- closeTx.redeemers, p /= Minting availCs]}
  , -- Fee
    closeCase "CloseChallenge fee zero" Reject (withFee 0 closeTx)
  , closeCase "CloseChallenge fee over the maximum" Reject (withFee (maxCloseFee + 1) closeTx)
  , closeCase
      "CloseChallenge remaining lovelace equal to the fee"
      Reject
      (onOutput 1 (const (refundOut recordLovelace)) (closeTerminal (setField 8 (I closeFee))))
  , -- The record
    closeCase "CloseChallenge record and terminal indices alike" Reject (withCloseR (closeR 0 2 2 1 0 1) closeTx)
  , closeCase "CloseChallenge record index -1" Reject (withCloseR (closeR 0 (-1) 2 1 0 1) closeTx)
  , closeCase "CloseChallenge record at another script" (ProvenRedundant s6) (onInput (ref 0) (withAddress (scriptAddr otherH)) closeTx)
  , closeCase
      "CloseChallenge record at a staked availability address"
      (ProvenRedundant s6)
      (onInput (ref 0) (withAddress (Address (ScriptCredential (ScriptHash (toBuiltin availabilityH))) (Just (StakingHash (PubKeyCredential (PubKeyHash (toBuiltin walletKey))))))) closeTx)
  , closeCase "CloseChallenge record one lovelace over" (ProvenRedundant s6) (onInput (ref 0) (withValue (value (recordLovelace + 1) [(availCs, tok challengeName, 1)])) closeTx)
  , closeCase "CloseChallenge record without its token" Reject (onInput (ref 0) (withValue (adaValue recordLovelace)) closeTx)
  , closeCase "CloseChallenge record with a second token" Reject (onInput (ref 0) (withValue (value recordLovelace [(availCs, tok challengeName, 1), (otherCs, tok "x", 1)])) closeTx)
  , closeCase "CloseChallenge record datum by hash" Reject (onInput (ref 0) byHash closeTx)
  , closeCase
      "CloseChallenge record naming a challenge of 31 bytes"
      Reject
      ( onInput
          (ref 0)
          (const (TxOut availAddr (value recordLovelace [(availCs, tok (BS.drop 1 challengeName), 1)]) (inline (setField 1 (B (BS.drop 1 challengeName)) (recordDatum oneTranche))) Nothing))
          closeTx
      )
  , closeCase
      "CloseChallenge record naming another challenger, the refund to it"
      (ProvenRedundant s6)
      (onOutput 1 (withAddress (keyAddr otherH)) (onInput (ref 0) (withDatum (setField 2 (B otherH) (recordDatum oneTranche))) closeTx))
  , closeCase
      "CloseChallenge record and terminal naming another challenger, the refund to the first"
      Reject
      (onInput (ref 0) (withDatum (setField 2 (B otherH) (recordDatum oneTranche))) (closeTerminal (setField 7 (B otherH))))
  , closeCase
      "CloseChallenge record and terminal naming another challenger, the refund to it"
      Accept
      (onOutput 1 (withAddress (keyAddr otherH)) (onInput (ref 0) (withDatum (setField 2 (B otherH) (recordDatum oneTranche))) (closeTerminal (setField 7 (B otherH)))))
  , -- The commitment (S6: DACH challenge record is validated canonically at OpenChallenge and never mutated)
    closeCase "CloseChallenge commitment of version 2" (ProvenRedundant s6) (withCommitment (setField 0 (I 2) oneTranche))
  , closeCase "CloseChallenge commitment of another deployment" (ProvenRedundant s6) (closeTerminal (setField 0 (B otherH)) `withRecordAndNode` setField 1 (B otherH) oneTranche)
  , closeCase "CloseChallenge commitment header hash of 27 bytes" Reject (withCommitment (setField 2 (B (BS.drop 1 headerHash)) oneTranche))
  , closeCase "CloseChallenge commitment payload zero" (ProvenRedundant s6) (withCommitment (commitmentWith 0 []))
  , closeCaseWith bigParams "CloseChallenge commitment payload of 64 MiB" Accept (withCommitment (bigCommitment 67_108_864))
  , closeCaseWith bigParams "CloseChallenge commitment payload past 64 MiB" (ProvenRedundant s6) (withCommitment (bigCommitment 67_108_865))
  , closeCaseWith
      [B availabilityH, B shortHubH, parameters]
      "CloseChallenge detached, deployment identity of 27 bytes equal to the hub parameter"
      (ProvenRedundant "the identity equals the hub_oracle_policy_id parameter, and a parameter's width is trusted (docs/cross-validator-facts.md, Trusted parameters)")
      ( onInput (ref 0) (withDatum (recordDatum (setField 1 (B shortHubH) oneTranche))) $
          withTerminal (ref 2) (setField 0 (B shortHubH)) (terminalDatum 1 false remaining true) detachedTx
      )
  , closeCase "CloseChallenge commitment geometry other than the parameters'" (ProvenRedundant s6) (withCommitment (setField 4 (Constr 0 [I 4, I 16, I 5]) oneTranche))
  , closeCase "CloseChallenge commitment geometry with an extra field" (ProvenRedundant s6) (withCommitment (setField 4 (Constr 0 [I 4, I 16, I 4, I 0]) oneTranche))
  , closeCase "CloseChallenge commitment geometry of constructor 1" (ProvenRedundant s6) (withCommitment (setField 4 (Constr 1 [I 4, I 16, I 4]) oneTranche))
  , closeCase "CloseChallenge descriptor with the wrong index" (ProvenRedundant s6) (withCommitment (commitmentWith 10 [setField 0 (I 1) (descriptor 0 0 10)]))
  , closeCase "CloseChallenge descriptor with the wrong start" (ProvenRedundant s6) (withCommitment (commitmentWith 26 [descriptor 0 0 16, setField 1 (I 15) (descriptor 1 16 10)]))
  , closeCase "CloseChallenge descriptor shorter than a tranche" (ProvenRedundant s6) (withCommitment (commitmentWith 26 [descriptor 0 0 12, descriptor 1 12 14]))
  , closeCase "CloseChallenge descriptor with the wrong chunk count" (ProvenRedundant s6) (withCommitment (commitmentWith 10 [setField 3 (I 4) (descriptor 0 0 10)]))
  , closeCase "CloseChallenge descriptor chunk commitment of 31 bytes" (ProvenRedundant s6) (withCommitment (commitmentWith 10 [setField 4 (B (bs 31 1)) (descriptor 0 0 10)]))
  , closeCase "CloseChallenge descriptor terminal accumulator of 31 bytes" (ProvenRedundant s6) (withCommitment (commitmentWith 10 [setField 5 (B (bs 31 1)) (descriptor 0 0 10)]))
  , closeCase "CloseChallenge descriptors short of the payload" Reject (withCommitment (commitmentWith 26 [descriptor 0 0 16]))
  , closeCase "CloseChallenge descriptors past the payload" Reject (withCommitment (commitmentWith 10 [descriptor 0 0 10, descriptor 1 10 0]))
  , -- The terminal accumulator
    closeCase "CloseChallenge terminal at another script" (ProvenRedundant s6) (onInput (ref 2) (withAddress (scriptAddr otherH)) closeTx)
  , closeCase "CloseChallenge terminal with a reference script" (ProvenRedundant s6) (onInput (ref 2) withScript closeTx)
  , closeCase "CloseChallenge terminal one lovelace over its datum" (ProvenRedundant s6) (onInput (ref 2) (withValue (value (remaining + 1) [(availCs, tok terminalName, 1)])) closeTx)
  , closeCase "CloseChallenge terminal without its token" Reject (onInput (ref 2) (withValue (adaValue remaining)) closeTx)
  , closeCase "CloseChallenge terminal with another challenge's token" Reject (onInput (ref 2) (withValue (value remaining [(availCs, tok ("DACT" <> bs 28 0xc5), 1)])) closeTx)
  , closeCase "CloseChallenge terminal of another deployment" (ProvenRedundant s6) (closeTerminal (setField 0 (B otherH)))
  , closeCase "CloseChallenge terminal of another header" (ProvenRedundant s6) (closeTerminal (setField 1 (B (bs 28 0x5d))))
  , closeCase "CloseChallenge terminal of another challenge" (ProvenRedundant s6) (closeTerminal (setField 2 (B ("DACH" <> bs 28 0xc5))))
  , closeCase "CloseChallenge terminal with a tranche left" Reject (closeTerminal (setField 3 (I 0)))
  , closeCase "CloseChallenge terminal of another challenger" (ProvenRedundant s6) (closeTerminal (setField 7 (B otherH)))
  , closeCase "CloseChallenge terminal with a timed-out tranche" Reject (closeTerminal (setField 5 true))
  , closeCase "CloseChallenge terminal index past the end" Reject (withCloseR (closeR 0 0 3 1 0 1) closeTx)
  , -- The burn
    closeCase "CloseChallenge terminal token not burned" Reject closeTx {mint = [(availCs, tok challengeName, -1)]}
  , closeCase "CloseChallenge challenge token not burned" Reject closeTx {mint = [(availCs, tok terminalName, -1)]}
  , closeCase "CloseChallenge burns a third token of the policy" Reject closeTx {mint = closeTx.mint <> [(availCs, tok "DT", -1)]}
  , closeCase "CloseChallenge burns the terminal token twice" Reject closeTx {mint = [(availCs, tok challengeName, -1), (availCs, tok terminalName, -2)]}
  , closeCase "CloseChallenge mints the challenge token" Reject closeTx {mint = [(availCs, tok challengeName, 1), (availCs, tok terminalName, -1)]}
  , closeCase "CloseChallenge with a burn under another policy" Accept closeTx {mint = closeTx.mint <> [(otherCs, tok "x", -1)]}
  , -- Transaction shape
    closeCase "CloseChallenge with a fourth input" Reject closeTx {inputs = closeTx.inputs <> [walletIn (TxOutRef (txIdOf 0x60) 0)]}
  , closeCase "CloseChallenge with a third output" Reject closeTx {outputs = closeTx.outputs <> [walletOut]}
  , closeCase "CloseChallenge node index is the record's" Reject (withCloseR (closeR 0 0 2 0 0 1) closeTx)
  , closeCase "CloseChallenge node index is the terminal's" Reject (withCloseR (closeR 0 0 2 2 0 1) closeTx)
  , closeCase "CloseChallenge refund is the node output" Reject (withCloseR (closeR 0 0 2 1 0 0) closeTx)
  , closeCase "CloseChallenge detached with a third input" Reject detachedTx {inputs = detachedTx.inputs <> [walletIn (TxOutRef (txIdOf 0x60) 0)]}
  , closeCase "CloseChallenge detached with a second output" Reject detachedTx {outputs = detachedTx.outputs <> [walletOut]}
  , closeCase
      "CloseChallenge detached flag of constructor 2"
      Reject
      (withTerminal (ref 2) (setField 9 (Constr 2 [])) (terminalDatum 1 false remaining true) detachedTx)
  , -- The hub oracle
    closeCase "CloseChallenge hub reference without the hub token" Reject closeTx {referenceInputs = [TxInInfo hubRef (TxOut (scriptAddr hubH) (adaValue 2_000_000) (inline hubDatum) Nothing)]}
  , closeCase "CloseChallenge hub token at another script" Reject closeTx {referenceInputs = [TxInInfo hubRef (TxOut (scriptAddr otherH) (value 2_000_000 [(hubCs, tok "MIDGARD_HUB_ORACLE", 1)]) (inline hubDatum) Nothing)]}
  , closeCase "CloseChallenge hub reference with a second token" Reject closeTx {referenceInputs = [TxInInfo hubRef (TxOut (scriptAddr hubH) (value 2_000_000 [(hubCs, tok "MIDGARD_HUB_ORACLE", 1), (otherCs, tok "x", 1)]) (inline hubDatum) Nothing)]}
  , closeCase "CloseChallenge hub index past the end" Reject (withCloseR (closeR 1 0 2 1 0 1) closeTx)
  , closeCase "CloseChallenge hub index -1" Reject (withCloseR (closeR (-1) 0 2 1 0 1) closeTx)
  , closeCase "CloseChallenge hub naming another state queue" Reject closeTx {referenceInputs = [hubRefIn (setField 4 (B otherH) hubDatum)]}
  , -- The node
    closeCase "CloseChallenge node not challenged" Reject (withNodes (nodeDatum oneTranche none none) writtenNode closeTx)
  , closeCase "CloseChallenge node challenged by another challenge" Reject (withNodes (nodeDatum oneTranche (some (Constr 0 [B ("DACH" <> bs 28 0xc5)])) none) writtenNode closeTx)
  , closeCase "CloseChallenge node already published" Reject (withNodes writtenNode writtenNode closeTx)
  , closeCase "CloseChallenge node of another commitment" Reject (withNodes (nodeDatum twoTranches (challenged oneTranche) none) (nodeDatum twoTranches (published oneTranche) none) closeTx)
  , closeCase "CloseChallenge node is the root" Reject (withNodes (asRoot spentNode) writtenNode closeTx)
  , closeCase "CloseChallenge node token of another header" Reject (onOutput 0 (withValue (value 3_000_000 [(sqCs, tok ("MBLC" <> bs 28 0x5d), 1)])) (onInput (ref 1) (withValue (value 3_000_000 [(sqCs, tok ("MBLC" <> bs 28 0x5d), 1)])) closeTx))
  , closeCase "CloseChallenge node input with a second token" Reject (onInput (ref 1) (withValue (value 3_000_000 [(sqCs, tok nodeName, 1), (otherCs, tok "x", 1)])) closeTx)
  , closeCase "CloseChallenge published node leaves the queue's address" Reject (onOutput 0 (withAddress (scriptAddr otherH)) closeTx)
  , closeCase "CloseChallenge published node with a reference script" Reject (onOutput 0 withScript closeTx)
  , closeCase "CloseChallenge published node without its token" Reject (onOutput 0 (withValue (adaValue 3_000_000)) closeTx)
  , closeCase "CloseChallenge published node with a second token" Reject (onOutput 0 (withValue (value 3_000_000 [(sqCs, tok nodeName, 1), (sqCs, tok "MBLCzz", 1)])) closeTx)
  , closeCase "CloseChallenge published node with more lovelace" Accept (onOutput 0 (withValue (value 4_000_000 [(sqCs, tok nodeName, 1)])) closeTx)
  , closeCase "CloseChallenge published node datum by hash" Reject (onOutput 0 byHash closeTx)
  , closeCase "CloseChallenge node left challenged" Reject (withNodes spentNode spentNode closeTx)
  , closeCase "CloseChallenge node published under another commitment" Reject (withNodes spentNode (nodeDatum oneTranche (published twoTranches) none) closeTx)
  , closeCase "CloseChallenge node published with a status carrying a field" Reject (withNodes spentNode (onNode (setField 3 (some (Constr 1 [B (publishedCommitment oneTranche), I 0]))) writtenNode) closeTx)
  , closeCase "CloseChallenge published node with another header" Reject (withNodes spentNode (onNode (setField 0 (Constr 0 [I 1])) writtenNode) closeTx)
  , closeCase "CloseChallenge published node with another commit time" Reject (withNodes spentNode (onNode (setField 1 (I 501)) writtenNode) closeTx)
  , closeCase "CloseChallenge published node with another commitment hash" Reject (withNodes spentNode (onNode (setField 2 (B (bs 32 1))) writtenNode) closeTx)
  , closeCase "CloseChallenge published node marked fraudulent" Reject (withNodes spentNode (onNode (setField 4 (some (B (bs 32 1)))) writtenNode) closeTx)
  , closeCase "CloseChallenge fraud marker kept" Accept (withNodes (onNode (setField 4 (some (B (bs 32 1)))) spentNode) (onNode (setField 4 (some (B (bs 32 1)))) writtenNode) closeTx)
  , closeCase "CloseChallenge fraud marker changed" Reject (withNodes (onNode (setField 4 (some (B (bs 32 1)))) spentNode) (onNode (setField 4 (some (B (bs 32 2)))) writtenNode) closeTx)
  , closeCase "CloseChallenge published node relinked" Reject (withNodes spentNode (setField 1 (some (B (bs 28 1))) writtenNode) closeTx)
  , closeCase "CloseChallenge published node unlinked" Reject (withNodes (setField 1 (some (B (bs 28 1))) spentNode) writtenNode closeTx)
  , closeCase "CloseChallenge published node with a sixth field" Reject (withNodes spentNode (onNode extraField writtenNode) closeTx)
  , closeCase "CloseChallenge published element with a third field" Reject (withNodes spentNode (extraField writtenNode) closeTx)
  , closeCase "CloseChallenge published element as the root" Reject (withNodes spentNode (asRoot writtenNode) closeTx)
  , closeCase "CloseChallenge published element of constructor 1" Reject (withNodes spentNode (retag 1 writtenNode) closeTx)
  , closeCase "CloseChallenge published Node wrapper with a second field" Reject (withNodes spentNode (onWrapper (<> [I 7]) writtenNode) closeTx)
  , closeCase
      "CloseChallenge published status option with a second field"
      Reject
      (withNodes spentNode (onNode (setField 3 (Constr 0 [Constr 1 [B (publishedCommitment oneTranche)], I 7])) writtenNode) closeTx)
  , closeCase "CloseChallenge published node of constructor 1" Reject (withNodes spentNode (onNode (retag 1) writtenNode) closeTx)
  , closeCase "CloseChallenge node output index past the end" Reject (withCloseR (closeR 0 0 2 1 2 1) closeTx)
  , closeCase "CloseChallenge node input index -1" Reject (withCloseR (closeR 0 0 2 (-1) 0 1) closeTx)
  , -- The refund
    closeCase "CloseChallenge refund one lovelace short" Reject (onOutput 1 (const (refundOut (remaining - closeFee + recordLovelace - 1))) closeTx)
  , closeCase "CloseChallenge refund to another key" Reject (onOutput 1 (withAddress wallet) closeTx)
  , closeCase "CloseChallenge refund to a staked address" Reject (onOutput 1 (withAddress (Address (PubKeyCredential (PubKeyHash (toBuiltin challengerKey))) (Just (StakingHash (PubKeyCredential (PubKeyHash (toBuiltin walletKey))))))) closeTx)
  , closeCase "CloseChallenge refund with a datum" Reject (onOutput 1 (withDatum (I 0)) closeTx)
  , closeCase "CloseChallenge refund with a reference script" Reject (onOutput 1 withScript closeTx)
  , closeCase "CloseChallenge refund with a token" Reject (onOutput 1 (withValue (value (remaining - closeFee + recordLovelace) [(otherCs, tok "x", 1)])) closeTx)
  , closeCase "CloseChallenge refund index past the end" Reject (withCloseR (closeR 0 0 2 1 0 2) closeTx)
  , closeCase "CloseChallenge terminal index -1" Reject (withCloseR (closeR 0 0 (-1) 1 0 1) closeTx)
  , closeCase "CloseChallenge record index past the end" Reject (withCloseR (closeR 0 3 2 1 0 1) closeTx)
  , closeCase "CloseChallenge node output index -1" Reject (withCloseR (closeR 0 0 2 1 (-1) 1) closeTx)
  , closeCase "CloseChallenge detached refund index -1" Reject (withCloseR (setField 6 (I (-1)) detachedR) detachedTx)
  , -- Shape
    closeCase
      "CloseChallenge yield redeemer with a field"
      (ShapeOnly "the yield redeemer is read by nothing: this yield reads the availability mint redeemer, and no other script reads a rewarding redeemer")
      (withRedeemer (Rewarding yieldCred) (Constr 0 [I 7]) closeTx)
  , closeCase
      "CloseChallenge yield redeemer of constructor 1"
      (ShapeOnly "the yield redeemer is read by nothing: this yield reads the availability mint redeemer, and no other script reads a rewarding redeemer")
      (withRedeemer (Rewarding yieldCred) (Constr 1 []) closeTx)
  , closeCase
      "CloseChallenge with an extra field"
      (ShapeOnly "the yield reads the constructor and fields 1 to 6 and checks what they name; the availability policy and the state queue read fields 0 and 2 to 5; a trailing field is read by nothing")
      (withCloseR (extraField (closeR 0 0 2 1 0 1)) closeTx)
  , closeCase
      "CloseChallenge detached, state-queue indices of the wrong kind"
      (ShapeOnly "with a detached terminal no node is spent or written, and the state-queue indices are read by nothing")
      (withCloseR (setField 4 (B "x") (setField 5 (B "y") detachedR)) detachedTx)
  , closeCase
      "CloseChallenge record with an extra field"
      (ShapeOnly "the record's commitment, challenge and challenger are read and checked; a sixth field is read by nothing and the record is burned")
      (onInput (ref 0) (withDatum (extraField (recordDatum oneTranche))) closeTx)
  , closeCase
      "CloseChallenge record opening time of the wrong kind"
      (ShapeOnly "the close reads no time of the record; the record is burned")
      (onInput (ref 0) (withDatum (setField 3 (B "x") (recordDatum oneTranche))) closeTx)
  , closeCase
      "CloseChallenge record of constructor 1"
      (ShapeOnly "the record's constructor is not read; its fields are read and checked and the record is burned")
      (onInput (ref 0) (withDatum (retag 1 (recordDatum oneTranche))) closeTx)
  , closeCase
      "CloseChallenge terminal with an extra field"
      (ShapeOnly "the terminal's fields up to the detached flag are read by position; an eleventh field is read by nothing and the terminal is burned")
      (closeTerminal extraField)
  , closeCase
      "CloseChallenge terminal folded accumulator of the wrong kind"
      (ShapeOnly "the close reads neither the folded accumulator nor the deadline of the terminal; the terminal is burned")
      (closeTerminal (setField 4 (I 0) . setField 6 (B "x")))
  , closeCase
      "CloseChallenge terminal detached flag False with a field"
      (ShapeOnly "the flag's constructor is read and selects the branch; its field is read by nothing and the terminal is burned")
      (closeTerminal (setField 9 (Constr 0 [I 0])))
  , closeCase
      "CloseChallenge hub datum with an extra field"
      (ShapeOnly "the hub oracle UTxO is authenticated by its token and its field 4, the state-queue policy, is read and used; a trailing field changes no field read")
      closeTx {referenceInputs = [hubRefIn (extraField hubDatum)]}
  , closeCase
      "CloseChallenge spent node with a sixth field"
      (ShapeOnly "the spent node's five fields are read and the written node is exactly five fields equal to them but the status; a sixth spent field reaches no output")
      (withNodes (onNode extraField spentNode) writtenNode closeTx)
  , closeCase
      "CloseChallenge queued, descriptor with a seventh field"
      (ShapeOnly "every field of the descriptor is read and checked; the commitment is hashed as stored and the hash is checked against the node's da_commitment, which the open wrote from the same bytes, so the Published hash commits to the attested commitment")
      (withCommitment (commitmentWith 10 [extraField (descriptor 0 0 10)]))
  , closeCase
      "CloseChallenge detached, descriptor with a seventh field"
      (ShapeOnly "every field of the descriptor is read and checked; with a detached terminal the commitment is hashed into nothing, and the seventh field is read by nothing")
      ( withCloseR detachedR $
          onInput (ref 0) (withDatum (recordDatum (commitmentWith 10 [extraField (descriptor 0 0 10)]))) detachedTx
      )
  ]

s6 :: String
s6 = "S6: DACH/DACT/DT availability-challenge tokens are minted once by OpenChallenge with canonical metadata, script address, no reference script, and exact lovelace preserved across transitions (docs/cross-validator-facts.md)"

-- | A close for the commitment whose terminal is also changed.
withRecordAndNode :: Tx -> Data -> Tx
withRecordAndNode tx c =
  onInput (ref 0) (const (recordOut c)) $
    withNodes (nodeDatum c (challenged c) none) (nodeDatum c (published c) none) tx

purposeCases :: [Case]
purposeCases =
  [ Case {name = "minting purpose", params = closeParams, scriptContext = mintingContext closeTx availCs, expect = Reject}
  , Case {name = "spending purpose", params = closeParams, scriptContext = spendingContext closeTx (ref 0), expect = Reject}
  , Case
      { name = "certifying purpose"
      , params = closeParams
      , scriptContext =
          let cert = TxCertRegStaking yieldCred Nothing
           in certifyingContext (closeTx {certs = [cert], redeemers = (Certifying 0 cert, yieldR) : closeTx.redeemers}) 0
      , expect = Reject
      }
  ]
