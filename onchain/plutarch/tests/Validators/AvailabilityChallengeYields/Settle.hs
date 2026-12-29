module Validators.AvailabilityChallengeYields.Settle (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (elemIndex, sort)
import Data.Maybe (fromMaybe, maybeToList)
import PlutusLedgerApi.V1.Value (flattenValue)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx
import Validators.AvailabilityChallengeYields.Open (
  Desc (..),
  availAddr,
  availCs,
  availabilityH,
  blake,
  bs,
  byHash,
  canonical,
  challengeName,
  challengerKey,
  closedRange,
  commitmentData,
  defaultP,
  descData,
  extraField,
  false,
  hashData,
  headerHash,
  hubH,
  none,
  onDatum,
  onField,
  onInput,
  onOutput,
  otherCs,
  otherH,
  paramsData,
  retag,
  scriptAddr,
  setField,
  some,
  stakedAvail,
  startAcc,
  tok,
  trancheName,
  terminalName,
  true,
  txIdOf,
  walletIn,
  walletKey,
  walletOut,
  withAddress,
  withScript,
  withValue,
  yieldCredential,
 )

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "availability_challenge_yields.settle"
    [ differentialPort ledger "availability_challenge_yields.settle.withdraw" settleCases
    , differentialPort ledger "availability_challenge_yields.settle.else" purposeCases
    ]

-- * The challenge

-- | The commitment of the open tests' default: two tranches, of 8 and 2 bytes.
descs :: [Desc]
descs = canonical defaultP 10

commitment :: Data
commitment = commitmentData defaultP 10 descs

deadline :: Integer
deadline = 900_000

recordDatum :: Data
recordDatum = Constr 0 [commitment, B challengeName, B challengerKey, I 20_000, I deadline]

recordRef :: TxOutRef
recordRef = TxOutRef (txIdOf 0x60) 0

recordUtxo :: Data -> TxOut
recordUtxo d = TxOut availAddr (value 27_000_000 [(availCs, tok challengeName, 1)]) (inline d) Nothing

inline :: Data -> OutputDatum
inline d = OutputDatum (Datum (dataToBuiltinData d))

-- * SettleTranche transactions

data Settle = Settle
  { sNext :: Integer
  -- ^ The terminal's next tranche index, the tranche settled.
  , sThread :: Data
  , sCarrier :: Maybe (Integer, Data)
  -- ^ The carrier's output index in the thread's transaction, and its publication.
  , sTimed, sDetached :: Data
  -- ^ The spent terminal's flags.
  , sStatus :: Data
  -- ^ The terminal status the settlement folds.
  , sTimedOut :: Bool
  , sRange :: POSIXTimeRange
  }

desc :: Integer -> Desc
desc i = descs !! fromInteger i

threadTx :: TxId
threadTx = txIdOf 0x41

threadRef, terminalRef :: TxOutRef
threadRef = TxOutRef threadTx 0
terminalRef = TxOutRef (txIdOf 0x34) 0

carrierRef :: Integer -> TxOutRef
carrierRef = TxOutRef threadTx

folded :: ByteString
folded = bs 32 0x0f

remaining, threadLovelace, carrierLovelace, settleFee :: Integer
remaining = 1_200_000
threadLovelace = 2_000_000
carrierLovelace = 1_500_000
settleFee = 200_000

publication :: Desc -> Integer -> Integer -> ByteString -> Data
publication d offset len next =
  Constr
    0
    [ B hubH
    , B headerHash
    , B challengeName
    , I (dsIndex d)
    , I 1
    , I offset
    , I len
    , B (blake "abcd")
    , List []
    , List []
    , B (bs 32 0xe2)
    , B next
    , B "abcd"
    ]

receiptOf :: Desc -> Integer -> Data
receiptOf d carrierIndex = Constr 1 [B hubH, B headerHash, B challengeName, descData d, B (dsTerminal d), I carrierIndex, B challengerKey]

activeOf :: Desc -> Integer -> ByteString -> Data -> Data
activeOf d offset acc latest = Constr 0 [B hubH, B headerHash, B challengeName, descData d, I offset, B acc, latest, I deadline, B challengerKey]

-- | A published tranche: its receipt and terminal carrier, a four-byte chunk
-- ending the tranche.
published :: Integer -> Settle
published i =
  let d = desc i
   in Settle
        { sNext = i
        , sThread = receiptOf d 1
        , sCarrier = Just (1, publication d (dsStart d + dsLength d - 1) 1 (dsTerminal d))
        , sTimed = false
        , sDetached = false
        , sStatus = Constr 0 [B (dsTerminal d)]
        , sTimedOut = False
        , sRange = closedRange 0 1_000
        }

-- | A tranche nobody published, at the deadline.
unpublished :: Integer -> Settle
unpublished i =
  let d = desc i
   in Settle
        { sNext = i
        , sThread = activeOf d (dsStart d) (startAcc d) none
        , sCarrier = Nothing
        , sTimed = false
        , sDetached = false
        , sStatus = Constr 1 [I (dsStart d), B (startAcc d)]
        , sTimedOut = True
        , sRange = closedRange deadline (deadline + 1_000)
        }

-- | A tranche published in part, past the deadline: one chunk of four bytes,
-- its carrier the thread's latest.
partial :: Settle
partial =
  let d = desc 0
      acc = bs 32 0x33
   in Settle
        { sNext = 0
        , sThread = activeOf d 4 acc (some (I 1))
        , sCarrier = Just (1, publication d 0 4 acc)
        , sTimed = false
        , sDetached = false
        , sStatus = Constr 1 [I 4, B acc]
        , sTimedOut = True
        , sRange = closedRange (deadline + 5) (deadline + 1_000)
        }

terminalIn :: Settle -> Data
terminalIn s = Constr 0 [B hubH, B headerHash, B challengeName, I (sNext s), B folded, sTimed s, I deadline, B challengerKey, I remaining, sDetached s]

outLovelace :: Settle -> Integer
outLovelace s = remaining + threadLovelace + maybe 0 (const carrierLovelace) (sCarrier s) - settleFee

terminalOut :: Settle -> Data
terminalOut s =
  Constr
    0
    [ B hubH
    , B headerHash
    , B challengeName
    , I (sNext s + 1)
    , B (hashData "MidgardDaAvailabilityTerminalStepV1" (Constr 0 [I 1, B folded, I (sNext s), sStatus s]))
    , if sTimedOut s || sTimed s == true then true else false
    , I deadline
    , B challengerKey
    , I (outLovelace s)
    , sDetached s
    ]

terminalValue :: Integer -> Value
terminalValue l = value l [(availCs, tok terminalName, 1)]

settleCred :: Credential
settleCred = yieldCredential (bs 28 0xb1)

-- | The ledger position of an input.
positionOf :: TxOutRef -> [TxInInfo] -> Integer
positionOf ref ins = toInteger (fromMaybe (error "positionOf: no such input") (elemIndex ref (sort (txInInfoOutRef <$> ins))))

settleR :: Integer -> Integer -> Integer -> Integer -> Data -> Data
settleR record terminal output tranche carrier = Constr 1 [I 0, I record, I terminal, I output, I tranche, carrier]

-- | The redeemer naming the inputs where the ledger places them.
honestR :: Settle -> [TxInInfo] -> Data
honestR s ins =
  settleR 0 (positionOf terminalRef ins) 0 (positionOf threadRef ins) (maybe none (\(i, _) -> some (I (positionOf (carrierRef i) ins))) (sCarrier s))

settleInputs :: Settle -> [TxInInfo]
settleInputs s =
  [ TxInInfo terminalRef (TxOut availAddr (terminalValue remaining) (inline (terminalIn s)) Nothing)
  , TxInInfo threadRef (TxOut availAddr (value threadLovelace [(availCs, tok (trancheName (sNext s)), 1)]) (inline (sThread s)) Nothing)
  ]
    <> [TxInInfo (carrierRef i) (TxOut availAddr (adaValue carrierLovelace) (inline p) Nothing) | (i, p) <- maybeToList (sCarrier s)]

settleTx :: Settle -> Tx
settleTx s =
  let ins = settleInputs s
   in emptyTx
        { inputs = ins
        , referenceInputs = [TxInInfo recordRef (recordUtxo recordDatum)]
        , outputs = [TxOut availAddr (terminalValue (outLovelace s)) (inline (terminalOut s)) Nothing]
        , fee = settleFee
        , mint = [(availCs, tok (trancheName (sNext s)), -1)]
        , withdrawals = [(settleCred, 0)]
        , validRange = sRange s
        , redeemers =
            [(Spending (txInInfoOutRef i), Constr 2 [I (toInteger (length ins))]) | i <- ins]
              <> [(Minting availCs, honestR s ins), (Rewarding settleCred, Constr 0 [])]
        }

yieldParams :: [Data]
yieldParams = [B availabilityH, B hubH, paramsData defaultP]

settleCaseTx :: String -> Expect -> Settle -> (Tx -> Tx) -> Case
settleCaseTx label verdict s f =
  Case {name = label, params = yieldParams, scriptContext = rewardingContext (f (settleTx s)) settleCred, expect = verdict}

settleCase :: String -> Expect -> Settle -> Case
settleCase label verdict s = settleCaseTx label verdict s id

withMintRedeemer :: Data -> Tx -> Tx
withMintRedeemer r tx = tx {redeemers = [(p, if p == Minting availCs then r else d) | (p, d) <- tx.redeemers]}

-- | The SettleTranche redeemer changed.
onRedeemer :: (Data -> Data) -> Tx -> Tx
onRedeemer f tx = tx {redeemers = [(p, if p == Minting availCs then f d else d) | (p, d) <- tx.redeemers]}

withRecord :: Data -> Tx -> Tx
withRecord d tx = tx {referenceInputs = [TxInInfo recordRef (recordUtxo d)]}

-- | The record with its commitment changed.
withCommitment :: (Data -> Data) -> Tx -> Tx
withCommitment f = withRecord (onField 0 f recordDatum)

onTerminalIn :: (Data -> Data) -> Tx -> Tx
onTerminalIn f = onInput terminalRef (onDatum f)

onThread :: (Data -> Data) -> Tx -> Tx
onThread f = onInput threadRef (onDatum f)

onCarrier :: (TxOut -> TxOut) -> Tx -> Tx
onCarrier = onInput (carrierRef 1)

onPublication :: (Data -> Data) -> Tx -> Tx
onPublication f = onCarrier (onDatum f)

onWritten :: (Data -> Data) -> Tx -> Tx
onWritten f = onOutput 0 (onDatum f)

-- | The spent terminal's flags and the written ones set together.
flagged :: Data -> Data -> Settle -> Settle
flagged timed detached s = s {sTimed = timed, sDetached = detached}

{- | Every occurrence of the given bytes replaced, in the datums and the token
names of the inputs, reference inputs, outputs and mint.
-}
replaced :: [(ByteString, ByteString)] -> Tx -> Tx
replaced table tx =
  tx
    { inputs = inInfo <$> tx.inputs
    , referenceInputs = inInfo <$> tx.referenceInputs
    , outputs = out <$> tx.outputs
    , mint = [(c, name t, q) | (c, t, q) <- tx.mint]
    }
  where
    swap b = fromMaybe b (lookup b table)
    name (TokenName t) = TokenName (toBuiltin (swap (fromBuiltin t)))
    datum = \case
      B b -> B (swap b)
      Constr i fs -> Constr i (datum <$> fs)
      List xs -> List (datum <$> xs)
      Map kvs -> Map [(datum k, datum v) | (k, v) <- kvs]
      d -> d
    inInfo i = i {txInInfoResolved = out (txInInfoResolved i)}
    out o =
      o
        { txOutDatum = case txOutDatum o of
            OutputDatum (Datum d) -> inline (datum (builtinDataToData d))
            other -> other
        , txOutValue =
            let flat = flattenValue (txOutValue o)
             in value (sum [q | (c, _, q) <- flat, c == adaSymbol]) [(c, name t, q) | (c, t, q) <- flat, c /= adaSymbol]
        }

-- | The challenge renamed to a 31-byte name, everywhere it appears.
shortName :: Tx -> Tx
shortName =
  let n = BS.take 31 challengeName
   in replaced
        ( [(challengeName, n), (terminalName, "DACT" <> BS.drop 4 n)]
            <> [(trancheName i, "DT" <> BS.drop 4 n <> BS.pack [fromIntegral i, 0]) | i <- [0, 1]]
        )

-- | A second input of the thread's transaction, spent too.
strayRef :: TxOutRef
strayRef = TxOutRef (txIdOf 0xf0) 0

settleCases :: [Case]
settleCases =
  [ settleCase "SettleTranche published first tranche" Accept (published 0)
  , settleCase "SettleTranche published last tranche, already timed out and detached" Accept (flagged true true (published 1))
  , settleCase "SettleTranche unpublished tranche at the deadline" Accept (unpublished 0)
  , settleCase "SettleTranche unpublished last tranche, already timed out" Accept (flagged true false (unpublished 1))
  , settleCase "SettleTranche partly published tranche with its latest carrier" Accept partial
  , settleCaseTx
      "SettleTranche unpublished tranche, range to infinity"
      Accept
      (unpublished 0)
      (\tx -> tx {validRange = Interval (LowerBound (Finite (POSIXTime deadline)) True) (UpperBound PosInf True)})
  , settleCaseTx
      "SettleTranche published, the record among other references"
      Accept
      (published 0)
      ( \tx ->
          onRedeemer
            (setField 1 (I 1))
            tx {referenceInputs = [walletIn (TxOutRef (txIdOf 0x20) 0), TxInInfo recordRef (recordUtxo recordDatum), walletIn (TxOutRef (txIdOf 0xf1) 0)]}
      )
  , settleCaseTx
      "SettleTranche fee at the maximum"
      Accept
      (published 0)
      (\tx -> onOutput 0 (withValue (terminalValue (outLovelace (published 0) + settleFee - 300_000))) (onWritten (setField 8 (I (outLovelace (published 0) + settleFee - 300_000))) tx {fee = 300_000}))
  , -- The redeemer.
    settleCaseTx
      "SettleTranche mint redeemer is OpenChallenge, SettleTranche under another policy"
      Reject
      (published 0)
      ( \tx ->
          withMintRedeemer
            (Constr 0 [I 0, I 0, I 0, I 0, I 0, I 0, I 0, I 0, B challengerKey])
            -- The other policy's token goes to no output: with one output
            -- allowed, an output for it would refuse the case on its own.
            tx
              { mint = tx.mint <> [(otherCs, tok "x", 1)]
              , redeemers = tx.redeemers <> [(Minting otherCs, honestR (published 0) (settleInputs (published 0)))]
              }
      )
  , -- The record.
    settleCaseTx "SettleTranche record index -1" Reject (published 0) (onRedeemer (setField 1 (I (-1))))
  , settleCaseTx "SettleTranche record index past the end" Reject (published 0) (onRedeemer (setField 1 (I 1)))
  , settleCaseTx
      "SettleTranche record at another script"
      (ProvenRedundant s6)
      (published 0)
      (\tx -> tx {referenceInputs = [TxInInfo recordRef ((recordUtxo recordDatum) {txOutAddress = scriptAddr otherH})]})
  , settleCaseTx
      "SettleTranche record with a stake credential"
      (ProvenRedundant s6)
      (published 0)
      (\tx -> tx {referenceInputs = [TxInInfo recordRef ((recordUtxo recordDatum) {txOutAddress = stakedAvail})]})
  , settleCaseTx
      "SettleTranche record without the challenge token"
      Reject
      (published 0)
      (\tx -> tx {referenceInputs = [TxInInfo recordRef (TxOut availAddr (adaValue 27_000_000) (inline recordDatum) Nothing)]})
  , settleCaseTx
      "SettleTranche record holds another challenge's token"
      Reject
      (published 0)
      (\tx -> tx {referenceInputs = [TxInInfo recordRef (TxOut availAddr (value 27_000_000 [(availCs, tok ("DACH" <> bs 28 0xc5), 1)]) (inline recordDatum) Nothing)]})
  , settleCaseTx
      "SettleTranche record one lovelace over"
      (ProvenRedundant s6)
      (published 0)
      (\tx -> tx {referenceInputs = [TxInInfo recordRef (TxOut availAddr (value 27_000_001 [(availCs, tok challengeName, 1)]) (inline recordDatum) Nothing)]})
  , settleCaseTx
      "SettleTranche record with an extra token"
      Reject
      (published 0)
      (\tx -> tx {referenceInputs = [TxInInfo recordRef (TxOut availAddr (value 27_000_000 [(availCs, tok challengeName, 1), (otherCs, tok "x", 1)]) (inline recordDatum) Nothing)]})
  , settleCaseTx "SettleTranche record of another challenger" (ProvenRedundant s6) (published 0) (withRecord (setField 2 (B walletKey) recordDatum))
  , settleCaseTx "SettleTranche record with another deadline" (ProvenRedundant s6) (published 0) (withRecord (setField 4 (I (deadline + 1)) recordDatum))
  , -- The commitment (S6: DACH challenge record is validated canonically at OpenChallenge and never mutated).
    settleCaseTx "SettleTranche commitment version 2" (ProvenRedundant s6) (published 0) (withCommitment (setField 0 (I 2)))
  , settleCaseTx "SettleTranche commitment of another deployment" (ProvenRedundant s6) (published 0) (withCommitment (setField 1 (B otherH)))
  , settleCaseTx "SettleTranche commitment payload above 64 MiB" (ProvenRedundant s6) (published 0) (withCommitment (setField 3 (I (64 * 1024 * 1024 + 1))))
  , settleCaseTx "SettleTranche commitment geometry of another tranche count" (ProvenRedundant s6) (published 0) (withCommitment (setField 4 (Constr 0 [I 4, I 8, I 17])))
  , settleCaseTx
      "SettleTranche commitment's other descriptor not canonical"
      (ProvenRedundant s6)
      (published 0)
      (withCommitment (setField 5 (List [descData (desc 0), setField 3 (I 2) (descData (desc 1))])))
  , settleCaseTx
      "SettleTranche commitment's descriptors short of the payload"
      (ProvenRedundant s6)
      (published 0)
      (withCommitment (setField 5 (List [descData (desc 0)])))
  , -- The terminal accumulator input.
    settleCaseTx "SettleTranche terminal at another script" (ProvenRedundant s6) (published 0) (onInput terminalRef (withAddress (scriptAddr otherH)))
  , settleCaseTx "SettleTranche terminal with a stake credential" (ProvenRedundant s6) (published 0) (onInput terminalRef (withAddress stakedAvail))
  , settleCaseTx "SettleTranche terminal with a reference script" (ProvenRedundant s6) (published 0) (onInput terminalRef withScript)
  , settleCaseTx "SettleTranche terminal one lovelace over its remaining" (ProvenRedundant s6) (published 0) (onInput terminalRef (withValue (terminalValue (remaining + 1))))
  , settleCaseTx "SettleTranche terminal without its token" Reject (published 0) (onInput terminalRef (withValue (adaValue remaining)))
  , settleCaseTx
      "SettleTranche terminal with an extra token"
      Reject
      (published 0)
      (onInput terminalRef (withValue (value remaining [(availCs, tok terminalName, 1), (otherCs, tok "x", 1)])))
  , settleCaseTx "SettleTranche terminal of another deployment" Reject (published 0) (onTerminalIn (setField 0 (B otherH)))
  , settleCaseTx "SettleTranche terminal of another header" Reject (published 0) (onTerminalIn (setField 1 (B (bs 28 0x5d))))
  , settleCaseTx "SettleTranche terminal of another challenge" (ProvenRedundant s6) (published 0) (onTerminalIn (setField 2 (B ("DACH" <> bs 28 0xc5))))
  , settleCaseTx "SettleTranche terminal with another deadline" Reject (published 0) (onTerminalIn (setField 6 (I (deadline + 1))))
  , settleCaseTx "SettleTranche terminal with another challenger" Reject (published 0) (onTerminalIn (setField 7 (B walletKey)))
  , settleCaseTx "SettleTranche terminal folded accumulator of 31 bytes" Reject (published 0) (onTerminalIn (setField 4 (B (bs 31 0x0f))))
  , settleCaseTx "SettleTranche terminal past the last tranche" Reject (published 1) (onTerminalIn (setField 3 (I 2)))
  , settleCaseTx "SettleTranche terminal at tranche -1" Reject (published 0) (onTerminalIn (setField 3 (I (-1))))
  , settleCaseTx "SettleTranche terminal timed-out flag of constructor 2" Reject (published 0) (onTerminalIn (setField 5 (Constr 2 [])))
  , settleCaseTx "SettleTranche terminal detached flag of constructor 2" Reject (published 0) (onTerminalIn (setField 9 (Constr 2 [])))
  , -- The tranche input.
    settleCaseTx "SettleTranche thread at another script" (ProvenRedundant s6) (published 0) (onInput threadRef (withAddress (scriptAddr otherH)))
  , settleCaseTx "SettleTranche thread with a reference script" (ProvenRedundant s6) (published 0) (onInput threadRef withScript)
  , settleCaseTx
      "SettleTranche thread holds the next tranche's token"
      Reject
      (published 0)
      (onInput threadRef (withValue (value threadLovelace [(availCs, tok (trancheName 1), 1)])))
  , settleCaseTx
      "SettleTranche thread with an extra token"
      Reject
      (published 0)
      (onInput threadRef (withValue (value threadLovelace [(availCs, tok (trancheName 0), 1), (otherCs, tok "x", 1)])))
  , settleCaseTx "SettleTranche thread of another deployment" (ProvenRedundant s6) (published 0) (onThread (setField 0 (B otherH)))
  , settleCaseTx "SettleTranche thread of another header" (ProvenRedundant s6) (published 0) (onThread (setField 1 (B (bs 28 0x5d))))
  , settleCaseTx "SettleTranche thread of another challenge" (ProvenRedundant s6) (published 0) (onThread (setField 2 (B ("DACH" <> bs 28 0xc5))))
  , settleCaseTx "SettleTranche thread with another descriptor" (ProvenRedundant s6) (published 0) (onThread (onField 3 (setField 4 (B (bs 32 1)))))
  , settleCaseTx "SettleTranche thread with another challenger" (ProvenRedundant s6) (published 0) (onThread (setField 6 (B walletKey)))
  , settleCaseTx "SettleTranche thread of constructor 2" Reject (published 0) (onThread (retag 2))
  , -- A receipt and its carrier.
    settleCaseTx "SettleTranche receipt without a carrier" Reject (published 0) (\tx -> onRedeemer (setField 5 none) tx {inputs = take 2 tx.inputs, redeemers = [r | r@(p, _) <- tx.redeemers, p /= Spending (carrierRef 1)]})
  , settleCaseTx
      "SettleTranche receipt of another terminal accumulator"
      Reject
      (published 0)
      (onThread (setField 4 (B (bs 32 1))) . onPublication (setField 11 (B (bs 32 1))))
  , settleCaseTx "SettleTranche receipt naming another carrier output" Reject (published 0) (onThread (setField 5 (I 2)))
  , settleCaseTx
      "SettleTranche carrier from another transaction"
      Reject
      (published 0)
      (\tx -> tx {inputs = [if txInInfoOutRef i == carrierRef 1 then i {txInInfoOutRef = TxOutRef (txIdOf 0x42) 1} else i | i <- tx.inputs], redeemers = [(if p == Spending (carrierRef 1) then Spending (TxOutRef (txIdOf 0x42) 1) else p, d) | (p, d) <- tx.redeemers]})
  , settleCaseTx "SettleTranche carrier at another script" Reject (published 0) (onCarrier (withAddress (scriptAddr otherH)))
  , settleCaseTx "SettleTranche carrier with a stake credential" Reject (published 0) (onCarrier (withAddress stakedAvail))
  , settleCaseTx "SettleTranche carrier with a reference script" Reject (published 0) (onCarrier withScript)
  , settleCaseTx "SettleTranche carrier holds a token" Reject (published 0) (onCarrier (withValue (value carrierLovelace [(otherCs, tok "x", 1)])))
  , settleCaseTx "SettleTranche carrier datum by hash" Reject (published 0) (onCarrier byHash)
  , settleCaseTx "SettleTranche publication of another deployment" Reject (published 0) (onPublication (setField 0 (B otherH)))
  , settleCaseTx "SettleTranche publication of another header" Reject (published 0) (onPublication (setField 1 (B (bs 28 0x5d))))
  , settleCaseTx "SettleTranche publication of another challenge" Reject (published 0) (onPublication (setField 2 (B ("DACH" <> bs 28 0xc5))))
  , settleCaseTx "SettleTranche publication of another tranche" Reject (published 0) (onPublication (setField 3 (I 1)))
  , settleCaseTx "SettleTranche publication ending before the tranche's end" Reject (published 0) (onPublication (setField 5 (I 6)))
  , settleCaseTx "SettleTranche publication with another accumulator" Reject (published 0) (onPublication (setField 11 (B (bs 32 1))))
  , -- An active thread.
    settleCaseTx "SettleTranche unpublished one millisecond before the deadline" Reject (unpublished 0) (\tx -> tx {validRange = closedRange (deadline - 1) (deadline + 1_000)})
  , settleCaseTx "SettleTranche unpublished with no lower bound" Reject (unpublished 0) (\tx -> tx {validRange = Interval (LowerBound NegInf True) (UpperBound (Finite (POSIXTime (deadline + 1_000))) False)})
  , settleCaseTx "SettleTranche thread with another deadline" (ProvenRedundant s6) (unpublished 0) (onThread (setField 7 (I (deadline + 1))))
  , settleCaseTx "SettleTranche unpublished thread past its start" Reject (unpublished 0) (onThread (setField 4 (I 1)))
  , settleCaseTx "SettleTranche unpublished thread from another accumulator" Reject (unpublished 0) (onThread (setField 5 (B (bs 32 1))))
  , settleCaseTx "SettleTranche thread with a carrier, none given" Reject (unpublished 0) (onThread (setField 6 (some (I 1))))
  , settleCaseTx
      "SettleTranche thread without a carrier, one given"
      Reject
      partial
      (onThread (setField 6 none))
  , settleCaseTx "SettleTranche thread's carrier at another output" Reject partial (onThread (setField 6 (some (I 2))))
  , settleCaseTx "SettleTranche thread's carrier ends elsewhere" Reject partial (onPublication (setField 6 (I 3)))
  , settleCaseTx "SettleTranche thread's carrier with another accumulator" Reject partial (onPublication (setField 11 (B (bs 32 1))))
  , -- Inputs and outputs named twice, and others.
    settleCaseTx "SettleTranche tranche index names the terminal" Reject (published 0) (onRedeemer (setField 4 (I 0)))
  , settleCaseTx "SettleTranche carrier index names the terminal" Reject (published 0) (onRedeemer (setField 5 (some (I 0))))
  , settleCaseTx "SettleTranche carrier index names the thread" Reject (published 0) (onRedeemer (setField 5 (some (I 1))))
  , settleCaseTx "SettleTranche carrier index -1" Reject (published 0) (onRedeemer (setField 5 (some (I (-1)))))
  , settleCaseTx "SettleTranche terminal index -1" Reject (published 0) (onRedeemer (setField 2 (I (-1))))
  , settleCaseTx "SettleTranche tranche index past the end" Reject (published 0) (onRedeemer (setField 4 (I 3)))
  , settleCaseTx
      "SettleTranche a fourth input"
      Reject
      (published 0)
      (\tx -> tx {inputs = tx.inputs <> [walletIn strayRef]})
  , settleCaseTx "SettleTranche unpublished with a third input" Reject (unpublished 0) (\tx -> tx {inputs = tx.inputs <> [walletIn strayRef]})
  , settleCaseTx "SettleTranche a second output" Reject (published 0) (\tx -> tx {outputs = tx.outputs <> [walletOut]})
  , settleCaseTx "SettleTranche terminal output index 1" Reject (published 0) (onRedeemer (setField 3 (I 1)))
  , settleCaseTx "SettleTranche terminal output index -1" Reject (published 0) (onRedeemer (setField 3 (I (-1))))
  , -- The fee and the mint.
    settleCaseTx "SettleTranche zero fee" Reject (published 0) (\tx -> onOutput 0 (withValue (terminalValue (outLovelace (published 0) + settleFee))) (onWritten (setField 8 (I (outLovelace (published 0) + settleFee))) tx {fee = 0}))
  , settleCaseTx
      "SettleTranche fee one above the maximum"
      Reject
      (published 0)
      (\tx -> onOutput 0 (withValue (terminalValue (outLovelace (published 0) + settleFee - 300_001))) (onWritten (setField 8 (I (outLovelace (published 0) + settleFee - 300_001))) tx {fee = 300_001}))
  , settleCaseTx "SettleTranche burns the next tranche's token" Reject (published 0) (\tx -> tx {mint = [(availCs, tok (trancheName 1), -1)]})
  , settleCaseTx "SettleTranche burns two" Reject (published 0) (\tx -> tx {mint = [(availCs, tok (trancheName 0), -2)]})
  , settleCaseTx
      "SettleTranche also mints an own token"
      Reject
      (published 0)
      (\tx -> tx {mint = tx.mint <> [(availCs, tok "zz", 1)]})
  , -- The written terminal accumulator.
    settleCaseTx "SettleTranche output at another script" Reject (published 0) (onOutput 0 (withAddress (scriptAddr otherH)))
  , settleCaseTx "SettleTranche output with a stake credential" Reject (published 0) (onOutput 0 (withAddress stakedAvail))
  , settleCaseTx "SettleTranche output with a reference script" Reject (published 0) (onOutput 0 withScript)
  , settleCaseTx "SettleTranche output one lovelace over" Reject (published 0) (onOutput 0 (withValue (terminalValue (outLovelace (published 0) + 1))))
  , settleCaseTx "SettleTranche output keeps the carrier's lovelace out" Reject (published 0) (onOutput 0 (withValue (terminalValue (outLovelace (published 0) - carrierLovelace))) . onWritten (setField 8 (I (outLovelace (published 0) - carrierLovelace))))
  , settleCaseTx "SettleTranche output without its token" Reject (published 0) (onOutput 0 (withValue (adaValue (outLovelace (published 0)))))
  , settleCaseTx "SettleTranche output datum by hash" Reject (published 0) (onOutput 0 byHash)
  , settleCaseTx "SettleTranche output with an extra field" Reject (published 0) (onWritten extraField)
  , settleCaseTx "SettleTranche output under constructor 1" Reject (published 0) (onWritten (retag 1))
  , settleCaseTx "SettleTranche output of another deployment" Reject (published 0) (onWritten (setField 0 (B otherH)))
  , settleCaseTx "SettleTranche output of another header" Reject (published 0) (onWritten (setField 1 (B (bs 28 0x5d))))
  , settleCaseTx "SettleTranche output of another challenge" Reject (published 0) (onWritten (setField 2 (B ("DACH" <> bs 28 0xc5))))
  , settleCaseTx "SettleTranche output not advanced" Reject (published 0) (onWritten (setField 3 (I 0)))
  , settleCaseTx "SettleTranche output folds a timed-out status" Reject (published 0) (onWritten (setField 4 (B (hashData "MidgardDaAvailabilityTerminalStepV1" (Constr 0 [I 1, B folded, I 0, Constr 1 [I 0, B (dsTerminal (desc 0))]])))))
  , settleCaseTx "SettleTranche output marks a published tranche timed out" Reject (published 0) (onWritten (setField 5 true))
  , settleCaseTx "SettleTranche output forgets a timed-out tranche" Reject (unpublished 0) (onWritten (setField 5 false))
  , settleCaseTx "SettleTranche output clears an earlier timeout" Reject (flagged true false (published 1)) (onWritten (setField 5 false))
  , settleCaseTx "SettleTranche output timed-out flag with a field" Reject (unpublished 0) (onWritten (setField 5 (Constr 1 [I 0])))
  , settleCaseTx "SettleTranche output with another deadline" Reject (published 0) (onWritten (setField 6 (I (deadline + 1))))
  , settleCaseTx "SettleTranche output with another challenger" Reject (published 0) (onWritten (setField 7 (B walletKey)))
  , settleCaseTx "SettleTranche output with another remaining lovelace" Reject (published 0) (onWritten (setField 8 (I 1)))
  , settleCaseTx "SettleTranche output detached" Reject (published 0) (onWritten (setField 9 true))
  , settleCaseTx "SettleTranche output no longer detached" Reject (flagged false true (published 0)) (onWritten (setField 9 false))
  , settleCaseTx "SettleTranche output detached flag with a field" Reject (published 0) (onWritten (setField 9 (Constr 0 [I 0])))
  , -- Conditions reached only on some paths.
    settleCaseTx
      "SettleTranche a non-canonical descriptor before the settled one"
      (ProvenRedundant s6)
      (published 1)
      (withCommitment (setField 5 (List [setField 3 (I 3) (descData (desc 0)), descData (desc 1)])))
  , settleCaseTx
      "SettleTranche commitment header hash of 27 bytes"
      (ProvenRedundant s6)
      (published 0)
      (replaced [(headerHash, BS.take 27 headerHash)])
  , settleCaseTx "SettleTranche commitment payload 0" (ProvenRedundant s6) (published 0) (withCommitment (setField 3 (I 0)))
  , settleCaseTx "SettleTranche commitment geometry of another chunk length" (ProvenRedundant s6) (published 0) (withCommitment (setField 4 (Constr 0 [I 5, I 8, I 16])))
  , settleCaseTx "SettleTranche challenge name of 31 bytes" (ProvenRedundant s6) (published 0) shortName
  , settleCaseTx
      "SettleTranche thread's latest carrier from another transaction"
      Reject
      partial
      (\tx -> tx {inputs = [if txInInfoOutRef i == carrierRef 1 then i {txInInfoOutRef = TxOutRef (txIdOf 0x42) 1} else i | i <- tx.inputs], redeemers = [(if p == Spending (carrierRef 1) then Spending (TxOutRef (txIdOf 0x42) 1) else p, d) | (p, d) <- tx.redeemers]})
  , settleCaseTx "SettleTranche thread's latest carrier holds a token" Reject partial (onCarrier (withValue (value carrierLovelace [(otherCs, tok "x", 1)])))
  , -- Shapes the port does not check.
    settleCaseTx
      "SettleTranche yield redeemer with a field"
      (ShapeOnly "this yield's own redeemer is read by no script; the settlement is decided by the availability redeemer and the transaction alone")
      (published 0)
      (\tx -> tx {redeemers = [(p, if p == Rewarding settleCred then Constr 0 [I 0] else d) | (p, d) <- tx.redeemers]})
  , settleCaseTx
      "SettleTranche yield redeemer of another constructor"
      (ShapeOnly "this yield's own redeemer is read by no script; the settlement is decided by the availability redeemer and the transaction alone")
      (published 0)
      (\tx -> tx {redeemers = [(p, if p == Rewarding settleCred then B "x" else d) | (p, d) <- tx.redeemers]})
  , settleCaseTx
      "SettleTranche mint redeemer with an extra field"
      (ShapeOnly "fields 1 to 5 are read and checked here, field 0 by the mint handler; a seventh field is read by no script and reaches no output")
      (published 0)
      (onRedeemer extraField)
  , settleCaseTx
      "SettleTranche no carrier with a field"
      (ShapeOnly "the option's constructor selects the no-carrier case, which requires two inputs and a thread with no carrier at its start; the field is read by no script and reaches no output")
      (unpublished 0)
      (onRedeemer (setField 5 (Constr 1 [I 2])))
  , settleCaseTx
      "SettleTranche record with an extra field"
      (ShapeOnly "the record, authenticated by its token, is read by position: the commitment, name, challenger and deadline are read and checked; a trailing field decides nothing and reaches no output")
      (published 0)
      (withRecord (extraField recordDatum))
  , settleCaseTx
      "SettleTranche record opening time of the wrong kind"
      (ShapeOnly "the record, authenticated by its token, is read by position: the commitment, name, challenger and deadline are read and checked; the opening time is not read and reaches no output")
      (published 0)
      (withRecord (setField 3 (B "x") recordDatum))
  , settleCaseTx
      "SettleTranche spent terminal with an extra field"
      (ShapeOnly "the spent terminal is read by position and the written one must have exactly ten fields, each checked, so the extra field decides nothing and reaches no output")
      (published 0)
      (onTerminalIn extraField)
  , settleCaseTx
      "SettleTranche spent timed-out flag False with a field"
      (ShapeOnly "only the flag's constructor is read; the written flag is exactly True or False without fields, so the field reaches no output")
      (published 0)
      (onTerminalIn (setField 5 (Constr 0 [I 0])))
  , settleCaseTx
      "SettleTranche spent detached flag False with a field"
      (ShapeOnly "only the flag's constructor is read; the written flag is exactly that constructor without fields, so the field reaches no output")
      (published 0)
      (onTerminalIn (setField 9 (Constr 0 [I 0])))
  , settleCaseTx
      "SettleTranche spent receipt with an extra field"
      (ShapeOnly "the thread is consumed and read by position, each field read checked; nothing of it but the fields read reaches the output")
      (published 0)
      (onThread extraField)
  , settleCaseTx
      "SettleTranche spent thread's descriptor with an extra field"
      (ShapeOnly "the spent descriptor's six fields are each compared with the record's; the thread is consumed and the extra field reaches no output")
      (unpublished 0)
      (onThread (onField 3 extraField))
  , settleCaseTx
      "SettleTranche spent publication with an extra field"
      (ShapeOnly "the carrier is consumed and its publication read by position, each field read checked; only its lovelace reaches the output")
      (published 0)
      (onPublication extraField)
  , settleCaseTx
      "SettleTranche spent publication chunk of the wrong kind"
      (ShapeOnly "the carrier is consumed and its publication read by position, each field read checked; the chunk is not read and reaches no output")
      (published 0)
      (onPublication (setField 12 (I 0)))
  ]

s6 :: String
s6 = "S6: DACH/DACT/DT availability-challenge tokens are minted once by OpenChallenge with canonical metadata, script address, no reference script, and exact lovelace preserved across transitions (docs/cross-validator-facts.md)"

-- * Purposes

purposeCases :: [Case]
purposeCases =
  [ Case {name = "minting purpose", params = yieldParams, scriptContext = mintingContext (settleTx (published 0)) availCs, expect = Reject}
  , Case {name = "spending purpose", params = yieldParams, scriptContext = spendingContext (settleTx (published 0)) terminalRef, expect = Reject}
  , Case
      { name = "certifying purpose"
      , params = yieldParams
      , scriptContext =
          let cert = TxCertRegStaking settleCred Nothing
              tx = settleTx (published 0)
           in certifyingContext tx {certs = [cert], redeemers = (Certifying 0 cert, Constr 0 []) : tx.redeemers} 0
      , expect = Reject
      }
  ]
