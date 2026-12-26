module Validators.SchedulerSpend (tests) where

import Data.ByteString qualified as BS
import Data.Word (Word8)
import PlutusLedgerApi.V3
import PlutusTx.AssocMap qualified as AssocMap
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx

-- Deployment identities ------------------------------------------------------------

bytes :: Int -> Word8 -> BuiltinByteString
bytes n w = toBuiltin (BS.replicate n w)

hash28 :: Word8 -> BuiltinByteString
hash28 = bytes 28

hubHash, schedulerHash, activeHash, registeredHash, stateQueueHash, depositHash, withdrawalHash, txOrderHash, otherHash :: BuiltinByteString
hubHash = hash28 0xa1
schedulerHash = hash28 0xa2
activeHash = hash28 0xa3
registeredHash = hash28 0xa4
stateQueueHash = hash28 0xa5
depositHash = hash28 0xa6
withdrawalHash = hash28 0xa7
txOrderHash = hash28 0xa8
otherHash = hash28 0xa9

cs :: BuiltinByteString -> CurrencySymbol
cs = CurrencySymbol

scriptAddress :: BuiltinByteString -> Address
scriptAddress h = Address (ScriptCredential (ScriptHash h)) Nothing

wallet :: Address
wallet = Address (PubKeyCredential (PubKeyHash (hash28 0x77))) Nothing

bData :: BuiltinByteString -> Data
bData = B . fromBuiltin

parameters :: [Data]
parameters = [bData registeredHash, toData (scriptAddress activeHash), bData activeHash, bData schedulerHash, bData hubHash]

-- Operators: opA takes the next shift, opB holds the current one.
opA, opB, opC :: BuiltinByteString
opA = hash28 0xc1
opB = hash28 0xc2
opC = hash28 0xc3

-- Fixture values ---------------------------------------------------------------------

shiftDuration, gracePeriod, negligenceTimeout :: Integer
shiftDuration = 1_800_000
gracePeriod = 480_000
negligenceTimeout = 1_200_000

shiftStart, shiftEnd :: Integer
shiftStart = 100_000_000
shiftEnd = shiftStart + shiftDuration

-- | The ledger's range for a transaction valid from @a@ to before @b@: the
-- inclusive bounds are @a@ and @b - 1@.
range :: Integer -> Integer -> POSIXTimeRange
range a b = Interval (LowerBound (Finite (POSIXTime a)) True) (UpperBound (Finite (POSIXTime b)) False)

-- | A one-minute range starting at @a@; its inclusive upper bound is @a + 59_999@.
minute :: Integer -> POSIXTimeRange
minute a = range a (a + 60_000)

upperOf :: Integer -> Integer
upperOf a = a + 59_999

-- Data builders ----------------------------------------------------------------------

inline :: Data -> OutputDatum
inline d = OutputDatum (Datum (dataToBuiltinData d))

activeOperator :: BuiltinByteString -> Integer -> Data
activeOperator op t = Constr 1 [bData op, I t]

noActiveOperators :: Data
noActiveOperators = Constr 0 []

none :: Data
none = Constr 1 []

some :: BuiltinByteString -> Data
some k = Constr 0 [bData k]

false, true :: Data
false = Constr 0 []
true = Constr 1 []

element :: Integer -> Data -> Data -> Data
element tag payload link = Constr 0 [Constr tag [payload], link]

refAt :: Word8 -> Integer -> TxOutRef
refAt w = TxOutRef (TxId (bytes 32 w))

schedulerRef, struckRef, walletRef :: TxOutRef
schedulerRef = refAt 0x01 0
struckRef = refAt 0x01 1
walletRef = refAt 0x00 0

-- | Reference inputs in the order given: the ledger sorts them by output
-- reference, which here is their position.
refInputs :: [TxOut] -> [TxInInfo]
refInputs outs = [TxInInfo (refAt 0x02 i) o | (i, o) <- zip [0 ..] outs]

lovelace :: Integer
lovelace = 2_000_000

-- Scheduler UTxO -------------------------------------------------------------------

schedulerName :: TokenName
schedulerName = TokenName "MIDGARD_SCHEDULER"

schedulerOut :: Data -> TxOut
schedulerOut d = TxOut (scriptAddress schedulerHash) (value lovelace [(cs schedulerHash, schedulerName, 1)]) (inline d) Nothing

schedulerIn :: Data -> TxInInfo
schedulerIn d = TxInInfo schedulerRef (schedulerOut d)

walletIn :: TxInInfo
walletIn = TxInInfo walletRef (TxOut wallet (adaValue 5_000_000) NoOutputDatum Nothing)

walletOut :: TxOut
walletOut = TxOut wallet (adaValue 3_000_000) NoOutputDatum Nothing

schedulerRedeemer :: Integer -> Integer -> Data -> Data
schedulerRedeemer i o approach = Constr 0 [I i, I o, approach]

-- Operator directory elements ---------------------------------------------------------

activeRootName, registeredRootName :: BuiltinByteString
activeRootName = "MIDGARD_ACTIVE_OPERATORS"
registeredRootName = "MIDGARD_REGISTERED_OPERATORS"

elementOut :: BuiltinByteString -> BuiltinByteString -> Data -> TxOut
elementOut policy name d = TxOut (scriptAddress policy) (value lovelace [(cs policy, TokenName name, 1)]) (inline d) Nothing

activeNode :: BuiltinByteString -> Data -> TxOut
activeNode op link = activeNodeWith op link 0

activeNodeWith :: BuiltinByteString -> Data -> Integer -> TxOut
activeNodeWith op link strikes = elementOut activeHash ("MACT" <> op) (element 1 (Constr 0 [I strikes]) link)

activeRoot :: Data -> TxOut
activeRoot link = elementOut activeHash activeRootName (element 0 (Constr 0 []) link)

registeredRoot :: TxOut
registeredRoot = elementOut registeredHash registeredRootName (element 0 (Constr 0 []) none)

-- | @activation_time_to_node_key@: big-endian, as few bytes as possible.
activationKey :: Integer -> BuiltinByteString
activationKey t = toBuiltin (BS.pack (go t []))
  where
    go 0 acc = acc
    go n acc = go (n `div` 256) (fromIntegral (n `mod` 256) : acc)

registeredNodeWith :: Integer -> Data -> TxOut
registeredNodeWith activation link =
  elementOut registeredHash ("MREG" <> activationKey activation) (element 1 (Constr 0 [bData opC]) link)

registeredNode :: Integer -> TxOut
registeredNode activation = registeredNodeWith activation none

-- Hub oracle, state queue and user events -------------------------------------------

hubFields :: [Data]
hubFields =
  fmap bData [registeredHash, activeHash, otherHash, schedulerHash, stateQueueHash, otherHash, otherHash, depositHash, withdrawalHash, txOrderHash]
    <> fmap
      (toData . scriptAddress)
      [registeredHash, activeHash, otherHash, schedulerHash, stateQueueHash, otherHash, otherHash, depositHash, withdrawalHash, txOrderHash, otherHash]
    <> [bData otherHash, bData (hash28 0x54), toData (scriptAddress otherHash)]

hubOutWith :: Data -> TxOut
hubOutWith d = TxOut (scriptAddress hubHash) (value lovelace [(cs hubHash, TokenName "MIDGARD_HUB_ORACLE", 1)]) (inline d) Nothing

hubOut :: TxOut
hubOut = hubOutWith (Constr 0 hubFields)

confirmedState :: Integer -> Data
confirmedState end =
  Constr 0 [bData (hash28 0xd1), bData (hash28 0xd2), bData (bytes 32 0xe1), I 0, I end, I 1, I 0, bData (bytes 32 0x00)]

stateQueueRootWith :: Data -> Data -> TxOut
stateQueueRootWith confirmed link = elementOut stateQueueHash "MIDGARD_CONFIRMED_STATE" (element 0 confirmed link)

stateQueueRoot :: Integer -> TxOut
stateQueueRoot end = stateQueueRootWith (confirmedState end) none

header :: Integer -> Data
header end =
  Constr 0 $
    fmap (bData . bytes 32) [1 .. 9]
      <> fmap I [1, 0, 1, 0, 1, 1, 0]
      <> [I (end - 1000), I end, I 77, I 0, I 44, I 155_381, I 0, bData (hash28 0xd3), bData opB, I 1]

-- | A committed block, last in the queue.
stateQueueBlock :: Integer -> TxOut
stateQueueBlock = stateQueueBlockWith ("MBLC" <> hash28 0xd4) []

-- | A last block under the given token name, its node datum with extra fields.
stateQueueBlockWith :: BuiltinByteString -> [Data] -> Integer -> TxOut
stateQueueBlockWith name extra end =
  elementOut stateQueueHash name (element 1 (Constr 0 ([header end, I end, bData (bytes 32 0xd5), none, none] <> extra)) none)

eventId :: Data
eventId = toData (TxOutRef (TxId (bytes 32 0x03)) 0)

eventKey :: BuiltinByteString
eventKey = Builtins.blake2b_256 (Builtins.serialiseData (dataToBuiltinData eventId))

facts :: Integer -> Data
facts inclusion = Constr 0 [eventId, I inclusion, Constr 1 [bData (bytes 32 0xf1)], I 3_000_000, bData opA]

-- | A deposit's or withdrawal's Order node: Link { Key(key), None, 0, Order { facts } }.
orderNodeWith :: BuiltinByteString -> Address -> BuiltinByteString -> Data -> TxOut
orderNodeWith policy address key d =
  TxOut address (value 10_000_000 [(cs policy, TokenName key, 1)]) (inline d) Nothing

orderLink :: Data -> Integer -> Data -> Data
orderLink next protectedUntil payload = Constr 0 [Constr 1 [bData eventKey], next, I protectedUntil, payload]

orderNode :: BuiltinByteString -> Integer -> TxOut
orderNode policy inclusion = orderNodeWith policy (scriptAddress policy) eventKey (orderLink none 0 (Constr 2 [facts inclusion]))

txOrderDatum :: Integer -> Data
txOrderDatum inclusion =
  Constr
    0
    [ Constr 0 [eventId, Constr 0 [bData (bytes 32 0x04), bData (bytes 32 0x05), Constr 0 [B "\x01", B "\x02\x03", B "\x04"]]]
    , I inclusion
    , bData otherHash
    , toData (Address (PubKeyCredential (PubKeyHash opA)) Nothing)
    , Constr 0 []
    ]

txOrderOutWith :: BuiltinByteString -> Data -> TxOut
txOrderOutWith policy d = TxOut (scriptAddress txOrderHash) (value 5_000_000 [(cs policy, TokenName eventKey, 1)]) (inline d) Nothing

txOrderOut :: Integer -> TxOut
txOrderOut inclusion = txOrderOutWith txOrderHash (txOrderDatum inclusion)

-- Cases ------------------------------------------------------------------------------

schedulerCase :: String -> Expect -> Tx -> Case
schedulerCase label verdict tx = Case {name = label, params = parameters, scriptContext = spendingContext tx schedulerRef, expect = verdict}

-- | A transaction spending the scheduler with the given datum and redeemer.
spendTx :: Data -> Data -> [TxOut] -> [TxOut] -> POSIXTimeRange -> Tx
spendTx datum redeemer refs outs validity =
  emptyTx
    { inputs = [schedulerIn datum]
    , referenceInputs = refInputs refs
    , outputs = outs
    , validRange = validity
    , redeemers = [(Spending schedulerRef, redeemer)]
    }

withRedeemer :: Data -> Tx -> Tx
withRedeemer r tx = tx {redeemers = (Spending schedulerRef, r) : filter ((/= Spending schedulerRef) . fst) tx.redeemers}

withOutputs :: [TxOut] -> Tx -> Tx
withOutputs o tx = tx {outputs = o}

withRefs :: [TxOut] -> Tx -> Tx
withRefs r tx = tx {referenceInputs = refInputs r}

-- GoToNextDueToEndOfShift ---------------------------------------------------------------

endOfShift :: Integer -> Data
endOfShift nodeIndex = Constr 0 [I nodeIndex]

-- | opB's shift ended; opA, whose node links to opB, takes the next one at the
-- range's lower bound.
endOfShiftTx :: Integer -> Data -> TxOut -> Tx
endOfShiftTx from outDatum node =
  spendTx (activeOperator opB shiftStart) (schedulerRedeemer 0 0 (endOfShift 0)) [node] [schedulerOut outDatum] (minute from)

goodEndOfShift :: Tx
goodEndOfShift = endOfShiftTx shiftEnd (activeOperator opA shiftEnd) (activeNode opA (some opB))

endOfShiftCases :: [Case]
endOfShiftCases =
  [ schedulerCase "end of shift: at the shift's end" Accept goodEndOfShift
  , schedulerCase
      "end of shift: late, beside other inputs, references and outputs"
      Accept
      goodEndOfShift
        { inputs = [walletIn, schedulerIn (activeOperator opB shiftStart)]
        , referenceInputs = refInputs [hubOut, activeNode opA (some opB), registeredRoot]
        , outputs = [walletOut, schedulerOut (activeOperator opA (shiftEnd + 7_000_000))]
        , validRange = minute (shiftEnd + 7_000_000)
        , redeemers = [(Spending schedulerRef, schedulerRedeemer 1 1 (endOfShift 1))]
        }
  , schedulerCase "end of shift: one millisecond early" Reject (endOfShiftTx (shiftEnd - 1) (activeOperator opA (shiftEnd - 1)) (activeNode opA (some opB)))
  , schedulerCase "end of shift: new start is not the lower bound" Reject (endOfShiftTx shiftEnd (activeOperator opA (shiftEnd + 1)) (activeNode opA (some opB)))
  , schedulerCase "end of shift: range longer than allowed" Reject goodEndOfShift {validRange = range shiftEnd (shiftEnd + 480_002)}
  , schedulerCase "end of shift: range at the longest allowed" Accept goodEndOfShift {validRange = range shiftEnd (shiftEnd + 480_001)}
  , -- [a, a + 1) normalises to lower == upper, which Aiken's normalisation
    -- refuses as an invalid range.
    schedulerCase "end of shift: one-millisecond range" Reject goodEndOfShift {validRange = range shiftEnd (shiftEnd + 1)}
  , schedulerCase "end of shift: range with no upper bound" Reject goodEndOfShift {validRange = Interval (LowerBound (Finite (POSIXTime shiftEnd)) True) (UpperBound PosInf True)}
  , schedulerCase "end of shift: node of another operator" Reject (endOfShiftTx shiftEnd (activeOperator opC shiftEnd) (activeNode opA (some opB)))
  , schedulerCase "end of shift: node links to another operator" Reject (endOfShiftTx shiftEnd (activeOperator opA shiftEnd) (activeNode opA (some opC)))
  , schedulerCase "end of shift: node has no link" Reject (endOfShiftTx shiftEnd (activeOperator opA shiftEnd) (activeNode opA none))
  , schedulerCase "end of shift: element is the root" Reject (endOfShiftTx shiftEnd (activeOperator opA shiftEnd) (activeRoot (some opB)))
  , schedulerCase
      "end of shift: node under another policy"
      Reject
      (endOfShiftTx shiftEnd (activeOperator opA shiftEnd) (elementOut otherHash ("MACT" <> opA) (element 1 (Constr 0 [I 0]) (some opB))))
  , schedulerCase "end of shift: node index -1" Reject (withRedeemer (schedulerRedeemer 0 0 (endOfShift (-1))) goodEndOfShift)
  , schedulerCase "end of shift: node index past the end" Reject (withRedeemer (schedulerRedeemer 0 0 (endOfShift 1)) goodEndOfShift)
  , schedulerCase
      "end of shift: node with a second asset"
      Reject
      (endOfShiftTx shiftEnd (activeOperator opA shiftEnd) ((activeNode opA (some opB)) {txOutValue = value lovelace [(cs activeHash, TokenName ("MACT" <> opA), 1), (cs otherHash, TokenName "x", 1)]}))
  , schedulerCase
      "end of shift: node holds two of its token"
      Reject
      (endOfShiftTx shiftEnd (activeOperator opA shiftEnd) ((activeNode opA (some opB)) {txOutValue = value lovelace [(cs activeHash, TokenName ("MACT" <> opA), 2)]}))
  , schedulerCase
      "end of shift: node with a datum hash"
      Reject
      (endOfShiftTx shiftEnd (activeOperator opA shiftEnd) ((activeNode opA (some opB)) {txOutDatum = OutputDatumHash (DatumHash (bytes 32 0x5e))}))
  , schedulerCase
      "end of shift: node token with another prefix"
      Reject
      (endOfShiftTx shiftEnd (activeOperator opA shiftEnd) (elementOut activeHash ("MREG" <> opA) (element 1 (Constr 0 [I 0]) (some opB))))
  , schedulerCase
      "end of shift: node datum with a third field"
      (ShapeOnly "a referenced active-operators node, written by that validator; its element constructor, token name and link are all that is read")
      (endOfShiftTx shiftEnd (activeOperator opA shiftEnd) (elementOut activeHash ("MACT" <> opA) (Constr 0 [Constr 1 [Constr 0 [I 0]], some opB, I 0])))
  , schedulerCase
      "end of shift: node link with a second field"
      (ShapeOnly "a referenced active-operators node, written by that validator; the link's constructor and key are all that is read")
      (endOfShiftTx shiftEnd (activeOperator opA shiftEnd) (activeNode opA (Constr 0 [bData opB, I 0])))
  , schedulerCase "end of shift: output operator of another kind" Reject (endOfShiftTx shiftEnd (Constr 1 [I 0, I shiftEnd]) (activeNode opA (some opB)))
  , schedulerCase "end of shift: output start time of another kind" Reject (endOfShiftTx shiftEnd (Constr 1 [bData opA, bData opA]) (activeNode opA (some opB)))
  , schedulerCase "end of shift: output datum without its start time" Reject (endOfShiftTx shiftEnd (Constr 1 [bData opA]) (activeNode opA (some opB)))
  , schedulerCase "end of shift: spent datum is NoActiveOperators" Reject goodEndOfShift {inputs = [schedulerIn noActiveOperators]}
  , schedulerCase "end of shift: output datum NoActiveOperators" Reject (endOfShiftTx shiftEnd noActiveOperators (activeNode opA (some opB)))
  , schedulerCase
      "end of shift: output datum with a third field"
      Reject
      (endOfShiftTx shiftEnd (Constr 1 [bData opA, I shiftEnd, I 0]) (activeNode opA (some opB)))
  , schedulerCase
      "end of shift: output datum of constructor 2"
      Reject
      (endOfShiftTx shiftEnd (Constr 2 [bData opA, I shiftEnd]) (activeNode opA (some opB)))
  ]
    <> authenticationCases goodEndOfShift (activeOperator opA shiftEnd)
    <> [ schedulerCase
          "redeemer with a fourth field"
          (ShapeOnly "no script reads it in this transaction: an end-of-shift advance runs no script but the scheduler")
          (withRedeemer (Constr 0 [I 0, I 0, endOfShift 0, I 9]) goodEndOfShift)
       , schedulerCase
          "end of shift: approach with a second field"
          (ShapeOnly "no script reads it in this transaction")
          (withRedeemer (schedulerRedeemer 0 0 (Constr 0 [I 0, B "junk"])) goodEndOfShift)
       , schedulerCase
          "end of shift: approach with an unknown constructor"
          Reject
          (withRedeemer (schedulerRedeemer 0 0 (Constr 7 [I 0])) goodEndOfShift)
       ]

-- | The checks every arm shares: the indexed input is the one spent, and the
-- output continues it.
authenticationCases :: Tx -> Data -> [Case]
authenticationCases tx outDatum =
  [ schedulerCase "scheduler input index names another input" Reject tx {inputs = walletIn : tx.inputs}
  , schedulerCase "scheduler input index -1" Reject (mapIndices (-1) 0 tx)
  , schedulerCase "scheduler input index past the end" Reject (mapIndices 1 0 tx)
  , schedulerCase
      "spent scheduler holds two of the token"
      Reject
      (withOutputs [(schedulerOut outDatum) {txOutValue = twoTokens}] tx {inputs = [TxInInfo schedulerRef ((txInInfoResolved (head tx.inputs)) {txOutValue = twoTokens})]})
  , schedulerCase
      "spent scheduler holds a second asset"
      Reject
      tx {inputs = [TxInInfo schedulerRef ((txInInfoResolved (head tx.inputs)) {txOutValue = value lovelace [(cs schedulerHash, schedulerName, 1), (cs otherHash, TokenName "x", 1)]})]}
  , schedulerCase "scheduler output holds two of the token" Reject (withOutputs [(schedulerOut outDatum) {txOutValue = twoTokens}] tx)
  , schedulerCase
      "scheduler output with the token's name under another policy"
      Reject
      (withOutputs [(schedulerOut outDatum) {txOutValue = value lovelace [(cs otherHash, schedulerName, 1)]}] tx)
  , schedulerCase "scheduler output index past the end" Reject (mapIndices 0 1 tx)
  , schedulerCase "scheduler output index -1" Reject (mapIndices 0 (-1) tx {outputs = [schedulerOut outDatum, walletOut]})
  , schedulerCase "scheduler output carries a reference script" Reject (withOutputs [(schedulerOut outDatum) {txOutReferenceScript = Just (ScriptHash otherHash)}] tx)
  , schedulerCase "scheduler output at another address" Reject (withOutputs [(schedulerOut outDatum) {txOutAddress = scriptAddress otherHash}] tx)
  , schedulerCase
      "scheduler output staked"
      Reject
      (withOutputs [(schedulerOut outDatum) {txOutAddress = Address (ScriptCredential (ScriptHash schedulerHash)) (Just (StakingHash (PubKeyCredential (PubKeyHash opA))))}] tx)
  , schedulerCase "scheduler output without the token" Reject (withOutputs [(schedulerOut outDatum) {txOutValue = adaValue lovelace}] tx)
  , schedulerCase
      "scheduler output with the token under another name"
      Reject
      (withOutputs [(schedulerOut outDatum) {txOutValue = value lovelace [(cs schedulerHash, TokenName "MIDGARD_SCHEDULES", 1)]}] tx)
  , schedulerCase
      "scheduler output with a second asset"
      Reject
      (withOutputs [(schedulerOut outDatum) {txOutValue = value lovelace [(cs schedulerHash, schedulerName, 1), (cs otherHash, TokenName "x", 1)]}] tx)
  , schedulerCase "scheduler output with a datum hash" Reject (datumHashOutput tx)
  , schedulerCase "scheduler output with more lovelace" Accept (withOutputs [(schedulerOut outDatum) {txOutValue = value 9_000_000 [(cs schedulerHash, schedulerName, 1)]}] tx)
  , schedulerCase
      "spent scheduler holds a token of another policy"
      Reject
      tx {inputs = [TxInInfo schedulerRef ((txInInfoResolved (head tx.inputs)) {txOutValue = value lovelace [(cs otherHash, schedulerName, 1)]})]}
  ]
  where
    twoTokens = value lovelace [(cs schedulerHash, schedulerName, 2)]
    mapIndices i o t = case lookup (Spending schedulerRef) t.redeemers of
      Just (Constr 0 [_, _, approach]) -> withRedeemer (schedulerRedeemer i o approach) t
      _ -> error "mapIndices: not a scheduler redeemer"
    datumHashOutput t =
      let h = DatumHash (bytes 32 0x5d)
       in t {outputs = [(schedulerOut outDatum) {txOutDatum = OutputDatumHash h}], datums = [(h, Datum (dataToBuiltinData outDatum))]}

-- RewindDueToEndOfShift -----------------------------------------------------------------

rewindEnd :: Data
rewindEnd = Constr 1 [I 0, I 1, I 2]

-- | opA, the last member, held the shift; the root links to it and opB, also
-- last here, takes over. References: [0] active root, [1] last node, [2]
-- registered element.
rewindEndTx :: Integer -> Data -> [TxOut] -> Tx
rewindEndTx from outDatum refs =
  spendTx (activeOperator opA shiftStart) (schedulerRedeemer 0 0 rewindEnd) refs [schedulerOut outDatum] (minute from)

rewindEndRefs :: TxOut -> [TxOut]
rewindEndRefs registered = [activeRoot (some opA), activeNode opB none, registered]

rewindEndCases :: [Case]
rewindEndCases =
  [ schedulerCase "rewind at end of shift: no registered operator" Accept (rewindEndTx shiftEnd (activeOperator opB shiftEnd) (rewindEndRefs registeredRoot))
  , schedulerCase
      "rewind at end of shift: registered operator activates after the range"
      Accept
      (rewindEndTx shiftEnd (activeOperator opB shiftEnd) (rewindEndRefs (registeredNode (upperOf shiftEnd + 1))))
  , schedulerCase
      "rewind at end of shift: registered operator activates at the range's end"
      Reject
      (rewindEndTx shiftEnd (activeOperator opB shiftEnd) (rewindEndRefs (registeredNode (upperOf shiftEnd))))
  , schedulerCase
      "rewind at end of shift: registered element is not the last"
      Reject
      (rewindEndTx shiftEnd (activeOperator opB shiftEnd) (rewindEndRefs (registeredNodeWith (upperOf shiftEnd + 1) (some "\x01"))))
  , schedulerCase
      "rewind at end of shift: registered root has a link"
      Reject
      (rewindEndTx shiftEnd (activeOperator opB shiftEnd) (rewindEndRefs (elementOut registeredHash registeredRootName (element 0 (Constr 0 []) (some "\x01")))))
  , schedulerCase
      "rewind at end of shift: registered element under the active policy"
      Reject
      (rewindEndTx shiftEnd (activeOperator opB shiftEnd) (rewindEndRefs (activeRoot none)))
  , schedulerCase
      "rewind at end of shift: root links to another operator"
      Reject
      (rewindEndTx shiftEnd (activeOperator opB shiftEnd) [activeRoot (some opC), activeNode opB none, registeredRoot])
  , schedulerCase
      "rewind at end of shift: root element is a node"
      Reject
      (rewindEndTx shiftEnd (activeOperator opB shiftEnd) [activeNode opC (some opA), activeNode opB none, registeredRoot])
  , schedulerCase
      "rewind at end of shift: last node has a link"
      Reject
      (rewindEndTx shiftEnd (activeOperator opB shiftEnd) [activeRoot (some opA), activeNode opB (some opC), registeredRoot])
  , schedulerCase
      "rewind at end of shift: last node is another operator's"
      Reject
      (rewindEndTx shiftEnd (activeOperator opC shiftEnd) (rewindEndRefs registeredRoot))
  , schedulerCase "rewind at end of shift: shift not ended" Reject (rewindEndTx (shiftEnd - 1) (activeOperator opB (shiftEnd - 1)) (rewindEndRefs registeredRoot))
  , schedulerCase
      "rewind at end of shift: root's token is not the root key"
      Reject
      (rewindEndTx shiftEnd (activeOperator opB shiftEnd) [elementOut activeHash "MIDGARD_ACTIVE_OPERATORZ" (element 0 (Constr 0 []) (some opA)), activeNode opB none, registeredRoot])
  , schedulerCase
      "rewind at end of shift: registered index past the end"
      Reject
      (withRedeemer (schedulerRedeemer 0 0 (Constr 1 [I 0, I 1, I 3])) (rewindEndTx shiftEnd (activeOperator opB shiftEnd) (rewindEndRefs registeredRoot)))
  , schedulerCase
      "rewind at end of shift: registered node token without the prefix"
      Reject
      (rewindEndTx shiftEnd (activeOperator opB shiftEnd) (rewindEndRefs (elementOut registeredHash ("MACT" <> activationKey (upperOf shiftEnd + 1)) (element 1 (Constr 0 [bData opC]) none))))
  , schedulerCase
      "rewind at end of shift: registered root's None link with a field"
      (ShapeOnly "a referenced registered-operators root, written by that validator; the link's constructor is all that is read")
      (rewindEndTx shiftEnd (activeOperator opB shiftEnd) (rewindEndRefs (elementOut registeredHash registeredRootName (element 0 (Constr 0 []) (Constr 1 [I 0])))))
  ]

-- Strikes for inactivity ----------------------------------------------------------------

data Cited = CitedDeposit | CitedWithdrawal | CitedTxOrder

citedOut :: Cited -> Integer -> TxOut
citedOut CitedDeposit = orderNode depositHash
citedOut CitedWithdrawal = orderNode withdrawalHash
citedOut CitedTxOrder = txOrderOut

neglected :: Cited -> Integer -> Data
neglected CitedDeposit i = Constr 0 [I i]
neglected CitedWithdrawal i = Constr 1 [I i]
neglected CitedTxOrder i = Constr 2 [I i]

thresholdOf :: Integer -> Integer
thresholdOf inclusion = max (shiftStart + gracePeriod) (inclusion + negligenceTimeout)

-- | The active-operators spend redeemer: StrikeForInactivity.
strikeRedeemer :: BuiltinByteString -> Data -> Integer -> Data
strikeRedeemer op link schedulerIndex = Constr 1 [I 1, I 1, bData op, link, I schedulerIndex, I 0, I 0]

struckNode :: BuiltinByteString -> Data -> TxInInfo
struckNode op link = TxInInfo struckRef (activeNode op link)

-- | Strike opB, the only (and last) member, citing an event; opA's node links
-- to it. References: [0] hub, [1] state-queue tail, [2] opA's node, [3] event.
skipTx :: Cited -> Integer -> Integer -> Integer -> Tx
skipTx cited tailEnd inclusion from =
  emptyTx
    { inputs = [schedulerIn (activeOperator opB shiftStart), struckNode opB none]
    , referenceInputs = refInputs [hubOut, stateQueueRoot tailEnd, activeNode opA (some opB), citedOut cited inclusion]
    , outputs = [schedulerOut (activeOperator opA (upperOf from)), activeNodeWith opB none 1]
    , validRange = minute from
    , redeemers =
        [ (Spending schedulerRef, schedulerRedeemer 0 0 (Constr 2 [I 2, I 1, I 1, I 1, I 0, neglected cited 3]))
        , (Spending struckRef, strikeRedeemer opB none 0)
        ]
    }

undelivered :: Integer
undelivered = shiftStart + 1_000

-- | A strike just after the event's threshold.
skipJustAfter :: Cited -> Integer -> Integer -> Tx
skipJustAfter cited tailEnd inclusion = skipTx cited tailEnd inclusion (thresholdOf inclusion + 1)

goodSkip :: Tx
goodSkip = skipJustAfter CitedDeposit shiftStart undelivered

withStrike :: Data -> Tx -> Tx
withStrike r tx = tx {redeemers = [(p, if p == Spending struckRef then r else d) | (p, d) <- tx.redeemers]}

replaceRef :: Int -> TxOut -> Tx -> Tx
replaceRef i o tx =
  let outs = txInInfoResolved <$> tx.referenceInputs
   in withRefs (take i outs <> [o] <> drop (i + 1) outs) tx

skipCases :: [Case]
skipCases =
  [ schedulerCase "skip: neglected deposit past the timeout" Accept goodSkip
  , schedulerCase "skip: neglected withdrawal past the timeout" Accept (skipJustAfter CitedWithdrawal shiftStart undelivered)
  , schedulerCase "skip: neglected tx order past the timeout" Accept (skipJustAfter CitedTxOrder shiftStart undelivered)
  , schedulerCase "skip: deposit at the timeout" Reject (skipTx CitedDeposit shiftStart undelivered (thresholdOf undelivered))
  , schedulerCase "skip: withdrawal at the timeout" Reject (skipTx CitedWithdrawal shiftStart undelivered (thresholdOf undelivered))
  , schedulerCase "skip: tx order at the timeout" Reject (skipTx CitedTxOrder shiftStart undelivered (thresholdOf undelivered))
  , schedulerCase "skip: event the tail delivered" Reject (skipJustAfter CitedDeposit shiftStart shiftStart)
  , schedulerCase "skip: event just after the tail" Accept (skipJustAfter CitedDeposit shiftStart (shiftStart + 1))
  , schedulerCase "skip: event after a block tail" Accept (replaceRef 1 (stateQueueBlock shiftStart) goodSkip)
  , schedulerCase "skip: event a block tail delivered" Reject (replaceRef 1 (stateQueueBlock (undelivered + 5)) goodSkip)
  , schedulerCase
      "skip: leftover event after the grace period"
      Accept
      (skipJustAfter CitedDeposit (shiftStart - 2_000_000) (shiftStart - 1_999_999))
  , schedulerCase
      "skip: leftover event within the grace period"
      Reject
      (skipTx CitedDeposit (shiftStart - 2_000_000) (shiftStart - 1_999_999) (shiftStart + gracePeriod))
  , schedulerCase
      "skip: event overdue only at the shift's end"
      Reject
      (skipJustAfter CitedDeposit shiftStart (shiftEnd - negligenceTimeout))
  , schedulerCase
      "skip: event overdue just before the shift's end"
      Accept
      (skipJustAfter CitedDeposit shiftStart (shiftEnd - negligenceTimeout - 1))
  , schedulerCase "skip: new start is not the upper bound" Reject (withOutputs [schedulerOut (activeOperator opA (thresholdOf undelivered + 2)), activeNodeWith opB none 1] goodSkip)
  , schedulerCase "skip: new operator's node does not link to the struck one" Reject (replaceRef 2 (activeNode opA (some opC)) goodSkip)
  , schedulerCase "skip: strike names another operator" Reject (withStrike (strikeRedeemer opC none 0) goodSkip)
  , schedulerCase "skip: strike names another scheduler input" Reject (withStrike (strikeRedeemer opB none 1) goodSkip)
  , schedulerCase "skip: struck node spent for a list transition" Reject (withStrike (Constr 0 []) goodSkip)
  , schedulerCase
      "skip: strike redeemer index names the scheduler's"
      Reject
      (withRedeemer (schedulerRedeemer 0 0 (Constr 2 [I 2, I 1, I 0, I 1, I 0, neglected CitedDeposit 3])) goodSkip)
  , schedulerCase
      "skip: struck input not at the active operators' address"
      Reject
      goodSkip {inputs = [schedulerIn (activeOperator opB shiftStart), TxInInfo struckRef ((activeNode opB none) {txOutAddress = scriptAddress otherHash})]}
  , schedulerCase
      "skip: struck input at the active operators' credential, staked"
      Accept
      goodSkip {inputs = [schedulerIn (activeOperator opB shiftStart), TxInInfo struckRef ((activeNode opB none) {txOutAddress = Address (ScriptCredential (ScriptHash activeHash)) (Just (StakingHash (PubKeyCredential (PubKeyHash opA))))})]}
  , schedulerCase
      "skip: hub index names the state queue"
      Reject
      (withRedeemer (schedulerRedeemer 0 0 (Constr 2 [I 2, I 1, I 1, I 1, I 1, neglected CitedDeposit 3])) goodSkip)
  , schedulerCase "skip: hub oracle under another policy" Reject (replaceRef 0 (hubOut {txOutValue = value lovelace [(cs otherHash, TokenName "MIDGARD_HUB_ORACLE", 1)]}) goodSkip)
  , schedulerCase "skip: state-queue tail has a link" Reject (replaceRef 1 (stateQueueRootWith (confirmedState shiftStart) (some (hash28 0xd4))) goodSkip)
  , schedulerCase "skip: state-queue element under another policy" Reject (replaceRef 1 (elementOut otherHash "MIDGARD_CONFIRMED_STATE" (element 0 (confirmedState shiftStart) none)) goodSkip)
  , schedulerCase "skip: deposit node at the withdrawal address" Reject (replaceRef 3 (orderNodeWith depositHash (scriptAddress withdrawalHash) eventKey (orderLink none 0 (Constr 2 [facts undelivered]))) goodSkip)
  , schedulerCase "skip: deposit node under the withdrawal policy" Reject (replaceRef 3 (orderNodeWith withdrawalHash (scriptAddress depositHash) eventKey (orderLink none 0 (Constr 2 [facts undelivered]))) goodSkip)
  , schedulerCase
      "skip: deposit node with a reference script"
      Reject
      (replaceRef 3 ((orderNode depositHash undelivered) {txOutReferenceScript = Just (ScriptHash otherHash)}) goodSkip)
  , schedulerCase
      "skip: deposit node key is not the event's nonce"
      Reject
      (replaceRef 3 (orderNodeWith depositHash (scriptAddress depositHash) (bytes 32 0x31) (Constr 0 [Constr 1 [bData (bytes 32 0x31)], none, I 0, Constr 2 [facts undelivered]])) goodSkip)
  , schedulerCase
      "skip: deposit node token is not its key"
      Reject
      (replaceRef 3 (orderNodeWith depositHash (scriptAddress depositHash) (bytes 32 0x31) (orderLink none 0 (Constr 2 [facts undelivered]))) goodSkip)
  , schedulerCase
      "skip: deposit node is a filler"
      Reject
      (replaceRef 3 (orderNodeWith depositHash (scriptAddress depositHash) eventKey (orderLink none 0 (Constr 1 [bData opA]))) goodSkip)
  , schedulerCase
      "skip: deposit node protected until a negative time"
      Reject
      (replaceRef 3 (orderNodeWith depositHash (scriptAddress depositHash) eventKey (orderLink none (-1) (Constr 2 [facts undelivered]))) goodSkip)
  , schedulerCase
      "skip: deposit node with a successor below it"
      Reject
      (replaceRef 3 (orderNodeWith depositHash (scriptAddress depositHash) eventKey (orderLink (some (bytes 32 0x00)) 0 (Constr 2 [facts undelivered]))) goodSkip)
  , schedulerCase
      "skip: deposit node with a successor above it"
      Accept
      (replaceRef 3 (orderNodeWith depositHash (scriptAddress depositHash) eventKey (orderLink (some (bytes 32 0xff)) 0 (Constr 2 [facts undelivered]))) goodSkip)
  , schedulerCase
      "skip: deposit node with a short successor"
      Reject
      (replaceRef 3 (orderNodeWith depositHash (scriptAddress depositHash) eventKey (orderLink (some (bytes 31 0xff)) 0 (Constr 2 [facts undelivered]))) goodSkip)
  , schedulerCase
      "skip: tx order under another policy"
      Reject
      (replaceRef 3 (txOrderOutWith otherHash (txOrderDatum undelivered)) (skipJustAfter CitedTxOrder shiftStart undelivered))
  , schedulerCase
      "skip: an event constructor that does not exist"
      Reject
      (withRedeemer (schedulerRedeemer 0 0 (Constr 2 [I 2, I 1, I 1, I 1, I 0, Constr 3 [I 3]])) goodSkip)
  , schedulerCase
      "skip: no-event encoding"
      Reject
      (withRedeemer (schedulerRedeemer 0 0 (Constr 2 [I 2, I 1, I 1, I 1, I 0, Constr 0 []])) goodSkip)
  , schedulerCase
      "skip: hub policy's token under another name"
      Reject
      (replaceRef 0 (hubOut {txOutValue = value lovelace [(cs hubHash, TokenName "MIDGARD_HUB_ORACLX", 1)]}) goodSkip)
  , schedulerCase
      "skip: hub datum not inline"
      Reject
      (replaceRef 0 (hubOut {txOutDatum = OutputDatumHash (DatumHash (bytes 32 0x5f))}) goodSkip)
  , schedulerCase
      "skip: strike redeemer index -1"
      Reject
      (withRedeemer (schedulerRedeemer 0 0 (Constr 2 [I 2, I 1, I (-1), I 1, I 0, neglected CitedDeposit 3])) goodSkip)
  , schedulerCase
      "skip: strike redeemer index past the end"
      Reject
      (withRedeemer (schedulerRedeemer 0 0 (Constr 2 [I 2, I 1, I 2, I 1, I 0, neglected CitedDeposit 3])) goodSkip)
  , schedulerCase
      "skip: deposit node at the root position"
      Reject
      (replaceRef 3 (orderNodeWith depositHash (scriptAddress depositHash) "" (Constr 0 [Constr 0 [], none, I 0, Constr 2 [facts undelivered]])) goodSkip)
  , schedulerCase
      "skip: deposit node holds two of its token"
      Reject
      (replaceRef 3 ((orderNode depositHash undelivered) {txOutValue = value 10_000_000 [(cs depositHash, TokenName eventKey, 2)]}) goodSkip)
  , schedulerCase
      "skip: deposit node with a second token of the list policy"
      Reject
      (replaceRef 3 ((orderNode depositHash undelivered) {txOutValue = value 10_000_000 [(cs depositHash, TokenName eventKey, 1), (cs depositHash, TokenName "x", 1)]}) goodSkip)
  , schedulerCase
      "skip: withdrawal node at the deposit address"
      Reject
      (replaceRef 3 (orderNodeWith withdrawalHash (scriptAddress depositHash) eventKey (orderLink none 0 (Constr 2 [facts undelivered]))) (skipJustAfter CitedWithdrawal shiftStart undelivered))
  , schedulerCase
      "skip: tx order with a second asset"
      Reject
      (replaceRef 3 ((txOrderOut undelivered) {txOutValue = value 5_000_000 [(cs txOrderHash, TokenName eventKey, 1), (cs otherHash, TokenName "x", 1)]}) (skipJustAfter CitedTxOrder shiftStart undelivered))
  , schedulerCase
      "skip: tx order datum not inline"
      Reject
      (replaceRef 3 ((txOrderOut undelivered) {txOutDatum = OutputDatumHash (DatumHash (bytes 32 0x60))}) (skipJustAfter CitedTxOrder shiftStart undelivered))
  , schedulerCase "skip: new operator's node is another operator's" Reject (replaceRef 2 (activeNode opC (some opB)) goodSkip)
  , schedulerCase "skip: hub oracle at another script's address" Reject (replaceRef 0 (hubOut {txOutAddress = scriptAddress otherHash}) goodSkip)
  , schedulerCase
      "skip: hub oracle with a second asset"
      Reject
      (replaceRef 0 (hubOut {txOutValue = value lovelace [(cs hubHash, TokenName "MIDGARD_HUB_ORACLE", 1), (cs otherHash, TokenName "x", 1)]}) goodSkip)
  , schedulerCase
      "skip: deposit node protected past the largest time"
      Reject
      (replaceRef 3 (orderNodeWith depositHash (scriptAddress depositHash) eventKey (orderLink none 9_223_372_036_854_775_808 (Constr 2 [facts undelivered]))) goodSkip)
  , schedulerCase
      "skip: deposit node protected until the largest time"
      Accept
      (replaceRef 3 (orderNodeWith depositHash (scriptAddress depositHash) eventKey (orderLink none 9_223_372_036_854_775_807 (Constr 2 [facts undelivered]))) goodSkip)
  , schedulerCase
      "skip: deposit node at the list address with a stake credential"
      Reject
      (replaceRef 3 (orderNodeWith depositHash (Address (ScriptCredential (ScriptHash depositHash)) (Just (StakingHash (PubKeyCredential (PubKeyHash opA))))) eventKey (orderLink none 0 (Constr 2 [facts undelivered]))) goodSkip)
  , schedulerCase
      "skip: state-queue root's token is not the confirmed state's"
      Reject
      (replaceRef 1 (elementOut stateQueueHash "MIDGARD_CONFIRMED_STATZ" (element 0 (confirmedState shiftStart) none)) goodSkip)
  , schedulerCase "skip: state-queue block token without the block prefix" Reject (replaceRef 1 (stateQueueBlockWith ("MBLX" <> hash28 0xd4) [] shiftStart) goodSkip)
  , schedulerCase
      "skip: struck input index past the end"
      Reject
      (withRedeemer (schedulerRedeemer 0 0 (Constr 2 [I 2, I 2, I 1, I 1, I 0, neglected CitedDeposit 3])) goodSkip)
  , schedulerCase
      "skip: state-queue index past the end"
      Reject
      (withRedeemer (schedulerRedeemer 0 0 (Constr 2 [I 2, I 1, I 1, I 4, I 0, neglected CitedDeposit 3])) goodSkip)
  , schedulerCase
      "skip: event index past the end"
      Reject
      (withRedeemer (schedulerRedeemer 0 0 (Constr 2 [I 2, I 1, I 1, I 1, I 0, neglected CitedDeposit 4])) goodSkip)
  , schedulerCase
      "skip: strike redeemer with an unread field of another kind"
      (ShapeOnly "the scheduler reads the strike redeemer's operator, link and scheduler input index and checks each; the field at issue has one reader, the active-operators spend, whose decision on its own redeemer is its own")
      (withStrike (Constr 1 [B "junk", I 1, bData opB, none, I 0, I 0, I 0]) goodSkip)
  , schedulerCase
      "skip: block node with a sixth field"
      (ShapeOnly "a referenced state-queue block, written by the state queue; only its link and end_time are read")
      (replaceRef 1 (stateQueueBlockWith ("MBLC" <> hash28 0xd4) [I 0] shiftStart) goodSkip)
  , schedulerCase
      "skip: deposit link with a fifth field"
      (ShapeOnly "a referenced event-history node under its token; position, next, protected_until and the facts are read")
      (replaceRef 3 (orderNodeWith depositHash (scriptAddress depositHash) eventKey (Constr 0 [Constr 1 [bData eventKey], none, I 0, Constr 2 [facts undelivered], I 0])) goodSkip)
  , schedulerCase
      "skip: cited deposit with a second field"
      (ShapeOnly "the scheduler reads only the cited event's constructor and its reference index and checks the event they name; no script reads a second field, so it changes no decision")
      (withRedeemer (schedulerRedeemer 0 0 (Constr 2 [I 2, I 1, I 1, I 1, I 0, Constr 0 [I 3, B "junk"]])) goodSkip)
  , schedulerCase
      "skip: hub datum with a 25th field"
      (ShapeOnly "the hub oracle UTxO is authenticated by its token and its datum is written at deployment; the scheduler reads the fields it uses by position and a trailing field changes none of them")
      (replaceRef 0 (hubOutWith (Constr 0 (hubFields <> [I 0]))) goodSkip)
  , schedulerCase
      "skip: hub datum with an unused address of another kind"
      (ShapeOnly "the hub oracle UTxO is authenticated by its token and its datum is written at deployment; the scheduler reads the fields it uses by position and never the address at issue")
      (replaceRef 0 (hubOutWith (Constr 0 (take 10 hubFields <> [I 0] <> drop 11 hubFields))) goodSkip)
  , schedulerCase
      "skip: confirmed state with a ninth field"
      (ShapeOnly "a referenced state-queue root, written by the state queue; only end_time is read")
      (replaceRef 1 (stateQueueRootWith (Constr 0 (fieldsOf (confirmedState shiftStart) <> [I 0])) none) goodSkip)
  , schedulerCase
      "skip: tx order datum with a sixth field"
      (ShapeOnly "a referenced tx order under its policy's token; only inclusion_time is read")
      (replaceRef 3 (txOrderOutWith txOrderHash (Constr 0 (fieldsOf (txOrderDatum undelivered) <> [I 0]))) (skipJustAfter CitedTxOrder shiftStart undelivered))
  , schedulerCase
      "skip: deposit facts with an unused field of another kind"
      (ShapeOnly "a referenced event-history node under its token; event_id and inclusion_time are read")
      ( replaceRef
          3
          (orderNodeWith depositHash (scriptAddress depositHash) eventKey (orderLink none 0 (Constr 2 [Constr 0 [eventId, I undelivered, I 0, I 3_000_000, bData opA]])))
          goodSkip
      )
  ]
  where
    fieldsOf (Constr _ fs) = fs
    fieldsOf _ = []

-- RewindDueToSkippedOperator ------------------------------------------------------------

-- | Strike opB, first of [opB, opA]; the root links to opB and opA, last,
-- takes the next shift. References: [0] hub, [1] state-queue tail, [2] active
-- root, [3] opA's node, [4] event, [5] registered element.
rewindSkipTx :: Data -> Data -> TxOut -> Data -> Tx
rewindSkipTx = rewindSkipTxAt (thresholdOf undelivered + 1) undelivered

-- | 'rewindSkipTx' with the range starting at @from@ and the cited withdrawal
-- included at @inclusion@.
rewindSkipTxAt :: Integer -> Integer -> Data -> Data -> TxOut -> Data -> Tx
rewindSkipTxAt from inclusion mLast struckLink registered newDatum =
  emptyTx
    { inputs = [schedulerIn (activeOperator opB shiftStart), struckNode opB struckLink]
    , referenceInputs = refInputs [hubOut, stateQueueRoot shiftStart, activeRoot (some opB), activeNode opA none, citedOut CitedWithdrawal inclusion, registered]
    , outputs = [schedulerOut newDatum, activeNodeWith opB struckLink 1]
    , validRange = minute from
    , redeemers =
        [ (Spending schedulerRef, schedulerRedeemer 0 0 (Constr 3 [I 2, I 1, I 1, I 1, I 0, mLast, I 5, neglected CitedWithdrawal 4]))
        , (Spending struckRef, strikeRedeemer opB struckLink 0)
        ]
    }

-- | The rewind to the last node, the range starting at @from@ and the event
-- included at @inclusion@.
rewindToLastAt :: Integer -> Integer -> Tx
rewindToLastAt from inclusion = rewindSkipTxAt from inclusion (Constr 0 [I 3]) (some opA) registeredRoot (activeOperator opA (upperOf from))

skippedLastNodeDefect :: Expect
skippedLastNodeDefect =
  AikenDefect "scheduler.ak:282-323: the lazy let skips the strike validation when a last node is given; the port checks it (PORT-STATE, Aiken defects)"

rewindSkipUpper :: Integer
rewindSkipUpper = upperOf (thresholdOf undelivered + 1)

goodRewindSkip :: Tx
goodRewindSkip = rewindSkipTx (Constr 0 [I 3]) (some opA) registeredRoot (activeOperator opA rewindSkipUpper)

rewindSkipCases :: [Case]
rewindSkipCases =
  [ schedulerCase "rewind on skip: to the last node" Accept goodRewindSkip
  , schedulerCase "rewind on skip: the only member keeps the shift" Accept (rewindSkipTx none none registeredRoot (activeOperator opB rewindSkipUpper))
  , schedulerCase "rewind on skip: only member, but the struck node has a link" Reject (rewindSkipTx none (some opA) registeredRoot (activeOperator opB rewindSkipUpper))
  , schedulerCase "rewind on skip: only member, another operator appointed" Reject (rewindSkipTx none none registeredRoot (activeOperator opA rewindSkipUpper))
  , schedulerCase
      "rewind on skip: registered operator activates after the range"
      Accept
      (rewindSkipTx (Constr 0 [I 3]) (some opA) (registeredNode (rewindSkipUpper + 1)) (activeOperator opA rewindSkipUpper))
  , schedulerCase
      "rewind on skip: registered operator can activate"
      Reject
      (rewindSkipTx (Constr 0 [I 3]) (some opA) (registeredNode rewindSkipUpper) (activeOperator opA rewindSkipUpper))
  , schedulerCase "rewind on skip: root links to another operator" Reject (replaceRef 2 (activeRoot (some opC)) goodRewindSkip)
  , schedulerCase "rewind on skip: last node has a link" Reject (replaceRef 3 (activeNode opA (some opC)) goodRewindSkip)
  , schedulerCase "rewind on skip: last node is another operator's" Reject (replaceRef 3 (activeNode opC none) goodRewindSkip)
  , schedulerCase "rewind on skip: new start is not the upper bound" Reject (withOutputs [schedulerOut (activeOperator opA (rewindSkipUpper - 1)), activeNodeWith opB (some opA) 1] goodRewindSkip)
  , schedulerCase
      "rewind on skip to the last node: deposit after a block tail, beside a wallet input"
      Accept
      goodRewindSkip
        { inputs = [walletIn, schedulerIn (activeOperator opB shiftStart), struckNode opB (some opA)]
        , referenceInputs = refInputs [hubOut, stateQueueBlock shiftStart, activeRoot (some opB), activeNode opA none, citedOut CitedDeposit undelivered, registeredRoot]
        , outputs = [walletOut, schedulerOut (activeOperator opA rewindSkipUpper), activeNodeWith opB (some opA) 1]
        , redeemers =
            [ (Spending schedulerRef, schedulerRedeemer 1 1 (Constr 3 [I 2, I 2, I 1, I 1, I 0, Constr 0 [I 3], I 5, neglected CitedDeposit 4]))
            , (Spending struckRef, strikeRedeemer opB (some opA) 1)
            ]
        }
  , -- The Aiken build checks nothing of the strike when a last node is given
    -- (PORT-STATE, "Aiken defects the port does not copy"); each case below
    -- breaks one strike condition, which the port refuses.
    schedulerCase "rewind on skip to the last node: strike names another operator" skippedLastNodeDefect (withStrike (strikeRedeemer opC (some opA) 0) goodRewindSkip)
  , schedulerCase
      "rewind on skip to the last node: no strike, no event, before any threshold"
      skippedLastNodeDefect
      goodRewindSkip
        { inputs = [schedulerIn (activeOperator opB shiftStart)]
        , referenceInputs = refInputs [hubOut, stateQueueRoot shiftStart, activeRoot (some opB), activeNode opA none, registeredRoot, registeredRoot]
        , outputs = [schedulerOut (activeOperator opA (upperOf (shiftStart + 1)))]
        , validRange = minute (shiftStart + 1)
        , redeemers = [(Spending schedulerRef, schedulerRedeemer 0 0 (Constr 3 [I 2, I 1, I 1, I 1, I 0, Constr 0 [I 3], I 5, neglected CitedWithdrawal 4]))]
        }
  , schedulerCase
      "rewind on skip to the last node: struck input not at the active operators' credential"
      skippedLastNodeDefect
      goodRewindSkip {inputs = [schedulerIn (activeOperator opB shiftStart), TxInInfo struckRef ((activeNode opB (some opA)) {txOutAddress = scriptAddress otherHash})]}
  , schedulerCase "rewind on skip to the last node: struck node spent for a list transition" skippedLastNodeDefect (withStrike (Constr 0 []) goodRewindSkip)
  , schedulerCase "rewind on skip to the last node: strike names another scheduler input" skippedLastNodeDefect (withStrike (strikeRedeemer opB (some opA) 1) goodRewindSkip)
  , schedulerCase "rewind on skip to the last node: event the tail delivered" skippedLastNodeDefect (replaceRef 1 (stateQueueRoot undelivered) goodRewindSkip)
  , schedulerCase "rewind on skip to the last node: range starts at the threshold" skippedLastNodeDefect (rewindToLastAt (thresholdOf undelivered) undelivered)
  , schedulerCase
      "rewind on skip to the last node: event overdue only at the shift's end"
      skippedLastNodeDefect
      (rewindToLastAt (thresholdOf (shiftEnd - negligenceTimeout) + 1) (shiftEnd - negligenceTimeout))
  , schedulerCase
      "rewind on skip, only member: strike names another operator"
      Reject
      (withStrike (strikeRedeemer opC none 0) (rewindSkipTx none none registeredRoot (activeOperator opB rewindSkipUpper)))
  , schedulerCase
      "rewind on skip, only member: event not yet overdue"
      Reject
      (rewindSkipTx none none registeredRoot (activeOperator opB rewindSkipUpper)) {validRange = minute (thresholdOf undelivered), outputs = [schedulerOut (activeOperator opB (upperOf (thresholdOf undelivered))), activeNodeWith opB none 1]}
  , schedulerCase
      "rewind on skip: an option constructor that does not exist"
      Reject
      (withRedeemer (schedulerRedeemer 0 0 (Constr 3 [I 2, I 1, I 1, I 1, I 0, Constr 2 [I 3], I 5, neglected CitedWithdrawal 4])) goodRewindSkip)
  , schedulerCase
      "rewind on skip: None with a field"
      (ShapeOnly "only the option's constructor is read, None, which then requires the previous operator to keep the shift and the struck node to have no link; no script reads a field under None")
      ( withRedeemer
          (schedulerRedeemer 0 0 (Constr 3 [I 2, I 1, I 1, I 1, I 0, Constr 1 [I 3], I 5, neglected CitedWithdrawal 4]))
          (rewindSkipTx none none registeredRoot (activeOperator opB rewindSkipUpper))
      )
  ]

-- Operator removal ---------------------------------------------------------------------

data Reason = Retirement | Slashing

reasonData :: Reason -> Data
reasonData Retirement = Constr 0 []
reasonData Slashing = Constr 1 []

advancingSync :: Integer -> Data -> Data -> Data
advancingSync schedulerIndex anchor isLast = Constr 1 [I schedulerIndex, I 0, anchor, isLast]

removalRedeemer :: Reason -> BuiltinByteString -> Data -> Data
removalRedeemer Retirement op sync = Constr 3 [bData op, I 0, toData (refAt 0x09 0), I 0, I 0, false, sync]
removalRedeemer Slashing op sync = Constr 4 [Constr 0 [bData op, I 0, toData (refAt 0x09 0), I 0, Constr 0 [I 0]], sync]

-- | opB is removed from the active set. Redeemers: [0] the scheduler's spend,
-- [1] the active-operators mint.
removalTx :: Data -> Data -> [TxOut] -> Data -> POSIXTimeRange -> Tx
removalTx approach mintRedeemer refs outDatum validity =
  emptyTx
    { inputs = [schedulerIn (activeOperator opB shiftStart)]
    , referenceInputs = refInputs refs
    , outputs = [schedulerOut outDatum]
    , mint = [(cs activeHash, TokenName ("MACT" <> opB), -1)]
    , validRange = validity
    , redeemers = [(Spending schedulerRef, schedulerRedeemer 0 0 approach), (Minting (cs activeHash), mintRedeemer)]
    }

withMintRedeemer :: Data -> Tx -> Tx
withMintRedeemer r tx = tx {redeemers = [(p, if p == Minting (cs activeHash) then r else d) | (p, d) <- tx.redeemers]}

removalAt :: Integer
removalAt = shiftStart + 600_000

goToNextRemoval :: Reason -> Data -> Data -> Tx
goToNextRemoval reason anchor isLast =
  removalTx
    (Constr 4 [I 1, reasonData reason])
    (removalRedeemer reason opB (advancingSync 0 anchor isLast))
    []
    (activeOperator opA (upperOf removalAt))
    (minute removalAt)

goToNextRemovalCases :: [Case]
goToNextRemovalCases =
  [ schedulerCase "removal, next: retirement" Accept (goToNextRemoval Retirement (some opA) false)
  , schedulerCase "removal, next: slashing" Accept (goToNextRemoval Slashing (some opA) false)
  , schedulerCase "removal, next: anchor is another operator" Reject (goToNextRemoval Retirement (some opC) false)
  , schedulerCase "removal, next: anchor is the root" Reject (goToNextRemoval Retirement none false)
  , schedulerCase
      "removal, next: another operator retires"
      Reject
      (withMintRedeemer (removalRedeemer Retirement opC (advancingSync 0 (some opA) false)) (goToNextRemoval Retirement (some opA) false))
  , schedulerCase
      "removal, next: another operator is slashed"
      Reject
      (withMintRedeemer (removalRedeemer Slashing opC (advancingSync 0 (some opA) false)) (goToNextRemoval Slashing (some opA) false))
  , schedulerCase
      "removal, next: sync names another scheduler input"
      Reject
      (withMintRedeemer (removalRedeemer Retirement opB (advancingSync 1 (some opA) false)) (goToNextRemoval Retirement (some opA) false))
  , schedulerCase
      "removal, next: sync shows the operator inactive"
      Reject
      (withMintRedeemer (removalRedeemer Retirement opB (Constr 0 [I 0])) (goToNextRemoval Retirement (some opA) false))
  , schedulerCase
      "removal, next: retirement reason with a slashing redeemer"
      Reject
      (withMintRedeemer (removalRedeemer Slashing opB (advancingSync 0 (some opA) false)) (goToNextRemoval Retirement (some opA) false))
  , schedulerCase
      "removal, next: slashing reason with a retirement redeemer"
      Reject
      (withMintRedeemer (removalRedeemer Retirement opB (advancingSync 0 (some opA) false)) (goToNextRemoval Slashing (some opA) false))
  , schedulerCase
      "removal, next: mint redeemer index names the scheduler's"
      Reject
      (withRedeemer (schedulerRedeemer 0 0 (Constr 4 [I 0, reasonData Retirement])) (goToNextRemoval Retirement (some opA) false))
  , schedulerCase
      "removal, next: mint redeemer index -1"
      Reject
      (withRedeemer (schedulerRedeemer 0 0 (Constr 4 [I (-1), reasonData Retirement])) (goToNextRemoval Retirement (some opA) false))
  , schedulerCase
      "removal, next: new start is not the upper bound"
      Reject
      (withOutputs [schedulerOut (activeOperator opA removalAt)] (goToNextRemoval Retirement (some opA) false))
  , -- Aiken reads the unused start time (`validate_active_datums_and_get_info`
    -- passes it on), so it refuses this; it does not otherwise check the
    -- spent datum's shape (see "appoint first: spent NoActiveOperators with a
    -- field").
    schedulerCase
      "removal, next: spent start time of another kind"
      (ShapeOnly "the start time is not read on this arm, and a spent scheduler datum sits under the scheduler's token, which this validator only ever writes with an integer start time, so no chain holds this datum")
      (goToNextRemoval Retirement (some opA) false) {inputs = [schedulerIn (Constr 1 [bData opB, B "junk"])]}
  , schedulerCase "removal, next: spent datum NoActiveOperators" Reject (goToNextRemoval Retirement (some opA) false) {inputs = [schedulerIn noActiveOperators]}
  , schedulerCase
      "removal, next: slashing reason of another shape"
      (ShapeOnly "the scheduler reads the removal redeemer's constructor, operator and sync and checks each against its own redeemer; the field at issue has one reader, the active-operators mint, whose decision on its own redeemer is its own")
      ( withMintRedeemer
          (Constr 4 [Constr 0 [bData opB, I 0, toData (refAt 0x09 0), I 0, Constr 0 []], advancingSync 0 (some opA) false])
          (goToNextRemoval Slashing (some opA) false)
      )
  , schedulerCase
      "removal, next: mint redeemer index names another policy's mint"
      Reject
      ( (goToNextRemoval Retirement (some opA) false)
          { mint = [(cs activeHash, TokenName ("MACT" <> opB), -1), (cs otherHash, TokenName "x", 1)]
          , redeemers =
              [ (Spending schedulerRef, schedulerRedeemer 0 0 (Constr 4 [I 2, reasonData Retirement]))
              , (Minting (cs activeHash), removalRedeemer Retirement opB (advancingSync 0 (some opA) false))
              , (Minting (cs otherHash), removalRedeemer Retirement opB (advancingSync 0 (some opA) false))
              ]
          }
      )
  , schedulerCase
      "removal, next: anchor with a second field"
      (ShapeOnly "the scheduler reads the anchor option's constructor and key and checks them against the new operator; no script reads a second field, so it changes no decision")
      (withMintRedeemer (removalRedeemer Retirement opB (advancingSync 0 (Constr 0 [bData opA, I 0]) false)) (goToNextRemoval Retirement (some opA) false))
  , schedulerCase
      "removal, next: retirement with an unread field of another kind"
      (ShapeOnly "the scheduler reads the removal redeemer's constructor, operator and sync and checks each against its own redeemer; the field at issue has one reader, the active-operators mint, whose decision on its own redeemer is its own")
      (withMintRedeemer (Constr 3 [bData opB, B "junk", toData (refAt 0x09 0), I 0, I 0, false, advancingSync 0 (some opA) false]) (goToNextRemoval Retirement (some opA) false))
  , schedulerCase
      "removal, next: reason with a field"
      (ShapeOnly "the scheduler reads only the removal reason's constructor and checks it against the removal redeemer's constructor; no script reads a field under the reason, so it changes no decision")
      (withRedeemer (schedulerRedeemer 0 0 (Constr 4 [I 1, Constr 0 [B "junk"]])) (goToNextRemoval Retirement (some opA) false))
  ]

rewindRemoval :: Reason -> Data -> Data -> Data -> [TxOut] -> Data -> POSIXTimeRange -> Tx
rewindRemoval reason mLast anchor isLast refs outDatum =
  removalTx
    (Constr 5 [I 1, mLast, reasonData reason, I 0])
    (removalRedeemer reason opB (advancingSync 0 anchor isLast))
    refs
    outDatum

-- | The removed operator was the last member: references [0] registered element.
emptied :: Reason -> Data -> Data -> TxOut -> Data -> POSIXTimeRange -> Tx
emptied reason anchor isLast registered = rewindRemoval reason none anchor isLast [registered]

-- | Another operator remains, last: references [0] registered element, [1] opA's node.
goodEmptied :: Tx
goodEmptied = emptied Retirement none true registeredRoot noActiveOperators always

remaining :: Reason -> Data -> TxOut -> TxOut -> Data -> Tx
remaining reason isLast registered lastNode outDatum =
  rewindRemoval reason (Constr 0 [I 1]) none isLast [registered, lastNode] outDatum (minute removalAt)

rewindRemovalCases :: [Case]
rewindRemovalCases =
  [ schedulerCase "removal, rewind: last member retires, no range" Accept (emptied Retirement none true registeredRoot noActiveOperators always)
  , schedulerCase "removal, rewind: last member slashed" Accept (emptied Slashing none true registeredRoot noActiveOperators (minute removalAt))
  , schedulerCase
      "removal, rewind: last member, registered operator activates after the range"
      Accept
      (emptied Retirement none true (registeredNode (upperOf removalAt + 1)) noActiveOperators (minute removalAt))
  , schedulerCase
      "removal, rewind: last member, registered operator can activate"
      Reject
      (emptied Retirement none true (registeredNode (upperOf removalAt)) noActiveOperators (minute removalAt))
  , schedulerCase
      "removal, rewind: last member, registered node and no upper bound"
      Reject
      (emptied Retirement none true (registeredNode (upperOf removalAt + 1)) noActiveOperators always)
  , schedulerCase
      "removal, rewind: last member, exclusive upper bound at the activation"
      Accept
      (emptied Retirement none true (registeredNode (removalAt + 60_000)) noActiveOperators (minute removalAt))
  , schedulerCase "removal, rewind: last member, but the node had a link" Reject (emptied Retirement none false registeredRoot noActiveOperators always)
  , schedulerCase "removal, rewind: anchor is a node" Reject (emptied Retirement (some opA) true registeredRoot noActiveOperators always)
  , schedulerCase "removal, rewind: last member, an operator appointed" Reject (emptied Retirement none true registeredRoot (activeOperator opA (upperOf removalAt)) (minute removalAt))
  , schedulerCase "removal, rewind: NoActiveOperators with a field" Reject (emptied Retirement none true registeredRoot (Constr 0 [I 0]) always)
  , schedulerCase "removal, rewind: spent datum NoActiveOperators" Reject (emptied Retirement none true registeredRoot noActiveOperators always) {inputs = [schedulerIn noActiveOperators]}
  , schedulerCase
      "removal, rewind: another operator retires"
      Reject
      (withMintRedeemer (removalRedeemer Retirement opC (advancingSync 0 none true)) goodEmptied)
  , schedulerCase
      "removal, rewind: another operator is slashed"
      Reject
      (withMintRedeemer (removalRedeemer Slashing opC (advancingSync 0 none true)) (emptied Slashing none true registeredRoot noActiveOperators always))
  , schedulerCase
      "removal, rewind: retirement reason with a slashing redeemer"
      Reject
      (withMintRedeemer (removalRedeemer Slashing opB (advancingSync 0 none true)) goodEmptied)
  , schedulerCase
      "removal, rewind: slashing reason with a retirement redeemer"
      Reject
      (withMintRedeemer (removalRedeemer Retirement opB (advancingSync 0 none true)) (emptied Slashing none true registeredRoot noActiveOperators always))
  , schedulerCase
      "removal, rewind: sync names another scheduler input"
      Reject
      (withMintRedeemer (removalRedeemer Retirement opB (advancingSync 1 none true)) goodEmptied)
  , schedulerCase
      "removal, rewind: mint redeemer index names another policy's mint"
      Reject
      ( goodEmptied
          { mint = [(cs activeHash, TokenName ("MACT" <> opB), -1), (cs otherHash, TokenName "x", 1)]
          , redeemers =
              [ (Spending schedulerRef, schedulerRedeemer 0 0 (Constr 5 [I 2, none, reasonData Retirement, I 0]))
              , (Minting (cs activeHash), removalRedeemer Retirement opB (advancingSync 0 none true))
              , (Minting (cs otherHash), removalRedeemer Retirement opB (advancingSync 0 none true))
              ]
          }
      )
  , schedulerCase "removal, rewind: to the last node" Accept (remaining Retirement false registeredRoot (activeNode opA none) (activeOperator opA (upperOf removalAt)))
  , schedulerCase "removal, rewind: to the last node, slashed" Accept (remaining Slashing false registeredRoot (activeNode opA none) (activeOperator opA (upperOf removalAt)))
  , schedulerCase "removal, rewind: to the last node, but none remains" Reject (remaining Retirement true registeredRoot (activeNode opA none) (activeOperator opA (upperOf removalAt)))
  , schedulerCase "removal, rewind: last node has a link" Reject (remaining Retirement false registeredRoot (activeNode opA (some opC)) (activeOperator opA (upperOf removalAt)))
  , schedulerCase "removal, rewind: last node is another operator's" Reject (remaining Retirement false registeredRoot (activeNode opA none) (activeOperator opC (upperOf removalAt)))
  , schedulerCase "removal, rewind: new start is not the upper bound" Reject (remaining Retirement false registeredRoot (activeNode opA none) (activeOperator opA removalAt))
  , schedulerCase
      "removal, rewind: registered operator can activate"
      Reject
      (remaining Retirement false (registeredNode removalAt) (activeNode opA none) (activeOperator opA (upperOf removalAt)))
  , schedulerCase "removal, rewind: output with no operators while one remains" Reject (remaining Retirement false registeredRoot (activeNode opA none) noActiveOperators)
  ]

-- AppointFirstOperator ------------------------------------------------------------------

appointAt :: Integer
appointAt = shiftStart + 5_000

-- | References: [0] opA's node, [1] registered element.
appointTx :: Data -> TxOut -> TxOut -> Data -> Tx
appointTx datum node registered outDatum =
  spendTx datum (schedulerRedeemer 0 0 (Constr 6 [I 0, I 1])) [node, registered] [schedulerOut outDatum] (minute appointAt)

goodAppoint :: Tx
goodAppoint = appointTx noActiveOperators (activeNode opA none) registeredRoot (activeOperator opA (upperOf appointAt))

appointCases :: [Case]
appointCases =
  [ schedulerCase "appoint first: no registered operator" Accept goodAppoint
  , schedulerCase
      "appoint first: registered operator activates after the range"
      Accept
      (appointTx noActiveOperators (activeNode opA none) (registeredNode (upperOf appointAt + 1)) (activeOperator opA (upperOf appointAt)))
  , schedulerCase
      "appoint first: registered operator can activate"
      Reject
      (appointTx noActiveOperators (activeNode opA none) (registeredNode (upperOf appointAt)) (activeOperator opA (upperOf appointAt)))
  , schedulerCase "appoint first: an operator is appointed already" Reject (appointTx (activeOperator opB shiftStart) (activeNode opA none) registeredRoot (activeOperator opA (upperOf appointAt)))
  , schedulerCase "appoint first: node has a link" Reject (appointTx noActiveOperators (activeNode opA (some opB)) registeredRoot (activeOperator opA (upperOf appointAt)))
  , schedulerCase "appoint first: node of another operator" Reject (appointTx noActiveOperators (activeNode opB none) registeredRoot (activeOperator opA (upperOf appointAt)))
  , schedulerCase "appoint first: new start is not the upper bound" Reject (appointTx noActiveOperators (activeNode opA none) registeredRoot (activeOperator opA appointAt))
  , schedulerCase "appoint first: output NoActiveOperators" Reject (appointTx noActiveOperators (activeNode opA none) registeredRoot noActiveOperators)
  , schedulerCase "appoint first: no validity range" Reject goodAppoint {validRange = always}
  , schedulerCase "appoint first: spent NoActiveOperators with a field" Accept (appointTx (Constr 0 [I 0]) (activeNode opA none) registeredRoot (activeOperator opA (upperOf appointAt)))
  , schedulerCase
      "appoint first: last node's None link with a field"
      (ShapeOnly "a referenced active-operators node, written by that validator; the link's constructor is all that is read")
      (appointTx noActiveOperators (activeNode opA (Constr 1 [I 0])) registeredRoot (activeOperator opA (upperOf appointAt)))
  , schedulerCase
      "appoint first: approach with a third field"
      (ShapeOnly "no script reads it in this transaction")
      (withRedeemer (schedulerRedeemer 0 0 (Constr 6 [I 0, I 1, B "junk"])) goodAppoint)
  ]

-- Other purposes -----------------------------------------------------------------------

{- | The accepted end of shift with, beside it, what another purpose needs of
this script (a mint under its hash, a withdrawal or a certificate of its
credential) under the spend's redeemer: the purpose alone differs.
-}
otherPurposes :: [Case]
otherPurposes =
  [ Case "minting purpose" parameters (mintingContext mintTx (cs schedulerHash)) Reject
  , Case "rewarding purpose" parameters (rewardingContext rewardTx credential) Reject
  , Case "certifying purpose" parameters (certifyingContext certTx 0) Reject
  , -- `Testing.Tx` does not model votes or proposals: these two contexts add
    -- them by hand to the end-of-shift transaction, the scheduler's own
    -- spending redeemer kept.
    Case "voting purpose" parameters (byHand (Voting voter) (VotingScript voter) (\i -> i {txInfoVotes = AssocMap.singleton voter (AssocMap.singleton action VoteYes)})) Reject
  , Case "proposing purpose" parameters (byHand (Proposing 0 proposal) (ProposingScript 0 proposal) (\i -> i {txInfoProposalProcedures = [proposal]})) Reject
  ]
  where
    redeemer = schedulerRedeemer 0 0 (endOfShift 0)
    voter = DRepVoter (DRepCredential credential)
    action = GovernanceActionId (TxId (bytes 32 0x0a)) 0
    proposal = ProposalProcedure (Lovelace 100_000_000_000) credential (TreasuryWithdrawals (AssocMap.singleton credential (Lovelace 1)) (Just (ScriptHash schedulerHash)))
    byHand purpose info extend =
      let base = txInfo goodEndOfShift
          allRedeemers = AssocMap.unsafeFromList (AssocMap.toList (txInfoRedeemers base) <> [(purpose, Redeemer (dataToBuiltinData redeemer))])
       in ScriptContext (extend base {txInfoRedeemers = allRedeemers}) (Redeemer (dataToBuiltinData redeemer)) info
    credential = ScriptCredential (ScriptHash schedulerHash)
    mintTx = goodEndOfShift {mint = (cs schedulerHash, TokenName "x", 1) : goodEndOfShift.mint, redeemers = (Minting (cs schedulerHash), redeemer) : goodEndOfShift.redeemers}
    rewardTx = goodEndOfShift {withdrawals = [(credential, 0)], redeemers = (Rewarding credential, redeemer) : goodEndOfShift.redeemers}
    cert = TxCertRegStaking credential Nothing
    certTx = goodEndOfShift {certs = [cert], redeemers = (Certifying 0 cert, redeemer) : goodEndOfShift.redeemers}

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "scheduler.spend"
    [ differentialPort ledger "scheduler.spend.spend" spendCases
    , differentialPort ledger "scheduler.spend.else" otherPurposes
    ]

spendCases :: [Case]
spendCases =
    endOfShiftCases
      <> rewindEndCases
      <> skipCases
      <> rewindSkipCases
      <> goToNextRemovalCases
      <> rewindRemovalCases
      <> appointCases
      <> [ schedulerCase "spent output has no datum" Reject goodEndOfShift {inputs = [TxInInfo schedulerRef ((schedulerOut noActiveOperators) {txOutDatum = NoOutputDatum})]}
         ]
