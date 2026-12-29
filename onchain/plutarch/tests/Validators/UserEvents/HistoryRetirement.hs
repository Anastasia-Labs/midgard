{- | Cases for @user_events/history_retirement.retirement_observer@.

Accepting proofs are built here: the MPF inclusion roots and the MMR roots are
computed by a Haskell model of @mpf_fast@ and @mmr@ over plutus-tx's
@blake2b_256@ and @serialiseData@, then checked by both builds.
-}
module Validators.UserEvents.HistoryRetirement (
  tests,
  -- * Fixtures shared with the retention cases
  bytes,
  hash28,
  bData,
  inline,
  refAt,
  scriptAddress,
  keyAddress,
  hubHash,
  hubIn,
  hubOut,
  hubDatum,
  hubCs,
  hubName,
  depositHash,
  withdrawalHash,
  ownerHash,
  linkData,
  optionData,
  positionData,
  keyOf,
  eventId,
  complete,
  closed,
  kindData,
  ListKind (..),
  listAddress,
  listPolicy,
  at,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Bits (testBit)
import Data.List (elemIndex, nub, sort, sortOn)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe)
import Data.Word (Word8)
import PlutusLedgerApi.V3
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "history retirement observer"
    [ differentialPort ledger "user_events/history_retirement.retirement_observer.withdraw" withdrawCases
    , differentialPort ledger "user_events/history_retirement.retirement_observer.else" elseCases
    ]

-- Hashes and addresses ---------------------------------------------------------

bytes :: Int -> Word8 -> BuiltinByteString
bytes n w = toBuiltin (BS.replicate n w)

hash28 :: Word8 -> BuiltinByteString
hash28 = bytes 28

bData :: BuiltinByteString -> Data
bData = B . fromBuiltin

inline :: Data -> OutputDatum
inline d = OutputDatum (Datum (dataToBuiltinData d))

refAt :: Word8 -> Integer -> TxOutRef
refAt w = TxOutRef (TxId (bytes 32 w))

scriptAddress :: BuiltinByteString -> Address
scriptAddress h = Address (ScriptCredential (ScriptHash h)) Nothing

keyAddress :: BuiltinByteString -> Address
keyAddress h = Address (PubKeyCredential (PubKeyHash h)) Nothing

hubHash, stateQueueHash, retentionHash, reserveHash, reserveObserverHash, depositHash, withdrawalHash, observerHash, ownerHash, refundHash, tokHash, strangerHash :: BuiltinByteString
hubHash = hash28 0x11
stateQueueHash = hash28 0x12
retentionHash = hash28 0x22
reserveHash = hash28 0x33
reserveObserverHash = hash28 0x34
depositHash = hash28 0x51
withdrawalHash = hash28 0x52
observerHash = hash28 0x55
ownerHash = hash28 0x66
refundHash = hash28 0x67
tokHash = hash28 0xaa
strangerHash = hash28 0x30

hubCs, stateQueueCs, tokCs :: CurrencySymbol
hubCs = CurrencySymbol hubHash
stateQueueCs = CurrencySymbol stateQueueHash
tokCs = CurrencySymbol tokHash

hubName, confirmedName, tokName, tok2Name :: TokenName
hubName = TokenName "MIDGARD_HUB_ORACLE"
confirmedName = TokenName "MIDGARD_CONFIRMED_STATE"
tokName = TokenName "tok"
tok2Name = TokenName "tol"

retentionAddress, reserveAddress, ownerAddress, refundAddress :: Address
retentionAddress = scriptAddress retentionHash
reserveAddress = scriptAddress reserveHash
ownerAddress = keyAddress ownerHash
refundAddress = keyAddress refundHash

observerCred :: Credential
observerCred = ScriptCredential (ScriptHash observerHash)

data ListKind = DepositList | WithdrawalList
  deriving stock (Eq, Show)

listPolicy :: ListKind -> BuiltinByteString
listPolicy DepositList = depositHash
listPolicy WithdrawalList = withdrawalHash

listAddress :: ListKind -> Address
listAddress = scriptAddress . listPolicy

listCs :: ListKind -> CurrencySymbol
listCs = CurrencySymbol . listPolicy

kindData :: ListKind -> Data
kindData DepositList = Constr 0 []
kindData WithdrawalList = Constr 1 []

-- | The validity range [99,900, 100,000]: protection runs to 100,200.
closed :: Integer -> Integer -> POSIXTimeRange
closed a b = Interval (LowerBound (Finite (POSIXTime a)) True) (UpperBound (Finite (POSIXTime b)) True)

-- Hub oracle and confirmed state -------------------------------------------------

{- | `hub.Datum`, 24 fields: 4 state_queue, 7 deposit, 8 withdrawal, 17
deposit_addr, 18 withdrawal_addr, 20 reserve_addr, 21 reserve_observer.
-}
hubDatum :: Data
hubDatum =
  Constr 0 $
    fmap bData [hash28 0x44, hash28 0x45, hash28 0x46, hash28 0x47, stateQueueHash, hash28 0x49, hash28 0x50, depositHash, withdrawalHash, hash28 0x53]
      <> fmap (toData . scriptAddress . hash28) [0x60 .. 0x66]
      <> [ toData (listAddress DepositList)
         , toData (listAddress WithdrawalList)
         , toData (scriptAddress (hash28 0x53))
         , toData reserveAddress
         , bData reserveObserverHash
         , bData (hash28 0x54)
         , toData (scriptAddress (hash28 0x54))
         ]

hubOut :: Data -> TxOut
hubOut d = TxOut (scriptAddress hubHash) (value 2_000_000 [(hubCs, hubName, 1)]) (inline d) Nothing

hubIn :: TxInInfo
hubIn = TxInInfo (refAt 0x03 0) (hubOut hubDatum)

endTime :: Integer
endTime = 2_000

-- | `Element { Root { ConfirmedState }, None }` under the confirmed-state token.
confirmedDatum :: ByteString -> Data
confirmedDatum mmrRoot =
  Constr 0 [Constr 0 [Constr 0 [bData (bytes 32 1), bData (bytes 32 2), bData (bytes 32 3), I 0, I endTime, I 1, I 1, B mmrRoot]], Constr 1 []]

confirmedOut :: Data -> TxOut
confirmedOut d = TxOut (scriptAddress stateQueueHash) (value 2_000_000 [(stateQueueCs, confirmedName, 1)]) (inline d) Nothing

confirmedRef :: TxOutRef
confirmedRef = refAt 0x04 0

-- List nodes ---------------------------------------------------------------------

positionData :: Maybe BuiltinByteString -> Data
positionData = maybe (Constr 0 []) (\k -> Constr 1 [bData k])

optionData :: Maybe BuiltinByteString -> Data
optionData = maybe (Constr 1 []) (\k -> Constr 0 [bData k])

-- | `Link { position, next, protected_until, payload }`.
linkData :: Maybe BuiltinByteString -> Maybe BuiltinByteString -> Integer -> Data -> Data
linkData position next protected payload = Constr 0 [positionData position, optionData next, I protected, payload]

eventId :: Word8 -> Integer -> TxOutRef
eventId w = TxOutRef (TxId (bytes 32 w))

-- | `user_events.out_ref_to_nonce`.
keyOf :: TxOutRef -> BuiltinByteString
keyOf ref = Builtins.blake2b_256 (Builtins.serialiseData (dataToBuiltinData (toData ref)))

-- | `Facts { event_id, inclusion_time, location, structural_lovelace, structural_refund_key }`.
factsData :: TxOutRef -> Integer -> Data -> Integer -> Data
factsData ref inclusion location structural = Constr 0 [toData ref, I inclusion, location, I structural, bData ownerHash]

data Dep = Dep
  { depId :: TxOutRef
  , depLovelace :: Integer
  , depTokens :: [(CurrencySymbol, TokenName, Integer)]
  , depStructural :: Integer
  , depInclusion :: Integer
  }

dep :: Integer -> Dep
dep i = Dep {depId = eventId 0x70 i, depLovelace = 10_000_000, depTokens = [], depStructural = 3_000_000, depInclusion = 1_000}

depositPayload :: TxOutRef -> Data
depositPayload ref = Constr 0 [Constr 0 [toData ref, Constr 0 [toData ownerAddress, I 0, Constr 1 []]]]

data Purpose = Direct | Refund Data

data Shape = PEmpty | PLeaf0 | PLeaf1 | PDeep | PNegativeFork

data Wd = Wd
  { wdId :: TxOutRef
  , wdLocked :: Integer
  , wdTarget :: Integer
  , wdTokens :: [(CurrencySymbol, TokenName, Integer)]
  , wdPurpose :: Purpose
  , wdShape :: Shape
  , wdExternal :: Bool
  , wdInclusion :: Integer
  , wdL2Value :: Maybe Data
  }

wd :: Integer -> Wd
wd i =
  Wd
    { wdId = eventId 0x90 i
    , wdLocked = 5_000_000
    , wdTarget = 8_000_000
    , wdTokens = []
    , wdPurpose = Direct
    , wdShape = PEmpty
    , wdExternal = False
    , wdInclusion = 1_000
    , wdL2Value = Nothing
    }

-- | `NonExistentWithdrawalUtxo`.
invalid :: Data
invalid = Constr 1 []

l2ValueOf :: Wd -> Data
l2ValueOf w = fromMaybe (toData (value w.wdTarget w.wdTokens)) w.wdL2Value

-- | `WithdrawalBody { l2_outref, l2_owner, l2_value, l1_address, l1_datum }`.
bodyData :: Wd -> Data
bodyData w = Constr 0 [toData w.wdId, bData ownerHash, l2ValueOf w, toData ownerAddress, toData NoOutputDatum]

signatureData :: Data
signatureData = List [bData (bytes 32 0x5a), bData (bytes 64 0x5b)]

-- | `WithdrawalInfo { body, signature, validity: WithdrawalIsValid }`.
infoData :: Wd -> Data
infoData w = Constr 0 [bodyData w, signatureData, Constr 0 []]

withdrawalPayload :: Wd -> Data
withdrawalPayload w = Constr 1 [Constr 0 [toData w.wdId, infoData w], toData refundAddress, toData NoOutputDatum]

-- | The retained datum of an external payload: `EventData { key, payload, reclaim }`.
retainedDatum :: Wd -> Data
retainedDatum w = Constr 0 [bData (keyOf w.wdId), withdrawalPayload w, toData (PubKeyCredential (PubKeyHash ownerHash))]

wdLocation :: Wd -> Data
wdLocation w
  | w.wdExternal = Constr 1 [B (blake (serialise (retainedDatum w)))]
  | otherwise = Constr 0 [withdrawalPayload w]

data Spec = SDep Dep | SWd Wd

specKey :: Spec -> BuiltinByteString
specKey (SDep d) = keyOf d.depId
specKey (SWd w) = keyOf w.wdId

-- | The node's position, value and payload in the list of the given kind.
data Node = Node (Maybe BuiltinByteString) Value Data

specNode :: ListKind -> Spec -> Node
specNode kind spec = case spec of
  SDep d ->
    Node (Just key) (value d.depLovelace ((listCs kind, TokenName key, 1) : d.depTokens)) (Constr 2 [factsData d.depId d.depInclusion (Constr 0 [depositPayload d.depId]) d.depStructural])
  SWd w ->
    Node (Just key) (value w.wdLocked [(listCs kind, TokenName key, 1)]) (Constr 2 [factsData w.wdId w.wdInclusion (wdLocation w) 0])
  where
    key = specKey spec

rootNode :: ListKind -> Node
rootNode kind = Node Nothing (value 3_000_000 [(listCs kind, TokenName "", 1)]) (Constr 0 [])

nodeOut :: ListKind -> Maybe BuiltinByteString -> Integer -> Node -> TxOut
nodeOut kind next protected (Node position v payload) =
  TxOut (listAddress kind) v (inline (linkData position next protected payload)) Nothing

-- | The list input at chain position i.
nodeRef :: Int -> TxOutRef
nodeRef i = refAt 0x20 (toInteger i)

walletRef, reserveRef :: TxOutRef
walletRef = refAt 0x00 0
reserveRef = refAt 0xf0 0

-- Scenarios ------------------------------------------------------------------------

data Setup = Setup
  { kind :: ListKind
  , wallet :: Bool
  , orders :: [Spec]
  , cuts :: [(Int, Int)]
  -- ^ (the predecessor's position in the list, counting the root as 0; the
  -- number of nodes removed after it)
  , sharedBlock :: Bool
  -- ^ every withdrawal proved in one block
  }

deposits :: [Dep] -> Setup
deposits ds = Setup {kind = DepositList, wallet = False, orders = SDep <$> ds, cuts = [(0, length ds)], sharedBlock = False}

withdrawals' :: [Wd] -> Setup
withdrawals' ws = Setup {kind = WithdrawalList, wallet = False, orders = SWd <$> ws, cuts = [(0, length ws)], sharedBlock = False}

-- | A transaction, the observer's redeemer and the parameters' kind.
data Scenario = Scenario {scTx :: Tx, scArgs :: Data, scKind :: ListKind}

scenario :: Setup -> Scenario
scenario setup =
  Scenario
    { scTx =
        emptyTx
          { inputs = [TxInInfo walletRef (TxOut ownerAddress (adaValue 20_000_000) NoOutputDatum Nothing) | setup.wallet] <> listInputs <> extraInputs
          , referenceInputs = [hubIn, TxInInfo confirmedRef (confirmedOut (confirmedDatum mmrRoot))] <> retainedRefs
          , outputs = continued <> armOutputs
          , mint = [(listCs setup.kind, TokenName k, -1) | Node (Just k) _ _ <- removedNodes]
          , withdrawals = [(observerCred, 0), (ScriptCredential (ScriptHash (listPolicy setup.kind)), 0)] <> extraWithdrawals
          , validRange = closed 99_900 100_000
          , redeemers = extraRedeemers
          }
    , scArgs = Constr 0 [I 0, action]
    , scKind = setup.kind
    }
  where
    chain = rootNode setup.kind : fmap (specNode setup.kind) sortedOrders
    sortedOrders = sortOn specKey setup.orders
    keyAt i = case chain !! i of Node k _ _ -> k
    nextOf i = if i + 1 < length chain then keyAt (i + 1) else Nothing
    spent = sort (concat [p : [p + 1 .. p + c] | (p, c) <- setup.cuts])
    listInputs = [TxInInfo (nodeRef i) (nodeOut setup.kind (nextOf i) 200 (chain !! i)) | i <- spent]
    offset = if setup.wallet then 1 else 0
    inputIndex i = toInteger (offset + fromMaybe (error "not spent") (elemIndex i spent))
    segments =
      [ Constr 0 [I (inputIndex p), I s, List [I (inputIndex j) | j <- [p + 1 .. p + c]]]
      | (s, (p, c)) <- zip [0 ..] setup.cuts
      ]
    continued = [nodeOut setup.kind (nextOf (p + c)) 100_200 (chain !! p) | (p, c) <- setup.cuts]
    removedPositions = [j | (p, c) <- setup.cuts, j <- [p + 1 .. p + c]]
    removedNodes = (chain !!) <$> removedPositions
    removedSpecs = (\j -> sortedOrders !! (j - 1)) <$> removedPositions
    base = toInteger (length continued)
    -- The deposit arm.
    removedDeps = [d | SDep d <- removedSpecs]
    removedWds = [w | SWd w <- removedSpecs]
    isDeposit = not (null removedDeps)
    refundIndices = go (base + 1) removedDeps
      where
        go _ [] = []
        go n (d : ds)
          | d.depStructural == 0 = -1 : go n ds
          | otherwise = n : go (n + 1) ds
    absorbed = sum [d.depLovelace - d.depStructural | d <- removedDeps]
    absorbedTokens = mergeTokens (concatMap (.depTokens) removedDeps)
    depositOutputs =
      -- A ledger output holds some lovelace, even where a case makes the
      -- absorbed or refunded amount nothing or less.
      TxOut reserveAddress (value (max 1 absorbed) absorbedTokens) NoOutputDatum Nothing
        : [TxOut ownerAddress (adaValue (max 1 d.depStructural)) NoOutputDatum Nothing | d <- removedDeps, d.depStructural /= 0]
    -- The withdrawal arm.
    blocks = if setup.sharedBlock then [removedWds] else (: []) <$> removedWds
    proved = proveBlocks blocks
    items =
      [ Constr 0 [I (base + toInteger j), I b, ext, List (stepData <$> steps), purposeData w]
      | (j, (w, b, steps)) <- zip [0 :: Int ..] proved.itemProofs
      , let ext = if w.wdExternal then Constr 0 [I (retainedIndex w)] else Constr 1 []
      ]
    externals = [w | w <- removedWds, w.wdExternal]
    retainedRefs = [TxInInfo (refAt 0xe0 (toInteger n)) (TxOut retentionAddress (adaValue 2_000_000) (inline (retainedDatum w)) Nothing) | (n, w) <- zip [0 :: Int ..] externals]
    retainedIndex w = 2 + toInteger (fromMaybe (error "not external") (elemIndex (keyOf w.wdId) (keyOf . (.wdId) <$> externals)))
    payouts =
      [ case w.wdPurpose of
          Direct -> TxOut ownerAddress (value w.wdTarget w.wdTokens) NoOutputDatum Nothing
          Refund _ -> TxOut refundAddress (adaValue w.wdLocked) NoOutputDatum Nothing
      | w <- removedWds
      ]
    deficitAda = sum [w.wdTarget - w.wdLocked | w <- removedWds, Direct <- [w.wdPurpose]]
    deficitTokens = mergeTokens (concat [w.wdTokens | w <- removedWds, Direct <- [w.wdPurpose]])
    owes = deficitAda /= 0 || not (null deficitTokens)
    mmrRoot = if isDeposit then BS.replicate 32 0 else proved.root
    armOutputs = if isDeposit then depositOutputs else payouts
    extraInputs = [TxInInfo reserveRef (TxOut reserveAddress (value 50_000_000 [(tokCs, tokName, 100), (tokCs, tok2Name, 100)]) NoOutputDatum Nothing) | not isDeposit, owes]
    extraWithdrawals = [(ScriptCredential (ScriptHash reserveObserverHash), 0) | not isDeposit, owes]
    extraRedeemers = [(Rewarding (ScriptCredential (ScriptHash reserveObserverHash)), directWithdrawal (deficitData deficitAda deficitTokens)) | not isDeposit, owes]
    action
      | isDeposit = Constr 0 [I 1, List segments, List (I <$> refundIndices), I base]
      | otherwise = Constr 1 [I 1, List segments, List items, List proved.witnesses]

-- | `reserve.DirectWithdrawal { hub_ref_input_index, authorized_deficit, reserve_output_indices }`.
directWithdrawal :: Data -> Data
directWithdrawal deficit = Constr 0 [I 0, deficit, List []]

purposeData :: Wd -> Data
purposeData w = case w.wdPurpose of
  Direct -> Constr 0 []
  Refund validity -> Constr 1 [validity]

-- | Token entries summed per asset, ascending.
mergeTokens :: [(CurrencySymbol, TokenName, Integer)] -> [(CurrencySymbol, TokenName, Integer)]
mergeTokens ts = [(cs, tn, q) | ((cs, tn), q) <- M.toAscList (M.fromListWith (+) [((cs, tn), q) | (cs, tn, q) <- ts])]

-- | `build_value_data(ada, tokens)`.
deficitData :: Integer -> [(CurrencySymbol, TokenName, Integer)] -> Data
deficitData ada ts =
  Map $
    [(B "", Map [(B "", I ada)]) | ada /= 0]
      <> [ (toData cs, Map [(toData tn, I q) | (cs', tn, q) <- ts, cs' == cs])
         | cs <- nub [cs | (cs, _, _) <- ts]
         ]

{- | Adds the redeemers the ledger requires (L17) that the description leaves
out: one for every spent script input, minted policy and script withdrawal.
The observer reads none of them but the reserve observer's.
-}
complete :: Tx -> Tx
complete tx = tx {redeemers = tx.redeemers <> [(p, Constr 0 []) | p <- needed, p `notElem` (fst <$> tx.redeemers)]}
  where
    needed =
      [Spending (txInInfoOutRef i) | i <- tx.inputs, ScriptCredential _ <- [addressCredential (txOutAddress (txInInfoResolved i))]]
        <> nub [Minting cs | (cs, _, _) <- tx.mint]
        <> [Rewarding c | (c@(ScriptCredential _), _) <- tx.withdrawals]

paramsFor :: ListKind -> [Data]
paramsFor kind = [bData hubHash, kindData kind, toData retentionAddress, I 200, I 1_000, I 15_000, I 1_024]

caseOf :: String -> Expect -> Scenario -> Case
caseOf label verdict sc =
  Case
    { name = label
    , params = paramsFor sc.scKind
    , scriptContext = rewardingContext (complete (sc.scTx) {redeemers = (Rewarding observerCred, sc.scArgs) : sc.scTx.redeemers}) observerCred
    , expect = verdict
    }

-- | Changes the transaction.
tweak :: (Tx -> Tx) -> Scenario -> Scenario
tweak f sc = sc {scTx = f sc.scTx}

-- | Changes the observer's redeemer at a path of field indices.
args :: [Int] -> (Data -> Data) -> Scenario -> Scenario
args path f sc = sc {scArgs = at path f sc.scArgs}

-- | The part of a `Data` at a path: field indices of a `Constr`, element indices of a `List`.
at :: [Int] -> (Data -> Data) -> Data -> Data
at [] f d = f d
at (i : is) f (Constr t fs) = Constr t (modifyAt i (at is f) fs)
at (i : is) f (List xs) = List (modifyAt i (at is f) xs)
at _ _ d = error ("no field to change in " <> show d)

modifyAt :: Int -> (a -> a) -> [a] -> [a]
modifyAt i f xs = case splitAt i xs of
  (before, x : after) -> before <> (f x : after)
  _ -> error "modifyAt: no such element"

-- | Changes output i.
output :: Int -> (TxOut -> TxOut) -> Tx -> Tx
output i f tx = tx {outputs = modifyAt i f tx.outputs}

-- | Changes the spent input with this reference.
input :: TxOutRef -> (TxOut -> TxOut) -> Tx -> Tx
input ref f tx = tx {inputs = [if txInInfoOutRef i == ref then i {txInInfoResolved = f (txInInfoResolved i)} else i | i <- tx.inputs]}

-- | Changes the reference input with this reference.
reference :: TxOutRef -> (TxOut -> TxOut) -> Tx -> Tx
reference ref f tx = tx {referenceInputs = [if txInInfoOutRef i == ref then i {txInInfoResolved = f (txInInfoResolved i)} else i | i <- tx.referenceInputs]}

-- | Changes an output's inline datum.
datumOf :: (Data -> Data) -> TxOut -> TxOut
datumOf f out = case txOutDatum out of
  OutputDatum (Datum d) -> out {txOutDatum = inline (f (Builtins.builtinDataToData d))}
  _ -> error "datumOf: no inline datum"

onConstr :: (Integer -> [Data] -> Data) -> Data -> Data
onConstr f (Constr t fs) = f t fs
onConstr _ d = error ("expected Constr, got " <> show d)

onList :: ([Data] -> Data) -> Data -> Data
onList f (List xs) = f xs
onList _ d = error ("expected List, got " <> show d)

onSingleton :: (Data -> Data) -> Data -> Data
onSingleton f (List [x]) = f x
onSingleton _ d = error ("expected singleton List, got " <> show d)

-- MPF model (lib/midgard/common/mpf-fast.ak) -----------------------------------------

blake :: ByteString -> ByteString
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

serialise :: Data -> ByteString
serialise = Builtins.fromBuiltin . Builtins.serialiseData . dataToBuiltinData

data Step
  = SBranch Integer ByteString
  | SFork Integer Integer ByteString ByteString
  | SLeaf Integer ByteString ByteString

stepData :: Step -> Data
stepData = \case
  SBranch skip neighbors -> Constr 0 [I skip, B neighbors]
  SFork skip nibble' prefix root -> Constr 1 [I skip, Constr 0 [I nibble', B prefix, B root]]
  SLeaf skip key val -> Constr 2 [I skip, B key, B val]

byteAt :: ByteString -> Integer -> Integer
byteAt bs i = toInteger (BS.index bs (fromInteger i))

slice :: Integer -> Integer -> ByteString -> ByteString
slice start len = BS.take (fromInteger len) . BS.drop (fromInteger start)

cons :: Integer -> ByteString -> ByteString
cons b = BS.cons (fromInteger b)

nibble :: ByteString -> Integer -> Integer
nibble path i = let q = i `div` 2; b = byteAt path q in if q * 2 == i then b `div` 16 else b `mod` 16

nibbles :: ByteString -> Integer -> Integer -> ByteString
nibbles path s e = if s >= e then BS.empty else cons (nibble path s) (nibbles path (s + 1) e)

suffix :: ByteString -> Integer -> ByteString
suffix path c =
  let q = c `div` 2
   in if q * 2 == c then cons 0xff (slice q 32 path) else cons 0x10 (cons (byteAt path q `mod` 16) (slice (q + 1) 32 path))

readBit :: ByteString -> Integer -> Bool
readBit bs i = testBit (BS.index bs (BS.length bs - 1 - fromInteger (i `div` 8))) (fromInteger (i `mod` 8))

merkle16 :: ByteString -> Integer -> ByteString -> ByteString -> ByteString
merkle16 path cursor root neighbors =
  let bit0 = 252 - cursor * 4
      level j off acc = let n = slice off 32 neighbors in blake (if readBit path (bit0 + j) then n <> acc else acc <> n)
   in level 3 0 (level 2 32 (level 1 64 (level 0 96 root)))

nullH, null2H, null4H, null8H :: ByteString
nullH = BS.replicate 32 0
null2H = blake (nullH <> nullH)
null4H = blake (null2H <> null2H)
null8H = blake (null4H <> null4H)

sparse16 :: Integer -> ByteString -> Integer -> ByteString -> ByteString
sparse16 me meHash nb nbHash =
  let h a b = blake (a <> b)
      side e x n = if e then h x n else h n x
      me1 = me `div` 2
      nb1 = nb `div` 2
   in if me1 == nb1
        then
          let h1 = if me < nb then h meHash nbHash else h nbHash meHash
              b2 = me1 `div` 2
              h2 = side (b2 * 2 == me1) h1 null2H
              b3 = b2 `div` 2
              h4 = side (b3 * 2 == b2) h2 null4H
           in side (b3 == 0) h4 null8H
        else
          let m1 = side (me1 * 2 == me) meHash nullH
              n1 = side (nb1 * 2 == nb) nbHash nullH
              me2 = me1 `div` 2
              nb2 = nb1 `div` 2
           in if me2 == nb2
                then
                  let h2 = if me1 < nb1 then h m1 n1 else h n1 m1
                      b3 = me2 `div` 2
                      h4 = side (b3 * 2 == me2) h2 null4H
                   in side (b3 == 0) h4 null8H
                else
                  let m2 = side (me2 * 2 == me1) m1 null2H
                      n2 = side (nb2 * 2 == nb1) n1 null2H
                      me3 = me2 `div` 2
                      nb3 = nb2 `div` 2
                   in if me3 == nb3
                        then side (me3 == 0) (if me2 < nb2 then h m2 n2 else h n2 m2) null8H
                        else
                          let m4 = side (me3 * 2 == me2) m2 null4H
                              n4 = side (nb3 * 2 == nb2) n2 null4H
                           in if me3 == 0 then h m4 n4 else h n4 m4

-- | `do_including_data` over a key's and a value's bytes.
mpfRoot :: ByteString -> ByteString -> [Step] -> ByteString
mpfRoot key val steps =
  let path = blake key
      vh = blake val
      go cursor step rest =
        let skip = case step of SBranch s _ -> s; SFork s _ _ _ -> s; SLeaf s _ _ -> s
            next = cursor + skip
            child = case rest of
              [] -> blake (suffix path (next + 1) <> vh)
              s : r -> go (next + 1) s r
            distinct a b = if a == b then error "mpfRoot: the neighbour shares the nibble" else ()
            sub = case step of
              SBranch _ neighbors -> merkle16 path next child neighbors
              SFork _ nb prefix root -> let b = nibble path next in distinct b nb `seq` sparse16 b child nb (blake (prefix <> root))
              SLeaf _ nbKey nbVal ->
                let q = next `div` 2
                    pb = byteAt path q
                    nbb = byteAt nbKey q
                 in if q * 2 == next
                      then distinct (pb `div` 16) (nbb `div` 16) `seq` sparse16 (pb `div` 16) child (nbb `div` 16) (blake (cons 0x10 (cons (nbb `mod` 16) (slice (q + 1) 32 nbKey)) <> nbVal))
                      else distinct (pb `mod` 16) (nbb `mod` 16) `seq` sparse16 (pb `mod` 16) child (nbb `mod` 16) (blake (cons 0xff (slice (q + 1) 32 nbKey) <> nbVal))
         in blake (if skip == 0 then sub else if skip == 1 then cons (nibble path cursor) sub else nibbles path cursor next <> sub)
   in case steps of
        [] -> blake (cons 0xff path <> vh)
        s : r -> go 0 s r

neighbors128 :: ByteString
neighbors128 = mconcat (blake <$> ["n0", "n1", "n2", "n3"])

-- | Proof steps of a shape for a key whose path is given.
shapeSteps :: Shape -> ByteString -> [Step]
shapeSteps shape path = case shape of
  PEmpty -> []
  PLeaf0 -> [SLeaf 0 (BS.map (255 -) path) (blake "neighbour")]
  PLeaf1 -> [SLeaf 1 (BS.map (255 -) path) (blake "neighbour")]
  PDeep ->
    [ SBranch 0 neighbors128
    , SFork 1 ((nibble path 2 + 1) `mod` 16) "\x01\x02" (blake "fork")
    , SBranch 3 neighbors128
    , SLeaf 2 (BS.map (255 -) path) (blake "neighbour")
    ]
  PNegativeFork -> [SFork 0 (-3) "\x03" (blake "fork")]

mpfKey :: Wd -> ByteString
mpfKey w = serialise (toData w.wdId)

-- | The leaf value the block commits: the info, with the invalid classification for a refund.
mpfValue :: Wd -> ByteString
mpfValue w = case w.wdPurpose of
  Direct -> serialise (infoData w)
  Refund validity -> serialise (Constr 0 [bodyData w, signatureData, validity])

-- MMR model (lib/midgard/common/mmr.ak) ------------------------------------------------

forcedRoot :: ByteString
forcedRoot = BS.replicate 32 0x0e

countedRoot :: ByteString -> Integer -> ByteString
countedRoot phas count = blake ("MidgardRootCountV1" <> serialise (Constr 0 []) <> phas <> serialise (I count))

leafHash :: ByteString -> ByteString
leafHash withdrawalsRoot = blake (cons 0 (withdrawalsRoot <> forcedRoot))

nodeHash :: ByteString -> ByteString -> ByteString
nodeHash l r = blake (cons 1 (l <> r))

bagStep :: ByteString -> ByteString -> ByteString
bagStep p t = blake (cons 2 (p <> t))

-- | A perfect tree's root and, per leaf, its path bits and bottom-up siblings.
tree :: [ByteString] -> (ByteString, [(Integer, [ByteString])])
tree [x] = (x, [(0, [])])
tree xs =
  let half = length xs `div` 2
      (l, r) = splitAt half xs
      (lRoot, lProofs) = tree l
      (rRoot, rProofs) = tree r
      top = toInteger half
   in (nodeHash lRoot rRoot, [(b, s <> [rRoot]) | (b, s) <- lProofs] <> [(b + top, s <> [lRoot]) | (b, s) <- rProofs])

{- | An MMR over the leaves, oldest first: its root and, per leaf, the block
proof's path bits, siblings, prefix peaks and tail bag.
-}
mmr :: [ByteString] -> (ByteString, [(Integer, [ByteString], [ByteString], ByteString)])
mmr leaves =
  let sizes = reverse [2 ^ i | i <- [0 :: Int .. 30], testBit (length leaves) i]
      groups = chunks sizes leaves
      peaksOld = fst . tree <$> groups
      peaksNew = reverse peaksOld
      bag = foldr bagStep (BS.replicate 32 0)
      root = bag peaksNew
      m = length peaksNew
      proofsOf g k = [(b, s, take k peaksNew, bag (drop (k + 1) peaksNew)) | (b, s) <- snd (tree g)]
   in (root, concat [proofsOf g (m - 1 - gi) | (gi, g) <- zip [0 ..] groups])
  where
    chunks [] _ = []
    chunks (n : ns) xs = let (a, b) = splitAt n xs in a : chunks ns b

data Proved = Proved
  { root :: ByteString
  , witnesses :: [Data]
  , itemProofs :: [(Wd, Integer, [Step])]
  }

-- | The blocks' witnesses and each withdrawal's block index and MPF proof.
proveBlocks :: [[Wd]] -> Proved
proveBlocks blocks =
  let opened = zipWith openBlock [0 ..] blocks
      (root, proofs) = mmr [leafHash (countedRoot phas (toInteger (length ws))) | (phas, ws, _) <- opened]
      witness (phas, ws, _) (b, s, prefix, tailBag) =
        Constr
          0
          [ Constr 0 [B (countedRoot phas (toInteger (length ws))), B forcedRoot, I b, List (B <$> s), List (B <$> prefix), B tailBag]
          , B phas
          , I (toInteger (length ws))
          ]
   in Proved
        { root = root
        , witnesses = zipWith witness opened proofs
        , itemProofs = concat [items | (_, _, items) <- opened]
        }
  where
    openBlock :: Integer -> [Wd] -> (ByteString, [Wd], [(Wd, Integer, [Step])])
    openBlock b [w] =
      let steps = shapeSteps w.wdShape (blake (mpfKey w))
       in (mpfRoot (mpfKey w) (mpfValue w) steps, [w], [(w, b, steps)])
    openBlock b [w1, w2] =
      let s1 = [SLeaf 0 (blake (mpfKey w2)) (blake (mpfValue w2))]
          s2 = [SLeaf 0 (blake (mpfKey w1)) (blake (mpfValue w1))]
          r1 = mpfRoot (mpfKey w1) (mpfValue w1) s1
          r2 = mpfRoot (mpfKey w2) (mpfValue w2) s2
       in if r1 /= r2 then error "the two-leaf trie roots differ" else (r1, [w1, w2], [(w1, b, s1), (w2, b, s2)])
    openBlock _ _ = error "a block holds one or two withdrawals here"

-- Cases --------------------------------------------------------------------------------

withdrawCases :: [Case]
withdrawCases = depositCases <> settleCases <> commonCases <> shapeCases

-- | One deposit removed after the root, its structural lovelace refunded.
oneDeposit :: Scenario
oneDeposit = scenario (deposits [dep 0])

-- | One direct payout of 8 ADA from a 5 ADA order, the reserve paying 3.
oneDirect :: Scenario
oneDirect = scenario (withdrawals' [wd 0])

-- | Two deposits whose first nibbles differ are found among the first ids.
pairWds :: (Wd, Wd)
pairWds =
  head
    [ (wd i, wd j)
    | i <- [0 .. 9]
    , j <- [i + 1 .. 10]
    , let n x = BS.head (blake (mpfKey (wd x))) `div` 16
    , n i /= n j
    ]

depositCases :: [Case]
depositCases =
  [ caseOf "AbsorbDeposits, one deposit" Accept oneDeposit
  , caseOf "AbsorbDeposits, two deposits" Accept (scenario (deposits [dep 0, dep 1]))
  , caseOf "AbsorbDeposits, eight deposits" Accept (scenario (deposits (dep <$> [0 .. 7])))
  , caseOf
      "AbsorbDeposits, a multi-asset deposit with no structural lovelace beside a fee input"
      Accept
      (scenario (deposits [(dep 0) {depTokens = [(tokCs, tokName, 5)], depStructural = 0}, (dep 1) {depTokens = [(tokCs, tokName, 2), (tokCs, tok2Name, 1)]}]) {wallet = True})
  , caseOf
      "AbsorbDeposits, two segments, the second behind the first"
      Accept
      (scenario (deposits (dep <$> [0 .. 3])) {cuts = [(2, 2), (0, 1)]})
  , caseOf
      "AbsorbDeposits, two segments in order, the second's predecessor ahead of the cursor"
      Accept
      (scenario (deposits (dep <$> [0 .. 2])) {cuts = [(0, 1), (2, 1)]})
  , caseOf "AbsorbDeposits, structural refund topped up" Accept (tweak (output 2 (\o -> o {txOutValue = adaValue 4_000_000})) oneDeposit)
  , caseOf
      "AbsorbDeposits, one refund output named twice (the history validator keeps outputs distinct)"
      Accept
      (args [1, 2, 1] (const (I 2)) (tweak (\tx -> tx {outputs = take 3 tx.outputs}) (scenario (deposits [dep 0, dep 1]))))
  , caseOf "AbsorbDeposits, the structural lovelace is all of a deposit's lovelace" Accept (scenario (deposits [(dep 0) {depLovelace = 3_000_000}, dep 1]))
  , caseOf "AbsorbDeposits, the only deposit is all structural lovelace" Reject (scenario (deposits [(dep 0) {depLovelace = 3_000_000}]))
  , caseOf "AbsorbDeposits, structural lovelace above the deposit's" Reject (scenario (deposits [(dep 0) {depLovelace = 2_000_000}]))
  , caseOf "AbsorbDeposits, negative structural lovelace" Reject (scenario (deposits [(dep 0) {depStructural = -1}]))
  , caseOf "AbsorbDeposits, included after the confirmed end" Reject (scenario (deposits [(dep 0) {depInclusion = endTime + 1}]))
  , caseOf "AbsorbDeposits, included at the confirmed end" Accept (scenario (deposits [(dep 0) {depInclusion = endTime}]))
  , caseOf "AbsorbDeposits, inclusion time zero" Reject (scenario (deposits [(dep 0) {depInclusion = 0}]))
  , caseOf "AbsorbDeposits, a refund index where none is due" Reject (args [1, 2, 0] (const (I 2)) (scenario (deposits [(dep 0) {depStructural = 0}])))
  , caseOf "AbsorbDeposits, no refund index" Reject (args [1, 2] (const (List [])) oneDeposit)
  , caseOf "AbsorbDeposits, a refund index too many" Reject (args [1, 2] (onList (\xs -> List (xs <> [I (-1)]))) oneDeposit)
  , caseOf "AbsorbDeposits, negative refund index" Reject (args [1, 2, 0] (const (I (-2))) oneDeposit)
  , caseOf "AbsorbDeposits, refund index past the outputs" Reject (args [1, 2, 0] (const (I 3)) oneDeposit)
  , caseOf "AbsorbDeposits, refund short" Reject (tweak (output 2 (\o -> o {txOutValue = adaValue 2_999_999})) oneDeposit)
  , caseOf "AbsorbDeposits, refund to another key" Reject (tweak (output 2 (\o -> o {txOutAddress = refundAddress})) oneDeposit)
  , caseOf
      "AbsorbDeposits, refund to a staked address"
      Reject
      (tweak (output 2 (\o -> o {txOutAddress = Address (PubKeyCredential (PubKeyHash ownerHash)) (Just (StakingHash (PubKeyCredential (PubKeyHash refundHash))))})) oneDeposit)
  , caseOf "AbsorbDeposits, refund to the key as a script" Reject (tweak (output 2 (\o -> o {txOutAddress = scriptAddress ownerHash})) oneDeposit)
  , caseOf "AbsorbDeposits, refund holding a token" Reject (tweak (output 2 (\o -> o {txOutValue = value 3_000_000 [(tokCs, tokName, 1)]})) oneDeposit)
  , caseOf "AbsorbDeposits, refund with a datum" Reject (tweak (output 2 (\o -> o {txOutDatum = inline (I 0)})) oneDeposit)
  , caseOf "AbsorbDeposits, refund with a reference script" Reject (tweak (output 2 (\o -> o {txOutReferenceScript = Just (ScriptHash observerHash)})) oneDeposit)
  , caseOf "AbsorbDeposits, reserve output short" Reject (tweak (output 1 (\o -> o {txOutValue = adaValue 6_999_999})) oneDeposit)
  , caseOf "AbsorbDeposits, reserve output over" Reject (tweak (output 1 (\o -> o {txOutValue = adaValue 7_000_001})) oneDeposit)
  , caseOf
      "AbsorbDeposits, reserve output missing a deposited token"
      Reject
      (tweak (output 1 (\o -> o {txOutValue = adaValue 7_000_000})) (scenario (deposits [(dep 0) {depTokens = [(tokCs, tokName, 5)]}])))
  , caseOf "AbsorbDeposits, reserve output at a staked reserve address" Reject (tweak (output 1 (\o -> o {txOutAddress = Address (ScriptCredential (ScriptHash reserveHash)) (Just (StakingHash (PubKeyCredential (PubKeyHash ownerHash))))})) oneDeposit)
  , caseOf "AbsorbDeposits, reserve output with a datum" Reject (tweak (output 1 (\o -> o {txOutDatum = inline (Constr 0 [])})) oneDeposit)
  , caseOf "AbsorbDeposits, reserve output with a reference script" Reject (tweak (output 1 (\o -> o {txOutReferenceScript = Just (ScriptHash observerHash)})) oneDeposit)
  , caseOf "AbsorbDeposits, reserve index past the outputs" Reject (args [1, 3] (const (I 3)) oneDeposit)
  , caseOf "AbsorbDeposits, negative reserve index" Reject (args [1, 3] (const (I (-1))) oneDeposit)
  , caseOf "AbsorbDeposits, a deposit without its order NFT under the policy" Reject (tweak (input (nodeRef 1) (\o -> o {txOutValue = value 10_000_000 [(tokCs, tokName, 1)]})) oneDeposit)
  , caseOf "AbsorbDeposits, a deposit's order NFT twice" Reject (tweak (input (nodeRef 1) (\o -> o {txOutValue = value 10_000_000 [(listCs DepositList, TokenName (keyOf (dep 0).depId), 2)]})) oneDeposit)
  , caseOf "AbsorbDeposits, a removed node that is a filler" Reject (tweak (input (nodeRef 1) (datumOf (at [3] (const (Constr 1 [bData ownerHash]))))) oneDeposit)
  , caseOf "AbsorbDeposits on the withdrawal list" Reject (scenario (deposits [dep 0]) {kind = WithdrawalList})
  , caseOf "AbsorbDeposits, confirmed state index on the hub" Reject (args [1, 0] (const (I 0)) oneDeposit)
  , caseOf "AbsorbDeposits, confirmed state without its token" Reject (tweak (reference confirmedRef (\o -> o {txOutValue = value 2_000_000 [(stateQueueCs, TokenName "MIDGARD_STATE_QUEUE", 1)]})) oneDeposit)
  , caseOf "AbsorbDeposits, confirmed state a node, not the root" Reject (tweak (reference confirmedRef (datumOf (at [0] (onConstr (\_ fs -> Constr 1 fs))))) oneDeposit)
  ]

settleCases :: [Case]
settleCases =
  [ caseOf "SettleWithdrawals, one direct payout" Accept oneDirect
  , caseOf "SettleWithdrawals, two direct payouts" Accept (scenario (withdrawals' [wd 0, wd 1]))
  , caseOf "SettleWithdrawals, eight direct payouts" Accept (scenario (withdrawals' (wd <$> [0 .. 7])))
  , caseOf
      "SettleWithdrawals, a payout and an invalid refund in three blocks beside a fee input"
      Accept
      (scenario (withdrawals' [(wd 0) {wdShape = PLeaf0}, (wd 1) {wdPurpose = Refund invalid, wdShape = PDeep}, (wd 2) {wdShape = PLeaf1}]) {wallet = True})
  , caseOf
      "SettleWithdrawals, payouts apart and out of order"
      Accept
      ( args [1, 2, 1, 0] (const (I 1)) . args [1, 2, 0, 0] (const (I 3)) $
          tweak (\tx -> tx {outputs = take 2 tx.outputs <> [TxOut ownerAddress (adaValue 2_000_000) NoOutputDatum Nothing] <> drop 2 tx.outputs}) (scenario (withdrawals' [wd 0, wd 1]))
      )
  , caseOf "SettleWithdrawals, two payouts in one block" Accept (scenario (withdrawals' [fst pairWds, snd pairWds]) {sharedBlock = True})
  , caseOf "SettleWithdrawals, a multi-asset payout" Accept (scenario (withdrawals' [(wd 0) {wdTokens = [(tokCs, tokName, 4)]}, (wd 1) {wdTokens = [(tokCs, tokName, 1), (tokCs, tok2Name, 2)]}]))
  , caseOf
      "SettleWithdrawals, an L2 value with its policies out of order"
      Accept
      (scenario (withdrawals' [(wd 0) {wdTokens = [(tokCs, tokName, 4)], wdL2Value = Just (Map [(bData tokHash, Map [(B "tok", I 4)]), (B "", Map [(B "", I 8_000_000)])])}]))
  , caseOf
      "SettleWithdrawals, an L2 value naming a policy twice"
      Reject
      (scenario (withdrawals' [(wd 0) {wdTokens = [(tokCs, tokName, 4)], wdL2Value = Just (Map [(bData tokHash, Map [(B "tok", I 4)]), (B "", Map [(B "", I 8_000_000)]), (bData tokHash, Map [(B "tok", I 4)])])}]))
  , caseOf
      "SettleWithdrawals, an L2 value with a zero asset"
      Reject
      (scenario (withdrawals' [(wd 0) {wdL2Value = Just (Map [(bData tokHash, Map [(B "tok", I 0)]), (B "", Map [(B "", I 8_000_000)])])}]))
  , caseOf "SettleWithdrawals, a retained payload" Accept (scenario (withdrawals' [(wd 0) {wdExternal = True}, wd 1]))
  , caseOf "SettleWithdrawals, an invalid refund alone, the reserve untouched" Accept (scenario (withdrawals' [(wd 0) {wdPurpose = Refund invalid}]))
  , caseOf "SettleWithdrawals, a payout of exactly the locked lovelace" Accept (scenario (withdrawals' [(wd 0) {wdTarget = 5_000_000}]))
  , caseOf
      "SettleWithdrawals, nothing owed and the reserve observer withdrawing rewards"
      Accept
      (tweak (\tx -> tx {withdrawals = tx.withdrawals <> [(ScriptCredential (ScriptHash reserveObserverHash), 7)]}) (scenario (withdrawals' [(wd 0) {wdPurpose = Refund invalid}])))
  , caseOf
      "SettleWithdrawals, nothing owed and the reserve observer withdrawing zero"
      Reject
      (tweak (\tx -> tx {withdrawals = tx.withdrawals <> [(ScriptCredential (ScriptHash reserveObserverHash), 0)]}) (scenario (withdrawals' [(wd 0) {wdPurpose = Refund invalid}])))
  , caseOf "SettleWithdrawals, a fork neighbour nibble below zero" Accept (scenario (withdrawals' [(wd 0) {wdShape = PNegativeFork}]))
  , caseOf "SettleWithdrawals, a payout short of the locked lovelace" Reject (scenario (withdrawals' [(wd 0) {wdTarget = 4_999_999}]))
  , caseOf "SettleWithdrawals, payout to another address" Reject (tweak (output 1 (\o -> o {txOutAddress = refundAddress})) oneDirect)
  , caseOf "SettleWithdrawals, payout with a datum" Reject (tweak (output 1 (\o -> o {txOutDatum = inline (I 0)})) oneDirect)
  , caseOf "SettleWithdrawals, payout short of the L2 value" Reject (tweak (output 1 (\o -> o {txOutValue = adaValue 7_999_999})) oneDirect)
  , caseOf "SettleWithdrawals, payout with a reference script" Reject (tweak (output 1 (\o -> o {txOutReferenceScript = Just (ScriptHash observerHash)})) oneDirect)
  , caseOf "SettleWithdrawals, payout index past the outputs" Reject (args [1, 2, 0, 0] (const (I 2)) oneDirect)
  , caseOf "SettleWithdrawals, negative payout index" Reject (args [1, 2, 0, 0] (const (I (-1))) oneDirect)
  , caseOf "SettleWithdrawals, an item too many" Reject (args [1, 2] (onList (\xs -> List (xs <> xs))) oneDirect)
  , caseOf "SettleWithdrawals, no item" Reject (args [1, 2] (const (List [])) oneDirect)
  , caseOf "SettleWithdrawals, an order holding another token" Reject (tweak (input (nodeRef 1) (\o -> o {txOutValue = value 5_000_000 [(listCs WithdrawalList, TokenName (keyOf (wd 0).wdId), 1), (tokCs, tokName, 1)]})) oneDirect)
  , caseOf "SettleWithdrawals, an order NFT under another policy" Reject (tweak (input (nodeRef 1) (\o -> o {txOutValue = value 5_000_000 [(tokCs, TokenName (keyOf (wd 0).wdId), 1)]})) oneDirect)
  , caseOf "SettleWithdrawals, included after the confirmed end" Reject (scenario (withdrawals' [(wd 0) {wdInclusion = endTime + 1}]))
  , caseOf "SettleWithdrawals, a deposit payload" Reject (tweak (input (nodeRef 1) (datumOf (at [3, 0, 2, 0] (const (depositPayload (wd 0).wdId))))) oneDirect)
  , caseOf "SettleWithdrawals, an inline payload with an external index" Reject (args [1, 2, 0, 2] (const (Constr 0 [I 1])) oneDirect)
  , caseOf "SettleWithdrawals, a location of another kind" Reject (tweak (input (nodeRef 1) (datumOf (at [3, 0, 2] (onConstr (\_ fs -> Constr 2 fs))))) oneDirect)
  , caseOf "SettleWithdrawals, a refund of a valid withdrawal" Reject (scenario (withdrawals' [(wd 0) {wdPurpose = Refund (Constr 0 [])}]))
  , caseOf "SettleWithdrawals, an invalid refund with a datum" Reject (tweak (output 1 (\o -> o {txOutDatum = inline (I 0)})) (scenario (withdrawals' [(wd 0) {wdPurpose = Refund invalid}])))
  , caseOf "SettleWithdrawals, an invalid refund carrying a token" Reject (tweak (output 1 (\o -> o {txOutValue = value 5_000_000 [(tokCs, tokName, 1)]})) (scenario (withdrawals' [(wd 0) {wdPurpose = Refund invalid}])))
  , caseOf
      "SettleWithdrawals, a fork neighbour sharing the nibble"
      Reject
      (args [1, 2, 0, 3] (const (List [stepData (SFork 0 (nibble (blake (mpfKey (wd 0))) 0) "\x01" (blake "fork"))])) oneDirect)
  , caseOf "SettleWithdrawals, a removed node that is a filler" Reject (tweak (input (nodeRef 1) (datumOf (at [3] (const (Constr 1 [bData ownerHash]))))) oneDirect)
  , caseOf "SettleWithdrawals, inclusion time zero" Reject (scenario (withdrawals' [(wd 0) {wdInclusion = 0}]))
  , caseOf "SettleWithdrawals, a retained payload not inline" Reject (tweak (reference (refAt 0xe0 0) (\o -> o {txOutDatum = NoOutputDatum})) (scenario (withdrawals' [(wd 0) {wdExternal = True}])))
  , caseOf "SettleWithdrawals, a negative retained payload index" Reject (args [1, 2, 0, 2] (const (Constr 0 [I (-1)])) (scenario (withdrawals' [(wd 0) {wdExternal = True}])))
  , caseOf "SettleWithdrawals, a forged forced transactions root" Reject (args [1, 3, 0, 0, 1] (const (B (BS.replicate 32 0x0f))) oneDirect)
  , caseOf "SettleWithdrawals, an invalid refund paying more than locked" Reject (tweak (output 1 (\o -> o {txOutValue = adaValue 5_000_001})) (scenario (withdrawals' [(wd 0) {wdPurpose = Refund invalid}])))
  , caseOf "SettleWithdrawals, an invalid refund to the payout address" Reject (tweak (output 1 (\o -> o {txOutAddress = ownerAddress})) (scenario (withdrawals' [(wd 0) {wdPurpose = Refund invalid}])))
  , caseOf "SettleWithdrawals, an invalid refund proved with another classification" Reject (args [1, 2, 0, 4] (const (Constr 1 [Constr 4 []])) (scenario (withdrawals' [(wd 0) {wdPurpose = Refund invalid}])))
  , caseOf "SettleWithdrawals, a purpose of another kind" Reject (args [1, 2, 0, 4] (const (Constr 2 [])) oneDirect)
  , caseOf "SettleWithdrawals, a payout proved as a refund" Reject (args [1, 2, 0, 4] (const (Constr 1 [invalid])) oneDirect)
  , caseOf "SettleWithdrawals, a forged membership proof" Reject (args [1, 2, 0, 3] (const (List [stepData (SLeaf 0 (BS.replicate 32 0xff) (blake "x"))])) oneDirect)
  , caseOf "SettleWithdrawals, an unknown proof step" Reject (args [1, 2, 0, 3] (const (List [Constr 3 [I 0]])) oneDirect)
  , caseOf
      "SettleWithdrawals, a leaf neighbour sharing the nibble"
      Reject
      (args [1, 2, 0, 3] (const (List [stepData (SLeaf 0 (blake (mpfKey (wd 0))) (blake "x"))])) oneDirect)
  , caseOf "SettleWithdrawals, block index past the witnesses" Reject (args [1, 2, 0, 1] (const (I 1)) oneDirect)
  , caseOf "SettleWithdrawals, negative block index" Reject (args [1, 2, 0, 1] (const (I (-1))) oneDirect)
  , caseOf "SettleWithdrawals, no block witness" Reject (args [1, 3] (const (List [])) oneDirect)
  , caseOf "SettleWithdrawals, an unused block witness that does not open" Reject (args [1, 3] (onSingleton (\w -> List [w, at [1] (const (B (BS.replicate 32 9))) w])) oneDirect)
  , caseOf "SettleWithdrawals, a forged tail bag" Reject (args [1, 3, 0, 0, 5] (const (B (BS.replicate 32 7))) oneDirect)
  , caseOf "SettleWithdrawals, a forged MMR sibling" Reject (args [1, 3, 0, 0, 3, 0] (const (B (BS.replicate 32 7))) (scenario (withdrawals' [wd 0, wd 1])))
  , caseOf "SettleWithdrawals, a forged prefix peak" Reject (args [1, 3, 1, 0, 4, 0] (const (B (BS.replicate 32 7))) threeBlocks)
  , caseOf "SettleWithdrawals, three blocks, peaks of two and one" Accept threeBlocks
  , caseOf "SettleWithdrawals, a tail bag of the wrong length" Reject (args [1, 3, 0, 0, 5] (const (B (BS.replicate 31 0))) oneDirect)
  , caseOf "SettleWithdrawals, a nonzero path with no sibling" Reject (args [1, 3, 0, 0, 2] (const (I 1)) oneDirect)
  , caseOf "SettleWithdrawals, a negative path with no sibling" Reject (args [1, 3, 0, 0, 2] (const (I (-1))) oneDirect)
  , caseOf "SettleWithdrawals, a short withdrawals root" Reject (args [1, 3, 0, 0, 0] (B . BS.take 31 . unB) oneDirect)
  , caseOf "SettleWithdrawals, a count of zero" Reject (args [1, 3, 0, 2] (const (I 0)) oneDirect)
  , caseOf "SettleWithdrawals, a count that does not match the root" Reject (args [1, 3, 0, 2] (const (I 2)) oneDirect)
  , caseOf "SettleWithdrawals, a short PHAS root" Reject (args [1, 3, 0, 1] (B . BS.take 31 . unB) oneDirect)
  , caseOf "SettleWithdrawals, a retained payload under another hash" Reject (tweak (reference (refAt 0xe0 0) (datumOf (at [2] (const (Constr 0 []))))) (scenario (withdrawals' [(wd 0) {wdExternal = True}])))
  , caseOf "SettleWithdrawals, a retained payload naming another key" Reject (retainedKeyed (bytes 32 0x01))
  , caseOf "SettleWithdrawals, a retained payload at another address" Reject (tweak (reference (refAt 0xe0 0) (\o -> o {txOutAddress = reserveAddress})) (scenario (withdrawals' [(wd 0) {wdExternal = True}])))
  , caseOf "SettleWithdrawals, a retained payload with a reference script" Reject (tweak (reference (refAt 0xe0 0) (\o -> o {txOutReferenceScript = Just (ScriptHash observerHash)})) (scenario (withdrawals' [(wd 0) {wdExternal = True}])))
  , caseOf "SettleWithdrawals, a retained payload without its index" Reject (args [1, 2, 0, 2] (const (Constr 1 [])) (scenario (withdrawals' [(wd 0) {wdExternal = True}])))
  , caseOf "SettleWithdrawals, a retained payload index on the hub" Reject (args [1, 2, 0, 2] (const (Constr 0 [I 0])) (scenario (withdrawals' [(wd 0) {wdExternal = True}])))
  , caseOf "SettleWithdrawals, a retained payload index past the references" Reject (args [1, 2, 0, 2] (const (Constr 0 [I 3])) (scenario (withdrawals' [(wd 0) {wdExternal = True}])))
  , caseOf "SettleWithdrawals, a deficit one lovelace short" Reject (reserveRedeemer (at [1] (const (deficitData 2_999_999 []))) oneDirect)
  , caseOf "SettleWithdrawals, a deficit with a zero token entry" Reject (reserveRedeemer (at [1] (const (Map [(B "", Map [(B "", I 3_000_000)]), (bData tokHash, Map [(B "tok", I 0)])]))) oneDirect)
  , caseOf
      "SettleWithdrawals, a deficit with a zero Ada entry"
      Reject
      (reserveRedeemer (at [1] (const (Map [(B "", Map [(B "", I 0)]), (bData tokHash, Map [(B "tok", I 1)])]))) (scenario (withdrawals' [(wd 0) {wdTarget = 5_000_000, wdTokens = [(tokCs, tokName, 1)]}])))
  , caseOf "SettleWithdrawals, only tokens owed" Accept (scenario (withdrawals' [(wd 0) {wdTarget = 5_000_000, wdTokens = [(tokCs, tokName, 1)]}]))
  , caseOf "SettleWithdrawals, a deficit without its tokens" Reject (reserveRedeemer (at [1] (const (deficitData 6_000_000 []))) (scenario (withdrawals' [(wd 0) {wdTokens = [(tokCs, tokName, 4)]}, wd 1])))
  , caseOf "SettleWithdrawals, the reserve redeemer under another hub index" Reject (reserveRedeemer (at [0] (const (I 1))) oneDirect)
  , caseOf "SettleWithdrawals, the reserve consolidating instead" Reject (reserveRedeemer (const (Constr 1 [I 0, List []])) oneDirect)
  , caseOf "SettleWithdrawals, owed but the reserve observer not withdrawing" Reject (tweak (\tx -> tx {withdrawals = filter ((/= ScriptCredential (ScriptHash reserveObserverHash)) . fst) tx.withdrawals, redeemers = []}) oneDirect)
  , caseOf "SettleWithdrawals, owed but the reserve observer withdrawing rewards" Reject (tweak (\tx -> tx {withdrawals = [(c, if c == ScriptCredential (ScriptHash reserveObserverHash) then 5 else q) | (c, q) <- tx.withdrawals]}) oneDirect)
  , caseOf
      "SettleWithdrawals, the deficit in another script's DirectWithdrawal, the reserve's consolidating"
      Reject
      ( tweak
          ( \tx ->
              tx
                { withdrawals = tx.withdrawals <> [(ScriptCredential (ScriptHash strangerHash), 0)]
                , redeemers = [(Rewarding (ScriptCredential (ScriptHash strangerHash)), directWithdrawal (deficitData 3_000_000 [])), (Rewarding (ScriptCredential (ScriptHash reserveObserverHash)), Constr 1 [I 0, List []])]
                }
          )
          oneDirect
      )
  , caseOf
      "SettleWithdrawals, another script's DirectWithdrawal ahead of the reserve's"
      Accept
      (tweak (\tx -> tx {withdrawals = tx.withdrawals <> [(ScriptCredential (ScriptHash strangerHash), 0)], redeemers = tx.redeemers <> [(Rewarding (ScriptCredential (ScriptHash strangerHash)), directWithdrawal (deficitData 1 []))]}) oneDirect)
  , caseOf "SettleWithdrawals on the deposit list" Reject (scenario (withdrawals' [wd 0]) {kind = DepositList})
  , caseOf "SettleWithdrawals, mmr root of another state" Reject (tweak (reference confirmedRef (datumOf (at [0, 0, 7] (const (B (BS.replicate 32 0)))))) oneDirect)
  ]
  where
    threeBlocks = scenario (withdrawals' [wd 0, wd 1, wd 2])
    unB (B b) = b
    unB _ = error "not bytes"
    reserveRedeemer f = tweak (\tx -> tx {redeemers = [(p, if p == Rewarding (ScriptCredential (ScriptHash reserveObserverHash)) then f r else r) | (p, r) <- tx.redeemers]})
    -- A retained datum naming another key, its hash in the facts kept in step.
    retainedKeyed key =
      let w = (wd 0) {wdExternal = True}
          sc = scenario (withdrawals' [w])
          changed = at [0] (const (bData key)) (retainedDatum w)
       in tweak
            ( reference (refAt 0xe0 0) (datumOf (const changed))
                . input (nodeRef 1) (datumOf (at [3, 0, 2] (const (Constr 1 [B (blake (serialise changed))]))))
            )
            sc

-- | Conditions shared by both arms: the purpose, the hub, the list and the batch removal.
commonCases :: [Case]
commonCases =
  [ caseOf "hub index on the confirmed state" Reject (args [0] (const (I 1)) oneDeposit)
  , caseOf "negative hub index" Reject (args [0] (const (I (-1))) oneDeposit)
  , caseOf "hub index past the references" Reject (args [0] (const (I 2)) oneDeposit)
  , caseOf "hub at another address" Reject (tweak (reference (refAt 0x03 0) (\o -> o {txOutAddress = scriptAddress stateQueueHash})) oneDeposit)
  , caseOf "hub without its token" Reject (tweak (reference (refAt 0x03 0) (\o -> o {txOutValue = value 2_000_000 [(hubCs, TokenName "MIDGARD_HUB", 1)]})) oneDeposit)
  , caseOf "hub datum by hash" Reject (tweak (reference (refAt 0x03 0) (\o -> o {txOutDatum = OutputDatumHash (DatumHash (bytes 32 1))})) oneDeposit)
  , caseOf "hub datum under constructor 1" Reject (tweak (reference (refAt 0x03 0) (datumOf (onConstr (\_ fs -> Constr 1 fs)))) oneDeposit)
  , caseOf "a predecessor without an inline datum" Reject (tweak (input (nodeRef 0) (\o -> o {txOutDatum = NoOutputDatum})) oneDeposit)
  , caseOf "the list's observer not withdrawing" Reject (tweak (\tx -> tx {withdrawals = [(observerCred, 0)]}) oneDeposit)
  , caseOf "the list's observer withdrawing rewards" Reject (tweak (\tx -> tx {withdrawals = [(observerCred, 0), (ScriptCredential (ScriptHash depositHash), 1)]}) oneDeposit)
  , caseOf "an action of another kind" Reject (args [1] (onConstr (\_ fs -> Constr 2 fs)) oneDeposit)
  , caseOf "no segment" Reject (args [1, 1] (const (List [])) oneDeposit)
  , caseOf "a segment removing nothing" Reject (args [1, 1, 0, 2] (const (List [])) oneDeposit)
  , caseOf "validity range longer than allowed" Reject (tweak (\tx -> tx {validRange = closed 0 480_001}) oneDeposit)
  , caseOf "validity range at the longest allowed" Accept (protectedTo 99_900 579_900)
  , caseOf "validity range open above" Reject (tweak (\tx -> tx {validRange = Interval (LowerBound (Finite (POSIXTime 99_900)) True) (UpperBound PosInf True)}) oneDeposit)
  , caseOf "protection at the largest time" Accept (protectedTo (maxTime - 400) (maxTime - 200))
  , caseOf "protection past the largest time" Reject (protectedTo (maxTime - 400) (maxTime - 199))
  , caseOf "no burn under the policy" Reject (tweak (\tx -> tx {mint = []}) oneDeposit)
  , caseOf "a burn left over" Reject (tweak (\tx -> tx {mint = tx.mint <> [(listCs DepositList, TokenName (bytes 32 0x01), -1)]}) oneDeposit)
  , caseOf "a burn of two" Reject (tweak (\tx -> tx {mint = [(cs, tn, -2) | (cs, tn, _) <- tx.mint]}) oneDeposit)
  , caseOf
      "a removed node at a staked list address"
      (ProvenRedundant "S8: every UTxO holding a history list token sits at the unstaked list address with no reference script")
      (tweak (input (nodeRef 1) (\o -> o {txOutAddress = Address (ScriptCredential (ScriptHash depositHash)) (Just (StakingHash (PubKeyCredential (PubKeyHash ownerHash))))})) oneDeposit)
  , caseOf
      "a removed node with a reference script"
      (ProvenRedundant "S8: every UTxO holding a history list token sits at the unstaked list address with no reference script")
      (tweak (input (nodeRef 1) (\o -> o {txOutReferenceScript = Just (ScriptHash observerHash)})) oneDeposit)
  , caseOf "a removed node without an inline datum" Reject (tweak (input (nodeRef 1) (\o -> o {txOutDatum = NoOutputDatum})) oneDeposit)
  , caseOf "a removed node in the root's position" Reject (tweak (input (nodeRef 1) (datumOf (at [0] (const (Constr 0 []))))) oneDeposit)
  , caseOf "a removed node not linked from the predecessor" Reject (tweak (input (nodeRef 0) (datumOf (at [1] (const (optionData (Just (bytes 32 0x01))))))) oneDeposit)
  , caseOf "a removed node still protected" Reject (tweak (input (nodeRef 1) (datumOf (at [2] (const (I 99_901))))) oneDeposit)
  , caseOf "a removed node protected to the lower bound" Accept (tweak (input (nodeRef 1) (datumOf (at [2] (const (I 99_900))))) oneDeposit)
  , caseOf "a removed index past the inputs" Reject (args [1, 1, 0, 2, 0] (const (I 2)) oneDeposit)
  , caseOf "a negative removed index" Reject (args [1, 1, 0, 2, 0] (const (I (-1))) oneDeposit)
  , caseOf "a predecessor at another address" Reject (tweak (input (nodeRef 0) (\o -> o {txOutAddress = listAddress WithdrawalList})) oneDeposit)
  , caseOf
      "a predecessor with a reference script"
      (ProvenRedundant "S8: every UTxO holding a history list token sits at the unstaked list address with no reference script")
      (tweak (input (nodeRef 0) (\o -> o {txOutReferenceScript = Just (ScriptHash observerHash)})) oneDeposit)
  , caseOf "a predecessor still protected" Reject (tweak (input (nodeRef 0) (datumOf (at [2] (const (I 99_901))))) oneDeposit)
  , caseOf "a predecessor of another position kind" Reject (tweak (input (nodeRef 0) (datumOf (at [0] (const (Constr 2 []))))) oneDeposit)
  , caseOf "a root predecessor with a named token" Reject (tweak (input (nodeRef 0) (\o -> o {txOutValue = value 3_000_000 [(listCs DepositList, TokenName "x", 1)]})) oneDeposit)
  , caseOf "a predecessor without the policy's token" Reject (tweak (input (nodeRef 0) (\o -> o {txOutValue = adaValue 3_000_000})) oneDeposit)
  , caseOf "a negative predecessor index" Reject (args [1, 1, 0, 0] (const (I (-1))) oneDeposit)
  , caseOf "a predecessor index past the inputs" Reject (args [1, 1, 0, 0] (const (I 2)) oneDeposit)
  , caseOf "continued predecessor index past the outputs" Reject (args [1, 1, 0, 1] (const (I 9)) oneDeposit)
  , caseOf "continued predecessor at another address" Reject (tweak (output 0 (\o -> o {txOutAddress = listAddress WithdrawalList})) oneDeposit)
  , caseOf "continued predecessor with another value" Reject (tweak (output 0 (\o -> o {txOutValue = value 3_000_001 [(listCs DepositList, TokenName "", 1)]})) oneDeposit)
  , caseOf "continued predecessor with a reference script" Reject (tweak (output 0 (\o -> o {txOutReferenceScript = Just (ScriptHash observerHash)})) oneDeposit)
  , caseOf "continued predecessor still linking the removed node" Reject (tweak (output 0 (datumOf (at [1] (const (optionData (Just (keyOf (dep 0).depId))))))) oneDeposit)
  , caseOf "continued predecessor with the old protection" Reject (tweak (output 0 (datumOf (at [2] (const (I 200))))) oneDeposit)
  , caseOf "continued predecessor with another payload" Reject (tweak (output 0 (datumOf (at [3] (const (Constr 0 [I 0]))))) oneDeposit)
  , caseOf "continued predecessor with a fifth link field" Reject (tweak (output 0 (datumOf (onConstr (\t fs -> Constr t (fs <> [I 0]))))) oneDeposit)
  , caseOf "continued predecessor as a datum hash" Reject (tweak (output 0 (\o -> o {txOutDatum = OutputDatumHash (DatumHash (bytes 32 1))})) oneDeposit)
  , caseOf "another input at the list's credential" Reject (tweak (\tx -> tx {inputs = tx.inputs <> [TxInInfo (refAt 0x30 0) (TxOut (listAddress DepositList) (adaValue 2_000_000) NoOutputDatum Nothing)]}) oneDeposit)
  , caseOf
      "another input at the list's credential, staked"
      Reject
      (tweak (\tx -> tx {inputs = tx.inputs <> [TxInInfo (refAt 0x30 0) (TxOut (Address (ScriptCredential (ScriptHash depositHash)) (Just (StakingHash (PubKeyCredential (PubKeyHash ownerHash))))) (adaValue 2_000_000) NoOutputDatum Nothing)]}) oneDeposit)
  , caseOf "a spent node named twice, the count kept up by a stray list input" Reject spentTwice
  ]
  where
    maxTime = 9_223_372_036_854_775_807
    -- The validity range [lower, upper], the predecessor continued with its protection.
    protectedTo lower upper =
      tweak (\tx -> output 0 (datumOf (at [2] (const (I (upper + 200))))) tx {validRange = closed lower upper}) oneDeposit
    -- The first removed node is also the second segment's predecessor; a list
    -- input outside the segments makes the count of inputs at the list's
    -- credential match, so only the distinctness of the spent indices refuses
    -- it (the ledger would refuse its balance: the node's NFT is both burned
    -- and continued).
    spentTwice =
      let sc = scenario (deposits [dep 0, dep 1])
          second = maximum [keyOf (dep 0).depId, keyOf (dep 1).depId]
          node1 = head [txInInfoResolved i | i <- sc.scTx.inputs, txInInfoOutRef i == nodeRef 1]
          node1Again = datumOf (at [1] (const (optionData Nothing)) . at [2] (const (I 100_200))) node1
          stray = TxInInfo (refAt 0x30 0) (TxOut (listAddress DepositList) (adaValue 2_000_000) NoOutputDatum Nothing)
       in args
            [1, 1]
            (const (List [Constr 0 [I 0, I 0, List [I 1]], Constr 0 [I 1, I 4, List [I 2]]]))
            ( tweak
                (\tx -> output 0 (datumOf (at [1] (const (optionData (Just second))))) tx {inputs = tx.inputs <> [stray], outputs = tx.outputs <> [node1Again]})
                sc
            )

-- | Purposes other than withdraw.
elseCases :: [Case]
elseCases =
  [ Case
      { name = "minting"
      , params = paramsFor DepositList
      , scriptContext = mintingContext (complete tx {redeemers = [(Minting (listCs DepositList), sc.scArgs)]}) (listCs DepositList)
      , expect = Reject
      }
  , Case
      { name = "spending a list node"
      , params = paramsFor DepositList
      , scriptContext = spendingContext (complete tx {redeemers = [(Spending (nodeRef 1), sc.scArgs)]}) (nodeRef 1)
      , expect = Reject
      }
  , Case
      { name = "certifying the observer"
      , params = paramsFor DepositList
      , scriptContext = certifyingContext (complete tx {certs = [TxCertRegStaking observerCred Nothing], redeemers = [(Certifying 0 (TxCertRegStaking observerCred Nothing), sc.scArgs)]}) 0
      , expect = Reject
      }
  ]
  where
    sc = oneDeposit
    tx = (sc.scTx) {redeemers = (Rewarding observerCred, sc.scArgs) : sc.scTx.redeemers}

-- | The observer's redeemer keeps every shape check the Aiken build makes (the
-- L1 follower decodes it strictly). Spent and referenced datums are read by
-- position.
shapeCases :: [Case]
shapeCases =
  [ caseOf "Args under constructor 1" Reject (args [] (onConstr (\_ fs -> Constr 1 fs)) oneDeposit)
  , caseOf "Args with a third field, which the Aiken build reads past" Accept (args [] (onConstr (\t fs -> Constr t (fs <> [I 0]))) oneDeposit)
  , caseOf "a segment under constructor 1" Reject (args [1, 1, 0] (onConstr (\_ fs -> Constr 1 fs)) oneDeposit)
  , caseOf "an item under constructor 1" Reject (args [1, 2, 0] (onConstr (\_ fs -> Constr 1 fs)) oneDirect)
  , caseOf "an item with a sixth field" Reject (args [1, 2, 0] (onConstr (\t fs -> Constr t (fs <> [I 0]))) oneDirect)
  , caseOf "an item with four fields" Reject (args [1, 2, 0] (onConstr (\t fs -> Constr t (take 4 fs))) oneDirect)
  , caseOf "a DirectPayout with a field" Reject (args [1, 2, 0, 4] (const (Constr 0 [I 0])) oneDirect)
  , caseOf "an inline payload's index None with a field" Reject (args [1, 2, 0, 2] (const (Constr 1 [I 0])) oneDirect)
  , caseOf "a block witness with a fourth field" Reject (args [1, 3, 0] (onConstr (\t fs -> Constr t (fs <> [I 0]))) oneDirect)
  , caseOf "a block witness under constructor 1" Reject (args [1, 3, 0] (onConstr (\_ fs -> Constr 1 fs)) oneDirect)
  , caseOf "a block proof with a seventh field" Reject (args [1, 3, 0, 0] (onConstr (\t fs -> Constr t (fs <> [I 0]))) oneDirect)
  , caseOf "a block proof under constructor 1" Reject (args [1, 3, 0, 0] (onConstr (\_ fs -> Constr 1 fs)) oneDirect)
  , caseOf
      "a fork neighbour under constructor 1"
      Reject
      (args [1, 2, 0, 3, 0, 1] (onConstr (\_ fs -> Constr 1 fs)) (scenario (withdrawals' [(wd 0) {wdShape = PNegativeFork}])))
  , caseOf
      "facts without a refund key, nothing structural, Ada only"
      Accept
      (tweak (input (nodeRef 1) (datumOf (at [3, 0] (onConstr (\t fs -> Constr t (take 4 fs)))))) (scenario (deposits [(dep 0) {depStructural = 0}])))
  , caseOf
      "facts without a refund key, nothing structural, with a token"
      Accept
      (tweak (input (nodeRef 1) (datumOf (at [3, 0] (onConstr (\t fs -> Constr t (take 4 fs)))))) (scenario (deposits [(dep 0) {depStructural = 0, depTokens = [(tokCs, tokName, 5)]}])))
  , caseOf
      "a spent predecessor's link under constructor 1"
      (ShapeOnly "the spent link's four fields are read by position and checked; the continued link is written as constructor 0 with exactly those fields, so the constructor decides nothing and reaches no output")
      (tweak (input (nodeRef 0) (datumOf (onConstr (\_ fs -> Constr 1 fs)))) oneDeposit)
  , caseOf
      "a removed node's link under constructor 1"
      (ShapeOnly "the removed link's key, successor, protection and payload are read by position and checked; the node is burned, so the constructor decides nothing and reaches no output")
      (tweak (input (nodeRef 1) (datumOf (onConstr (\_ fs -> Constr 1 fs)))) oneDeposit)
  , caseOf
      "a predecessor's successor with a second field"
      (ShapeOnly "the successor's constructor and key are read and matched to the removed node; the extra field is read by nothing, and the continued link is written with the last removed node's successor, so it reaches no output")
      (tweak (input (nodeRef 0) (datumOf (at [1] (onConstr (\t fs -> Constr t (fs <> [I 0])))))) oneDeposit)
  , caseOf
      "confirmed state's element under constructor 1"
      (ShapeOnly "the confirmed state is authenticated by its token; the root's constructor, the end time and the MMR root are read by position and checked; the element's constructor decides nothing and reaches no output")
      (tweak (reference confirmedRef (datumOf (onConstr (\_ fs -> Constr 1 fs)))) oneDeposit)
  , caseOf
      "confirmed state under constructor 1"
      (ShapeOnly "the confirmed state is authenticated by its token and its end time and MMR root are read by position and checked; its constructor decides nothing and reaches no output")
      (tweak (reference confirmedRef (datumOf (at [0, 0] (onConstr (\_ fs -> Constr 1 fs))))) oneDirect)
  , caseOf
      "a retained datum under constructor 1"
      (ShapeOnly "the retained datum is pinned by its whole hash to the hash in the spent order's facts, and its key and payload are read by position; its constructor decides nothing and reaches no output")
      retainedUnder1
  , Case
      { name = "a retained payload spent as well as referenced"
      , params = paramsFor WithdrawalList
      , scriptContext = alsoSpent
      , expect = ProvenRedundant "L2: no reference input is also a spent input"
      }
  ]
  where
    retainedUnder1 =
      let w = (wd 0) {wdExternal = True}
          changed = onConstr (\_ fs -> Constr 1 fs) (retainedDatum w)
       in tweak
            ( reference (refAt 0xe0 0) (datumOf (const changed))
                . input (nodeRef 1) (datumOf (at [3, 0, 2] (const (Constr 1 [B (blake (serialise changed))]))))
            )
            (scenario (withdrawals' [w]))
    -- L2 makes this context impossible; Testing.Tx refuses it, so the retained
    -- reference is added to the spent inputs by hand, after every list input.
    alsoSpent =
      let sc = scenario (withdrawals' [(wd 0) {wdExternal = True}])
          ctx = scriptContext (caseOf "" Accept sc)
          info = scriptContextTxInfo ctx
       in ctx {scriptContextTxInfo = info {txInfoInputs = sortOn txInInfoOutRef (txInfoInputs info <> drop 2 (txInfoReferenceInputs info))}}
