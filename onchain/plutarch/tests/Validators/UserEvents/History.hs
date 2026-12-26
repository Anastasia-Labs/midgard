module Validators.UserEvents.History (tests) where

import Data.ByteString qualified as BS
import Data.List (elemIndex, nub, sortOn)
import Data.Maybe (fromMaybe)
import Data.Word (Word8)
import PlutusLedgerApi.V3
import PlutusTx.AssocMap qualified as AssocMap
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx

-- Fixtures ------------------------------------------------------------------------

bytes :: Int -> Word8 -> BuiltinByteString
bytes n w = toBuiltin (BS.replicate n w)

hash28 :: Word8 -> BuiltinByteString
hash28 = bytes 28

bb :: BuiltinByteString -> Data
bb = B . fromBuiltin

hubHash, depositHash, withdrawalHash, txOrderHash, retireHash, retentionHash, userHash, refundKey, tokHash, strangerHash :: BuiltinByteString
hubHash = hash28 0x11
depositHash = hash28 0x51
withdrawalHash = hash28 0x52
txOrderHash = hash28 0x53
retireHash = hash28 0x55
retentionHash = hash28 0x56
userHash = hash28 0x66
refundKey = hash28 0x67
tokHash = hash28 0xaa
strangerHash = hash28 0x99

data Kind = Dep | Wd
  deriving stock (Eq, Show)

ownHash, otherHash :: Kind -> BuiltinByteString
ownHash = \case
  Dep -> depositHash
  Wd -> withdrawalHash
otherHash = \case
  Dep -> withdrawalHash
  Wd -> depositHash

ownCs :: Kind -> CurrencySymbol
ownCs = CurrencySymbol . ownHash

ownCred, otherCred :: Kind -> Credential
ownCred = ScriptCredential . ScriptHash . ownHash
otherCred = ScriptCredential . ScriptHash . otherHash

retireCred, strangerCred :: Credential
retireCred = ScriptCredential (ScriptHash retireHash)
-- | A script whose hash sorts before the observers'.
strangerCred = ScriptCredential (ScriptHash (hash28 0x40))

scriptAddress :: BuiltinByteString -> Address
scriptAddress h = Address (ScriptCredential (ScriptHash h)) Nothing

keyAddress :: BuiltinByteString -> Address
keyAddress h = Address (PubKeyCredential (PubKeyHash h)) Nothing

listAddress :: Kind -> Address
listAddress = scriptAddress . ownHash

userAddress, retentionAddress, reserveAddress :: Address
userAddress = keyAddress userHash
retentionAddress = scriptAddress retentionHash
reserveAddress = scriptAddress (hash28 0x60)

kindData :: Kind -> Data
kindData = \case
  Dep -> Constr 0 []
  Wd -> Constr 1 []

lower, upper, duration, protected, inclusion :: Integer
lower = 1_700_000_000_000
upper = lower + 100_000
duration = 600_000
protected = upper + duration
inclusion = upper + 300_000

closedRange :: POSIXTimeRange
closedRange = Interval (LowerBound (Finite (POSIXTime lower)) True) (UpperBound (Finite (POSIXTime upper)) True)

refAt :: Word8 -> Integer -> TxOutRef
refAt w = TxOutRef (TxId (bytes 32 w))

walletRef, nonceRef, oneShotRef, hubRef, retentionRef, l2Ref :: TxOutRef
walletRef = refAt 0x00 7
nonceRef = refAt 0x02 0
oneShotRef = refAt 0x03 0
hubRef = refAt 0x05 0
retentionRef = refAt 0x06 0
l2Ref = refAt 0x0a 3

nodeRef :: Integer -> TxOutRef
nodeRef = refAt 0x01

-- | Parameters, in blueprint order.
paramsFor :: Kind -> [Data]
paramsFor k = [bb hubHash, kindData k, toData retentionAddress, bb retireHash, toData oneShotRef, I duration, I 1_000, I 15_000, I 1_024]

setParam :: Int -> Data -> [Data] -> [Data]
setParam i d ps = take i ps <> [d] <> drop (i + 1) ps

inline :: Data -> OutputDatum
inline d = OutputDatum (Datum (dataToBuiltinData d))

cborLen :: Data -> Integer
cborLen d = Builtins.lengthOfByteString (Builtins.serialiseData (dataToBuiltinData d))

-- | `out_ref_to_nonce`
nonceOf :: TxOutRef -> BuiltinByteString
nonceOf ref = Builtins.blake2b_256 (Builtins.serialiseData (dataToBuiltinData (toData ref)))

nonceKey :: BuiltinByteString
nonceKey = nonceOf nonceRef

-- | The Data nodes `data_budget.within_nodes` counts.
nodeCount :: Data -> Integer
nodeCount = \case
  Constr _ fs -> 1 + sum (nodeCount <$> fs)
  Map es -> 1 + sum [nodeCount k + nodeCount v | (k, v) <- es]
  List xs -> 1 + sum (nodeCount <$> xs)
  _ -> 1

withExtraField :: Data -> Data
withExtraField = \case
  Constr i fs -> Constr i (fs <> [I 9])
  d -> d

-- | The hub datum, 24 fields: deposit 7, withdrawal 8, deposit_addr 17, withdrawal_addr 18.
hubFields :: Data -> Data -> [Data]
hubFields depositAddress withdrawalAddress =
  fmap (bb . hash28) [0x41 .. 0x47]
    <> fmap bb [depositHash, withdrawalHash, txOrderHash]
    <> fmap (toData . scriptAddress . hash28) [0x41 .. 0x47]
    <> [depositAddress, withdrawalAddress, toData (scriptAddress txOrderHash), toData reserveAddress, bb (hash28 0x61), bb (hash28 0x62), toData (scriptAddress (hash28 0x62))]

hubDatum :: Data
hubDatum = Constr 0 (hubFields (toData (listAddress Dep)) (toData (listAddress Wd)))

hubOut :: Data -> TxOut
hubOut d = TxOut (scriptAddress hubHash) (value 2_000_000 [(CurrencySymbol hubHash, TokenName "MIDGARD_HUB_ORACLE", 1)]) (inline d) Nothing

hubIn :: TxInInfo
hubIn = TxInInfo hubRef (hubOut hubDatum)

walletOut :: Integer -> TxOut
walletOut lovelace = TxOut userAddress (adaValue lovelace) NoOutputDatum Nothing

walletIn :: TxOutRef -> TxInInfo
walletIn ref = TxInInfo ref (walletOut 50_000_000)

-- Links ---------------------------------------------------------------------------

rootP :: Data
rootP = Constr 0 []

keyP :: BuiltinByteString -> Data
keyP k = Constr 1 [bb k]

-- | `Link { position, next, protected_until, payload }`
link :: Data -> Maybe BuiltinByteString -> Integer -> Data -> Data
link position next protectedUntil payload = Constr 0 [position, maybe (Constr 1 []) (\k -> Constr 0 [bb k]) next, I protectedUntil, payload]

rootContent :: Data
rootContent = Constr 0 []

fillerContent :: BuiltinByteString -> Data
fillerContent rk = Constr 1 [bb rk]

nodeValue :: Kind -> BuiltinByteString -> Integer -> [(CurrencySymbol, TokenName, Integer)] -> Value
nodeValue k name lovelace extra = value lovelace ((ownCs k, TokenName name, 1) : extra)

nodeOut :: Kind -> Value -> Data -> TxOut
nodeOut k v d = TxOut (listAddress k) v (inline d) Nothing

-- | `minimum_output_lovelace(value, InlineDatum(worst))` of `node_is_funded`.
nodeFunding :: Value -> Data -> Integer
nodeFunding v = \case
  Constr 0 [position, _, _, payload] ->
    4_310 * (256 + cborLen (toData v) + cborLen (Constr 2 [Constr 0 [position, Constr 0 [B (BS.replicate 32 0xff)], I 9_223_372_036_854_775_807, payload]]))
  _ -> error "not a link"

-- | The least amount that meets a requirement depending on the amount itself.
leastAmount :: (Integer -> Integer) -> Integer
leastAmount requirement = go 1
  where
    go a = let r = requirement a in if r <= a then a else go r

-- Contexts ------------------------------------------------------------------------

{- | Adds the redeemers the ledger requires (L17) that the description leaves
out: one for every spent script input, minted policy and script withdrawal.
-}
complete :: Tx -> Tx
complete tx = tx {redeemers = tx.redeemers <> [(p, Constr 0 []) | p <- needed, p `notElem` (fst <$> tx.redeemers)]}
  where
    needed =
      [Spending (txInInfoOutRef i) | i <- tx.inputs, ScriptCredential _ <- [addressCredential (txOutAddress (txInInfoResolved i))]]
        <> nub [Minting cs | (cs, _, _) <- tx.mint]
        <> [Rewarding c | (c@(ScriptCredential _), _) <- tx.withdrawals]

inIx :: Tx -> TxOutRef -> Integer
inIx tx ref = toInteger . fromMaybe (error "no such input") $ elemIndex ref (txInInfoOutRef <$> sortOn txInInfoOutRef tx.inputs)

refIx :: Tx -> TxOutRef -> Integer
refIx tx ref = toInteger . fromMaybe (error "no such reference input") $ elemIndex ref (txInInfoOutRef <$> sortOn txInInfoOutRef tx.referenceInputs)

-- | A withdraw-handler scenario: the kind, parameters, transaction and the own redeemer.
data Sc = Sc
  { kindS :: Kind
  , paramsS :: [Data]
  , txS :: Tx
  , redeemerS :: Tx -> Data
  }

onTx :: (Tx -> Tx) -> Sc -> Sc
onTx f sc = sc {txS = f sc.txS}

onRedeemer :: (Data -> Data) -> Sc -> Sc
onRedeemer f sc = sc {redeemerS = f . sc.redeemerS}

onParams :: ([Data] -> [Data]) -> Sc -> Sc
onParams f sc = sc {paramsS = f sc.paramsS}

-- | The own observer withdraws zero, with the scenario's redeemer.
observeCase :: String -> Expect -> Sc -> Case
observeCase label verdict sc =
  Case {name = label, params = sc.paramsS, scriptContext = rewardingContext (complete tx) cred, expect = verdict}
  where
    cred = ownCred sc.kindS
    base = sc.txS
    tx =
      base
        { withdrawals = if any ((== cred) . fst) base.withdrawals then base.withdrawals else (cred, 0) : base.withdrawals
        , redeemers = (Rewarding cred, sc.redeemerS base) : [r | r@(p, _) <- base.redeemers, p /= Rewarding cred]
        }

-- | `Apply { hub_reference_index, operation }`
applyR :: Tx -> Data -> Data
applyR tx op = Constr 1 [I (refIx tx hubRef), op]

modifyAt :: Int -> (a -> a) -> [a] -> [a]
modifyAt i f xs = [if j == i then f x else x | (j, x) <- zip [0 ..] xs]

withDatum :: Data -> TxOut -> TxOut
withDatum d o = o {txOutDatum = inline d}

datumOf :: TxOut -> Data
datumOf o = case txOutDatum o of
  OutputDatum (Datum d) -> Builtins.builtinDataToData d
  _ -> error "no inline datum"

-- | Changes the link datum of output i.
onOutputLink :: Int -> (Data -> Data) -> Tx -> Tx
onOutputLink i f tx = tx {outputs = modifyAt i (\o -> withDatum (f (datumOf o)) o) tx.outputs}

-- | Field j of a constructor.
onField :: Int -> (Data -> Data) -> Data -> Data
onField j f = \case
  Constr i fs -> Constr i (modifyAt j f fs)
  d -> d

-- Tests ---------------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "user_events/history"
    [ differentialPort ledger "user_events/history.history.spend" spendCases
    , differentialPort ledger "user_events/history.history.mint" mintCases
    , differentialPort ledger "user_events/history.history.publish" publishCases
    , differentialPort ledger "user_events/history.history.else" elseCases
    , differentialPort ledger "user_events/history.history.withdraw" $
        initializeCases
          <> hubCases
          <> insertFillerCases
          <> insertOrderCases
          <> promoteCases
          <> reclaimCases
          <> retireCases
          <> exclusiveCases
    ]

-- Spend ---------------------------------------------------------------------------

rootIn :: Kind -> TxInInfo
rootIn k = TxInInfo (nodeRef 0) (nodeOut k (nodeValue k "" 3_000_000 []) (link rootP Nothing 0 rootContent))

spendTx :: Kind -> Tx
spendTx k = emptyTx {inputs = [rootIn k, walletIn walletRef], withdrawals = [(ownCred k, 0)]}

spendCase :: String -> Expect -> Kind -> TxOutRef -> (Tx -> Data) -> Tx -> Case
spendCase label verdict k ref r tx =
  Case {name = label, params = paramsFor k, scriptContext = spendingContext (complete tx {redeemers = (Spending ref, r tx) : tx.redeemers}) ref, expect = verdict}

spendCases :: [Case]
spendCases =
  [ spendCase "deposit: own input first" Accept Dep (nodeRef 0) own (spendTx Dep)
  , spendCase "withdrawal: own input first" Accept Wd (nodeRef 0) own (spendTx Wd)
  , spendCase
      "own input last, among other withdrawals"
      Accept
      Dep
      (nodeRef 0)
      own
      (spendTx Dep)
        { inputs = [walletIn (refAt 0x00 1), rootIn Dep, walletIn (refAt 0xf0 0)]
        , withdrawals = [(ScriptCredential (ScriptHash (hash28 0x40)), 0), (ownCred Dep, 0), (PubKeyCredential (PubKeyHash userHash), 5)]
        }
  , spendCase "no withdrawal" Reject Dep (nodeRef 0) own (spendTx Dep) {withdrawals = []}
  , spendCase "own observer withdraws one lovelace" Reject Dep (nodeRef 0) own (spendTx Dep) {withdrawals = [(ownCred Dep, 1)]}
  , spendCase "only the other kind's observer withdraws" Reject Dep (nodeRef 0) own (spendTx Dep) {withdrawals = [(ownCred Wd, 0)]}
  , spendCase "index names another input" Reject Dep (nodeRef 0) (\tx -> I (inIx tx walletRef)) (spendTx Dep)
  , spendCase
      "index names another list input"
      Reject
      Dep
      (nodeRef 0)
      (\tx -> I (inIx tx (nodeRef 1)))
      (spendTx Dep) {inputs = [rootIn Dep, TxInInfo (nodeRef 1) (txInInfoResolved (rootIn Dep)), walletIn walletRef]}
  , spendCase "negative index" Reject Dep (nodeRef 0) (const (I (-1))) (spendTx Dep)
  , spendCase "index past the end" Reject Dep (nodeRef 0) (const (I 2)) (spendTx Dep)
  , spendCase "redeemer not an integer" Reject Dep (nodeRef 0) (const (B "0")) (spendTx Dep)
  ]
  where
    own tx = I (inIx tx (nodeRef 0))

-- Mint ----------------------------------------------------------------------------

mintTx :: Kind -> Tx
mintTx k = emptyTx {inputs = [walletIn walletRef], mint = [(ownCs k, TokenName "x", 1)], withdrawals = [(ownCred k, 0)]}

mintCase :: String -> Expect -> Kind -> Tx -> Case
mintCase label verdict k tx = Case {name = label, params = paramsFor k, scriptContext = mintingContext (complete tx) (ownCs k), expect = verdict}

mintCases :: [Case]
mintCases =
  [ mintCase "deposit: own observer withdraws zero" Accept Dep (mintTx Dep)
  , mintCase "withdrawal: burning, any redeemer" Accept Wd (mintTx Wd) {mint = [(ownCs Wd, TokenName "x", -1)], redeemers = [(Minting (ownCs Wd), B "any")]}
  , mintCase "no withdrawal" Reject Dep (mintTx Dep) {withdrawals = []}
  , mintCase "another script withdraws" Reject Dep (mintTx Dep) {withdrawals = [(ownCred Wd, 0)]}
  , mintCase "own observer withdraws one lovelace" Reject Dep (mintTx Dep) {withdrawals = [(ownCred Dep, 1)]}
  ]

-- Publish and else -----------------------------------------------------------------

publishCase :: String -> Expect -> TxCert -> Case
publishCase label verdict cert =
  Case
    { name = label
    , params = paramsFor Dep
    , scriptContext = certifyingContext (complete (mintTx Dep) {mint = [], certs = [cert], redeemers = [(Certifying 0 cert, I 0)]}) 0
    , expect = verdict
    }

publishCases :: [Case]
publishCases =
  [ publishCase "registration" Accept (TxCertRegStaking (ownCred Dep) Nothing)
  , publishCase "registration with a deposit" Accept (TxCertRegStaking (ownCred Dep) (Just (Lovelace 2_000_000)))
  , publishCase "deregistration" Reject (TxCertUnRegStaking (ownCred Dep) Nothing)
  , publishCase "delegation" Reject (TxCertDelegStaking (ownCred Dep) (DelegStake (PubKeyHash userHash)))
  ]

{- | A voting or a proposing context. 'Testing.Tx' models neither, so the vote
or the proposal, and its redeemer (last, L10), are added here by hand.
-}
votingContext, proposingContext :: Tx -> Credential -> Data -> ScriptContext
votingContext tx cred r =
  let voter = DRepVoter (DRepCredential cred)
      base = txInfo (complete tx)
   in ScriptContext
        base
          { txInfoVotes = AssocMap.singleton voter (AssocMap.singleton (GovernanceActionId (TxId (bytes 32 0x0e)) 0) VoteYes)
          , txInfoRedeemers = AssocMap.unsafeFromList (AssocMap.toList (txInfoRedeemers base) <> [(Voting voter, Redeemer (dataToBuiltinData r))])
          }
        (Redeemer (dataToBuiltinData r))
        (VotingScript voter)
proposingContext tx cred r =
  let guardrail = case cred of
        ScriptCredential h -> h
        PubKeyCredential _ -> error "a guardrail is a script"
      proposal = ProposalProcedure (Lovelace 100_000_000_000) (PubKeyCredential (PubKeyHash userHash)) (TreasuryWithdrawals (AssocMap.singleton (PubKeyCredential (PubKeyHash userHash)) (Lovelace 1)) (Just guardrail))
      base = txInfo (complete tx)
   in ScriptContext
        base
          { txInfoProposalProcedures = [proposal]
          , txInfoRedeemers = AssocMap.unsafeFromList (AssocMap.toList (txInfoRedeemers base) <> [(Proposing 0 proposal, Redeemer (dataToBuiltinData r))])
          }
        (Redeemer (dataToBuiltinData r))
        (ProposingScript 0 proposal)

elseCases :: [Case]
elseCases =
  [ Case "voting purpose" (paramsFor Dep) (votingContext (mintTx Dep) {mint = []} (ownCred Dep) (I 0)) Reject
  , Case "proposing purpose" (paramsFor Dep) (proposingContext (mintTx Dep) {mint = []} (ownCred Dep) (I 0)) Reject
  ]

-- Initialize ------------------------------------------------------------------------

rootLink :: Data
rootLink = link rootP Nothing protected rootContent

initSc :: Kind -> Integer -> Sc
initSc k lovelace =
  Sc
    { kindS = k
    , paramsS = paramsFor k
    , txS =
        emptyTx
          { inputs = [walletIn oneShotRef, walletIn walletRef]
          , outputs = [nodeOut k (nodeValue k "" lovelace []) rootLink]
          , mint = [(ownCs k, TokenName "", 1)]
          , validRange = closedRange
          }
    , redeemerS = \tx -> Constr 0 [I (inIx tx oneShotRef), I 0]
    }

rootLeast :: Integer
rootLeast = leastAmount (\a -> nodeFunding (nodeValue Dep "" a []) rootLink)

initializeCases :: [Case]
initializeCases =
  [ observeCase "Initialize: deposit" Accept (initSc Dep 5_000_000)
  , observeCase "Initialize: withdrawal" Accept (initSc Wd 5_000_000)
  , observeCase "Initialize: root output after another output" Accept $
      onTx (\tx -> tx {outputs = walletOut 2_000_000 : tx.outputs}) (initSc Dep 5_000_000) {redeemerS = \tx -> Constr 0 [I (inIx tx oneShotRef), I 1]}
  , observeCase "Initialize: least funding" Accept (initSc Dep rootLeast)
  , observeCase "Initialize: one lovelace short of the funding" Reject (initSc Dep (rootLeast - 1))
  , -- Aiken reads `Initialize` by position too.
    observeCase "Initialize: redeemer with an extra field" Accept (onRedeemer withExtraField (initSc Dep 5_000_000))
  , observeCase "Initialize: nonce index names another input" Reject (initSc Dep 5_000_000) {redeemerS = \tx -> Constr 0 [I (inIx tx walletRef), I 0]}
  , observeCase "Initialize: negative nonce index" Reject $ onRedeemer (onField 0 (const (I (-1)))) (initSc Dep 5_000_000)
  , observeCase "Initialize: root index past the outputs" Reject $ onRedeemer (onField 1 (const (I 1))) (initSc Dep 5_000_000)
  , observeCase "Initialize: a list input is spent" Reject $
      onTx (\tx -> tx {inputs = rootIn Dep : tx.inputs}) (initSc Dep 5_000_000)
  , observeCase "Initialize: list input at a staked address" Reject $
      onTx (\tx -> tx {inputs = TxInInfo (nodeRef 0) (walletOut 2_000_000) {txOutAddress = Address (ownCred Dep) (Just (StakingHash (PubKeyCredential (PubKeyHash userHash))))} : tx.inputs}) (initSc Dep 5_000_000)
  , observeCase "Initialize: root with a successor" Reject $ onTx (onOutputLink 0 (onField 1 (const (Constr 0 [bb (bytes 32 0x40)])))) (initSc Dep 5_000_000)
  , observeCase "Initialize: root protection off by one" Reject $ onTx (onOutputLink 0 (onField 2 (const (I (protected + 1))))) (initSc Dep 5_000_000)
  , observeCase "Initialize: root at a key position" Reject $ onTx (onOutputLink 0 (onField 0 (const (keyP (bytes 32 0x40))))) (initSc Dep 5_000_000)
  , observeCase "Initialize: root position with a field" Reject $ onTx (onOutputLink 0 (onField 0 (const (Constr 0 [I 0])))) (initSc Dep 5_000_000)
  , observeCase "Initialize: root carries a filler" Reject $ onTx (onOutputLink 0 (onField 3 (const (fillerContent refundKey)))) (initSc Dep 5_000_000)
  , observeCase "Initialize: root content with a field" Reject $ onTx (onOutputLink 0 (onField 3 (const (Constr 0 [I 0])))) (initSc Dep 5_000_000)
  , observeCase "Initialize: root datum with an extra field" Reject $ onTx (onOutputLink 0 withExtraField) (initSc Dep 5_000_000)
  , observeCase "Initialize: root token of another name" Reject $
      onTx (\tx -> tx {mint = [(ownCs Dep, TokenName "r", 1)], outputs = [nodeOut Dep (value 5_000_000 [(ownCs Dep, TokenName "r", 1)]) rootLink]}) (initSc Dep 5_000_000)
  , observeCase "Initialize: two root tokens" Reject $
      onTx (\tx -> tx {mint = [(ownCs Dep, TokenName "", 2)], outputs = [nodeOut Dep (value 5_000_000 [(ownCs Dep, TokenName "", 2)]) rootLink]}) (initSc Dep 5_000_000)
  , observeCase "Initialize: another own token minted elsewhere" Reject $
      onTx (\tx -> tx {mint = [(ownCs Dep, TokenName "", 1), (ownCs Dep, TokenName "y", 1)], outputs = tx.outputs <> [TxOut userAddress (value 2_000_000 [(ownCs Dep, TokenName "y", 1)]) NoOutputDatum Nothing]}) (initSc Dep 5_000_000)
  , observeCase "Initialize: root holds another token" Reject $
      onTx (\tx -> tx {outputs = [nodeOut Dep (nodeValue Dep "" 5_000_000 [(CurrencySymbol tokHash, TokenName "t", 1)]) rootLink]}) (initSc Dep 5_000_000)
  , observeCase "Initialize: root at a staked address" Reject $
      onTx (\tx -> tx {outputs = modifyAt 0 (\o -> o {txOutAddress = Address (ownCred Dep) (Just (StakingHash (PubKeyCredential (PubKeyHash userHash))))}) tx.outputs}) (initSc Dep 5_000_000)
  , observeCase "Initialize: root with a reference script" Reject $
      onTx (\tx -> tx {outputs = modifyAt 0 (\o -> o {txOutReferenceScript = Just (ScriptHash strangerHash)}) tx.outputs}) (initSc Dep 5_000_000)
  , observeCase "Initialize: unbounded range" Reject $ onTx (\tx -> tx {validRange = always}) (initSc Dep 5_000_000)
  , observeCase "Initialize: range too long" Reject $
      onTx (\tx -> tx {validRange = Interval (LowerBound (Finite (POSIXTime (upper - 480_001))) True) (UpperBound (Finite (POSIXTime upper)) True)}) (initSc Dep 5_000_000)
  ]

-- Hub oracle ----------------------------------------------------------------------

fillerKey, predKey, succKey :: BuiltinByteString
fillerKey = bytes 32 0x40
predKey = bytes 32 0x20
succKey = bytes 32 0xf0

fillerLink :: Data
fillerLink = link (keyP fillerKey) Nothing protected (fillerContent refundKey)

-- | `InsertFiller` after the root, which has no successor.
insertFillerSc :: Kind -> Integer -> Sc
insertFillerSc k lovelace =
  Sc
    { kindS = k
    , paramsS = paramsFor k
    , txS =
        emptyTx
          { inputs = [rootIn k, walletIn walletRef]
          , referenceInputs = [hubIn]
          , outputs =
              [ nodeOut k (nodeValue k "" 3_000_000 []) (link rootP (Just fillerKey) protected rootContent)
              , nodeOut k (nodeValue k fillerKey lovelace []) fillerLink
              ]
          , mint = [(ownCs k, TokenName fillerKey, 1)]
          , validRange = closedRange
          }
    , redeemerS = \tx -> applyR tx (Constr 0 [I (inIx tx (nodeRef 0)), I 0, I 1])
    }

withHubDatum :: Data -> Sc -> Sc
withHubDatum d = onTx (\tx -> tx {referenceInputs = [TxInInfo hubRef (hubOut d)]})

hubCases :: [Case]
hubCases =
  [ observeCase "hub: token at another address" Reject $ onTx (\tx -> tx {referenceInputs = [TxInInfo hubRef (hubOut hubDatum) {txOutAddress = scriptAddress strangerHash}]}) sc
  , observeCase "hub: UTxO holds another token too" Reject $
      onTx (\tx -> tx {referenceInputs = [TxInInfo hubRef (hubOut hubDatum) {txOutValue = value 2_000_000 [(CurrencySymbol hubHash, TokenName "MIDGARD_HUB_ORACLE", 1), (CurrencySymbol tokHash, TokenName "t", 1)]}]}) sc
  , observeCase "hub: datum of another constructor" Reject $ withHubDatum (Constr 1 (hubFields (toData (listAddress Dep)) (toData (listAddress Wd)))) sc
  , observeCase "hub: index names another reference input" Reject $
      onRedeemer (onField 0 (const (I 1))) $
        onTx (\tx -> tx {referenceInputs = [hubIn, TxInInfo retentionRef (walletOut 2_000_000)]}) sc
  , observeCase "hub: negative index" Reject $ onRedeemer (onField 0 (const (I (-1)))) sc
  , observeCase "hub: names this script's address but another policy" Reject $
      withHubDatum (Constr 0 (modifyAt 7 (const (bb strangerHash)) (hubFields (toData (listAddress Dep)) (toData (listAddress Wd))))) sc
  , observeCase "hub: names this policy at a staked address" Reject $
      withHubDatum (Constr 0 (hubFields (toData (Address (ownCred Dep) (Just (StakingHash (PubKeyCredential (PubKeyHash userHash)))))) (toData (listAddress Wd)))) sc
  , observeCase "hub: both kinds name the same policy" Reject $
      withHubDatum (Constr 0 (modifyAt 8 (const (bb depositHash)) (hubFields (toData (listAddress Dep)) (toData (listAddress Wd))))) sc
  , observeCase "hub: deposit parameters on the withdrawal script" Reject $
      sc {paramsS = paramsFor Dep, kindS = Wd, txS = (insertFillerSc Wd 5_000_000).txS}
  , observeCase
      "hub: list address with an extra field"
      ( ShapeOnly
          "the hub datum is written once by the deployment, under the hub oracle token; a hub so written would make the scheduler, which compares this address with nodes' addresses as Data, recognise no order; no transaction author can produce it"
      )
      $ withHubDatum (Constr 0 (hubFields (withExtraField (toData (listAddress Dep))) (toData (listAddress Wd)))) sc
  , -- Lazy binding: under `Deposit` the withdrawal address (field 18) is
    -- never read, so a hub datum that stops after field 17 is accepted.
    observeCase "hub: datum ends after deposit_addr, deposit kind" Accept $
      withHubDatum (Constr 0 (take 18 (hubFields (toData (listAddress Dep)) (toData (listAddress Wd))))) sc
  , observeCase "hub: datum ends after deposit_addr, withdrawal kind" Reject $
      withHubDatum (Constr 0 (take 18 (hubFields (toData (listAddress Dep)) (toData (listAddress Wd))))) (insertFillerSc Wd 5_000_000)
  ]
  where
    sc = insertFillerSc Dep 5_000_000

-- InsertFiller --------------------------------------------------------------------

fillerLeast :: Integer
fillerLeast = leastAmount (\a -> nodeFunding (nodeValue Dep fillerKey a []) fillerLink)

{- | `InsertFiller` between a key node and its successor, with unrelated
inputs and outputs around.
-}
insertBetweenSc :: Kind -> Sc
insertBetweenSc k =
  Sc
    { kindS = k
    , paramsS = paramsFor k
    , txS =
        emptyTx
          { inputs = [walletIn walletRef, predIn, walletIn (refAt 0xf0 1)]
          , referenceInputs = [hubIn]
          , outputs =
              [ walletOut 3_000_000
              , nodeOut k (nodeValue k fillerKey 5_000_000 []) (link (keyP fillerKey) (Just succKey) protected (fillerContent refundKey))
              , nodeOut k predValue (link (keyP predKey) (Just fillerKey) protected (fillerContent userHash))
              ]
          , mint = [(ownCs k, TokenName fillerKey, 1)]
          , validRange = closedRange
          }
    , redeemerS = \tx -> applyR tx (Constr 0 [I (inIx tx (nodeRef 3)), I 2, I 1])
    }
  where
    predValue = nodeValue k predKey 4_000_000 []
    predIn = TxInInfo (nodeRef 3) (nodeOut k predValue (link (keyP predKey) (Just succKey) lower (fillerContent userHash)))

insertFillerCases :: [Case]
insertFillerCases =
  [ observeCase "InsertFiller: deposit, after the root" Accept sc
  , observeCase "InsertFiller: withdrawal, after the root" Accept (insertFillerSc Wd 5_000_000)
  , observeCase "InsertFiller: between two keys, among other inputs and outputs" Accept (insertBetweenSc Dep)
  , observeCase "InsertFiller: least funding" Accept (insertFillerSc Dep fillerLeast)
  , observeCase "InsertFiller: one lovelace short of the funding" Reject (insertFillerSc Dep (fillerLeast - 1))
  , observeCase "InsertFiller: key before the predecessor's" Reject $
      onTx (\tx -> tx {mint = [(ownCs Dep, TokenName small, 1)], outputs = [nodeOut Dep predValue (link (keyP predKey) (Just small) protected (fillerContent userHash)), nodeOut Dep (nodeValue Dep small 5_000_000 []) (link (keyP small) (Just succKey) protected (fillerContent refundKey)), walletOut 3_000_000]}) $
        onRedeemer (onField 1 (onField 1 (const (I 0)) . onField 2 (const (I 1)))) (insertBetweenSc Dep)
  , observeCase "InsertFiller: key equal to the successor" Reject $
      onTx (\tx -> tx {mint = [(ownCs Dep, TokenName succKey, 1)], outputs = [walletOut 3_000_000, nodeOut Dep (nodeValue Dep succKey 5_000_000 []) (link (keyP succKey) (Just succKey) protected (fillerContent refundKey)), nodeOut Dep predValue (link (keyP predKey) (Just succKey) protected (fillerContent userHash))]}) (insertBetweenSc Dep)
  , observeCase "InsertFiller: new node drops the successor" Reject $ onTx (onOutputLink 1 (onField 1 (const (Constr 1 [])))) (insertBetweenSc Dep)
  , observeCase "InsertFiller: new node's successor with an extra field" Reject $ onTx (onOutputLink 1 (onField 1 withExtraField)) (insertBetweenSc Dep)
  , observeCase "InsertFiller: new node's protection off by one" Reject $ onTx (onOutputLink 1 (onField 2 (const (I (protected - 1))))) sc
  , observeCase "InsertFiller: predecessor still protected" Reject $
      onTx (\tx -> tx {inputs = [TxInInfo (nodeRef 0) (nodeOut Dep rootValue (link rootP Nothing (lower + 1) rootContent)), walletIn walletRef]}) sc
  , observeCase "InsertFiller: predecessor without its list token" Reject $
      onTx (\tx -> tx {inputs = [TxInInfo (nodeRef 0) (nodeOut Dep (adaValue 3_000_000) (link rootP Nothing 0 rootContent)), walletIn walletRef], outputs = modifyAt 0 (\o -> o {txOutValue = adaValue 3_000_000}) tx.outputs}) sc
  , observeCase "InsertFiller: another list input is spent" Reject $
      onTx (\tx -> tx {inputs = tx.inputs <> [TxInInfo (nodeRef 9) (nodeOut Dep (nodeValue Dep succKey 2_000_000 []) (link (keyP succKey) Nothing 0 (fillerContent refundKey)))]}) sc
  , observeCase "InsertFiller: a staked input at the list credential" Reject $
      onTx (\tx -> tx {inputs = tx.inputs <> [TxInInfo (nodeRef 9) (walletOut 2_000_000) {txOutAddress = Address (ownCred Dep) (Just (StakingHash (PubKeyCredential (PubKeyHash userHash))))}]}) sc
  , observeCase "InsertFiller: no token minted" Reject $ onTx (\tx -> tx {mint = [], outputs = modifyAt 1 (\o -> o {txOutValue = adaValue 5_000_000}) tx.outputs}) sc
  , observeCase "InsertFiller: two tokens minted" Reject $
      onTx (\tx -> tx {mint = [(ownCs Dep, TokenName fillerKey, 2)], outputs = modifyAt 1 (\o -> o {txOutValue = value 5_000_000 [(ownCs Dep, TokenName fillerKey, 2)]}) tx.outputs}) sc
  , observeCase "InsertFiller: claims the same output twice" Reject $ onRedeemer (onField 1 (onField 1 (const (I 1)))) sc
  , observeCase "InsertFiller: filler index past the outputs" Reject $ onRedeemer (onField 1 (onField 2 (const (I 2)))) sc
  , observeCase "InsertFiller: predecessor not continued (value changed)" Reject $
      onTx (\tx -> tx {outputs = modifyAt 0 (\o -> o {txOutValue = nodeValue Dep "" 3_000_001 []}) tx.outputs}) sc
  , observeCase "InsertFiller: continued payload changed" Reject $ onTx (onOutputLink 0 (onField 3 (const (Constr 0 [I 1])))) sc
  , observeCase "InsertFiller: continued without the new successor" Reject $ onTx (onOutputLink 0 (onField 1 (const (Constr 1 [])))) sc
  , observeCase "InsertFiller: continued protection off by one" Reject $ onTx (onOutputLink 0 (onField 2 (const (I (protected + 1))))) sc
  , observeCase "InsertFiller: continued moved to another key" Reject $ onTx (onOutputLink 0 (onField 0 (const (keyP predKey)))) sc
  , observeCase "InsertFiller: continued datum with an extra field" Reject $ onTx (onOutputLink 0 withExtraField) sc
  , observeCase "InsertFiller: refund key of 27 bytes" Reject $ onTx (onOutputLink 1 (onField 3 (const (fillerContent (bytes 27 0x67))))) sc
  , observeCase "InsertFiller: filler content with an extra field" Reject $ onTx (onOutputLink 1 (onField 3 withExtraField)) sc
  , observeCase "InsertFiller: new node carries an order" Reject $ onTx (onOutputLink 1 (onField 3 (const (Constr 2 [I 0])))) sc
  , observeCase "InsertFiller: new node datum with an extra field" Reject $ onTx (onOutputLink 1 withExtraField) sc
  , observeCase "InsertFiller: filler holds another token" Reject $
      onTx (\tx -> tx {outputs = modifyAt 1 (\o -> o {txOutValue = nodeValue Dep fillerKey 5_000_000 [(CurrencySymbol tokHash, TokenName "t", 1)]}) tx.outputs}) sc
  , observeCase "InsertFiller: filler at a staked address" Reject $
      onTx (\tx -> tx {outputs = modifyAt 1 (\o -> o {txOutAddress = Address (ownCred Dep) (Just (StakingHash (PubKeyCredential (PubKeyHash userHash))))}) tx.outputs}) sc
  , observeCase "InsertFiller: open range" Reject $ onTx (\tx -> tx {validRange = Interval (LowerBound (Finite (POSIXTime lower)) True) (UpperBound PosInf True)}) sc
  , observeCase "InsertFiller: key of 31 bytes" Reject $
      onTx (\tx -> tx {mint = [(ownCs Dep, TokenName short, 1)], outputs = [nodeOut Dep rootValue (link rootP (Just short) protected rootContent), nodeOut Dep (nodeValue Dep short 5_000_000 []) (link (keyP short) Nothing protected (fillerContent refundKey))]}) sc
  , observeCase "InsertFiller: Apply with an extra field" (ShapeOnly "the port reads Apply's two fields; no script reads a third") (onRedeemer withExtraField sc)
  , observeCase "InsertFiller: operation with an extra field" (ShapeOnly "the port reads the operation's three fields; no script reads a fourth") (onRedeemer (onField 1 withExtraField) sc)
  , observeCase
      "InsertFiller: spent predecessor datum with an extra field"
      ( ShapeOnly
          "a spent node's datum, written by this script, is read by position; the continued node is checked in full against the four fields read, so the extra field is dropped and nothing reads it"
      )
      $ onTx (\tx -> tx {inputs = [TxInInfo (nodeRef 0) (nodeOut Dep rootValue (withExtraField (link rootP Nothing 0 rootContent))), walletIn walletRef]}) sc
  ]
  where
    sc = insertFillerSc Dep 5_000_000
    rootValue = nodeValue Dep "" 3_000_000 []
    predValue = nodeValue Dep predKey 4_000_000 []
    small = bytes 32 0x10
    short = bytes 31 0x40

-- Orders --------------------------------------------------------------------------

data Loc = InlineLoc | ExternalLoc
  deriving stock (Eq)

-- | `DepositPayload { DepositEvent { id, DepositInfo { l2_address, l2_network_id, l2_datum } } }`
data DP = DP {dId :: Data, dAddress :: Data, dNetwork :: Integer, dDatum :: Data}

dp0 :: DP
dp0 = DP (toData nonceRef) (toData userAddress) 0 (Constr 1 [])

dpData :: DP -> Data
dpData d = Constr 0 [Constr 0 [d.dId, Constr 0 [d.dAddress, I d.dNetwork, d.dDatum]]]

{- | `WithdrawalPayload { WithdrawalEvent { id, WithdrawalInfo { WithdrawalBody
{ l2_outref, l2_owner, l2_value, l1_address, l1_datum }, signature, validity }
}, refund_address, refund_datum }`
-}
data WP = WP
  { wId :: Data
  , wL2Outref :: Data
  , wOwner :: Data
  , wValue :: Data
  , wL1Address :: Data
  , wL1Datum :: Data
  , wSignature :: Data
  , wValidity :: Data
  , wRefundAddress :: Data
  , wRefundDatum :: Data
  }

lovelaceMap :: Integer -> Data
lovelaceMap t = Map [(B "", Map [(B "", I t)])]

wp0 :: WP
wp0 = WP (toData nonceRef) (toData l2Ref) (bb userHash) (lovelaceMap 8_000_000) (toData userAddress) (Constr 0 []) (List [bb (bytes 32 0x55), bb (bytes 64 0x66)]) (Constr 0 []) (toData userAddress) (Constr 0 [])

wpData :: WP -> Data
wpData w = Constr 1 [Constr 0 [w.wId, Constr 0 [Constr 0 [w.wL2Outref, w.wOwner, w.wValue, w.wL1Address, w.wL1Datum], w.wSignature, w.wValidity]], w.wRefundAddress, w.wRefundDatum]

data OrderSpec = OrderSpec
  { okind :: Kind
  , oloc :: Loc
  , opayload :: Data
  , ostructural :: Integer
  , oada :: Integer
  , otokens :: [(CurrencySymbol, TokenName, Integer)]
  , ofacts :: Data -> Data
  , oeventData :: Data -> Data
  , oretention :: TxOut -> TxOut
  , oexternal :: Maybe (Tx -> Data)
  , ovalue :: Maybe Value
  , okey :: BuiltinByteString
  }

depositSpec, withdrawalSpec :: Loc -> OrderSpec
depositSpec loc = OrderSpec Dep loc (dpData dp0) 2_000_000 20_000_000 [] id id id Nothing Nothing nonceKey
withdrawalSpec loc = OrderSpec Wd loc (wpData wp0) 0 5_000_000 [] id id id Nothing Nothing nonceKey

-- | `EventData { event_key, event_payload, reclaim_auth }`
eventDataOf :: OrderSpec -> Data
eventDataOf s = s.oeventData (Constr 0 [bb s.okey, s.opayload, Constr 0 [bb userHash]])

factsOf :: OrderSpec -> Data
factsOf s = s.ofacts (Constr 0 [toData nonceRef, I inclusion, location, I s.ostructural, bb refundKey])
  where
    location = case s.oloc of
      InlineLoc -> Constr 0 [s.opayload]
      ExternalLoc -> Constr 1 [bb (Builtins.blake2b_256 (Builtins.serialiseData (dataToBuiltinData (eventDataOf s))))]

orderLinkOf :: OrderSpec -> Data
orderLinkOf s = link (keyP s.okey) Nothing protected (Constr 2 [factsOf s])

orderValueOf :: OrderSpec -> Value
orderValueOf s = fromMaybe (nodeValue s.okind s.okey s.oada s.otokens) s.ovalue

orderOutOf :: OrderSpec -> TxOut
orderOutOf s = nodeOut s.okind (orderValueOf s) (orderLinkOf s)

nonceIn :: TxInInfo
nonceIn = TxInInfo nonceRef (walletOut 30_000_000)

orderRefs :: OrderSpec -> [TxInInfo]
orderRefs s = hubIn : [TxInInfo retentionRef (s.oretention (TxOut retentionAddress (adaValue 2_000_000) (inline (eventDataOf s)) Nothing)) | s.oloc == ExternalLoc]

externalOf :: OrderSpec -> Tx -> Data
externalOf s tx = case s.oexternal of
  Just f -> f tx
  Nothing -> if s.oloc == ExternalLoc then Constr 0 [I (refIx tx retentionRef)] else Constr 1 []

insertOrderSc :: OrderSpec -> Sc
insertOrderSc s =
  Sc
    { kindS = k
    , paramsS = paramsFor k
    , txS =
        emptyTx
          { inputs = [rootIn k, nonceIn]
          , referenceInputs = orderRefs s
          , outputs = [nodeOut k (nodeValue k "" 3_000_000 []) (link rootP (Just s.okey) protected rootContent), orderOutOf s]
          , mint = [(ownCs k, TokenName s.okey, 1)]
          , validRange = closedRange
          }
    , redeemerS = \tx -> applyR tx (Constr 1 [I (inIx tx (nodeRef 0)), I 0, I 1, I (inIx tx nonceRef), externalOf s tx])
    }
  where
    k = s.okind

fillerIn :: Kind -> TxInInfo
fillerIn k = TxInInfo (nodeRef 1) (nodeOut k (nodeValue k nonceKey 5_000_000 []) (link (keyP nonceKey) Nothing 0 (fillerContent refundKey)))

refundOut :: Integer -> TxOut
refundOut lovelace = TxOut (keyAddress refundKey) (adaValue lovelace) NoOutputDatum Nothing

promoteSc :: OrderSpec -> Sc
promoteSc s =
  Sc
    { kindS = k
    , paramsS = paramsFor k
    , txS =
        emptyTx
          { inputs = [fillerIn k, nonceIn]
          , referenceInputs = orderRefs s
          , outputs = [orderOutOf s, refundOut 5_000_000]
          , validRange = closedRange
          }
    , redeemerS = \tx -> applyR tx (Constr 2 [I (inIx tx (nodeRef 1)), I 0, I 1, I (inIx tx nonceRef), externalOf s tx])
    }
  where
    k = s.okind

-- | Changes field j of the payload of `Facts`' inline location.
onDeposit :: (DP -> DP) -> OrderSpec -> OrderSpec
onDeposit f s = s {opayload = dpData (f dp0)}

onWithdrawal :: (WP -> WP) -> OrderSpec -> OrderSpec
onWithdrawal f s = s {opayload = wpData (f wp0)}

pointerAddress, shortCredentialAddress, stakedAddress :: Data
pointerAddress = toData (Address (PubKeyCredential (PubKeyHash userHash)) (Just (StakingPtr 1 2 3)))
shortCredentialAddress = toData (keyAddress (bytes 27 0x66))
stakedAddress = toData (Address (ScriptCredential (ScriptHash userHash)) (Just (StakingHash (PubKeyCredential (PubKeyHash refundKey)))))

otherTokens :: Int -> [(CurrencySymbol, TokenName, Integer)]
otherTokens n = [(CurrencySymbol tokHash, TokenName (bytes 4 (fromIntegral i)), 7) | i <- [1 .. n]]

insertOrderCases :: [Case]
insertOrderCases =
  [ observeCase "InsertOrder: deposit, inline" Accept (insertOrderSc dep)
  , observeCase "InsertOrder: deposit, external, with tokens and an L2 datum" Accept $
      insertOrderSc (onDeposit (\d -> d {dDatum = Constr 0 [Constr 0 [I 1, B "datum"]], dAddress = stakedAddress}) (depositSpec ExternalLoc)) {otokens = otherTokens 3 <> [(CurrencySymbol (hash28 0xbb), TokenName "b", 1)]}
  , observeCase "InsertOrder: withdrawal, inline" Accept (insertOrderSc wd)
  , observeCase "InsertOrder: withdrawal, external, with datums and tokens to pay" Accept $
      insertOrderSc (onWithdrawal (\w -> w {wValue = Map [(bb tokHash, Map [(B "a", I 5), (B "b", I 6)]), (B "", Map [(B "", I 8_000_000)])], wL1Datum = Constr 1 [bb (bytes 32 0x01)], wRefundDatum = Constr 2 [I 7], wL1Address = stakedAddress}) (withdrawalSpec ExternalLoc))
  , -- Funding boundaries, worked out from the Aiken definitions here.
    observeCase "InsertOrder: deposit node at least funding" Accept (insertOrderSc dep {ostructural = 0, oada = depositNodeLeast})
  , observeCase "InsertOrder: deposit node one lovelace short" Reject (insertOrderSc dep {ostructural = 0, oada = depositNodeLeast - 1})
  , observeCase "InsertOrder: deposit original at least funding" Accept (insertOrderSc depTokens {ostructural = 20_000_000 - originalLeast})
  , observeCase "InsertOrder: deposit original one lovelace short" Reject (insertOrderSc depTokens {ostructural = 20_000_000 - originalLeast + 1})
  , observeCase "InsertOrder: deposit structural lovelace is all the lovelace" Reject (insertOrderSc dep {ostructural = 20_000_000})
  , observeCase "InsertOrder: deposit of 2^32 - 1 lovelace" Accept (insertOrderSc dep {oada = wide - 1})
  , observeCase "InsertOrder: deposit of 2^32 lovelace, original below 2^32" Accept (insertOrderSc dep {oada = wide})
  , observeCase "InsertOrder: deposit of 2^32 lovelace, original at least funding" Accept (insertOrderSc dep {oada = wide, ostructural = wide - netLeast})
  , observeCase "InsertOrder: deposit of 2^32 lovelace, original one lovelace short" Reject (insertOrderSc dep {oada = wide, ostructural = wide - netLeast + 1})
  , observeCase "InsertOrder: withdrawal node at least funding" Accept (insertOrderSc wd {oada = withdrawalNodeLeast})
  , observeCase "InsertOrder: withdrawal node one lovelace short" Reject (insertOrderSc wd {oada = withdrawalNodeLeast - 1})
  , observeCase "InsertOrder: withdrawal locked at least funding" Accept (insertOrderSc bigRefund {oada = lockedLeast})
  , observeCase "InsertOrder: withdrawal locked one lovelace short" Reject (insertOrderSc bigRefund {oada = lockedLeast - 1})
  , observeCase "InsertOrder: withdrawal target at least funding" Accept (insertOrderSc (bigL1 targetLeast))
  , observeCase "InsertOrder: withdrawal target one lovelace short" Reject (insertOrderSc (bigL1 (targetLeast - 1)))
  , -- Payload limits, at the boundary.
    observeCase "InsertOrder: payload at the inline limit" Accept (onParams (setParam 6 (I inlineLength)) (insertOrderSc dep))
  , observeCase "InsertOrder: payload one byte over the inline limit" Reject (onParams (setParam 6 (I (inlineLength - 1))) (insertOrderSc dep))
  , observeCase "InsertOrder: inline payload at the byte limit" Accept (onParams (setParam 7 (I inlineLength)) (insertOrderSc dep))
  , observeCase "InsertOrder: inline payload one byte over the byte limit" Reject (onParams (setParam 7 (I (inlineLength - 1))) (insertOrderSc dep))
  , observeCase "InsertOrder: external payload at the byte limit" Accept (onParams (setParam 7 (I externalLength)) (insertOrderSc depExternal))
  , observeCase "InsertOrder: external payload one byte over the byte limit" Reject (onParams (setParam 7 (I (externalLength - 1))) (insertOrderSc depExternal))
  , observeCase "InsertOrder: inline payload at the node limit" Accept (onParams (setParam 8 (I inlineNodes)) (insertOrderSc dep))
  , observeCase "InsertOrder: inline payload one node over the limit" Reject (onParams (setParam 8 (I (inlineNodes - 1))) (insertOrderSc dep))
  , observeCase "InsertOrder: external payload at the node limit" Accept (onParams (setParam 8 (I externalNodes)) (insertOrderSc depExternal))
  , observeCase "InsertOrder: external payload one node over the limit" Reject (onParams (setParam 8 (I (externalNodes - 1))) (insertOrderSc depExternal))
  , -- Facts.
    observeCase "InsertOrder: inclusion time off by one" Reject (insertOrderSc dep {ofacts = onField 1 (const (I (inclusion + 1)))})
  , observeCase "InsertOrder: event id is not the nonce input" Reject $ onRedeemer (onField 1 (onField 3 (const (I 0)))) (insertOrderSc dep)
  , observeCase "InsertOrder: negative nonce index" Reject $ onRedeemer (onField 1 (onField 3 (const (I (-1))))) (insertOrderSc dep)
  , -- Key and payload name the other output too: only the nonce input differs.
    observeCase "InsertOrder: event id names another output" Reject $
      insertOrderSc (onDeposit (\d -> d {dId = toData otherRef}) dep) {ofacts = onField 0 (const (toData otherRef)), okey = nonceOf otherRef}
  , -- The key is the hash of the malformed id, so only its shape is wrong.
    observeCase "InsertOrder: event id with an extra field" Reject (insertOrderSc dep {ofacts = onField 0 (const badIdData), okey = hashOf badIdData})
  , observeCase "InsertOrder: key is not the nonce" Reject $
      onTx (\tx -> tx {mint = [(ownCs Dep, TokenName other, 1)], outputs = [nodeOut Dep (nodeValue Dep "" 3_000_000 []) (link rootP (Just other) protected rootContent), nodeOut Dep (nodeValue Dep other 20_000_000 []) (onField 0 (const (keyP other)) (orderLinkOf dep))]}) (insertOrderSc dep)
  , observeCase "InsertOrder: refund key of 27 bytes" Reject (insertOrderSc dep {ofacts = onField 4 (const (bb (bytes 27 0x67)))})
  , observeCase "InsertOrder: negative structural lovelace" Reject (insertOrderSc dep {ostructural = -1})
  , observeCase "InsertOrder: structural lovelace over the lovelace" Reject (insertOrderSc dep {ostructural = 20_000_001})
  , observeCase "InsertOrder: facts with an extra field" Reject (insertOrderSc dep {ofacts = withExtraField})
  , observeCase "InsertOrder: order content with an extra field" Reject $ onTx (onOutputLink 1 (onField 3 withExtraField)) (insertOrderSc dep)
  , observeCase "InsertOrder: node carries a filler" Reject $ onTx (onOutputLink 1 (onField 3 (const (fillerContent refundKey)))) (insertOrderSc dep)
  , observeCase "InsertOrder: inline location with an extra field" Reject (insertOrderSc dep {ofacts = onField 2 withExtraField})
  , observeCase "InsertOrder: inline payload with an external index" Reject (insertOrderSc dep {oexternal = Just (const (Constr 0 [I 0]))})
  , observeCase
      "InsertOrder: inline payload, None with a field"
      (ShapeOnly "the external index of an inline payload is read only for its constructor; no script reads the field")
      (insertOrderSc dep {oexternal = Just (const (Constr 1 [B "x"]))})
  , observeCase "InsertOrder: operation with an extra field" (ShapeOnly "the port reads the operation's five fields; no script reads a sixth") (onRedeemer (onField 1 withExtraField) (insertOrderSc dep))
  , observeCase "InsertOrder: order holds two tokens of its key" Reject (insertOrderSc dep {ovalue = Just (value 20_000_000 [(ownCs Dep, TokenName nonceKey, 2)])})
  , observeCase "InsertOrder: order holds another own token" Reject (insertOrderSc dep {otokens = [(ownCs Dep, TokenName "z", 1)]})
  , -- Deposit payload.
    observeCase "InsertOrder: deposit payload names another event" Reject (insertOrderSc (onDeposit (\d -> d {dId = toData (refAt 0x02 1)}) dep))
  , observeCase "InsertOrder: deposit on network 2" Reject (insertOrderSc (onDeposit (\d -> d {dNetwork = 2}) dep))
  , observeCase "InsertOrder: deposit on network 1" Accept (insertOrderSc (onDeposit (\d -> d {dNetwork = 1}) dep))
  , observeCase "InsertOrder: deposit to a pointer address" Reject (insertOrderSc (onDeposit (\d -> d {dAddress = pointerAddress}) dep))
  , observeCase "InsertOrder: deposit to a 27-byte credential" Reject (insertOrderSc (onDeposit (\d -> d {dAddress = shortCredentialAddress}) dep))
  , observeCase "InsertOrder: deposit address with an extra field" Reject (insertOrderSc (onDeposit (\d -> d {dAddress = withExtraField (toData userAddress)}) dep))
  , observeCase "InsertOrder: deposit L2 datum Some with two fields" Reject (insertOrderSc (onDeposit (\d -> d {dDatum = Constr 0 [I 1, I 2]}) dep))
  , observeCase "InsertOrder: deposit payload with an extra field" Reject (insertOrderSc dep {opayload = withExtraField (dpData dp0)})
  , observeCase "InsertOrder: deposit info with an extra field" Reject (insertOrderSc dep {opayload = onField 0 (onField 1 withExtraField) (dpData dp0)})
  , observeCase "InsertOrder: withdrawal payload on the deposit list" Reject (insertOrderSc dep {opayload = wpData wp0})
  , observeCase "InsertOrder: deposit with nine other assets" Accept (insertOrderSc dep {otokens = otherTokens 9})
  , observeCase "InsertOrder: deposit with ten other assets" Reject (insertOrderSc dep {otokens = otherTokens 10})
  , -- External payload.
    observeCase "InsertOrder: external payload without an index" Reject (insertOrderSc depExternal {oexternal = Just (const (Constr 1 []))})
  , observeCase "InsertOrder: external index past the reference inputs" Reject (insertOrderSc depExternal {oexternal = Just (const (Constr 0 [I 2]))})
  , observeCase "InsertOrder: external index names the hub" Reject (insertOrderSc depExternal {oexternal = Just (\tx -> Constr 0 [I (refIx tx hubRef)])})
  , observeCase "InsertOrder: retained datum at another address" Reject (insertOrderSc depExternal {oretention = \o -> o {txOutAddress = scriptAddress strangerHash}})
  , observeCase "InsertOrder: retained datum with a reference script" Reject (insertOrderSc depExternal {oretention = \o -> o {txOutReferenceScript = Just (ScriptHash strangerHash)}})
  , observeCase "InsertOrder: retained datum of another hash" Reject (insertOrderSc depExternal {ofacts = onField 2 (const (Constr 1 [bb (bytes 32 0x00)]))})
  , observeCase "InsertOrder: retained datum for another key" Reject (insertOrderSc depExternal {oeventData = onField 0 (const (bb (bytes 32 0x00)))})
  , observeCase "InsertOrder: retained reclaim credential of 27 bytes" Reject (insertOrderSc depExternal {oeventData = onField 2 (const (Constr 0 [bb (bytes 27 0x66)]))})
  , observeCase "InsertOrder: retained datum with an extra field" Reject (insertOrderSc depExternal {oeventData = withExtraField})
  , observeCase "InsertOrder: retained payload with an extra field" Reject (insertOrderSc depExternal {opayload = withExtraField (dpData dp0)})
  , -- Withdrawal payload.
    observeCase "InsertOrder: withdrawal with structural lovelace" Reject (insertOrderSc wd {ostructural = 1})
  , observeCase "InsertOrder: withdrawal order holds another token" Reject (insertOrderSc wd {otokens = [(CurrencySymbol tokHash, TokenName "t", 1)]})
  , observeCase "InsertOrder: withdrawal marked invalid" Reject (insertOrderSc (onWithdrawal (\w -> w {wValidity = Constr 1 []}) wd))
  , observeCase "InsertOrder: withdrawal validity with a field" Reject (insertOrderSc (onWithdrawal (\w -> w {wValidity = Constr 0 [I 0]}) wd))
  , observeCase "InsertOrder: withdrawal payload names another event" Reject (insertOrderSc (onWithdrawal (\w -> w {wId = toData (refAt 0x02 1)}) wd))
  , observeCase "InsertOrder: L2 transaction id of 31 bytes" Reject (insertOrderSc (onWithdrawal (\w -> w {wL2Outref = Constr 0 [bb (bytes 31 0x0a), I 3]}) wd))
  , observeCase "InsertOrder: L2 output index 65535" Accept (insertOrderSc (onWithdrawal (\w -> w {wL2Outref = toData (refAt 0x0a 65_535)}) wd))
  , observeCase "InsertOrder: L2 output index 65536" Reject (insertOrderSc (onWithdrawal (\w -> w {wL2Outref = toData (refAt 0x0a 65_536)}) wd))
  , observeCase "InsertOrder: L2 output index -1" Reject (insertOrderSc (onWithdrawal (\w -> w {wL2Outref = Constr 0 [bb (bytes 32 0x0a), I (-1)]}) wd))
  , observeCase "InsertOrder: L2 owner of 27 bytes" Reject (insertOrderSc (onWithdrawal (\w -> w {wOwner = bb (bytes 27 0x66)}) wd))
  , observeCase "InsertOrder: L1 pointer address" Reject (insertOrderSc (onWithdrawal (\w -> w {wL1Address = pointerAddress}) wd))
  , observeCase "InsertOrder: refund to a 27-byte credential" Reject (insertOrderSc (onWithdrawal (\w -> w {wRefundAddress = shortCredentialAddress}) wd))
  , observeCase "InsertOrder: L1 datum hash of 31 bytes" Reject (insertOrderSc (onWithdrawal (\w -> w {wL1Datum = Constr 1 [bb (bytes 31 0x01)]}) wd))
  , observeCase "InsertOrder: refund datum hash of 31 bytes" Reject (insertOrderSc (onWithdrawal (\w -> w {wRefundDatum = Constr 1 [bb (bytes 31 0x01)]}) wd))
  , observeCase "InsertOrder: refund datum of another constructor" Reject (insertOrderSc (onWithdrawal (\w -> w {wRefundDatum = Constr 3 []}) wd))
  , observeCase "InsertOrder: signature of three parts" Reject (insertOrderSc (onWithdrawal (\w -> w {wSignature = List [B "a", B "b", B "c"]}) wd))
  , observeCase "InsertOrder: L2 value with a repeated policy" Reject (insertOrderSc (onWithdrawal (\w -> w {wValue = Map [(B "", Map [(B "", I 8_000_000)]), (bb tokHash, Map [(B "a", I 1)]), (bb tokHash, Map [(B "b", I 1)])]}) wd))
  , observeCase "InsertOrder: L2 value with an empty policy" Reject (insertOrderSc (onWithdrawal (\w -> w {wValue = Map [(B "", Map [(B "", I 8_000_000)]), (bb tokHash, Map [])]}) wd))
  , observeCase "InsertOrder: L2 value with unsorted names" Reject (insertOrderSc (onWithdrawal (\w -> w {wValue = Map [(B "", Map [(B "", I 8_000_000)]), (bb tokHash, Map [(B "b", I 1), (B "a", I 1)])]}) wd))
  , observeCase "InsertOrder: L2 value with a zero quantity" Reject (insertOrderSc (onWithdrawal (\w -> w {wValue = Map [(B "", Map [(B "", I 8_000_000)]), (bb tokHash, Map [(B "a", I 0)])]}) wd))
  , observeCase "InsertOrder: L2 value with a negative quantity" Reject (insertOrderSc (onWithdrawal (\w -> w {wValue = Map [(B "", Map [(B "", I 8_000_000)]), (bb tokHash, Map [(B "a", I (-1))])]}) wd))
  , observeCase "InsertOrder: L2 value below the locked lovelace" Reject (insertOrderSc (onWithdrawal (\w -> w {wValue = lovelaceMap 4_999_999}) wd))
  , observeCase "InsertOrder: L2 value equal to the locked lovelace" Accept (insertOrderSc (onWithdrawal (\w -> w {wValue = lovelaceMap 5_000_000}) wd))
  , observeCase "InsertOrder: withdrawal body with an extra field" Reject (insertOrderSc wd {opayload = onField 0 (onField 1 (onField 0 withExtraField)) (wpData wp0)})
  , observeCase "InsertOrder: deposit payload on the withdrawal list" Reject (insertOrderSc wd {opayload = dpData dp0})
  , observeCase "InsertOrder: withdrawal parameters on the deposit order" Reject (insertOrderSc dep) {paramsS = paramsFor Wd, kindS = Dep}
  ]
  where
    dep = depositSpec InlineLoc
    depExternal = depositSpec ExternalLoc
    wd = withdrawalSpec InlineLoc
    depTokens = dep {otokens = otherTokens 3 <> [(CurrencySymbol (hash28 0xbb), TokenName "b", 1)]}
    other = bytes 32 0x77
    badIdData = withExtraField (toData nonceRef)
    hashOf d = Builtins.blake2b_256 (Builtins.serialiseData (dataToBuiltinData d))
    otherRef = refAt 0x02 1
    -- The original's lovelace crosses 2^32 between the order and the original.
    wide = 4_294_967_296
    netLeast = leastAmount (\n -> 4_310 * (256 + cborLen (lovelaceMap n) + cborLen (Constr 0 [])))
    inlineLength = cborLen (dpData dp0)
    externalLength = cborLen (dpData dp0)
    inlineNodes = nodeCount (dpData dp0)
    externalNodes = nodeCount (dpData dp0)
    depositNodeLeast = leastAmount (\a -> nodeFunding (nodeValue Dep nonceKey a []) (orderLinkOf dep {ostructural = 0}))
    originalLeast = leastAmount (\n -> 4_310 * (256 + cborLen (toData (value n (otherTokens 3 <> [(CurrencySymbol (hash28 0xbb), TokenName "b", 1)]))) + cborLen (Constr 0 [])))
    withdrawalNodeLeast = leastAmount (\a -> nodeFunding (nodeValue Wd nonceKey a []) (orderLinkOf wd))
    bigDatum = Constr 2 [B (BS.replicate 700 0x77)]
    bigRefund = onWithdrawal (\w -> w {wRefundDatum = bigDatum}) (withdrawalSpec ExternalLoc)
    lockedLeast =
      leastAmount
        ( \a ->
            max
              (nodeFunding (nodeValue Wd nonceKey a []) (orderLinkOf bigRefund))
              (4_310 * (256 + cborLen (lovelaceMap a) + cborLen bigDatum))
        )
    targetLeast = leastAmount (\t -> 4_310 * (256 + cborLen (lovelaceMap t) + cborLen bigDatum))
    bigL1 t = onWithdrawal (\w -> w {wValue = lovelaceMap t, wL1Datum = bigDatum}) (withdrawalSpec ExternalLoc) {oada = 2_500_000}

-- PromoteFiller -------------------------------------------------------------------

promoteCases :: [Case]
promoteCases =
  [ observeCase "PromoteFiller: deposit, inline" Accept (promoteSc dep)
  , observeCase "PromoteFiller: withdrawal, external" Accept (promoteSc (withdrawalSpec ExternalLoc))
  , observeCase "PromoteFiller: refund output first, among others" Accept $
      onTx (\tx -> tx {outputs = [refundOut 5_000_000, walletOut 2_000_000, orderOutOf dep]}) $
        onRedeemer (onField 1 (\op -> onField 1 (const (I 2)) (onField 2 (const (I 0)) op))) (promoteSc dep)
  , observeCase "PromoteFiller: refund one lovelace short" Reject $ onTx (\tx -> tx {outputs = modifyAt 1 (const (refundOut 4_999_999)) tx.outputs}) (promoteSc dep)
  , observeCase "PromoteFiller: refund to another key" Reject $ onTx (\tx -> tx {outputs = modifyAt 1 (\o -> o {txOutAddress = userAddress}) tx.outputs}) (promoteSc dep)
  , observeCase "PromoteFiller: refund at a staked address" Reject $
      onTx (\tx -> tx {outputs = modifyAt 1 (\o -> o {txOutAddress = Address (PubKeyCredential (PubKeyHash refundKey)) (Just (StakingHash (PubKeyCredential (PubKeyHash userHash))))}) tx.outputs}) (promoteSc dep)
  , observeCase "PromoteFiller: refund with a datum" Reject $ onTx (\tx -> tx {outputs = modifyAt 1 (withDatum (I 0)) tx.outputs}) (promoteSc dep)
  , observeCase "PromoteFiller: refund with a reference script" Reject $ onTx (\tx -> tx {outputs = modifyAt 1 (\o -> o {txOutReferenceScript = Just (ScriptHash strangerHash)}) tx.outputs}) (promoteSc dep)
  , observeCase "PromoteFiller: refund holds a token" Reject $ onTx (\tx -> tx {outputs = modifyAt 1 (\o -> o {txOutValue = value 5_000_000 [(CurrencySymbol tokHash, TokenName "t", 1)]}) tx.outputs}) (promoteSc dep)
  , observeCase "PromoteFiller: refund output is the order output" Reject $ onRedeemer (onField 1 (onField 2 (const (I 0)))) (promoteSc dep)
  , observeCase "PromoteFiller: refund index past the outputs" Reject $ onRedeemer (onField 1 (onField 2 (const (I 2)))) (promoteSc dep)
  , observeCase "PromoteFiller: filler holds another token" Reject $
      onTx (\tx -> tx {inputs = [TxInInfo (nodeRef 1) (nodeOut Dep (nodeValue Dep nonceKey 5_000_000 [(CurrencySymbol tokHash, TokenName "t", 1)]) (datumOf (txInInfoResolved (fillerIn Dep)))), nonceIn]}) (promoteSc dep)
  , observeCase "PromoteFiller: own token minted" Reject $
      onTx (\tx -> tx {mint = [(ownCs Dep, TokenName "z", 1)], outputs = tx.outputs <> [TxOut userAddress (value 2_000_000 [(ownCs Dep, TokenName "z", 1)]) NoOutputDatum Nothing]}) (promoteSc dep)
  , observeCase "PromoteFiller: order at another key" Reject $ onTx (onOutputLink 0 (onField 0 (const (keyP (bytes 32 0x77))))) (promoteSc dep)
  , observeCase "PromoteFiller: order gains a successor" Reject $ onTx (onOutputLink 0 (onField 1 (const (Constr 0 [bb succKey])))) (promoteSc dep)
  , observeCase "PromoteFiller: order protection off by one" Reject $ onTx (onOutputLink 0 (onField 2 (const (I (protected + 1))))) (promoteSc dep)
  , observeCase "PromoteFiller: spent node is an order, not a filler" Reject $
      onTx (\tx -> tx {inputs = [TxInInfo (nodeRef 1) (nodeOut Dep (nodeValue Dep nonceKey 5_000_000 []) (link (keyP nonceKey) Nothing 0 (Constr 2 [bb refundKey]))), nonceIn]}) (promoteSc dep)
  , observeCase "PromoteFiller: spent filler still protected" Reject $
      onTx (\tx -> tx {inputs = [TxInInfo (nodeRef 1) (nodeOut Dep (nodeValue Dep nonceKey 5_000_000 []) (link (keyP nonceKey) Nothing (lower + 1) (fillerContent refundKey))), nonceIn]}) (promoteSc dep)
  , observeCase "PromoteFiller: another list input is spent" Reject $ onTx (\tx -> tx {inputs = rootIn Dep : tx.inputs}) (promoteSc dep)
  , observeCase "PromoteFiller: inclusion time off by one" Reject (promoteSc dep {ofacts = onField 1 (const (I (inclusion - 1)))})
  , observeCase "PromoteFiller: with an extra field" (ShapeOnly "the port reads the operation's five fields; no script reads a sixth") (onRedeemer (onField 1 withExtraField) (promoteSc dep))
  , observeCase
      "PromoteFiller: spent filler content with an extra field"
      ( ShapeOnly
          "a spent node's datum, written by this script, is read by position: the refund key read is still paid exactly, and the node is replaced"
      )
      $ onTx (\tx -> tx {inputs = [TxInInfo (nodeRef 1) (nodeOut Dep (nodeValue Dep nonceKey 5_000_000 []) (link (keyP nonceKey) Nothing 0 (withExtraField (fillerContent refundKey)))), nonceIn]}) (promoteSc dep)
  ]
  where
    dep = depositSpec InlineLoc

-- ReclaimFiller -------------------------------------------------------------------

reclaimSc :: Kind -> Maybe BuiltinByteString -> Sc
reclaimSc k successor =
  Sc
    { kindS = k
    , paramsS = paramsFor k
    , txS =
        emptyTx
          { inputs = [TxInInfo (nodeRef 0) (nodeOut k rootValue (link rootP (Just fillerKey) 0 rootContent)), removed, walletIn walletRef]
          , referenceInputs = [hubIn]
          , outputs = [nodeOut k rootValue (link rootP successor protected rootContent), refundOut 5_000_000]
          , mint = [(ownCs k, TokenName fillerKey, -1)]
          , signatories = [PubKeyHash refundKey]
          , validRange = closedRange
          }
    , redeemerS = \tx -> applyR tx (Constr 3 [I (inIx tx (nodeRef 0)), I (inIx tx (nodeRef 1)), I 0, I 1])
    }
  where
    rootValue = nodeValue k "" 3_000_000 []
    removed = TxInInfo (nodeRef 1) (nodeOut k (nodeValue k fillerKey 5_000_000 []) (link (keyP fillerKey) successor 0 (fillerContent refundKey)))

reclaimCases :: [Case]
reclaimCases =
  [ observeCase "ReclaimFiller: deposit, last node" Accept sc
  , observeCase "ReclaimFiller: withdrawal, with a successor and other signers" Accept $
      onTx (\tx -> tx {signatories = [PubKeyHash userHash, PubKeyHash refundKey]}) (reclaimSc Wd (Just succKey))
  , observeCase "ReclaimFiller: not signed by the refund key" Reject $ onTx (\tx -> tx {signatories = [PubKeyHash userHash]}) sc
  , observeCase "ReclaimFiller: predecessor points elsewhere" Reject $
      onTx (\tx -> tx {inputs = modifyAt 0 (\i -> i {txInInfoResolved = withDatum (link rootP (Just succKey) 0 rootContent) (txInInfoResolved i)}) tx.inputs}) sc
  , observeCase "ReclaimFiller: token not burned" Reject $ onTx (\tx -> tx {mint = []}) sc
  , observeCase "ReclaimFiller: another token burned too" Reject $
      onTx (\tx -> tx {mint = [(ownCs Dep, TokenName fillerKey, -1), (ownCs Dep, TokenName "", -1)]}) sc
  , observeCase "ReclaimFiller: continued keeps the removed successor" Reject $ onTx (onOutputLink 0 (onField 1 (const (Constr 0 [bb fillerKey])))) sc
  , observeCase "ReclaimFiller: continued protection off by one" Reject $ onTx (onOutputLink 0 (onField 2 (const (I (protected - 1))))) sc
  , observeCase "ReclaimFiller: predecessor and filler the same input" Reject $ onRedeemer (\r -> onField 1 (onField 1 (const (onFieldValue 0 r))) r) sc
  , observeCase "ReclaimFiller: another list input is spent" Reject $
      onTx (\tx -> tx {inputs = tx.inputs <> [TxInInfo (nodeRef 9) (nodeOut Dep (nodeValue Dep succKey 2_000_000 []) (link (keyP succKey) Nothing 0 (fillerContent refundKey)))]}) sc
  , observeCase "ReclaimFiller: predecessor without its list token" Reject $
      onTx (\tx -> tx {inputs = modifyAt 0 (\i -> i {txInInfoResolved = (txInInfoResolved i) {txOutValue = adaValue 3_000_000}}) tx.inputs, outputs = modifyAt 0 (\o -> o {txOutValue = adaValue 3_000_000}) tx.outputs}) sc
  , observeCase "ReclaimFiller: predecessor still protected" Reject $
      onTx (\tx -> tx {inputs = modifyAt 0 (\i -> i {txInInfoResolved = withDatum (link rootP (Just fillerKey) (lower + 1) rootContent) (txInInfoResolved i)}) tx.inputs}) sc
  , observeCase "ReclaimFiller: filler still protected" Reject $
      onTx (\tx -> tx {inputs = modifyAt 1 (\i -> i {txInInfoResolved = withDatum (link (keyP fillerKey) Nothing (lower + 1) (fillerContent refundKey)) (txInInfoResolved i)}) tx.inputs}) sc
  , observeCase "ReclaimFiller: refund one lovelace short" Reject $ onTx (\tx -> tx {outputs = modifyAt 1 (const (refundOut 4_999_999)) tx.outputs}) sc
  , observeCase "ReclaimFiller: refund output is the predecessor output" Reject $ onRedeemer (onField 1 (onField 3 (const (I 0)))) sc
  , observeCase "ReclaimFiller: removed node is the root" Reject $
      onTx (\tx -> tx {inputs = modifyAt 1 (\i -> i {txInInfoResolved = withDatum (link rootP Nothing 0 (fillerContent refundKey)) (txInInfoResolved i)}) tx.inputs}) sc
  , observeCase "ReclaimFiller: with an extra field" (ShapeOnly "the port reads the operation's four fields; no script reads a fifth") (onRedeemer (onField 1 withExtraField) sc)
  , observeCase
      "ReclaimFiller: spent filler content with an extra field"
      (ShapeOnly "a spent node's datum, written by this script, is read by position: the refund key read signs and is paid exactly, and the node is burned")
      $ onTx (\tx -> tx {inputs = modifyAt 1 (\i -> i {txInInfoResolved = withDatum (link (keyP fillerKey) Nothing 0 (withExtraField (fillerContent refundKey))) (txInInfoResolved i)}) tx.inputs}) sc
  ]
  where
    sc = reclaimSc Dep Nothing
    onFieldValue j = \case
      Constr _ fs -> case fs !! 1 of
        Constr _ op -> op !! j
        d -> d
      d -> d

-- RetireOrders --------------------------------------------------------------------

-- | `RemovalSegment { predecessor_input_index, predecessor_output_index, removed_input_indices }`
segment :: Tx -> Integer -> Integer -> [Integer] -> Data
segment tx predOut predIn removed = Constr 0 [I (inIx tx (nodeRef predIn)), I predOut, List [I (inIx tx (nodeRef i)) | i <- removed]]

retireKeys :: Int -> [BuiltinByteString]
retireKeys n = [bytes 32 (fromIntegral (0x10 + i)) | i <- [1 .. n]]

-- | The root and n orders after it, spent; the root continued at output 0.
retireTx :: Kind -> Int -> [TxOut] -> Tx
retireTx k n more =
  emptyTx
    { inputs = rootIn' : orders <> [walletIn walletRef]
    , referenceInputs = [hubIn]
    , outputs = nodeOut k rootValue (link rootP Nothing protected rootContent) : more
    , mint = [(ownCs k, TokenName key, -1) | key <- keys]
    , withdrawals = [(ownCred k, 0), (retireCred, 0)]
    , validRange = closedRange
    }
  where
    keys = retireKeys n
    rootValue = nodeValue k "" 3_000_000 []
    rootIn' = TxInInfo (nodeRef 0) (nodeOut k rootValue (link rootP (Just (head keys)) 0 rootContent))
    nexts = fmap Just (drop 1 keys) <> [Nothing]
    orders = [TxInInfo (nodeRef i) (nodeOut k (nodeValue k key 10_000_000 []) (link (keyP key) next 0 (Constr 2 [I 0]))) | (i, key, next) <- zip3 [1 ..] keys nexts]

withRetireRedeemer :: (Tx -> Data) -> Tx -> Tx
withRetireRedeemer f tx = tx {redeemers = (Rewarding retireCred, f tx) : [r | r@(p, _) <- tx.redeemers, p /= Rewarding retireCred]}

-- | `RetireOrders { predecessor_output_indices, funds_output_indices, structural_refund_output_indices }`
retireR :: [Integer] -> [Integer] -> [Integer] -> Tx -> Data
retireR preds funds structural tx = applyR tx (Constr 4 [List (I <$> preds), List (I <$> funds), List (I <$> structural)])

-- | `AbsorbDeposits` of n deposits into the reserve output 1.
absorbSc :: Int -> Sc
absorbSc n =
  Sc
    { kindS = Dep
    , paramsS = paramsFor Dep
    , txS = withRetireRedeemer args (retireTx Dep n [TxOut reserveAddress (adaValue (10_000_000 * toInteger n)) NoOutputDatum Nothing])
    , redeemerS = retireR [0] [1] []
    }
  where
    args tx = Constr 0 [I (refIx tx hubRef), Constr 0 [I 0, List [segment tx 0 0 [1 .. toInteger n]], List (replicate n (I (-1))), I 1]]

-- | The arguments `absorbSc 1` gives the retirement observer.
absorbArgs1 :: Tx -> Data
absorbArgs1 tx = Constr 0 [I (refIx tx hubRef), Constr 0 [I 0, List [segment tx 0 0 [1]], List [I (-1)], I 1]]

-- | `SettleWithdrawals` of n withdrawals, paid at outputs 1 to n.
settleSc :: Int -> Sc
settleSc n =
  Sc
    { kindS = Wd
    , paramsS = paramsFor Wd
    , txS = withRetireRedeemer args (retireTx Wd n (replicate n (walletOut 9_000_000)))
    , redeemerS = retireR [0] [1 .. toInteger n] []
    }
  where
    args tx = Constr 0 [I (refIx tx hubRef), Constr 1 [I 0, List [segment tx 0 0 [1 .. toInteger n]], List [settleItem i | i <- [1 .. toInteger n]], List []]]

-- | `WithdrawalRetirementItem { funds_output_index, block_index, external_reference_index, proof, purpose }`
settleItem :: Integer -> Data
settleItem funds = Constr 0 [I funds, I 0, Constr 1 [], List [], Constr 0 []]

retireCases :: [Case]
retireCases =
  [ observeCase "RetireOrders: absorb 1 deposit" Accept (absorbSc 1)
  , observeCase "RetireOrders: absorb 2 deposits" Accept (absorbSc 2)
  , observeCase "RetireOrders: absorb 8 deposits" Accept (absorbSc 8)
  , observeCase "RetireOrders: settle 1 withdrawal" Accept (settleSc 1)
  , observeCase "RetireOrders: settle 2 withdrawals" Accept (settleSc 2)
  , observeCase "RetireOrders: settle 8 withdrawals" Accept (settleSc 8)
  , observeCase "RetireOrders: absorb with a structural refund" Accept $
      onTx (withRetireRedeemer (\tx -> Constr 0 [I (refIx tx hubRef), Constr 0 [I 0, List [segment tx 0 0 [1, 2]], List [I (-1), I 2], I 1]]) . (\tx -> tx {outputs = tx.outputs <> [refundOut 2_000_000]})) $
        (absorbSc 2) {redeemerS = retireR [0] [1] [2]}
  , observeCase "RetireOrders: absorb, refund claimed but not in the retirement" Reject $
      onTx (\tx -> tx {outputs = tx.outputs <> [refundOut 2_000_000]}) (absorbSc 2) {redeemerS = retireR [0] [1] [2]}
  , observeCase "RetireOrders: absorb, refund in the retirement but not claimed" Reject $
      onTx (withRetireRedeemer (\tx -> Constr 0 [I (refIx tx hubRef), Constr 0 [I 0, List [segment tx 0 0 [1, 2]], List [I (-1), I 2], I 1]]) . (\tx -> tx {outputs = tx.outputs <> [refundOut 2_000_000]})) (absorbSc 2)
  , observeCase "RetireOrders: retirement observer does not withdraw" Reject $
      onTx (\tx -> tx {withdrawals = [(ownCred Dep, 0)], redeemers = [r | r@(p, _) <- tx.redeemers, p /= Rewarding retireCred]}) (absorbSc 1)
  , -- A stranger script, sorted before the retirement observer, carries
    -- the matching arguments; the retirement observer's own do not match.
    observeCase "RetireOrders: matching arguments under another script's withdrawal" Reject $
      onTx (\tx -> withRetireRedeemer (\t -> Constr 0 [I (refIx t hubRef), Constr 0 [I 0, List [segment t 2 0 [1]], List [I (-1)], I 1]]) tx {withdrawals = tx.withdrawals <> [(strangerCred, 0)], redeemers = tx.redeemers <> [(Rewarding strangerCred, absorbArgs1 tx)]}) (absorbSc 1)
  , observeCase "RetireOrders: retirement observer withdraws one lovelace" Reject $ onTx (\tx -> tx {withdrawals = [(ownCred Dep, 0), (retireCred, 1)]}) (absorbSc 1)
  , observeCase "RetireOrders: retirement names another hub reference" Reject $
      onTx (\tx -> withRetireRedeemer (const (Constr 0 [I 1, Constr 0 [I 0, List [segment tx 0 0 [1]], List [I (-1)], I 1]])) tx {referenceInputs = tx.referenceInputs <> [TxInInfo retentionRef (walletOut 2_000_000)]}) (absorbSc 1)
  , observeCase "RetireOrders: retirement arguments of another constructor" Reject $
      onTx (withRetireRedeemer (\tx -> Constr 1 [I (refIx tx hubRef), Constr 0 [I 0, List [segment tx 0 0 [1]], List [I (-1)], I 1]])) (absorbSc 1)
  , observeCase "RetireOrders: retirement action of another constructor" Reject $
      onTx (withRetireRedeemer (\tx -> Constr 0 [I (refIx tx hubRef), Constr 2 [I 0, List [segment tx 0 0 [1]], List [I (-1)], I 1]])) (absorbSc 1)
  , observeCase "RetireOrders: predecessor output differs" Reject $
      onTx (\tx -> tx {outputs = tx.outputs <> [walletOut 2_000_000]}) (absorbSc 1) {redeemerS = retireR [2] [1] []}
  , -- The retirement names output 0 for both segments, so only distinctness breaks.
    observeCase "RetireOrders: a predecessor claimed twice" Reject $
      onTx (withRetireRedeemer (\tx -> Constr 0 [I (refIx tx hubRef), Constr 0 [I 0, List [segment tx 0 0 [1], segment tx 0 0 [2]], List [I (-1), I (-1)], I 1]])) (absorbSc 2) {redeemerS = retireR [0, 0] [1] []}
  , observeCase "RetireOrders: reserve output differs" Reject $
      onTx (\tx -> tx {outputs = tx.outputs <> [walletOut 2_000_000]}) (absorbSc 1) {redeemerS = retireR [0] [2] []}
  , observeCase "RetireOrders: absorb claims two funds outputs" Reject $
      onTx (\tx -> tx {outputs = tx.outputs <> [walletOut 2_000_000]}) (absorbSc 1) {redeemerS = retireR [0] [1, 2] []}
  , observeCase "RetireOrders: reserve output is the predecessor output" Reject $
      onTx (withRetireRedeemer (\tx -> Constr 0 [I (refIx tx hubRef), Constr 0 [I 0, List [segment tx 0 0 [1]], List [I (-1)], I 0]])) (absorbSc 1) {redeemerS = retireR [0] [0] []}
  , observeCase "RetireOrders: claims past the outputs" Reject $
      onTx (withRetireRedeemer (\tx -> Constr 0 [I (refIx tx hubRef), Constr 0 [I 0, List [segment tx 0 0 [1]], List [I (-1)], I 2]])) (absorbSc 1) {redeemerS = retireR [0] [2] []}
  , observeCase "RetireOrders: settle with a structural refund" Reject $
      onTx (\tx -> tx {outputs = tx.outputs <> [refundOut 2_000_000]}) (settleSc 1) {redeemerS = retireR [0] [1] [2]}
  , observeCase "RetireOrders: settle funds in another order" Reject (settleSc 2) {redeemerS = retireR [0] [2, 1] []}
  , observeCase "RetireOrders: settle claims one payout fewer" Reject (settleSc 2) {redeemerS = retireR [0] [1] []}
  , -- Lazy binding: `SettleWithdrawals` never reads the reserve output's
    -- position, so the retirement arguments may stop after `items`.
    observeCase "RetireOrders: settle arguments end after items" Accept $
      onTx (withRetireRedeemer (\tx -> Constr 0 [I (refIx tx hubRef), Constr 1 [I 0, List [segment tx 0 0 [1]], List [settleItem 1]]])) (settleSc 1)
  , -- Aiken reads `RetireOrders` by position.
    observeCase "RetireOrders: with an extra field" Accept (onRedeemer (onField 1 withExtraField) (absorbSc 1))
  ]

-- Output claims of both kinds -------------------------------------------------------

-- | `InsertFiller` on the deposit list, beside the withdrawal observer with the given redeemer.
besideSc :: [TxOut] -> (Tx -> Data) -> Sc
besideSc more r =
  onTx
    (\tx -> (tx {outputs = tx.outputs <> more, withdrawals = [(ownCred Dep, 0), (otherCred Dep, 0)]}) {redeemers = [(Rewarding (otherCred Dep), r tx)]})
    (insertFillerSc Dep 5_000_000)

exclusiveCases :: [Case]
exclusiveCases =
  [ observeCase "claims: the other kind initializes beside" Accept $ besideSc [walletOut 2_000_000] (\_ -> Constr 0 [I 0, I 2])
  , observeCase "claims: the other kind retires beside" Accept $ besideSc [walletOut 2_000_000, walletOut 2_000_000] (\tx -> retireR [2] [3] [] tx)
  , observeCase "claims: the other kind claims the filler output" Reject $ besideSc [] (\_ -> Constr 0 [I 0, I 1])
  , observeCase "claims: the other kind claims past the outputs" Reject $ besideSc [] (\_ -> Constr 0 [I 0, I 2])
  , observeCase "claims: the other kind reclaims onto the predecessor output" Reject $
      besideSc [walletOut 2_000_000] (\tx -> applyR tx (Constr 3 [I 0, I 1, I 2, I 0]))
  , -- A stranger script, sorted before the other kind's observer, claims a
    -- free output; the other kind's observer claims the filler output.
    observeCase "claims: free claims under another script's withdrawal" Reject $
      onTx (\tx -> (tx {outputs = tx.outputs <> [walletOut 2_000_000], withdrawals = tx.withdrawals <> [(strangerCred, 0)]}) {redeemers = tx.redeemers <> [(Rewarding strangerCred, Constr 0 [I 0, I 2])]}) (besideSc [] (\_ -> Constr 0 [I 0, I 1]))
  , observeCase "claims: the other kind withdraws one lovelace" Reject $
      onTx (\tx -> tx {withdrawals = [(ownCred Dep, 0), (otherCred Dep, 1)]}) (besideSc [walletOut 2_000_000] (\_ -> Constr 0 [I 0, I 2]))
  , observeCase "claims: the other policy minted without its observer" (ProvenRedundant "C2: with no withdrawal by the other kind's observer its mint handler cannot run (history.ak:52-57; L15, L17), so its policy is not minted") $
      onTx (\tx -> tx {mint = tx.mint <> [(ownCs Wd, TokenName "x", 1)], outputs = tx.outputs <> [TxOut userAddress (value 2_000_000 [(ownCs Wd, TokenName "x", 1)]) NoOutputDatum Nothing]}) (insertFillerSc Dep 5_000_000)
  , observeCase "claims: an input at the other list without its observer" (ProvenRedundant "C2: with no withdrawal by the other kind's observer its spend handler cannot run (history.ak:44-50), so no input sits at its script") $
      onTx (\tx -> tx {inputs = tx.inputs <> [TxInInfo (refAt 0x07 0) (walletOut 2_000_000) {txOutAddress = listAddress Wd}]}) (insertFillerSc Dep 5_000_000)
  , observeCase "claims: an input holds the other policy's token without its observer" (ProvenRedundant "C2: the other kind's tokens exist only in nodes at its list address, and spending one needs its observer's withdrawal (history.ak:44-50)") $
      onTx (\tx -> tx {inputs = tx.inputs <> [TxInInfo (refAt 0x07 0) (TxOut userAddress (value 2_000_000 [(CurrencySymbol tokHash, TokenName "t", 1), (ownCs Wd, TokenName "x", 1)]) NoOutputDatum Nothing)]}) (insertFillerSc Dep 5_000_000)
  , observeCase "claims: retiring beside the other kind" Accept $
      onTx (\tx -> (tx {outputs = tx.outputs <> [walletOut 2_000_000], withdrawals = tx.withdrawals <> [(otherCred Dep, 0)]}) {redeemers = tx.redeemers <> [(Rewarding (otherCred Dep), Constr 0 [I 0, I 2])]}) (absorbSc 1)
  , observeCase "claims: retiring onto the other kind's output" Reject $
      onTx (\tx -> (tx {withdrawals = tx.withdrawals <> [(otherCred Dep, 0)]}) {redeemers = tx.redeemers <> [(Rewarding (otherCred Dep), Constr 0 [I 0, I 1])]}) (absorbSc 1)
  , observeCase
      "claims: the other kind's redeemer with an extra field"
      (ShapeOnly "the other kind's observer reads its own redeemer by position, at the positions read here; neither reads the extra field")
      $ besideSc [walletOut 2_000_000] (\_ -> Constr 0 [I 0, I 2, I 9])
  , observeCase
      "claims: the other kind's hub index not an integer"
      (ShapeOnly "this observer reads only the other kind's claims, at the positions that observer reads them for its own outputs; the hub index decides nothing here")
      $ besideSc [walletOut 2_000_000, walletOut 2_000_000] (\_ -> Constr 1 [B "hub", Constr 4 [List [I 2], List [I 3], List []]])
  ]
