module Validators.OperatorDirectory.ActiveOperators (tests) where

import Data.ByteString qualified as BS
import Data.Word (Word8)
import PlutusLedgerApi.V3
import PlutusTx.AssocMap qualified as AssocMap
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx
import Validators.ProtocolParams (policyParam, withParams)

-- Identities ---------------------------------------------------------------------

bytes :: Int -> Word8 -> BuiltinByteString
bytes n w = toBuiltin (BS.replicate n w)

hash28 :: Word8 -> BuiltinByteString
hash28 = bytes 28

bData :: BuiltinByteString -> Data
bData = B . fromBuiltin

hubHash, schedulerHash, activeHash, activeSpendHash, registeredHash, retiredHash, stateQueueHash, receiptHash, otherHash :: BuiltinByteString
hubHash = hash28 0xa1
schedulerHash = hash28 0xa2
activeHash = hash28 0xa3
registeredHash = hash28 0xa4
retiredHash = hash28 0xa5
stateQueueHash = hash28 0xa6
receiptHash = hash28 0xa7
otherHash = hash28 0xa9
activeSpendHash = hash28 0xb3

cs :: BuiltinByteString -> CurrencySymbol
cs = CurrencySymbol

activeCs, registeredCs, retiredCs, stateQueueCs, receiptCs, hubCs :: CurrencySymbol
activeCs = cs activeHash
registeredCs = cs registeredHash
retiredCs = cs retiredHash
stateQueueCs = cs stateQueueHash
receiptCs = cs receiptHash
hubCs = cs hubHash

scriptAddress :: BuiltinByteString -> Address
scriptAddress h = Address (ScriptCredential (ScriptHash h)) Nothing

keyAddress :: BuiltinByteString -> Address
keyAddress h = Address (PubKeyCredential (PubKeyHash h)) Nothing

staked :: Address -> Address
staked (Address c _) = Address c (Just (StakingHash (PubKeyCredential (PubKeyHash (hash28 0x5a)))))

activeAddr, wallet :: Address
activeAddr = scriptAddress activeSpendHash
wallet = keyAddress (hash28 0x77)

-- | Protocol treasury script hash carried in the fixture's MidgardProtocolParams.
treasuryHash :: BuiltinByteString
treasuryHash = hash28 0x79

-- Operators, in key order.
opA, opB, opC :: BuiltinByteString
opA = hash28 0xc1
opB = hash28 0xc2
opC = hash28 0xc3

refAt :: Word8 -> Integer -> TxOutRef
refAt w = TxOutRef (TxId (bytes 32 w))

inline :: Data -> OutputDatum
inline d = OutputDatum (Datum (dataToBuiltinData d))

none :: Data
none = Constr 1 []

some :: BuiltinByteString -> Data
some k = Constr 0 [bData k]

linkD :: Maybe BuiltinByteString -> Data
linkD = maybe none some

false, true :: Data
false = Constr 0 []
true = Constr 1 []

bondL :: Integer
bondL = 900_000_000

-- Elements ---------------------------------------------------------------------------

rootName :: BuiltinByteString
rootName = "MIDGARD_ACTIVE_OPERATORS"

nodeName :: BuiltinByteString -> BuiltinByteString
nodeName op = "MACT" <> op

rootDatum :: Maybe BuiltinByteString -> Data
rootDatum l = Constr 0 [Constr 0 [B ""], linkD l]

nodeDatum :: Maybe BuiltinByteString -> Integer -> Data
nodeDatum l s = Constr 0 [Constr 1 [Constr 0 [I s]], linkD l]

element :: BuiltinByteString -> Data -> Integer -> TxOut
element name d lovelace = TxOut activeAddr (value lovelace [(activeCs, TokenName name, 1)]) (inline d) Nothing

rootOut :: Maybe BuiltinByteString -> TxOut
rootOut l = element rootName (rootDatum l) 2_000_000

nodeOut :: BuiltinByteString -> Maybe BuiltinByteString -> Integer -> TxOut
nodeOut op l s = element (nodeName op) (nodeDatum l s) bondL

nodeOutWith :: BuiltinByteString -> Maybe BuiltinByteString -> Integer -> Integer -> TxOut
nodeOutWith op l s = element (nodeName op) (nodeDatum l s)

withAddress :: Address -> TxOut -> TxOut
withAddress a o = o {txOutAddress = a}

withDatum :: Data -> TxOut -> TxOut
withDatum d o = o {txOutDatum = inline d}

withLovelace :: Integer -> TxOut -> TxOut
withLovelace n o =
  o {txOutValue = value n [(c, t, q) | (c, m) <- AssocMap.toList (getValue (txOutValue o)), c /= adaSymbol, (t, q) <- AssocMap.toList m]}

-- Hub, scheduler, wallet -------------------------------------------------------------

hubFields :: [Data]
hubFields =
  fmap bData [registeredHash, activeHash, retiredHash, schedulerHash, stateQueueHash, otherHash, otherHash, otherHash, otherHash, otherHash]
    <> fmap
      (toData . scriptAddress)
      [registeredHash, activeSpendHash, retiredHash, schedulerHash, stateQueueHash, otherHash, otherHash, otherHash, otherHash, otherHash, otherHash]
    <> [bData otherHash, bData (hash28 0x54), toData (scriptAddress otherHash)]

hubOutWith :: Data -> TxOut
hubOutWith d = TxOut (scriptAddress hubHash) (value 2_000_000 [(hubCs, TokenName "MIDGARD_HUB_ORACLE", 1)]) (inline d) Nothing

hubOut :: TxOut
hubOut = hubOutWith (Constr 0 hubFields)

activeOperator :: BuiltinByteString -> Integer -> Data
activeOperator op t = Constr 1 [bData op, I t]

noActiveOperators :: Data
noActiveOperators = Constr 0 []

schedulerOut :: Data -> TxOut
schedulerOut d = TxOut (scriptAddress schedulerHash) (value 2_000_000 [(cs schedulerHash, TokenName "MIDGARD_SCHEDULER", 1)]) (inline d) Nothing

walletOut :: TxOut
walletOut = TxOut wallet (adaValue 3_000_000) NoOutputDatum Nothing

-- | An input at another script, spent beside the scheduler.
fakeRef :: TxOutRef
fakeRef = refAt 0x01 2

fakeOut :: TxOut
fakeOut = TxOut (scriptAddress otherHash) (adaValue 2_000_000) (inline noActiveOperators) Nothing

walletIn :: TxInInfo
walletIn = TxInInfo (refAt 0x00 0) (TxOut wallet (adaValue 5_000_000) NoOutputDatum Nothing)

-- | Reference inputs in the order given; the ledger sorts them by reference.
refInputs :: [TxOut] -> [TxInInfo]
refInputs outs = [TxInInfo (refAt 0x02 i) o | (i, o) <- zip [0 ..] outs]

-- Transaction edits ------------------------------------------------------------------

withRedeemer :: ScriptPurpose -> Data -> Tx -> Tx
withRedeemer p r tx = tx {redeemers = (p, r) : filter ((/= p) . fst) tx.redeemers}

withOutput :: Int -> TxOut -> Tx -> Tx
withOutput i o tx = tx {outputs = take i tx.outputs <> [o] <> drop (i + 1) tx.outputs}

withInput :: TxOutRef -> TxOut -> Tx -> Tx
withInput ref o tx = tx {inputs = [if txInInfoOutRef i == ref then TxInInfo ref o else i | i <- tx.inputs]}

withRefs :: [TxOut] -> Tx -> Tx
withRefs r tx = tx {referenceInputs = refInputs r}

listStateTransition :: Data
listStateTransition = Constr 0 []

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "operator_directory/active_operators"
    [ differentialPort ledger "operator_directory/active_operators.spend.spend" spendCases
    , differentialPort ledger "operator_directory/active_operators.spend.else" spendElseCases
    , differentialPort ledger "operator_directory/active_operators.mint.mint" mintCases
    , differentialPort ledger "operator_directory/active_operators.mint.else" mintElseCases
    ]

-- Spend ---------------------------------------------------------------------------------

spendParams :: [Data]
spendParams = [bData activeHash, bData hubHash]

schedulerRef, struckRef :: TxOutRef
schedulerRef = refAt 0x01 0
struckRef = refAt 0x01 1

spendCase :: String -> Expect -> Tx -> Case
spendCase label verdict tx = Case {name = label, params = spendParams, scriptContext = spendingContext tx struckRef, expect = verdict}

-- | GoToNextDueToSkippedOperator, skipping the input at the index.
skipNext :: Integer -> Data
skipNext k = Constr 2 [I 0, I k, I 1, I 0, I 0, Constr 0 [I 0]]

-- | RewindDueToSkippedOperator, skipping the input at the index.
skipRewind :: Integer -> Data
skipRewind k = Constr 3 [I 0, I k, I 1, I 0, I 0, Constr 1 [], I 0, Constr 0 [I 0]]

schedulerSpendR :: Integer -> Data -> Data
schedulerSpendR i approach = Constr 0 [I i, I 0, approach]

-- | StrikeForInactivity { node in, node out, operator, link, scheduler in, scheduler redeemer, hub }.
strikeR :: Integer -> Integer -> BuiltinByteString -> Data -> Integer -> Integer -> Integer -> Data
strikeR nodeIn nodeOutIx op l schedIn schedRed hubIx = Constr 1 [I nodeIn, I nodeOutIx, bData op, l, I schedIn, I schedRed, I hubIx]

-- | opB's node, with the given link and strikes, is struck once; the scheduler
-- (input 0, redeemer 0) skips it (input 1). Reference 0 is the hub.
strikeTx :: Data -> Maybe BuiltinByteString -> Integer -> Tx
strikeTx approach l s =
  emptyTx
    { inputs = [TxInInfo schedulerRef (schedulerOut (activeOperator opB 0)), TxInInfo struckRef (nodeOut opB l s)]
    , referenceInputs = refInputs [hubOut]
    , outputs = [schedulerOut (activeOperator opA 1), nodeOut opB l (s + 1)]
    , redeemers = [(Spending schedulerRef, schedulerSpendR 0 approach), (Spending struckRef, strikeR 1 1 opB (linkD l) 0 0 0)]
    }

goodStrike :: Tx
goodStrike = strikeTx (skipNext 1) Nothing 0

withStrike :: Data -> Tx -> Tx
withStrike = withRedeemer (Spending struckRef)

withSchedulerSpend :: Data -> Tx -> Tx
withSchedulerSpend = withRedeemer (Spending schedulerRef)

-- | The fifth strike by a rewind, the node linking on, beside a wallet input,
-- a wallet output and another reference: inputs [wallet, scheduler, node],
-- references [scheduler output as noise, hub].
strikeBeside :: Tx
strikeBeside =
  (strikeTx (skipRewind 2) (Just opC) 4)
    { inputs = [walletIn, TxInInfo schedulerRef (schedulerOut (activeOperator opB 0)), TxInInfo struckRef (nodeOut opB (Just opC) 4)]
    , referenceInputs = refInputs [schedulerOut noActiveOperators, hubOut]
    , outputs = [walletOut, schedulerOut (activeOperator opA 1), nodeOut opB (Just opC) 5]
    , redeemers = [(Spending schedulerRef, schedulerSpendR 1 (skipRewind 2)), (Spending struckRef, strikeR 2 2 opB (some opC) 1 0 1)]
    }

spendCases :: [Case]
spendCases =
  [ spendCase "strike: first strike, skipped to the next shift" Accept goodStrike
  , spendCase "strike: fifth strike by a rewind, beside other inputs and outputs" Accept strikeBeside
  , spendCase "strike: more lovelace on the continued node" Accept (withOutput 1 (withLovelace (bondL + 1) (nodeOut opB Nothing 1)) goodStrike)
  , spendCase "strike: sixth strike" Reject (strikeTx (skipNext 1) Nothing 5)
  , spendCase "strike: approach is an end of shift" Reject (withSchedulerSpend (schedulerSpendR 0 (Constr 0 [I 0])) goodStrike)
  , spendCase "strike: approach is a removal" Reject (withSchedulerSpend (schedulerSpendR 0 (Constr 4 [I 0, Constr 0 []])) goodStrike)
  , spendCase "strike: approach skips another input" Reject (withSchedulerSpend (schedulerSpendR 0 (skipNext 0)) goodStrike)
  , spendCase "strike: scheduler redeemer index names the strike" Reject (withStrike (strikeR 1 1 opB none 0 1 0) goodStrike)
  , spendCase
      "strike: scheduler redeemer index names another input's skip"
      Reject
      -- The scheduler does not skip; another script's input carries a
      -- well-formed skip of this node, and the index names its redeemer.
      goodStrike
        { inputs = goodStrike.inputs <> [TxInInfo fakeRef fakeOut]
        , redeemers =
            [ (Spending schedulerRef, schedulerSpendR 0 (Constr 0 [I 0]))
            , (Spending struckRef, strikeR 1 1 opB none 0 2 0)
            , (Spending fakeRef, schedulerSpendR 0 (skipNext 1))
            ]
        }
  , spendCase "strike: node input index -1" Reject (withSchedulerSpend (schedulerSpendR 0 (skipNext (-1))) (withStrike (strikeR (-1) 1 opB none 0 0 0) goodStrike))
  , spendCase "strike: scheduler redeemer index -1" Reject (withStrike (strikeR 1 1 opB none 0 (-1) 0) goodStrike)
  , spendCase "strike: scheduler input index names the node" Reject (withStrike (strikeR 1 1 opB none 1 0 0) goodStrike)
  , spendCase "strike: scheduler input index -1" Reject (withStrike (strikeR 1 1 opB none (-1) 0 0) goodStrike)
  , spendCase
      "strike: scheduler input at another credential"
      Reject
      (withInput schedulerRef ((schedulerOut (activeOperator opB 0)) {txOutAddress = scriptAddress otherHash}) goodStrike)
  , spendCase
      "strike: scheduler input staked, same credential"
      Accept
      (withInput schedulerRef ((schedulerOut (activeOperator opB 0)) {txOutAddress = staked (scriptAddress schedulerHash)}) goodStrike)
  , spendCase "strike: hub index names another reference" Reject (withRefs [hubOut, schedulerOut noActiveOperators] (withStrike (strikeR 1 1 opB none 0 0 1) goodStrike))
  , spendCase "strike: hub index -1" Reject (withStrike (strikeR 1 1 opB none 0 0 (-1)) goodStrike)
  , spendCase
      "strike: hub with a second asset"
      Reject
      (withRefs [hubOut {txOutValue = value 2_000_000 [(hubCs, TokenName "MIDGARD_HUB_ORACLE", 1), (cs otherHash, TokenName "x", 1)]}] goodStrike)
  , spendCase "strike: hub at another script" Reject (withRefs [hubOut {txOutAddress = scriptAddress otherHash}] goodStrike)
  , spendCase "strike: hub with a datum hash" Reject (withRefs [hubOut {txOutDatum = OutputDatumHash (DatumHash (bytes 32 0x5e))}] goodStrike)
  , spendCase
      "strike: hub's scheduler address is another"
      Reject
      (withRefs [hubOutWith (Constr 0 (take 13 hubFields <> [toData (scriptAddress otherHash)] <> drop 14 hubFields))] goodStrike)
  , spendCase
      "strike: a list token is minted"
      Reject
      (withRedeemer (Minting activeCs) (Constr 1 []) goodStrike {mint = [(activeCs, TokenName (nodeName opC), 1)]})
  , spendCase
      "strike: another policy mints"
      Accept
      (withRedeemer (Minting (cs otherHash)) (Constr 1 []) goodStrike {mint = [(cs otherHash, TokenName "x", 1)]})
  , spendCase "strike: node input index names the scheduler" Reject (withSchedulerSpend (schedulerSpendR 0 (skipNext 0)) (withStrike (strikeR 0 1 opB none 0 0 0) goodStrike))
  , spendCase "strike: node output index -1" Reject (withStrike (strikeR 1 (-1) opB none 0 0 0) goodStrike)
  , spendCase "strike: node output index names the scheduler" Reject (withStrike (strikeR 1 0 opB none 0 0 0) goodStrike)
  , spendCase "strike: continued node at another address" Reject (withOutput 1 (withAddress (scriptAddress otherHash) (nodeOut opB Nothing 1)) goodStrike)
  , spendCase "strike: continued node staked" Reject (withOutput 1 (withAddress (staked activeAddr) (nodeOut opB Nothing 1)) goodStrike)
  , spendCase "strike: continued node under another name" Reject (withOutput 1 (element (nodeName opC) (nodeDatum Nothing 1) bondL) goodStrike)
  , spendCase "strike: continued node gains a link" Reject (withOutput 1 (nodeOut opB (Just opC) 1) goodStrike)
  , spendCase "strike: continued node becomes a root" Reject (withOutput 1 (element (nodeName opB) (Constr 0 [Constr 0 [Constr 0 [I 1]], none]) bondL) goodStrike)
  , spendCase "strike: less lovelace on the continued node" Reject (withOutput 1 (withLovelace (bondL - 1) (nodeOut opB Nothing 1)) goodStrike)
  , spendCase "strike: count unchanged" Reject (withOutput 1 (nodeOut opB Nothing 0) goodStrike)
  , spendCase "strike: count up by two" Reject (withOutput 1 (nodeOut opB Nothing 2) goodStrike)
  , spendCase "strike: continued datum with a third field" Reject (withOutput 1 (withDatum (Constr 0 [Constr 1 [Constr 0 [I 1]], none, I 0]) (nodeOut opB Nothing 1)) goodStrike)
  , spendCase "strike: continued node data with a second field" Reject (withOutput 1 (withDatum (Constr 0 [Constr 1 [Constr 0 [I 1, I 0]], none]) (nodeOut opB Nothing 1)) goodStrike)
  , spendCase "strike: continued element data with a second field" Reject (withOutput 1 (withDatum (Constr 0 [Constr 1 [Constr 0 [I 1], I 0], none]) (nodeOut opB Nothing 1)) goodStrike)
  , spendCase
      "strike: continued link with a second field"
      Reject
      (withOutput 1 (withDatum (Constr 0 [Constr 1 [Constr 0 [I 1]], Constr 0 [bData opC, I 0]]) (nodeOut opB (Just opC) 1)) (strikeTx (skipNext 1) (Just opC) 0))
  , spendCase
      "strike: continued None link with a field"
      Reject
      (withOutput 1 (withDatum (Constr 0 [Constr 1 [Constr 0 [I 1]], Constr 1 [I 0]]) (nodeOut opB Nothing 1)) goodStrike)
  , spendCase
      "strike: the struck element is the root"
      Reject
      ( withOutput 1 (rootOut Nothing) $
          withInput struckRef (rootOut Nothing) goodStrike
      )
  , spendCase "strike: redeemer operator is another" Reject (withStrike (strikeR 1 1 opA none 0 0 0) goodStrike)
  , spendCase "strike: redeemer link is not the node's" Reject (withStrike (strikeR 1 1 opB (some opC) 0 0 0) goodStrike)
  , spendCase "strike: redeemer link None for a linked node" Reject (withStrike (strikeR 2 2 opB none 1 0 1) strikeBeside)
  , spendCase
      "strike: node name outside the namespace"
      Reject
      ( withOutput 1 (element ("MACX" <> opB) (nodeDatum Nothing 1) bondL) $
          withInput struckRef (element ("MACX" <> opB) (nodeDatum Nothing 0) bondL) goodStrike
      )
  , spendCase
      "strike: node under another policy"
      Reject
      ( withOutput 1 (nodeOut opB Nothing 1) {txOutValue = value bondL [(cs otherHash, TokenName (nodeName opB), 1)]} $
          withInput struckRef ((nodeOut opB Nothing 0) {txOutValue = value bondL [(cs otherHash, TokenName (nodeName opB), 1)]}) goodStrike
      )
  , spendCase
      "strike: redeemer with an eighth field"
      (ShapeOnly "the scheduler reads fields 2 to 4 by position; nothing reads an eighth")
      (withStrike (Constr 1 [I 1, I 1, bData opB, none, I 0, I 0, I 0, I 9]) goodStrike)
  , spendCase
      "strike: redeemer's None link with a field"
      (ShapeOnly "the scheduler reads the link's constructor only, and it is checked to be the node's")
      (withStrike (strikeR 1 1 opB (Constr 1 [I 0]) 0 0 0) goodStrike)
  , spendCase
      "strike: scheduler redeemer, unread field of another kind"
      (ShapeOnly "this port reads only field 2, the approach, of the scheduler's redeemer; field 1 has one reader, the scheduler, whose decision on its own redeemer is its own")
      (withSchedulerSpend (Constr 0 [I 0, B "junk", skipNext 1]) goodStrike)
  , spendCase
      "strike: skip approach, unread field of another kind"
      (ShapeOnly "this port reads only the approach's constructor and field 1, the skipped input; field 0 has one reader, the scheduler, whose decision on its own redeemer is its own")
      (withSchedulerSpend (schedulerSpendR 0 (Constr 2 [B "junk", I 1, I 1, I 0, I 0, Constr 0 [I 0]])) goodStrike)
  , spendCase
      "strike: hub datum with a 25th field"
      (ShapeOnly "a referenced hub oracle datum under its token, written at deployment; only scheduler_addr is read")
      (withRefs [hubOutWith (Constr 0 (hubFields <> [I 0]))] goodStrike)
  , spendCase
      "strike: hub datum, unread field of another kind"
      (ShapeOnly "a referenced hub oracle datum under its token, written at deployment; only scheduler_addr is read")
      (withRefs [hubOutWith (Constr 0 (take 12 hubFields <> [I 0] <> drop 13 hubFields))] goodStrike)
  , spendCase
      "strike: spent node datum with a third field"
      (ShapeOnly "a spent element, written exactly by this policy; its data, payload and link are read by position")
      (withInput struckRef (withDatum (Constr 0 [Constr 1 [Constr 0 [I 0]], none, I 0]) (nodeOut opB Nothing 0)) goodStrike)
  , spendCase "list transition: a list token is burned" Accept listTransition
  , spendCase "list transition: no list token moves" Reject listTransition {mint = [(cs otherHash, TokenName "x", -1)], redeemers = [(Spending struckRef, listStateTransition), (Minting (cs otherHash), I 0)]}
  , spendCase
      "list transition with a field"
      (ShapeOnly "no other script reads this redeemer; the list policy checks the transition")
      (withStrike (Constr 0 [I 0]) listTransition)
  , spendCase "unknown spend redeemer constructor" Reject (withStrike (Constr 2 []) listTransition)
  ]
  where
    listTransition =
      emptyTx
        { inputs = [TxInInfo struckRef (nodeOut opB Nothing 0)]
        , mint = [(activeCs, TokenName (nodeName opB), -1)]
        , redeemers = [(Spending struckRef, listStateTransition), (Minting activeCs, Constr 3 [])]
        }

activeCred :: Credential
activeCred = ScriptCredential (ScriptHash activeHash)

-- | The rewarding and certifying purposes, which neither handler takes.
otherPurposes :: [Data] -> [Case]
otherPurposes ps =
  [ Case
      { name = "rewarding purpose"
      , params = ps
      , scriptContext = rewardingContext emptyTx {withdrawals = [(activeCred, 0)], redeemers = [(Rewarding activeCred, I 0)]} activeCred
      , expect = Reject
      }
  , Case
      { name = "certifying purpose"
      , params = ps
      , scriptContext = certifyingContext emptyTx {certs = [cert], redeemers = [(Certifying 0 cert, I 0)]} 0
      , expect = Reject
      }
  ]
  where
    cert = TxCertRegStaking activeCred Nothing

spendElseCases :: [Case]
spendElseCases =
  Case
    { name = "minting purpose"
    , params = spendParams
    , scriptContext = mintingContext emptyTx {mint = [(activeCs, TokenName (nodeName opB), 1)], redeemers = [(Minting activeCs, listStateTransition)]} activeCs
    , expect = Reject
    }
    : otherPurposes spendParams

-- Mint ----------------------------------------------------------------------------------

mintParams :: [Data]
mintParams = [bData hubHash, bData registeredHash, bData retiredHash, bData receiptHash, policyParam]

mintCase :: String -> Expect -> Tx -> Case
mintCase label verdict tx = Case {name = label, params = mintParams, scriptContext = mintingContext tx activeCs, expect = verdict}

withMintR :: Data -> Tx -> Tx
withMintR = withRedeemer (Minting activeCs)

mintCases :: [Case]
mintCases = initCases <> deinitCases <> activateCases <> retireCases <> advancingCases <> slashCases <> lostDefenseCases <> [mintCase "unknown mint redeemer constructor" Reject (withMintR (Constr 5 []) initTx)]

mintElseCases :: [Case]
mintElseCases =
  Case {name = "spending purpose", params = mintParams, scriptContext = spendingContext goodStrike struckRef, expect = Reject}
    : otherPurposes mintParams

-- Init and Deinit -------------------------------------------------------------------------

hubToken :: Integer -> (CurrencySymbol, TokenName, Integer)
hubToken q = (hubCs, TokenName "MIDGARD_HUB_ORACLE", q)

initTx :: Tx
initTx =
  emptyTx
    { outputs = [rootOut Nothing]
    , mint = [hubToken 1, (activeCs, TokenName rootName, 1)]
    , redeemers = [(Minting activeCs, Constr 0 [I 0]), (Minting hubCs, Constr 0 [])]
    }

initCases :: [Case]
initCases =
  [ mintCase "init: the root" Accept initTx
  , mintCase "init: the root after a wallet output" Accept (withMintR (Constr 0 [I 1]) initTx {outputs = [walletOut, rootOut Nothing]})
  , mintCase "init: the root at any address" Accept initTx {outputs = [withAddress wallet (rootOut Nothing)]}
  , mintCase "init: no hub token minted" Reject initTx {mint = [(activeCs, TokenName rootName, 1)], redeemers = [(Minting activeCs, Constr 0 [I 0])]}
  , mintCase "init: output index -1" Reject (withMintR (Constr 0 [I (-1)]) initTx {outputs = [rootOut Nothing, walletOut]})
  , mintCase "init: output index names a wallet output" Reject (withMintR (Constr 0 [I 0]) initTx {outputs = [walletOut, rootOut Nothing]})
  , mintCase "init: root has a link" Reject initTx {outputs = [rootOut (Just opA)]}
  , mintCase "init: root data is not empty" Reject initTx {outputs = [withDatum (Constr 0 [Constr 0 [B "x"], none]) (rootOut Nothing)]}
  , mintCase "init: root data is an integer" Reject initTx {outputs = [withDatum (Constr 0 [Constr 0 [I 0], none]) (rootOut Nothing)]}
  , mintCase "init: root datum is a node" Reject initTx {outputs = [withDatum (Constr 0 [Constr 1 [B ""], none]) (rootOut Nothing)]}
  , mintCase "init: root datum with a third field" Reject initTx {outputs = [withDatum (Constr 0 [Constr 0 [B ""], none, I 0]) (rootOut Nothing)]}
  , mintCase
      "init: root token under another name"
      Reject
      initTx {outputs = [element "MIDGARD_ACTIVE_OPERATORZ" (rootDatum Nothing) 2_000_000], mint = [hubToken 1, (activeCs, TokenName "MIDGARD_ACTIVE_OPERATORZ", 1)]}
  , mintCase "init: a second token minted" Reject initTx {mint = [hubToken 1, (activeCs, TokenName rootName, 1), (activeCs, TokenName "x", 1)]}
  , mintCase "init with a second field" (ShapeOnly "no other script reads this redeemer") (withMintR (Constr 0 [I 0, I 0]) initTx)
  ]

rootRef :: TxOutRef
rootRef = refAt 0x10 0

deinitTx :: Tx
deinitTx =
  emptyTx
    { inputs = [TxInInfo rootRef (rootOut Nothing)]
    , mint = [hubToken (-1), (activeCs, TokenName rootName, -1)]
    , redeemers = [(Spending rootRef, listStateTransition), (Minting activeCs, Constr 1 []), (Minting hubCs, Constr 1 [])]
    }

deinitCases :: [Case]
deinitCases =
  [ mintCase "deinit: the empty root" Accept deinitTx
  , mintCase "deinit: no hub token burned" Reject deinitTx {mint = [(activeCs, TokenName rootName, -1)], redeemers = [(Spending rootRef, listStateTransition), (Minting activeCs, Constr 1 [])]}
  , mintCase "deinit: root has a link" Reject deinitTx {inputs = [TxInInfo rootRef (rootOut (Just opA))]}
  , mintCase
      "deinit: a node instead of the root"
      Reject
      deinitTx {inputs = [TxInInfo rootRef (nodeOut opA Nothing 0)], mint = [hubToken (-1), (activeCs, TokenName (nodeName opA), -1)]}
  , mintCase "deinit with a field" (ShapeOnly "no other script reads this redeemer") (withMintR (Constr 1 [I 0]) deinitTx)
  ]

-- ActivateOperator --------------------------------------------------------------------------

anchorRef, regAnchorRef, regNodeRef :: TxOutRef
anchorRef = refAt 0x10 0
regAnchorRef = refAt 0x20 0
regNodeRef = refAt 0x20 1

regElement :: BuiltinByteString -> Data -> TxOut
regElement name d = TxOut (scriptAddress registeredHash) (value 2_000_000 [(registeredCs, TokenName name, 1)]) (inline d) Nothing

regKey :: BuiltinByteString
regKey = "\x01\x02"

-- | ActivateOperator { key, anchor out 0, new node out 1, registered redeemer 4, flag }.
activateR :: BuiltinByteString -> Data -> Data
activateR op flag = Constr 2 [bData op, I 0, I 1, I 4, flag]

-- | The registered list's ActivateOperator, naming the active redeemer at 3.
registeredActivateR :: BuiltinByteString -> Data
registeredActivateR op = Constr 3 [bData op, toData regAnchorRef, I 2, I 0, I 0, I 3]

{- | opB moves from the registered list to the active one. Inputs: [0] the
active anchor, [1] the registered root, [2] opB's registered node. Redeemers:
three spends, [3] this policy, [4] the registered policy. Outputs: [0] the
continued anchor, [1] the new node, [2] the registered root.
-}
activateTx :: TxOut -> TxOut -> TxOut -> Data -> Tx
activateTx anchorIn anchorOut newNode flag =
  emptyTx
    { inputs =
        [ TxInInfo anchorRef anchorIn
        , TxInInfo regAnchorRef (regElement "MIDGARD_REGISTERED_OPERATORS" (Constr 0 [Constr 0 [B ""], some regKey]))
        , TxInInfo regNodeRef (regElement ("MREG" <> regKey) (Constr 0 [Constr 1 [Constr 0 [bData opB]], none]))
        ]
    , outputs = [anchorOut, newNode, regElement "MIDGARD_REGISTERED_OPERATORS" (Constr 0 [Constr 0 [B ""], none])]
    , mint = [(activeCs, TokenName (nodeName opB), 1), (registeredCs, TokenName ("MREG" <> regKey), -1)]
    , redeemers =
        [ (Spending anchorRef, listStateTransition)
        , (Spending regAnchorRef, Constr 0 [])
        , (Spending regNodeRef, Constr 0 [])
        , (Minting activeCs, activateR opB flag)
        , (Minting registeredCs, registeredActivateR opB)
        ]
    }

activateEmpty, activateBefore, activateAfter :: Tx
activateEmpty = activateTx (rootOut Nothing) (rootOut (Just opB)) (nodeOut opB Nothing 0) true
activateBefore = activateTx (rootOut (Just opC)) (rootOut (Just opB)) (nodeOut opB (Just opC) 0) false
activateAfter = activateTx (nodeOut opA Nothing 2) (nodeOut opA (Just opB) 2) (nodeOut opB Nothing 0) false

withRegisteredR :: Data -> Tx -> Tx
withRegisteredR = withRedeemer (Minting registeredCs)

activateCases :: [Case]
activateCases =
  [ mintCase "activate: into the empty set" Accept activateEmpty
  , mintCase "activate: after the root, before a node" Accept activateBefore
  , mintCase "activate: after a node, last" Accept activateAfter
  , mintCase "activate: new node staked" Accept (withOutput 1 (withAddress (staked activeAddr) (nodeOut opB Nothing 0)) activateEmpty)
  , mintCase "activate: anchor gains lovelace" Accept (withOutput 0 (withLovelace 3_000_000 (rootOut (Just opB))) activateEmpty)
  , mintCase "activate: anchor loses lovelace" Reject (withOutput 0 (withLovelace 1_999_999 (rootOut (Just opB))) activateEmpty)
  , mintCase "activate: flag False for the empty set" Reject (withMintR (activateR opB false) activateEmpty)
  , mintCase "activate: flag True before a node" Reject (withMintR (activateR opB true) activateBefore)
  , mintCase "activate: flag True after a node" Reject (withMintR (activateR opB true) activateAfter)
  , mintCase "activate: flag of constructor 2" Reject (withMintR (activateR opB (Constr 2 [])) activateEmpty)
  , mintCase "activate: registered redeemer index names this policy's" Reject (withMintR (Constr 2 [bData opB, I 0, I 1, I 3, true]) activateEmpty)
  , mintCase "activate: registered redeemer index -1" Reject (withMintR (Constr 2 [bData opB, I 0, I 1, I (-1), true]) activateEmpty)
  , mintCase "activate: registered redeemer activates another operator" Reject (withRegisteredR (registeredActivateR opC) activateEmpty)
  , mintCase "activate: registered redeemer deregisters" Reject (withRegisteredR (Constr 4 [bData opB, toData regAnchorRef, I 2]) activateEmpty)
  , mintCase
      "activate: registered redeemer index names another policy's"
      Reject
      ( withMintR (Constr 2 [bData opB, I 0, I 1, I 5, true]) $
          withRedeemer (Minting (cs otherHash)) (registeredActivateR opB) activateEmpty {mint = activateEmpty.mint <> [(cs otherHash, TokenName "x", 1)]}
      )
  , mintCase "activate: new node holds more than the bond" Reject (withOutput 1 (withLovelace (bondL + 1) (nodeOut opB Nothing 0)) activateEmpty)
  , mintCase "activate: new node holds less than the bond" Reject (withOutput 1 (withLovelace (bondL - 1) (nodeOut opB Nothing 0)) activateEmpty)
  , mintCase "activate: new node with a strike" Reject (withOutput 1 (nodeOut opB Nothing 1) activateEmpty)
  , mintCase "activate: new node data with a second field" Reject (withOutput 1 (withDatum (Constr 0 [Constr 1 [Constr 0 [I 0, I 0]], none]) (nodeOut opB Nothing 0)) activateEmpty)
  , mintCase "activate: new node datum with a third field" Reject (withOutput 1 (withDatum (Constr 0 [Constr 1 [Constr 0 [I 0]], none, I 0]) (nodeOut opB Nothing 0)) activateEmpty)
  , mintCase "activate: new node None link with a field" Reject (withOutput 1 (withDatum (Constr 0 [Constr 1 [Constr 0 [I 0]], Constr 1 [I 0]]) (nodeOut opB Nothing 0)) activateEmpty)
  , mintCase
      "activate: new node is another operator's"
      Reject
      ( withOutput 0 (rootOut (Just opC)) $
          withOutput 1 (nodeOut opC Nothing 0) activateEmpty {mint = [(activeCs, TokenName (nodeName opC), 1), (registeredCs, TokenName ("MREG" <> regKey), -1)]}
      )
  , mintCase "activate: new node at another credential" Reject (withOutput 1 (withAddress (scriptAddress otherHash) (nodeOut opB Nothing 0)) activateEmpty)
  , mintCase "activate: continued anchor staked" Reject (withOutput 0 (withAddress (staked activeAddr) (rootOut (Just opB))) activateEmpty)
  , mintCase "activate: continued anchor data changed" Reject (withOutput 0 (withDatum (Constr 0 [Constr 0 [B "x"], some opB]) (rootOut (Just opB))) activateEmpty)
  , mintCase "activate: continued anchor links elsewhere" Reject (withOutput 0 (rootOut (Just opC)) activateBefore)
  , mintCase "activate: continued anchor link with a field" Reject (withOutput 0 (withDatum (Constr 0 [Constr 0 [B ""], Constr 0 [bData opB, I 0]]) (rootOut (Just opB))) activateEmpty)
  , mintCase "activate: new node does not take the old link" Reject (withOutput 1 (nodeOut opB Nothing 0) activateBefore)
  , mintCase
      "activate: node anchor above the new key"
      Reject
      (activateTx (nodeOut opC Nothing 0) (nodeOut opC (Just opB) 0) (nodeOut opB Nothing 0) false)
  , mintCase
      "activate: successor below the new key"
      Reject
      (activateTx (rootOut (Just opA)) (rootOut (Just opB)) (nodeOut opB (Just opA) 0) false)
  , mintCase
      "activate: successor is the new key"
      Reject
      (activateTx (rootOut (Just opB)) (rootOut (Just opB)) (nodeOut opB (Just opB) 0) false)
  , mintCase
      "activate: a second active element spent"
      Reject
      ( activateEmpty
          { inputs = activateEmpty.inputs <> [TxInInfo (refAt 0x10 1) (nodeOut opC Nothing 0)]
          , outputs = activateEmpty.outputs <> [nodeOut opC Nothing 0]
          , redeemers =
              [ (Spending anchorRef, listStateTransition)
              , (Spending (refAt 0x10 1), listStateTransition)
              , (Spending regAnchorRef, Constr 0 [])
              , (Spending regNodeRef, Constr 0 [])
              , (Minting activeCs, Constr 2 [bData opB, I 0, I 1, I 5, true])
              , (Minting registeredCs, Constr 3 [bData opB, toData regAnchorRef, I 2, I 0, I 0, I 4])
              ]
          }
      )
  , mintCase "activate: new node written as a root" Reject (withOutput 1 (withDatum (Constr 0 [Constr 0 [Constr 0 [I 0]], none]) (nodeOut opB Nothing 0)) activateEmpty)
  , mintCase "activate: continued anchor under another name" Reject (withOutput 0 (element "MIDGARD_ACTIVE_OPERATORZ" (rootDatum (Just opB)) 2_000_000) activateEmpty)
  , mintCase
      "activate: node anchor outside the namespace"
      Reject
      (activateTx (element ("MACX" <> opA) (nodeDatum Nothing 2) bondL) (element ("MACX" <> opA) (nodeDatum (Just opB) 2) bondL) (nodeOut opB Nothing 0) false)
  , mintCase
      "activate: root anchor not under the root name"
      Reject
      (activateTx (element "MIDGARD_ACTIVE_OPERATORZ" (rootDatum Nothing) 2_000_000) (element "MIDGARD_ACTIVE_OPERATORZ" (rootDatum (Just opB)) 2_000_000) (nodeOut opB Nothing 0) true)
  , mintCase "activate: a second token minted" Reject activateEmpty {mint = activateEmpty.mint <> [(activeCs, TokenName (nodeName opC), 1)]}
  , mintCase
      "activate: new node outside the namespace"
      Reject
      ( withOutput 1 (element ("MACX" <> opB) (nodeDatum Nothing 0) bondL) $
          withOutput 0 (rootOut (Just opB)) activateEmpty {mint = [(activeCs, TokenName ("MACX" <> opB), 1), (registeredCs, TokenName ("MREG" <> regKey), -1)]}
      )
  , mintCase "activate: anchor output index -1" Reject (withMintR (Constr 2 [bData opB, I (-1), I 1, I 4, true]) activateEmpty)
  , mintCase "activate: new node output index past the end" Reject (withMintR (Constr 2 [bData opB, I 0, I 3, I 4, true]) activateEmpty)
  , mintCase
      "activate with a sixth field"
      (ShapeOnly "the registered policy reads the key and the flag by position; nothing reads a sixth field")
      (withMintR (Constr 2 [bData opB, I 0, I 1, I 4, true, I 0]) activateEmpty)
  , mintCase
      "activate: flag True with a field"
      (ShapeOnly "the flag's constructor is all that is read, here and by the registered policy")
      (withMintR (activateR opB (Constr 1 [I 0])) activateEmpty)
  , mintCase
      "activate: registered redeemer, unread field of another kind"
      (ShapeOnly "this port reads only the constructor and field 0, the operator, of the registered redeemer; field 2 has one reader, the registered policy, whose decision on its own redeemer is its own")
      (withRegisteredR (Constr 3 [bData opB, toData regAnchorRef, B "junk", I 0, I 0, I 3]) activateEmpty)
  , mintCase
      "activate: spent anchor datum with a third field"
      (ShapeOnly "a spent element, written exactly by this policy; its data and link are read by position")
      (withInput anchorRef (withDatum (Constr 0 [Constr 0 [B ""], none, I 0]) (rootOut Nothing)) activateEmpty)
  ]

-- RetireOperator ------------------------------------------------------------------------

nodeRef, retiredRootRef :: TxOutRef
nodeRef = refAt 0x10 1
retiredRootRef = refAt 0x30 0

retiredElement :: BuiltinByteString -> Data -> Integer -> TxOut
retiredElement name d lovelace = TxOut (scriptAddress retiredHash) (value lovelace [(retiredCs, TokenName name, 1)]) (inline d) Nothing

retiredRootIn :: TxOut
retiredRootIn = retiredElement "MIDGARD_RETIRED_OPERATORS" (rootDatum Nothing) 2_000_000

retiredOuts :: Bool -> [TxOut]
retiredOuts p =
  [ retiredElement "MIDGARD_RETIRED_OPERATORS" (rootDatum (Just opB)) 2_000_000
  , retiredElement ("MRET" <> opB) (Constr 0 [Constr 1 [Constr 0 [I unlock]], none]) (if p then bondL - 100_000_000 else bondL)
  ]

-- | [10_000, 70_000): inclusive upper bound 69_999.
retireRange :: POSIXTimeRange
retireRange = Interval (LowerBound (Finite 10_000) True) (UpperBound (Finite 70_000) False)

-- | The upper bound, then block maturity and the longest validity range.
unlock :: Integer
unlock = 69_999 + 900_000 + 480_000

-- | RetireOperator { key, hub 0, anchor, anchor out 0, retired redeemer, flag, sync }.
retireR :: BuiltinByteString -> Integer -> Data -> Data -> Data
retireR op retiredIx flag sync = Constr 3 [bData op, I 0, toData rootRef, I 0, I retiredIx, flag, sync]

retiredR :: BuiltinByteString -> Integer -> Integer -> Data
retiredR op u activeIx = Constr 2 [bData op, I u, I 0, I 1, I 2, I activeIx]

inactive :: Data
inactive = Constr 0 [I 1]

{- | opB, the root's first node, retires; the scheduler (reference 1) holds
opC's shift. Inputs: [0] the root, [1] opB's node, [2] the retired root.
Redeemers: three spends, [3] this policy, [4] the retired policy. Outputs:
[0] the root, [1] the retired root, [2] the retired node.
-}
retireTx :: Bool -> Integer -> Tx
retireTx p strikes =
  emptyTx
    { inputs = [TxInInfo rootRef (rootOut (Just opB)), TxInInfo nodeRef (nodeOut opB Nothing strikes), TxInInfo retiredRootRef retiredRootIn]
    , referenceInputs = refInputs [hubOut, schedulerOut (activeOperator opC 0)]
    , outputs = rootOut Nothing : retiredOuts p
    , fee = if p then 100_000_000 else 300_000
    , mint = [(activeCs, TokenName (nodeName opB), -1), (retiredCs, TokenName ("MRET" <> opB), 1)]
    , validRange = retireRange
    , signatories = [PubKeyHash opB | not p]
    , redeemers =
        [ (Spending rootRef, listStateTransition)
        , (Spending nodeRef, listStateTransition)
        , (Spending retiredRootRef, Constr 0 [])
        , (Minting activeCs, retireR opB 4 (if p then true else false) inactive)
        , (Minting retiredCs, retiredR opB unlock 3)
        ]
    }

voluntary, forced :: Tx
voluntary = retireTx False 0
forced = retireTx True 5

-- | 'voluntary' with the root's output reference sorting after the node's.
voluntaryAnchorLater :: Tx
voluntaryAnchorLater =
  voluntary
    { inputs = [TxInInfo laterRef (rootOut (Just opB)), TxInInfo nodeRef (nodeOut opB Nothing 0), TxInInfo retiredRootRef retiredRootIn]
    , redeemers =
        [ (Spending laterRef, listStateTransition)
        , (Spending nodeRef, listStateTransition)
        , (Spending retiredRootRef, Constr 0 [])
        , (Minting activeCs, Constr 3 [bData opB, I 0, toData laterRef, I 0, I 4, false, inactive])
        , (Minting retiredCs, retiredR opB unlock 3)
        ]
    }
  where
    laterRef = refAt 0x10 2

withRetiredR :: Data -> Tx -> Tx
withRetiredR = withRedeemer (Minting retiredCs)

retireCases :: [Case]
retireCases =
  [ mintCase "retire: voluntary, scheduler elsewhere" Accept voluntary
  , mintCase "retire: voluntary, no active operator scheduled" Accept (withRefs [hubOut, schedulerOut noActiveOperators] voluntary)
  , mintCase "retire: voluntary with four strikes" Accept (retireTx False 4)
  , mintCase "retire: forced at five strikes" Accept forced
  , mintCase "retire: forced at six strikes" Accept (retireTx True 6)
  , mintCase "retire: voluntary at five strikes" Reject (retireTx False 5)
  , mintCase "retire: forced at four strikes" Reject (retireTx True 4)
  , mintCase "retire: voluntary, unsigned" Reject voluntary {signatories = []}
  , mintCase "retire: voluntary, signed by another" Reject voluntary {signatories = [PubKeyHash opA]}
  , mintCase "retire: forced, fee one more" Reject forced {fee = 100_000_001}
  , mintCase "retire: forced, fee one less" Reject forced {fee = 99_999_999}
  , mintCase "retire: flag of constructor 2" Reject (withMintR (retireR opB 4 (Constr 2 []) inactive) voluntary)
  , mintCase "retire: range longer than allowed" Reject voluntary {validRange = Interval (LowerBound (Finite 10_000) True) (UpperBound (Finite 490_002) False)}
  , mintCase "retire: range with no upper bound" Reject voluntary {validRange = Interval (LowerBound (Finite 10_000) True) (UpperBound PosInf True)}
  , mintCase "retire: range with no lower bound" Reject voluntary {validRange = Interval (LowerBound NegInf True) (UpperBound (Finite 70_000) False)}
  , mintCase "retire: unlock time one less" Reject (withRetiredR (retiredR opB (unlock - 1) 3) voluntary)
  , mintCase "retire: unlock time one more" Reject (withRetiredR (retiredR opB (unlock + 1) 3) voluntary)
  , mintCase "retire: retired redeemer for another operator" Reject (withRetiredR (retiredR opC unlock 3) voluntary)
  , mintCase "retire: retired redeemer index names this policy's" Reject (withMintR (retireR opB 3 false inactive) voluntary)
  , mintCase "retire: retired redeemer index -1" Reject (withMintR (retireR opB (-1) false inactive) voluntary)
  , mintCase
      "retire: retired redeemer index names another policy's RetireOperator"
      Reject
      ( withMintR (retireR opB 5 false inactive) $
          withRedeemer (Minting (cs otherHash)) (retiredR opB unlock 3) voluntary {mint = voluntary.mint <> [(cs otherHash, TokenName "x", 1)]}
      )
  , mintCase "retire: empty validity range" Reject voluntary {validRange = Interval (LowerBound (Finite 70_000) True) (UpperBound (Finite 10_000) False)}
  , mintCase "retire: anchor after the removed node" Accept voluntaryAnchorLater
  , mintCase "retire: removed element is a root" Reject (withInput nodeRef (withDatum (Constr 0 [Constr 0 [Constr 0 [I 0]], none]) (nodeOut opB Nothing 0)) voluntary)
  , mintCase
      "retire: removed name outside the namespace"
      Reject
      (withInput nodeRef (element ("MACX" <> opB) (nodeDatum Nothing 0) bondL) voluntary {mint = [(activeCs, TokenName ("MACX" <> opB), -1), (retiredCs, TokenName ("MRET" <> opB), 1)]})
  , mintCase "retire: continued anchor under another name" Reject (withOutput 0 (element "MIDGARD_ACTIVE_OPERATORZ" (rootDatum Nothing) 2_000_000) voluntary)
  , mintCase "retire: continued anchor with other data" Reject (withOutput 0 (withDatum (Constr 0 [Constr 0 [B "x"], none]) (rootOut Nothing)) voluntary)
  , mintCase "retire: anchor does not link to the removed node" Reject (withInput rootRef (rootOut (Just opC)) voluntary)
  , mintCase
      "retire: a third list input at the list credential"
      Reject
      ( voluntary
          { inputs = TxInInfo (refAt 0x0f 0) (nodeOut opA Nothing 0) : voluntary.inputs
          , redeemers =
              [ (Spending (refAt 0x0f 0), listStateTransition)
              , (Spending rootRef, listStateTransition)
              , (Spending nodeRef, listStateTransition)
              , (Spending retiredRootRef, Constr 0 [])
              , (Minting activeCs, retireR opB 5 false inactive)
              , (Minting retiredCs, retiredR opB unlock 4)
              ]
          }
      )
  , mintCase "retire: retired redeemer recovers a bond" Reject (withRetiredR (Constr 3 [bData opB, toData rootRef, I 0]) voluntary)
  , mintCase "retire: hub index names the scheduler" Reject (withMintR (Constr 3 [bData opB, I 1, toData rootRef, I 0, I 4, false, inactive]) voluntary)
  , mintCase "retire: redeemer key is another operator" Reject (withRetiredR (retiredR opA unlock 3) (withMintR (retireR opA 4 false inactive) voluntary {signatories = [PubKeyHash opA]}))
  , mintCase "retire: anchor loses lovelace" Reject (withOutput 0 (withLovelace 1_999_999 (rootOut Nothing)) voluntary)
  , mintCase "retire: anchor gains lovelace" Accept (withOutput 0 (withLovelace 2_000_001 (rootOut Nothing)) voluntary)
  , mintCase "retire: anchor output index -1" Reject (withMintR (Constr 3 [bData opB, I 0, toData rootRef, I (-1), I 4, false, inactive]) voluntary)
  , mintCase "retire: anchor reference names the node" Reject (withMintR (Constr 3 [bData opB, I 0, toData nodeRef, I 0, I 4, false, inactive]) voluntary)
  , mintCase "retire: continued anchor keeps the link" Reject (withOutput 0 (rootOut (Just opB)) voluntary)
  , mintCase "retire: continued anchor staked" Reject (withOutput 0 (withAddress (staked activeAddr) (rootOut Nothing)) voluntary)
  , mintCase "retire: continued anchor datum with a third field" Reject (withOutput 0 (withDatum (Constr 0 [Constr 0 [B ""], none, I 0]) (rootOut Nothing)) voluntary)
  , mintCase "retire: another token burned too" Reject voluntary {mint = voluntary.mint <> [(activeCs, TokenName (nodeName opC), -1)]}
  , mintCase "retire: scheduler shows the operator" Reject (withRefs [hubOut, schedulerOut (activeOperator opB 0)] voluntary)
  , mintCase
      "retire: scheduler reference without its token"
      Reject
      (withRefs [hubOut, (schedulerOut (activeOperator opC 0)) {txOutValue = value 2_000_000 [(cs otherHash, TokenName "MIDGARD_SCHEDULER", 1)]}] voluntary)
  , mintCase "retire: scheduler reference index -1" Reject (withMintR (retireR opB 4 false (Constr 0 [I (-1)])) voluntary)
  , mintCase "retire: scheduler datum of constructor 2" Reject (withRefs [hubOut, schedulerOut (Constr 2 [bData opC, I 0])] voluntary)
  , mintCase "retire: sync of constructor 2" Reject (withMintR (retireR opB 4 false (Constr 2 [I 1])) voluntary)
  , mintCase
      "retire with an eighth field"
      (ShapeOnly "the scheduler and the retired policy read fields 0, 5 and 6 by position; nothing reads an eighth")
      (withMintR (Constr 3 [bData opB, I 0, toData rootRef, I 0, I 4, false, inactive, I 0]) voluntary)
  , mintCase
      "retire: flag False with a field"
      (ShapeOnly "the flag's constructor is all that is read, here and by the retired policy")
      (withMintR (retireR opB 4 (Constr 0 [I 0]) inactive) voluntary)
  , mintCase
      "retire: inactive sync with a second field"
      (ShapeOnly "no other script reads ShowOperatorIsInactive")
      (withMintR (retireR opB 4 false (Constr 0 [I 1, I 0])) voluntary)
  , mintCase
      "retire: retired redeemer, unread field of another kind"
      (ShapeOnly "this port reads only the constructor and fields 0 and 1, the key and the unlock time, of the retired redeemer; field 2 has one reader, the retired policy, whose decision on its own redeemer is its own")
      (withRetiredR (Constr 2 [bData opB, I unlock, B "junk", I 1, I 2, I 3]) voluntary)
  , mintCase
      "retire: referenced NoActiveOperators with a field"
      (ShapeOnly "a referenced scheduler datum under its token, written exactly by the scheduler; its constructor is read")
      (withRefs [hubOut, schedulerOut (Constr 0 [I 0])] voluntary)
  , -- `let hub_datum` is used only inside the scheduler sync; Aiken still
    -- casts the whole hub datum on the ShowOperatorIsInactive branch.
    mintCase
      "retire: hub datum, unread field of another kind"
      (ShapeOnly "a referenced hub oracle datum under its token, written at deployment; only the scheduler policy is read here")
      (withRefs [hubOutWith (Constr 0 (take 12 hubFields <> [I 0] <> drop 13 hubFields)), schedulerOut (activeOperator opC 0)] voluntary)
  , mintCase
      "retire: spent node datum with a third field"
      (ShapeOnly "a spent element, written exactly by this policy; its data and link are read by position")
      (withInput nodeRef (withDatum (Constr 0 [Constr 1 [Constr 0 [I 0]], none, I 0]) (nodeOut opB Nothing 0)) voluntary)
  ]

-- Removal with the scheduler advancing ------------------------------------------------------

goNextRemoval, rewindRemoval :: Data -> Data
goNextRemoval reason = Constr 4 [I 4, reason]
rewindRemoval reason = Constr 5 [I 4, Constr 1 [], reason, I 0]

advancing :: Integer -> Integer -> Data -> Data -> Data
advancing schedIn schedRed anchorKey isLast = Constr 1 [I schedIn, I schedRed, anchorKey, isLast]

{- | opB, holding the shift, retires; the scheduler moves on. Inputs: [0] the
scheduler, [1] the anchor, [2] opB's node, [3] the retired root. Redeemers:
four spends, [4] this policy, [5] the retired policy. Outputs: [0] the anchor,
[1] the retired root, [2] the retired node, [3] the scheduler.
-}
advancingTx :: TxOut -> TxOut -> TxOut -> Data -> Data -> Data -> Tx
advancingTx anchorIn anchorOut removedIn approach anchorKey isLast =
  emptyTx
    { inputs =
        [ TxInInfo schedulerRef (schedulerOut (activeOperator opB 0))
        , TxInInfo rootRef anchorIn
        , TxInInfo nodeRef removedIn
        , TxInInfo retiredRootRef retiredRootIn
        ]
    , referenceInputs = refInputs [hubOut]
    , outputs = [anchorOut] <> retiredOuts False <> [schedulerOut (activeOperator opA 1)]
    , fee = 300_000
    , mint = [(activeCs, TokenName (nodeName opB), -1), (retiredCs, TokenName ("MRET" <> opB), 1)]
    , validRange = retireRange
    , signatories = [PubKeyHash opB]
    , redeemers =
        [ (Spending schedulerRef, Constr 0 [I 0, I 3, approach])
        , (Spending rootRef, listStateTransition)
        , (Spending nodeRef, listStateTransition)
        , (Spending retiredRootRef, Constr 0 [])
        , (Minting activeCs, retireR opB 5 false (advancing 0 0 anchorKey isLast))
        , (Minting retiredCs, retiredR opB unlock 4)
        ]
    }

-- | opA's node anchors opB, which links to opC.
advanceNext :: Tx
advanceNext = advancingTx (nodeOut opA (Just opB) 0) (nodeOut opA (Just opC) 0) (nodeOut opB (Just opC) 0) (goNextRemoval (Constr 0 [])) (some opA) false

-- | opB is the only member.
advanceRewind :: Tx
advanceRewind = advancingTx (rootOut (Just opB)) (rootOut Nothing) (nodeOut opB Nothing 0) (rewindRemoval (Constr 0 [])) none true

advancingCases :: [Case]
advancingCases =
  [ mintCase "retire, scheduler advancing: to the next operator" Accept advanceNext
  , mintCase "retire, scheduler advancing: rewind, last member" Accept advanceRewind
  , mintCase "retire, scheduler advancing: anchor key None for a node anchor" Reject (withMintR (retireR opB 5 false (advancing 0 0 none false)) advanceNext)
  , mintCase "retire, scheduler advancing: anchor key of another node" Reject (withMintR (retireR opB 5 false (advancing 0 0 (some opC) false)) advanceNext)
  , mintCase "retire, scheduler advancing: anchor key Some for the root" Reject (withMintR (retireR opB 5 false (advancing 0 0 (some opA) true)) advanceRewind)
  , mintCase "retire, scheduler advancing: last-member flag True with a successor" Reject (withMintR (retireR opB 5 false (advancing 0 0 (some opA) true)) advanceNext)
  , mintCase "retire, scheduler advancing: last-member flag False for the last" Reject (withMintR (retireR opB 5 false (advancing 0 0 none false)) advanceRewind)
  , mintCase "retire, scheduler advancing: scheduler holds another operator" Reject (withInput schedulerRef (schedulerOut (activeOperator opC 0)) advanceNext)
  , mintCase "retire, scheduler advancing: scheduler holds NoActiveOperators" Reject (withInput schedulerRef (schedulerOut noActiveOperators) advanceNext)
  , mintCase "retire, scheduler advancing: approach is an end of shift" Reject (withRedeemer (Spending schedulerRef) (Constr 0 [I 0, I 3, Constr 0 [I 0]]) advanceNext)
  , mintCase "retire, scheduler advancing: approach is a skip" Reject (withRedeemer (Spending schedulerRef) (Constr 0 [I 0, I 3, skipNext 2]) advanceNext)
  , mintCase "retire, scheduler advancing: scheduler input index names the anchor" Reject (withMintR (retireR opB 5 false (advancing 1 0 (some opA) false)) advanceNext)
  , mintCase "retire, scheduler advancing: scheduler redeemer index names the anchor's" Reject (withMintR (retireR opB 5 false (advancing 0 1 (some opA) false)) advanceNext)
  , mintCase
      "retire, scheduler advancing: scheduler redeemer index names another input's removal"
      Reject
      -- The scheduler does not advance for a removal; another script's input
      -- carries a well-formed removal approach, and the index names it.
      advanceNext
        { inputs = advanceNext.inputs <> [TxInInfo fakeRef fakeOut]
        , redeemers =
            [ (Spending schedulerRef, Constr 0 [I 0, I 3, Constr 0 [I 0]])
            , (Spending fakeRef, Constr 0 [I 0, I 3, goNextRemoval (Constr 0 [])])
            , (Spending rootRef, listStateTransition)
            , (Spending nodeRef, listStateTransition)
            , (Spending retiredRootRef, Constr 0 [])
            , (Minting activeCs, retireR opB 6 false (advancing 0 1 (some opA) false))
            , (Minting retiredCs, retiredR opB unlock 5)
            ]
        }
  , mintCase "retire, scheduler advancing: scheduler input index -1" Reject (withMintR (retireR opB 5 false (advancing (-1) 0 (some opA) false)) advanceNext)
  , mintCase
      "retire, scheduler advancing: scheduler with a datum hash"
      Reject
      ( let h = DatumHash (bytes 32 0x5d)
         in (withInput schedulerRef ((schedulerOut (activeOperator opB 0)) {txOutDatum = OutputDatumHash h}) advanceNext) {datums = [(h, Datum (dataToBuiltinData (activeOperator opB 0)))]}
      )
  , mintCase
      "retire, scheduler advancing: anchor key with a second field"
      (ShapeOnly "the scheduler reads the option's constructor and key by position")
      (withMintR (retireR opB 5 false (advancing 0 0 (Constr 0 [bData opA, I 0]) false)) advanceNext)
  , mintCase
      "retire, scheduler advancing: spent start time of another kind"
      (ShapeOnly "a spent scheduler datum, written exactly by the scheduler; its constructor and operator are read")
      (withInput schedulerRef (schedulerOut (Constr 1 [bData opB, B "junk"])) advanceNext)
  , mintCase
      "retire, scheduler advancing: removal reason with a field"
      (ShapeOnly "this port reads only the approach's constructor and the scheduler port only the reason's constructor, so with both ports the transaction is accepted; no script reads the reason's field, and the scheduler checks the reason's constructor against this redeemer's")
      (withRedeemer (Spending schedulerRef) (Constr 0 [I 0, I 3, goNextRemoval (Constr 0 [B "junk"])]) advanceNext)
  ]

-- SlashOperator -----------------------------------------------------------------------------

blockName :: TokenName
blockName = TokenName ("MBLC" <> hash28 0xd4)

slashArgs :: BuiltinByteString -> Data -> Data
slashArgs op reason = Constr 0 [bData op, I 0, toData rootRef, I 0, reason]

-- | SlashOperator { arguments, sync }.
slashR :: BuiltinByteString -> Data -> Data -> Data
slashR op reason sync = Constr 4 [slashArgs op reason, sync]

-- | RemoveFraudulentBlockHeader { yield, operator, header hash, approach, proof, removal }.
removeR :: BuiltinByteString -> Data -> Data
removeR op approach = Constr 3 [I 0, bData op, bData (hash28 0xdd), approach, I 0, Constr 0 [toData (refAt 0x50 0), I 0]]

{- | opB, the root's first node holding the given lovelace, is slashed for a
bad state with the given fee. Inputs: [0] the root, [1] opB's node.
Redeemers: two spends, [2] this policy, [3] the state queue. References: [0]
the hub, [1] the scheduler.
-}
badStateTx :: Integer -> Integer -> Tx
badStateTx lovelace fee =
  emptyTx
    { inputs = [TxInInfo rootRef (rootOut (Just opB)), TxInInfo nodeRef (nodeOutWith opB Nothing 0 lovelace)]
    , referenceInputs = refInputs [hubOut, schedulerOut noActiveOperators]
    , outputs = [rootOut Nothing, walletOut]
    , fee = fee
    , mint = [(activeCs, TokenName (nodeName opB), -1), (stateQueueCs, blockName, -1)]
    , redeemers =
        [ (Spending rootRef, listStateTransition)
        , (Spending nodeRef, listStateTransition)
        , (Minting activeCs, slashR opB (Constr 0 [I 3]) inactive)
        , (Minting stateQueueCs, removeR opB (Constr 0 [I 2]))
        ]
    }

badState :: Tx
badState = badStateTx bondL 500_000_000

withStateQueueR :: Data -> Tx -> Tx
withStateQueueR = withRedeemer (Minting stateQueueCs)

-- | Slashing opB while it holds the shift: the scheduler (input 0) rewinds to no operator.
slashAdvancing :: Tx
slashAdvancing =
  badState
    { inputs = TxInInfo schedulerRef (schedulerOut (activeOperator opB 0)) : badState.inputs
    , outputs = badState.outputs <> [schedulerOut noActiveOperators]
    , redeemers =
        [ (Spending schedulerRef, Constr 0 [I 0, I 2, rewindRemoval (Constr 1 [])])
        , (Spending rootRef, listStateTransition)
        , (Spending nodeRef, listStateTransition)
        , (Minting activeCs, slashR opB (Constr 0 [I 4]) (advancing 0 0 none true))
        , (Minting stateQueueCs, removeR opB (Constr 0 [I 3]))
        ]
    }

slashCases :: [Case]
slashCases =
  [ mintCase "slash, bad state: full bond" Accept badState
  , mintCase "slash, bad state: inactivity tranche" Accept (badStateTx 800_000_000 400_000_000)
  , mintCase "slash, bad state: inactivity tranche and one lovelace" Accept (badStateTx 800_000_001 400_000_001)
  , mintCase "slash, bad state: more than the bond" Accept (badStateTx 1_000_000_000 500_000_000)
  , mintCase "slash, bad state: scheduler rewinds" Accept slashAdvancing
  , mintCase
      "slash, scheduler advancing: scheduler redeemer index names another input's removal"
      Reject
      slashAdvancing
        { inputs = slashAdvancing.inputs <> [TxInInfo fakeRef fakeOut]
        , redeemers =
            [ (Spending schedulerRef, Constr 0 [I 0, I 2, Constr 0 [I 0]])
            , (Spending fakeRef, Constr 0 [I 0, I 2, rewindRemoval (Constr 1 [])])
            , (Spending rootRef, listStateTransition)
            , (Spending nodeRef, listStateTransition)
            , (Minting activeCs, slashR opB (Constr 0 [I 5]) (advancing 0 1 none true))
            , (Minting stateQueueCs, removeR opB (Constr 0 [I 4]))
            ]
        }
  , mintCase "slash, bad state: full bond, fee one less" Reject (badStateTx bondL 499_999_999)
  , mintCase "slash, bad state: full bond, fee one more" Reject (badStateTx bondL 500_000_001)
  , mintCase "slash, bad state: more than the bond, fee is the excess" Reject (badStateTx 1_000_000_000 600_000_000)
  , mintCase "slash, bad state: inactivity tranche, fee one more" Reject (badStateTx 800_000_000 400_000_001)
  , mintCase "slash, bad state: below the inactivity tranche" Reject (badStateTx 799_999_999 399_999_999)
  , mintCase
      "slash: the registered policy mints too"
      Reject
      -- The registered policy sorts before the state queue: its redeemer is 4.
      (withMintR (slashR opB (Constr 0 [I 4]) inactive) (withRedeemer (Minting registeredCs) (I 0) badState {mint = badState.mint <> [(registeredCs, TokenName "x", 1)]}))
  , mintCase
      "slash: the retired policy burns too"
      Reject
      (withMintR (slashR opB (Constr 0 [I 4]) inactive) (withRedeemer (Minting retiredCs) (I 0) badState {mint = badState.mint <> [(retiredCs, TokenName "x", -1)]}))
  , mintCase
      "slash: another policy mints"
      Accept
      (withRedeemer (Minting (cs otherHash)) (I 0) badState {mint = badState.mint <> [(cs otherHash, TokenName "x", 1)]})
  , mintCase "slash: arguments name another operator" Reject (withStateQueueR (removeR opC (Constr 0 [I 2])) (withMintR (slashR opC (Constr 0 [I 3]) inactive) badState))
  , mintCase "slash: hub index names the scheduler" Reject (withMintR (Constr 4 [Constr 0 [bData opB, I 1, toData rootRef, I 0, Constr 0 [I 3]], inactive]) badState)
  , mintCase "slash: anchor loses lovelace" Reject (withOutput 0 (withLovelace 1_999_999 (rootOut Nothing)) badState)
  , mintCase "slash: scheduler shows the operator" Reject (withRefs [hubOut, schedulerOut (activeOperator opB 0)] badState)
  , mintCase "slash: reason of constructor 2" Reject (withMintR (slashR opB (Constr 2 [I 3]) inactive) badState)
  , mintCase "slash, bad state: removal names another operator" Reject (withStateQueueR (removeR opC (Constr 0 [I 2])) badState)
  , mintCase "slash, bad state: removal slashes a retired operator" Reject (withStateQueueR (removeR opB (Constr 1 [I 2])) badState)
  , mintCase "slash, bad state: removal slashes nothing" Reject (withStateQueueR (removeR opB (Constr 3 [])) badState)
  , mintCase "slash, bad state: removal redeemer is a merge" Reject (withStateQueueR (Constr 5 [I 0]) badState)
  , mintCase "slash, bad state: state-queue index names this policy's" Reject (withMintR (slashR opB (Constr 0 [I 2]) inactive) badState)
  , mintCase "slash, bad state: state-queue index -1" Reject (withMintR (slashR opB (Constr 0 [I (-1)]) inactive) badState)
  , mintCase
      "slash, bad state: state-queue index names another policy's"
      Reject
      ( withMintR (slashR opB (Constr 0 [I 4]) inactive) $
          withRedeemer (Minting (cs otherHash)) (removeR opB (Constr 0 [I 2])) badState {mint = badState.mint <> [(cs otherHash, TokenName "x", 1)]}
      )
  , mintCase
      "slash with a third field"
      (ShapeOnly "the scheduler and the removal yields read fields 0 and 1 by position; nothing reads a third")
      (withMintR (Constr 4 [slashArgs opB (Constr 0 [I 3]), inactive, I 0]) badState)
  , mintCase
      "slash: arguments with a sixth field"
      (ShapeOnly "the scheduler and the removal yields read fields 0 and 4 by position; nothing reads a sixth")
      (withMintR (Constr 4 [Constr 0 [bData opB, I 0, toData rootRef, I 0, Constr 0 [I 3], I 0], inactive]) badState)
  , mintCase
      "slash: bad-state reason with a second field"
      (ShapeOnly "the removal yield reads the reason's constructor only")
      (withMintR (slashR opB (Constr 0 [I 3, I 0]) inactive) badState)
  , mintCase
      "slash, bad state: removal redeemer, unread field of another kind"
      (ShapeOnly "this port reads only the constructor, field 1, the operator, and the constructor of field 3, the approach; field 0 has one reader, the state-queue policy, whose decision on its own redeemer is its own")
      (withStateQueueR (Constr 3 [B "junk", bData opB, bData (hash28 0xdd), Constr 0 [I 2], I 0, Constr 0 [toData (refAt 0x50 0), I 0]]) badState)
  ]

-- Lost-defense slash ------------------------------------------------------------------------

receiptRef :: TxOutRef
receiptRef = refAt 0x40 0

caseId, claimant :: BuiltinByteString
caseId = bytes 32 0xca
claimant = hash28 0xee

receiptNameOf :: BuiltinByteString -> BuiltinByteString -> TokenName
receiptNameOf c d = TokenName (Builtins.blake2b_256 (c <> d))

receiptName :: TokenName
receiptName = receiptNameOf caseId opB

receiptDatum :: BuiltinByteString -> BuiltinByteString -> Data -> Data
receiptDatum c d outcome = Constr 0 [bData c, bData d, outcome, bData claimant]

receiptOut :: TokenName -> Data -> TxOut
receiptOut name d = TxOut wallet (value 2_000_000 [(receiptCs, name, 1)]) (inline d) Nothing

challengerWins, neitherClaimValid :: Data
challengerWins = Constr 1 []
neitherClaimValid = Constr 2 []

bountyTo :: Address -> TxOut
bountyTo a = TxOut a (adaValue 400_000_000) NoOutputDatum Nothing

{- | opB is slashed for a lost defense. Inputs: [0] the root, [1] opB's node,
[2] the receipt. Redeemers: two spends, [2] this policy, [3] the receipt
policy. Outputs: [0] the root, [1] the bounty.
-}
lostTx :: Data -> Address -> Tx
lostTx = lostTxOf opB

-- | 'lostTx' for an operator of any key.
lostTxOf :: BuiltinByteString -> Data -> Address -> Tx
lostTxOf op outcome payee =
  emptyTx
    { inputs = [TxInInfo rootRef (rootOut (Just op)), TxInInfo nodeRef (nodeOut op Nothing 0), TxInInfo receiptRef (receiptOut (receiptNameOf caseId op) (receiptDatum caseId op outcome))]
    , referenceInputs = refInputs [hubOut, schedulerOut noActiveOperators]
    , outputs = [rootOut Nothing, bountyTo payee]
    , fee = 500_000_000
    , mint = [(activeCs, TokenName (nodeName op), -1), (receiptCs, receiptNameOf caseId op, -1)]
    , redeemers =
        [ (Spending rootRef, listStateTransition)
        , (Spending nodeRef, listStateTransition)
        , (Minting activeCs, slashR op (Constr 1 [I 2]) inactive)
        , (Minting receiptCs, Constr 0 [])
        ]
    }

lostToClaimant, lostToTreasury :: Tx
lostToClaimant = lostTx challengerWins (keyAddress claimant)
lostToTreasury = withParams (scriptAddress treasuryHash) Nothing (lostTx neitherClaimValid (scriptAddress treasuryHash))

-- | A receipt of another case or defender, its token named for it and burned.
withReceipt :: BuiltinByteString -> BuiltinByteString -> Data -> Tx -> Tx
withReceipt c d outcome tx =
  withInput receiptRef (receiptOut (receiptNameOf c d) (receiptDatum c d outcome)) tx {mint = [(activeCs, TokenName (nodeName opB), -1), (receiptCs, receiptNameOf c d, -1)]}

lostDefenseCases :: [Case]
lostDefenseCases =
  [ mintCase "slash, lost defense: bounty to the claimant" Accept lostToClaimant
  , mintCase "slash, lost defense: neither claim valid, bounty to the treasury" Accept lostToTreasury
  , mintCase "slash, neither claim valid: key treasury" Accept (withParams (keyAddress opC) Nothing (lostTx neitherClaimValid (keyAddress opC)))
  , mintCase "slash, neither claim valid: old treasury" Reject (withParams (keyAddress opC) Nothing (lostTx neitherClaimValid (scriptAddress treasuryHash)))
  , mintCase "slash, neither claim valid: missing parameters" Reject (lostTx neitherClaimValid (scriptAddress treasuryHash))
  , mintCase "slash, lost defense: bounty beside other outputs" Accept lostToClaimant {outputs = [rootOut Nothing, walletOut, bountyTo (keyAddress claimant), walletOut]}
  , mintCase "slash, lost defense: no bounty" Reject lostToClaimant {outputs = [rootOut Nothing, walletOut]}
  , mintCase "slash, lost defense: bounty one lovelace more" Reject (withOutput 1 ((bountyTo (keyAddress claimant)) {txOutValue = adaValue 400_000_001}) lostToClaimant)
  , mintCase "slash, lost defense: bounty one lovelace less" Reject (withOutput 1 ((bountyTo (keyAddress claimant)) {txOutValue = adaValue 399_999_999}) lostToClaimant)
  , mintCase
      "slash, lost defense: bounty holds a token"
      Reject
      (withOutput 1 ((bountyTo (keyAddress claimant)) {txOutValue = value 400_000_000 [(cs otherHash, TokenName "x", 1)]}) lostToClaimant)
  , mintCase "slash, lost defense: bounty with a datum" Reject (withOutput 1 ((bountyTo (keyAddress claimant)) {txOutDatum = inline (I 0)}) lostToClaimant)
  , mintCase "slash, lost defense: bounty with a reference script" Reject (withOutput 1 ((bountyTo (keyAddress claimant)) {txOutReferenceScript = Just (ScriptHash otherHash)}) lostToClaimant)
  , mintCase "slash, lost defense: bounty staked" Reject (withOutput 1 (bountyTo (staked (keyAddress claimant))) lostToClaimant)
  , mintCase "slash, lost defense: two outputs to the claimant" Reject lostToClaimant {outputs = [rootOut Nothing, bountyTo (keyAddress claimant), (bountyTo (keyAddress claimant)) {txOutValue = adaValue 1_000_000}]}
  , mintCase "slash, lost defense: challenger won, bounty to the treasury" Reject (lostTx challengerWins (scriptAddress treasuryHash))
  , mintCase "slash, lost defense: neither claim valid, bounty to the claimant" Reject (withParams (scriptAddress treasuryHash) Nothing (lostTx neitherClaimValid (keyAddress claimant)))
  , mintCase "slash, lost defense: bounty to the claimant's script" Reject (lostTx challengerWins (scriptAddress claimant))
  , mintCase "slash, lost defense: receipt of another defender" Reject (withReceipt caseId opC challengerWins lostToClaimant)
  , mintCase "slash, lost defense: receipt of another case" Accept (withReceipt (bytes 32 0xcb) opB challengerWins lostToClaimant)
  , mintCase
      "slash, lost defense: receipt token of another case"
      Reject
      (withInput receiptRef (receiptOut (receiptNameOf (bytes 32 0xcb) opB) (receiptDatum caseId opB challengerWins)) lostToClaimant {mint = [(activeCs, TokenName (nodeName opB), -1), (receiptCs, receiptNameOf (bytes 32 0xcb) opB, -1)]})
  , -- A 27-byte key keeps the node's token name within 32 bytes; the operator,
    -- the node and the receipt agree, so only the length check refuses.
    mintCase "slash, lost defense: defender of 27 bytes" Reject (lostTxOf (bytes 27 0xc2) challengerWins (keyAddress claimant))
  , mintCase "slash, lost defense: case id of 31 bytes" Reject (withReceipt (bytes 31 0xca) opB challengerWins lostToClaimant)
  , mintCase "slash, lost defense: receipt not burned" Reject lostToClaimant {mint = [(activeCs, TokenName (nodeName opB), -1)], redeemers = take 3 lostToClaimant.redeemers}
  , mintCase
      "slash, lost defense: receipt under another policy"
      Reject
      ( withInput receiptRef ((receiptOut receiptName (receiptDatum caseId opB challengerWins)) {txOutValue = value 2_000_000 [(cs otherHash, receiptName, 1)]}) $
          withRedeemer (Minting (cs otherHash)) (Constr 0 []) lostToClaimant {mint = [(activeCs, TokenName (nodeName opB), -1), (cs otherHash, receiptName, -1)], redeemers = take 3 lostToClaimant.redeemers}
      )
  , mintCase "slash, lost defense: receipt index names the node" Reject (withMintR (slashR opB (Constr 1 [I 1]) inactive) lostToClaimant)
  , mintCase "slash, lost defense: receipt index -1" Reject (withMintR (slashR opB (Constr 1 [I (-1)]) inactive) lostToClaimant)
  , mintCase "slash, lost defense: fee one less" Reject lostToClaimant {fee = 499_999_999}
  , mintCase
      "slash, lost defense: receipt datum with a fifth field"
      (ShapeOnly "a spent receipt under its token, written by the thread close that minted it; read by position")
      (withInput receiptRef (receiptOut receiptName (Constr 0 [bData caseId, bData opB, challengerWins, bData claimant, I 0])) lostToClaimant)
  , mintCase
      "slash, lost defense: NeitherClaimValid with a field, bounty to the claimant"
      (ShapeOnly "a spent receipt under its token, written by the thread close that minted it with a fieldless outcome")
      (withInput receiptRef (receiptOut receiptName (receiptDatum caseId opB (Constr 2 [I 0]))) (lostTx neitherClaimValid (keyAddress claimant)))
  , mintCase
      "slash, lost defense: treasury bounty, claimant of another kind"
      (ShapeOnly "a spent receipt under its token, written by the thread close; the claimant is not read when the treasury is paid")
      (withInput receiptRef (receiptOut receiptName (Constr 0 [bData caseId, bData opB, neitherClaimValid, I 0])) lostToTreasury)
  ]
