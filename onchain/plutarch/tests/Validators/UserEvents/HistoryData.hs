-- | Cases for @user_events/history_data.retention@.
module Validators.UserEvents.HistoryData (tests) where

import PlutusLedgerApi.V3
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), differentialPort)
import Testing.Tx
import Validators.UserEvents.HistoryRetirement (
  ListKind (..),
  at,
  bData,
  bytes,
  complete,
  hash28,
  hubDatum,
  hubHash,
  hubIn,
  hubOut,
  inline,
  keyAddress,
  kindData,
  linkData,
  listAddress,
  listPolicy,
  ownerHash,
  refAt,
  scriptAddress,
 )

tests :: TestTree
tests =
  testGroup
    "history data retention"
    [ differentialPort "user_events/history_data.retention.spend" spendCases
    , differentialPort "user_events/history_data.retention.else" elseCases
    ]

-- Fixtures ---------------------------------------------------------------------

-- | The reclaimed key, a node before it and one after it.
target, before, after :: BuiltinByteString
target = bytes 32 0x80
before = bytes 32 0x40
after = bytes 32 0xc0

ownerScript :: BuiltinByteString
ownerScript = hash28 0x68

keyOwner, scriptOwner :: Data
keyOwner = toData (PubKeyCredential (PubKeyHash ownerHash))
scriptOwner = toData (ScriptCredential (ScriptHash ownerScript))

retainedRef, witnessRef :: TxOutRef
retainedRef = refAt 0xe0 0
witnessRef = refAt 0x10 0

rootContent, orderContent :: Data
rootContent = Constr 0 []
orderContent = Constr 2 [Constr 0 [I 1]]

fillerContent :: Data
fillerContent = Constr 1 [bData ownerHash]

-- | A list node of the kind, holding the NFT of its position.
node :: ListKind -> Maybe BuiltinByteString -> Maybe BuiltinByteString -> Data -> TxOut
node kind position next content =
  TxOut
    (listAddress kind)
    (value 3_000_000 [(CurrencySymbol (listPolicy kind), TokenName (maybe "" id position), 1)])
    (inline (linkData position next 200 content))
    Nothing

data Reclaim = Reclaim
  { kind :: ListKind
  , witness :: TxOut
  , owner :: Data
  , tx :: Tx
  , redeemer :: Data
  , datum :: Maybe Data
  }

-- | A retained datum for the target, reclaimed by its key owner against an empty list.
reclaim :: Reclaim
reclaim =
  Reclaim
    { kind = DepositList
    , witness = node DepositList Nothing Nothing rootContent
    , owner = keyOwner
    , tx = emptyTx {signatories = [PubKeyHash ownerHash], validRange = always}
    , redeemer = Constr 0 [I 1, I 0]
    , datum = Nothing
    }

eventData :: Reclaim -> Data
eventData r = Constr 0 [bData target, Constr 0 [I 7], r.owner]

reclaimTx :: Reclaim -> Tx
reclaimTx r =
  complete
    (r.tx)
      { inputs = TxInInfo retainedRef (TxOut (scriptAddress (hash28 0x22)) (adaValue 2_000_000) (maybe (inline (eventData r)) inline r.datum) Nothing) : r.tx.inputs
      , referenceInputs = if null r.tx.referenceInputs then [hubIn, TxInInfo witnessRef r.witness] else r.tx.referenceInputs
      , redeemers = (Spending retainedRef, r.redeemer) : r.tx.redeemers
      }

spendCase :: String -> Expect -> Reclaim -> Case
spendCase label verdict r =
  Case
    { name = label
    , params = [bData hubHash, kindData r.kind]
    , scriptContext = spendingContext (reclaimTx r) retainedRef
    , expect = verdict
    }

byScript :: Integer -> Reclaim
byScript amount = reclaim {owner = scriptOwner, tx = emptyTx {withdrawals = [(ScriptCredential (ScriptHash ownerScript), amount)]}}

withWitness :: TxOut -> Reclaim
withWitness w = reclaim {witness = w}

withDatum :: (Data -> Data) -> TxOut -> TxOut
withDatum f out = case txOutDatum out of
  OutputDatum (Datum d) -> out {txOutDatum = inline (f (Builtins.builtinDataToData d))}
  _ -> error "withDatum: no inline datum"

-- Cases --------------------------------------------------------------------------

spendCases :: [Case]
spendCases =
  [ spendCase "key owner, empty list" Accept reclaim
  , spendCase "script owner, an order before the key" Accept (byScript 0) {witness = node DepositList (Just before) (Just after) orderContent}
  , spendCase "a filler at the key" Accept (withWitness (node DepositList (Just target) (Just after) fillerContent))
  , spendCase "the last node before the key" Accept (withWitness (node DepositList (Just before) Nothing orderContent))
  , spendCase "a root whose successor follows the key" Accept (withWitness (node DepositList Nothing (Just after) rootContent))
  , spendCase "withdrawal list" Accept reclaim {kind = WithdrawalList, witness = node WithdrawalList (Just before) (Just after) fillerContent}
  , spendCase "an order at the key" Reject (withWitness (node DepositList (Just target) (Just after) orderContent))
  , spendCase "a root whose successor is the key" Reject (withWitness (node DepositList Nothing (Just target) rootContent))
  , spendCase "a node whose successor is the key" Reject (withWitness (node DepositList (Just before) (Just target) orderContent))
  , spendCase "a filler after the key" Reject (withWitness (node DepositList (Just after) Nothing fillerContent))
  , spendCase "an order after the key" Reject (withWitness (node DepositList (Just after) Nothing orderContent))
  , spendCase "the owner not signing" Reject reclaim {tx = emptyTx}
  , spendCase "another key signing" Reject reclaim {tx = emptyTx {signatories = [PubKeyHash (hash28 0x67)]}}
  , spendCase "script owner withdrawing rewards" Reject (byScript 1)
  , spendCase "script owner not withdrawing" Reject reclaim {owner = scriptOwner}
  , spendCase "an owner credential of a third kind" Reject reclaim {owner = Constr 2 [bData ownerHash]}
  , spendCase "a witness of the other kind's list" Reject (withWitness (node WithdrawalList Nothing Nothing rootContent))
  , spendCase "a witness without an inline datum" Reject (withWitness ((node DepositList Nothing Nothing rootContent) {txOutDatum = NoOutputDatum}))
  , spendCase "a witness NFT of another name" Reject (withWitness ((node DepositList (Just before) Nothing orderContent) {txOutValue = value 3_000_000 [(CurrencySymbol (listPolicy DepositList), TokenName after, 1)]}))
  , spendCase "a witness NFT twice" Reject (withWitness ((node DepositList Nothing Nothing rootContent) {txOutValue = value 3_000_000 [(CurrencySymbol (listPolicy DepositList), TokenName "", 2)]}))
  , spendCase "a witness with a second list token" Reject (withWitness ((node DepositList Nothing Nothing rootContent) {txOutValue = value 3_000_000 [(CurrencySymbol (listPolicy DepositList), TokenName "", 1), (CurrencySymbol (listPolicy DepositList), TokenName before, 1)]}))
  , spendCase "a witness without the NFT" Reject (withWitness ((node DepositList Nothing Nothing rootContent) {txOutValue = adaValue 3_000_000}))
  , spendCase "a reclaimed key of 31 bytes" Reject reclaim {datum = Just (Constr 0 [bData (bytes 31 0x80), I 0, keyOwner])}
  , spendCase "a successor not after its node" Reject (withWitness (node DepositList (Just before) (Just (bytes 32 0x20)) orderContent))
  , spendCase "protection at the largest time" Accept (withWitness (withDatum (at [2] (const (I 9_223_372_036_854_775_807))) (node DepositList Nothing Nothing rootContent)))
  , spendCase "a position of a third kind" Reject (withWitness (withDatum (at [0] (const (Constr 2 []))) (node DepositList Nothing Nothing rootContent)))
  , spendCase "a successor of a third kind" Reject (withWitness (withDatum (at [1] (const (Constr 2 []))) (node DepositList Nothing Nothing rootContent)))
  , spendCase "absence index on the hub" Reject reclaim {redeemer = Constr 0 [I 0, I 0]}
  , spendCase "negative absence index" Reject reclaim {redeemer = Constr 0 [I (-1), I 0]}
  , spendCase "absence index past the references" Reject reclaim {redeemer = Constr 0 [I 2, I 0]}
  , spendCase "hub index on the witness" Reject reclaim {redeemer = Constr 0 [I 1, I 1]}
  , spendCase "hub without its token" Reject reclaim {tx = (reclaim.tx) {referenceInputs = [TxInInfo (refAt 0x03 0) ((hubOut hubDatum) {txOutValue = value 2_000_000 [(CurrencySymbol hubHash, TokenName "MIDGARD", 1)]}), TxInInfo witnessRef reclaim.witness]}}
  , spendCase "hub at a key address" Reject reclaim {tx = (reclaim.tx) {referenceInputs = [TxInInfo (refAt 0x03 0) ((hubOut hubDatum) {txOutAddress = keyAddress hubHash}), TxInInfo witnessRef reclaim.witness]}}
  , Case
      { name = "no datum"
      , params = [bData hubHash, kindData DepositList]
      , scriptContext = spendingContext (complete noDatum) retainedRef
      , expect = Reject
      }
  ]
  where
    noDatum =
      let t = reclaimTx reclaim
       in t {inputs = [if txInInfoOutRef i == retainedRef then i {txInInfoResolved = (txInInfoResolved i) {txOutDatum = NoOutputDatum}} else i | i <- t.inputs]}
    -- L2 makes this context impossible and Testing.Tx refuses it, so the
    -- witness is added to the spent inputs by hand.

-- | Purposes other than spend.
elseCases :: [Case]
elseCases =
  [ Case
      { name = "minting"
      , params = [bData hubHash, kindData DepositList]
      , scriptContext = mintingContext (complete t {mint = [(cs, TokenName "x", 1)], redeemers = [(Minting cs, r)]}) cs
      , expect = Reject
      }
  , Case
      { name = "rewarding"
      , params = [bData hubHash, kindData DepositList]
      , scriptContext = rewardingContext (complete t {withdrawals = [(ScriptCredential (ScriptHash (hash28 0x22)), 0)], redeemers = [(Rewarding (ScriptCredential (ScriptHash (hash28 0x22))), r)]}) (ScriptCredential (ScriptHash (hash28 0x22)))
      , expect = Reject
      }
  ]
  where
    t = (reclaimTx reclaim) {redeemers = []}
    r = Constr 0 [I 1, I 0]
    cs = CurrencySymbol (hash28 0x22)
