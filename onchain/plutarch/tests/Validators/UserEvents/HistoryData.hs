-- | Cases for @user_events/history_data.retention@.
module Validators.UserEvents.HistoryData (tests) where

import PlutusLedgerApi.V3
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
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

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "history data retention"
    [ differentialPort ledger "user_events/history_data.retention.spend" spendCases
    , differentialPort ledger "user_events/history_data.retention.else" elseCases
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

withHubDatum :: Data -> Reclaim
withHubDatum d = reclaim {tx = (reclaim.tx) {referenceInputs = [TxInInfo (refAt 0x03 0) (hubOut d), TxInInfo witnessRef reclaim.witness]}}

onConstr :: (Integer -> [Data] -> Data) -> Data -> Data
onConstr f (Constr t fs) = f t fs
onConstr _ d = error ("expected Constr, got " <> show d)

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
  , spendCase
      "a witness at a staked list address"
      (ProvenRedundant "S8: every UTxO holding a history list token sits at the unstaked list address with no reference script")
      (withWitness ((node DepositList Nothing Nothing rootContent) {txOutAddress = Address (ScriptCredential (ScriptHash (listPolicy DepositList))) (Just (StakingHash (PubKeyCredential (PubKeyHash ownerHash))))}))
  , spendCase
      "a witness with a reference script"
      (ProvenRedundant "S8: every UTxO holding a history list token sits at the unstaked list address with no reference script")
      (withWitness ((node DepositList Nothing Nothing rootContent) {txOutReferenceScript = Just (ScriptHash ownerScript)}))
  , spendCase "a witness without an inline datum" Reject (withWitness ((node DepositList Nothing Nothing rootContent) {txOutDatum = NoOutputDatum}))
  , spendCase "a witness NFT of another name" Reject (withWitness ((node DepositList (Just before) Nothing orderContent) {txOutValue = value 3_000_000 [(CurrencySymbol (listPolicy DepositList), TokenName after, 1)]}))
  , spendCase "a witness NFT twice" Reject (withWitness ((node DepositList Nothing Nothing rootContent) {txOutValue = value 3_000_000 [(CurrencySymbol (listPolicy DepositList), TokenName "", 2)]}))
  , spendCase "a witness with a second list token" Reject (withWitness ((node DepositList Nothing Nothing rootContent) {txOutValue = value 3_000_000 [(CurrencySymbol (listPolicy DepositList), TokenName "", 1), (CurrencySymbol (listPolicy DepositList), TokenName before, 1)]}))
  , spendCase "a witness without the NFT" Reject (withWitness ((node DepositList Nothing Nothing rootContent) {txOutValue = adaValue 3_000_000}))
  , spendCase
      "a root with filler content"
      (ProvenRedundant "S8: every history list root carries RootContent")
      (withWitness (node DepositList Nothing Nothing fillerContent))
  , spendCase
      "a root content with a field"
      (ProvenRedundant "S8: every history list root carries exact RootContent (Constr 0 [])")
      (withWitness (node DepositList Nothing Nothing (Constr 0 [I 0])))
  , spendCase
      "a node with root content"
      (ProvenRedundant "S8: every Key node in a history list carries Filler or Order content")
      (withWitness (node DepositList (Just before) Nothing rootContent))
  , spendCase
      "a node key of 31 bytes"
      (ProvenRedundant "S8: every Key node in a history list has a 32-byte key")
      (withWitness (node DepositList (Just (bytes 31 0x40)) Nothing orderContent))
  , spendCase "a reclaimed key of 31 bytes" Reject reclaim {datum = Just (Constr 0 [bData (bytes 31 0x80), I 0, keyOwner])}
  , spendCase
      "a filler at a reclaimed key of 31 bytes"
      (ProvenRedundant "S8: every Key node in a history list has a 32-byte key")
      reclaim {datum = Just (Constr 0 [bData (bytes 31 0x80), I 0, keyOwner]), witness = node DepositList (Just (bytes 31 0x80)) Nothing fillerContent}
  , spendCase
      "a successor of 31 bytes"
      (ProvenRedundant "S8: every Some successor in a history list has a 32-byte key")
      (withWitness (node DepositList (Just before) (Just (bytes 31 0xc0)) orderContent))
  , spendCase
      "a root successor of 31 bytes"
      (ProvenRedundant "S8: every Some successor in a history list has a 32-byte key")
      (withWitness (node DepositList Nothing (Just (bytes 31 0xc0)) rootContent))
  , spendCase "a successor not after its node" Reject (withWitness (node DepositList (Just before) (Just (bytes 32 0x20)) orderContent))
  , spendCase
      "a negative protection"
      (ProvenRedundant "S8: every history list node has 0 <= protected_until <= max_protection_time")
      (withWitness (withDatum (at [2] (const (I (-1)))) (node DepositList Nothing Nothing rootContent)))
  , spendCase "protection at the largest time" Accept (withWitness (withDatum (at [2] (const (I 9_223_372_036_854_775_807))) (node DepositList Nothing Nothing rootContent)))
  , spendCase
      "protection past the largest time"
      (ProvenRedundant "S8: every history list node has 0 <= protected_until <= max_protection_time")
      (withWitness (withDatum (at [2] (const (I 9_223_372_036_854_775_808))) (node DepositList Nothing Nothing rootContent)))
  , spendCase "a position of a third kind" Reject (withWitness (withDatum (at [0] (const (Constr 2 []))) (node DepositList Nothing Nothing rootContent)))
  , spendCase "a successor of a third kind" Reject (withWitness (withDatum (at [1] (const (Constr 2 []))) (node DepositList Nothing Nothing rootContent)))
  , spendCase "absence index on the hub" Reject reclaim {redeemer = Constr 0 [I 0, I 0]}
  , spendCase "negative absence index" Reject reclaim {redeemer = Constr 0 [I (-1), I 0]}
  , spendCase "absence index past the references" Reject reclaim {redeemer = Constr 0 [I 2, I 0]}
  , spendCase "hub index on the witness" Reject reclaim {redeemer = Constr 0 [I 1, I 1]}
  , spendCase "hub without its token" Reject reclaim {tx = (reclaim.tx) {referenceInputs = [TxInInfo (refAt 0x03 0) ((hubOut hubDatum) {txOutValue = value 2_000_000 [(CurrencySymbol hubHash, TokenName "MIDGARD", 1)]}), TxInInfo witnessRef reclaim.witness]}}
  , spendCase "hub at a key address" Reject reclaim {tx = (reclaim.tx) {referenceInputs = [TxInInfo (refAt 0x03 0) ((hubOut hubDatum) {txOutAddress = keyAddress hubHash}), TxInInfo witnessRef reclaim.witness]}}
  , spendCase
      "a hub datum cut short of field 17"
      (ShapeOnly "S8: the hub oracle UTxO is authenticated by its token and under S8 the validator reads only the list policies (fields 7 and 8) by position; fields 17 and 18 are no longer read")
      (withHubDatum (onConstr (\t fs -> Constr t (take 17 fs)) hubDatum))
  , spendCase
      "a hub datum of 20 fields"
      (ShapeOnly "the hub oracle UTxO is authenticated by its token and the validator reads fields 7 and 8 by position and checks what they name; the fields it lacks are read by nothing")
      (withHubDatum (onConstr (\t fs -> Constr t (take 20 fs)) hubDatum))
  , Case
      { name = "no datum"
      , params = [bData hubHash, kindData DepositList]
      , scriptContext = spendingContext (complete noDatum) retainedRef
      , expect = Reject
      }
  , -- Shape alone.
    spendCase
      "a redeemer with a third field"
      (ShapeOnly "the validator reads the redeemer's two indices and checks what each names; a third field is read by nothing and decides nothing")
      reclaim {redeemer = Constr 0 [I 1, I 0, I 9]}
  , spendCase
      "a redeemer under constructor 1"
      (ShapeOnly "the validator reads the redeemer's two indices by position and checks what each names; the constructor decides nothing")
      reclaim {redeemer = Constr 1 [I 1, I 0]}
  , spendCase
      "a hub datum with a 25th field"
      (ShapeOnly "the hub oracle UTxO is authenticated by its token, and the validator reads the list policies and addresses, fields 7, 8, 17 and 18, by position; a trailing field is read by nothing")
      (withHubDatum (onConstr (\t fs -> Constr t (fs <> [I 0])) hubDatum))
  , spendCase
      "a hub datum whose field 10 is not an address"
      (ShapeOnly "the hub oracle UTxO is authenticated by its token, and the validator reads fields 7, 8, 17 and 18 by position; field 10 is read by nothing")
      (withHubDatum (at [10] (const (I 0)) hubDatum))
  , spendCase
      "a witness link with a fifth field"
      (ShapeOnly "the witness is authenticated by the list's address and NFT, and its four link fields are read by position and checked; a fifth is read by nothing")
      (withWitness (withDatum (onConstr (\t fs -> Constr t (fs <> [I 0]))) (node DepositList Nothing Nothing rootContent)))
  , spendCase
      "a witness successor with a second field"
      (ShapeOnly "the successor's constructor and key are read and checked; the extra field is read by nothing")
      (withWitness (withDatum (at [1] (const (Constr 0 [bData after, I 0]))) (node DepositList (Just before) (Just after) orderContent)))
  , spendCase
      "a filler at the key without its refund key"
      (ShapeOnly "only the content's constructor is read, a filler's at the key; the refund key is not used by this validator, which writes nothing")
      (withWitness (node DepositList (Just target) (Just after) (Constr 1 [])))
  , spendCase
      "an order before the key without its facts"
      (ShapeOnly "only the content's constructor is read, not a root's; the gap after the node proves the absence, and nothing of the content is used")
      (withWitness (node DepositList (Just before) (Just after) (Constr 2 [])))
  , spendCase
      "a script owner credential with a second field"
      (ShapeOnly "the spent datum is read by position: the credential's constructor and hash are read, and that script's zero withdrawal is required; the extra field is read by nothing")
      (byScript 0) {owner = Constr 1 [bData ownerScript, I 0]}
  , Case
      { name = "a witness spent as well as referenced"
      , params = [bData hubHash, kindData DepositList]
      , scriptContext = alsoSpent
      , expect = ProvenRedundant "L2: no reference input is also a spent input"
      }
  ]
  where
    noDatum =
      let t = reclaimTx reclaim
       in t {inputs = [if txInInfoOutRef i == retainedRef then i {txInInfoResolved = (txInInfoResolved i) {txOutDatum = NoOutputDatum}} else i | i <- t.inputs]}
    -- L2 makes this context impossible and Testing.Tx refuses it, so the
    -- witness is added to the spent inputs by hand.
    alsoSpent =
      let ctx = spendingContext (reclaimTx reclaim) retainedRef
          info = scriptContextTxInfo ctx
       in ctx {scriptContextTxInfo = info {txInfoInputs = TxInInfo witnessRef reclaim.witness : txInfoInputs info}}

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
