module Validators.OperatorDirectory.RegisteredOperators (
  tests,

  -- * Fixtures shared with the retired-operators cases
  bytes,
  hash28,
  bData,
  be,
  bool,
  range,
  inline,
  refAt,
  scriptAddress,
  keyAddress,
  stakedAt,
  hubHash,
  regHash,
  activeHash,
  retHash,
  sqHash,
  otherHash,
  hubCs,
  regCs,
  activeCs,
  retCs,
  sqCs,
  otherCs,
  opLow,
  opA,
  opB,
  opC,
  claimant,
  hubName,
  lockName,
  hubMint,
  hubDatumWith,
  hubDatum,
  hubOut,
  hubRef,
  walletIn,
  walletOut,
  wallet,
  link,
  rootDatum,
  nodeDatum,
  elementOut,
  activeAddr,
  activeRoot,
  activeNode,
  activeRootOut,
  activeNodeOut,
  retAddr,
  retRoot,
  retNode,
  retRootOut,
  retNodeOut,
  regAddr,
  regRootOut,
  regNodeOut,
  bountyOut,
  inputIndex,
  refIndex,
  redeemerIndex,
  tie,
  listSpends,
  withReferenceScript,
) where

import Data.ByteString qualified as BS
import Data.List (elemIndex, nub, sort)
import Data.Maybe (fromMaybe)
import Data.Word (Word8)
import Midgard.Env (Env (..), preprodTesting)
import Midgard.Scripts (compiled)
import Midgard.Validators.OperatorDirectory.RegisteredOperators (registeredOperatorsMint)
import Plutarch.Evaluate (applyArguments, evalScript')
import Plutarch.Script (Script (Script))
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx
import UntypedPlutusCore qualified as UPLC

-- Names and addresses ------------------------------------------------------------

bytes :: Int -> Word8 -> BuiltinByteString
bytes n w = toBuiltin (BS.replicate n w)

hash28 :: Word8 -> BuiltinByteString
hash28 = bytes 28

bData :: BuiltinByteString -> Data
bData = B . fromBuiltin

-- | The minimal big-endian bytes of a non-negative integer (@integer_to_bytearray(True, 0, n)@).
be :: Integer -> BuiltinByteString
be n = toBuiltin (BS.pack (go n []))
  where
    go 0 acc = acc
    go m acc = go (m `div` 256) (fromIntegral (m `mod` 256) : acc)

bool :: Bool -> Data
bool b = Constr (if b then 1 else 0) []

range :: Integer -> Integer -> POSIXTimeRange
range a b = Interval (LowerBound (Finite (POSIXTime a)) True) (UpperBound (Finite (POSIXTime b)) False)

inline :: Data -> OutputDatum
inline d = OutputDatum (Datum (dataToBuiltinData d))

refAt :: Word8 -> Integer -> TxOutRef
refAt w = TxOutRef (TxId (bytes 32 w))

scriptAddress :: BuiltinByteString -> Address
scriptAddress h = Address (ScriptCredential (ScriptHash h)) Nothing

keyAddress :: BuiltinByteString -> Address
keyAddress k = Address (PubKeyCredential (PubKeyHash k)) Nothing

-- | The address with a key stake credential added.
stakedAt :: Address -> Address
stakedAt (Address c _) = Address c (Just (StakingHash (PubKeyCredential (PubKeyHash (hash28 0x99)))))

hubHash, regHash, regSpendHash, activeHash, activeSpendHash, retHash, retSpendHash, sqHash, otherHash :: BuiltinByteString
hubHash = hash28 0x11
sqHash = hash28 0x22
regHash = hash28 0x33
regSpendHash = hash28 0x35
activeHash = hash28 0x44
activeSpendHash = hash28 0x45
retHash = hash28 0x55
retSpendHash = hash28 0x56
otherHash = hash28 0x77

hubCs, regCs, activeCs, retCs, sqCs, otherCs :: CurrencySymbol
hubCs = CurrencySymbol hubHash
regCs = CurrencySymbol regHash
activeCs = CurrencySymbol activeHash
retCs = CurrencySymbol retHash
sqCs = CurrencySymbol sqHash
otherCs = CurrencySymbol otherHash

-- | Operator keys in ascending order.
opLow, opA, opB, opC, claimant :: BuiltinByteString
opLow = hash28 0x05
opA = hash28 0xa1
opB = hash28 0xb2
opC = hash28 0xc3
claimant = hash28 0xd4

hubName, lockName, regRoot :: TokenName
hubName = TokenName "MIDGARD_HUB_ORACLE"
lockName = TokenName "MIDGARD_CORRECTION_LOCK"
regRoot = TokenName "MIDGARD_REGISTERED_OPERATORS"

regNode :: BuiltinByteString -> TokenName
regNode k = TokenName ("MREG" <> k)

hubMint :: Integer -> [(CurrencySymbol, TokenName, Integer)]
hubMint q = [(hubCs, hubName, q), (hubCs, lockName, q)]

wallet :: Address
wallet = keyAddress (hash28 0xee)

walletIn :: TxOutRef -> TxInInfo
walletIn ref = TxInInfo ref (TxOut wallet (adaValue 5_000_000) NoOutputDatum Nothing)

walletOut :: TxOut
walletOut = TxOut wallet (adaValue 3_000_000) NoOutputDatum Nothing

withReferenceScript :: TxOut -> TxOut
withReferenceScript o = o {txOutReferenceScript = Just (ScriptHash otherHash)}

-- Hub oracle ---------------------------------------------------------------------

-- | The 24 fields of a hub datum naming the given active policy and state queue.
hubFieldsWith :: BuiltinByteString -> BuiltinByteString -> [Data]
hubFieldsWith active sq =
  [bData regHash, bData active, bData retHash, bData otherHash, bData sq]
    <> replicate 5 (bData otherHash)
    <> replicate 11 (toData (scriptAddress otherHash))
    <> [bData otherHash, bData otherHash, toData (scriptAddress otherHash)]

hubDatumWith :: BuiltinByteString -> BuiltinByteString -> Data
hubDatumWith active sq = Constr 0 (hubFieldsWith active sq)

hubDatum :: Data
hubDatum = hubDatumWith activeHash sqHash

hubOut :: TxOut
hubOut = TxOut (scriptAddress hubHash) (value 2_000_000 [(hubCs, hubName, 1)]) (inline hubDatum) Nothing

hubRef :: TxOutRef
hubRef = refAt 0x01 0

-- Elements -----------------------------------------------------------------------

link :: Maybe BuiltinByteString -> Data
link = maybe (Constr 1 []) (\k -> Constr 0 [bData k])

rootDatum :: Maybe BuiltinByteString -> Data
rootDatum l = Constr 0 [Constr 0 [B ""], link l]

nodeDatum :: Data -> Maybe BuiltinByteString -> Data
nodeDatum payload l = Constr 0 [Constr 1 [payload], link l]

elementOut :: Address -> CurrencySymbol -> Integer -> TokenName -> Data -> TxOut
elementOut address cs lovelace name datum = TxOut address (value lovelace [(cs, name, 1)]) (inline datum) Nothing

activeAddr, retAddr, regAddr :: Address
activeAddr = scriptAddress activeSpendHash
retAddr = scriptAddress retSpendHash
regAddr = scriptAddress regSpendHash

activeRoot, retRoot :: TokenName
activeRoot = TokenName "MIDGARD_ACTIVE_OPERATORS"
retRoot = TokenName "MIDGARD_RETIRED_OPERATORS"

activeNode, retNode :: BuiltinByteString -> TokenName
activeNode op = TokenName ("MACT" <> op)
retNode op = TokenName ("MRET" <> op)

activeRootOut :: Maybe BuiltinByteString -> TxOut
activeRootOut l = elementOut activeAddr activeCs 2_000_000 activeRoot (rootDatum l)

activeNodeOut :: BuiltinByteString -> Maybe BuiltinByteString -> TxOut
activeNodeOut op l = elementOut activeAddr activeCs 900_000_000 (activeNode op) (nodeDatum (Constr 0 [I 0]) l)

retRootOut :: Maybe BuiltinByteString -> TxOut
retRootOut l = elementOut retAddr retCs 2_000_000 retRoot (rootDatum l)

retNodeOut :: BuiltinByteString -> Maybe BuiltinByteString -> Integer -> Integer -> TxOut
retNodeOut op l lovelace unlock = elementOut retAddr retCs lovelace (retNode op) (nodeDatum (Constr 0 [I unlock]) l)

regRootOut :: Maybe BuiltinByteString -> TxOut
regRootOut l = elementOut regAddr regCs 2_000_000 regRoot (rootDatum l)

regData :: BuiltinByteString -> Data
regData op = Constr 0 [bData op]

regNodeOut :: BuiltinByteString -> BuiltinByteString -> Maybe BuiltinByteString -> TxOut
regNodeOut k op l = elementOut regAddr regCs 900_000_000 (regNode k) (nodeDatum (regData op) l)

regNodeAt :: Address -> Integer -> BuiltinByteString -> Data -> TxOut
regNodeAt address lovelace k = elementOut address regCs lovelace (regNode k)

bountyOut :: BuiltinByteString -> Integer -> TxOut
bountyOut k lovelace = TxOut (keyAddress k) (adaValue lovelace) NoOutputDatum Nothing

-- Indices --------------------------------------------------------------------------

{- | The index of a redeemer in the ledger's order (spend, mint, reward; see
'Testing.Tx'). Only the purposes are read, so a redeemer may name its own
index.
-}
redeemerIndex :: Tx -> ScriptPurpose -> Integer
redeemerIndex tx p =
  fromIntegral . fromMaybe (error "no such redeemer") $ elemIndex (key p) (sort (key . fst <$> tx.redeemers))
  where
    key :: ScriptPurpose -> (Int, Int)
    key = \case
      Spending r -> (0, position r (sort (txInInfoOutRef <$> tx.inputs)))
      Minting cs -> (1, position cs (sort (nub [c | (c, _, _) <- tx.mint])))
      Rewarding c -> (3, position (credentialKey c) (sort [credentialKey cred | (cred, _) <- tx.withdrawals]))
      _ -> error "unmodelled purpose"
    credentialKey :: Credential -> (Int, BuiltinByteString)
    credentialKey = \case
      ScriptCredential (ScriptHash h) -> (0, h)
      PubKeyCredential (PubKeyHash h) -> (1, h)
    position :: Eq a => a -> [a] -> Int
    position x xs = fromMaybe (error "not in the transaction") (elemIndex x xs)

inputIndex :: Tx -> TxOutRef -> Integer
inputIndex tx ref = fromIntegral . fromMaybe (error "no such input") $ elemIndex ref (sort (txInInfoOutRef <$> tx.inputs))

refIndex :: Tx -> TxOutRef -> Integer
refIndex tx ref = fromIntegral . fromMaybe (error "no such reference input") $ elemIndex ref (sort (txInInfoOutRef <$> tx.referenceInputs))

-- | Sets the redeemers from the finished transaction, so they can name indices in it.
tie :: (Tx -> [(ScriptPurpose, Data)]) -> Tx -> Tx
tie f tx = let t = tx {redeemers = f t} in t

-- | A spend redeemer for every input at a directory address.
listSpends :: Tx -> [(ScriptPurpose, Data)]
listSpends t =
  [ (Spending (txInInfoOutRef i), Constr 0 [])
  | i <- t.inputs
  , txOutAddress (txInInfoResolved i) `elem` [regAddr, activeAddr, retAddr, stakedAt regAddr]
  ]

-- Cases ------------------------------------------------------------------------------

spendParams, mintParams :: [Data]
spendParams = [bData regHash]
mintParams = [bData retHash, bData hubHash]

rootRef, nodeRef, walletRef, laterRef, activeElRef, retElRef, proofRef :: TxOutRef
activeElRef = refAt 0x02 0
retElRef = refAt 0x03 0
proofRef = refAt 0x04 0
walletRef = refAt 0x20 0
rootRef = refAt 0x60 0
nodeRef = refAt 0x70 1
laterRef = refAt 0xf0 0

mintCase :: String -> Expect -> Tx -> Case
mintCase label verdict tx =
  Case {name = label, params = mintParams, scriptContext = mintingContext tx regCs, expect = verdict}

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "registered_operators"
    [ differentialPort ledger "operator_directory/registered_operators.spend.spend" spendCases
    , differentialPort ledger "operator_directory/registered_operators.spend.else" spendElseCases
    , differentialPort ledger "operator_directory/registered_operators.mint.mint" mintCases
    , differentialPort ledger "operator_directory/registered_operators.mint.else" mintElseCases
    , allowListTests
    ]

-- Spend -----------------------------------------------------------------------------

spendCase :: String -> Expect -> TxOutRef -> Tx -> Case
spendCase label verdict ref tx =
  Case {name = label, params = spendParams, scriptContext = spendingContext tx ref, expect = verdict}

spendCases :: [Case]
spendCases =
  [ spendCase "a registered-list token is minted" Accept rootRef registerTx
  , spendCase "a registered-list token is burned among other policies" Accept nodeRef activateTx
  , spendCase
      "the redeemer and datum are not read"
      Accept
      rootRef
      registerTx {redeemers = [(r, if r == Spending rootRef then I 5 else d) | (r, d) <- registerTx.redeemers]}
  , spendCase
      "no registered-list token in the mint"
      Reject
      rootRef
      registerTx {mint = [(otherCs, TokenName "x", 1)], redeemers = [(Spending rootRef, Constr 0 []), (Minting otherCs, Constr 0 [])]}
  , spendCase
      "only another directory's token in the mint"
      Reject
      rootRef
      registerTx {mint = [(activeCs, activeNode opA, 1)], redeemers = [(Spending rootRef, Constr 0 []), (Minting activeCs, Constr 0 [])]}
  ]

spendElseCases :: [Case]
spendElseCases =
  [ Case {name = "minting purpose", params = spendParams, scriptContext = mintingContext registerTx regCs, expect = Reject}
  , Case
      { name = "rewarding purpose"
      , params = spendParams
      , scriptContext =
          rewardingContext
            registerTx {withdrawals = [(spendCred, 0)], redeemers = (Rewarding spendCred, Constr 0 []) : registerTx.redeemers}
            spendCred
      , expect = Reject
      }
  , Case
      { name = "certifying purpose"
      , params = spendParams
      , scriptContext = certifyingContext registerTx {certs = [spendCert], redeemers = (Certifying 0 spendCert, Constr 0 []) : registerTx.redeemers} 0
      , expect = Reject
      }
  ]
  where
    spendCred = ScriptCredential (ScriptHash regSpendHash)
    spendCert = TxCertRegStaking spendCred Nothing

-- Mint: Init and Deinit -------------------------------------------------------------

withRegRedeemer :: Data -> Tx -> Tx
withRegRedeemer r tx = tx {redeemers = (Minting regCs, r) : [p | p@(purpose, _) <- tx.redeemers, purpose /= Minting regCs]}

initTx :: Tx
initTx =
  emptyTx
    { inputs = [walletIn walletRef]
    , outputs = [regRootOut Nothing]
    , mint = hubMint 1 <> [(regCs, regRoot, 1)]
    , redeemers = [(Minting regCs, Constr 0 [I 0]), (Minting hubCs, Constr 0 [])]
    }

initWith :: TxOut -> Tx
initWith o = initTx {outputs = [o]}

initCases :: [Case]
initCases =
  [ mintCase "Init the root with the hub-oracle mint" Accept initTx
  , mintCase
      "Init the root second of two outputs, at another script"
      Accept
      (withRegRedeemer (Constr 0 [I 1]) initTx {outputs = [walletOut, elementOut (scriptAddress otherHash) regCs 5_000_000 regRoot (rootDatum Nothing)]})
  , mintCase "Init without the hub-oracle mint" Reject initTx {mint = [(regCs, regRoot, 1)], redeemers = [(Minting regCs, Constr 0 [I 0])]}
  , mintCase "Init with the hub-oracle burn" Reject initTx {mint = hubMint (-1) <> [(regCs, regRoot, 1)]}
  , mintCase "Init: root links to a node" Reject (initWith (regRootOut (Just opA)))
  , mintCase "Init: root data not empty" Reject (initWith (elementOut regAddr regCs 2_000_000 regRoot (Constr 0 [Constr 0 [B "x"], link Nothing])))
  , mintCase "Init: root datum is a node" Reject (initWith (elementOut regAddr regCs 2_000_000 regRoot (Constr 0 [Constr 1 [B ""], link Nothing])))
  , mintCase "Init: root datum with an extra field" Reject (initWith (elementOut regAddr regCs 2_000_000 regRoot (Constr 0 [Constr 0 [B ""], link Nothing, I 0])))
  , mintCase
      "Init: root under a node name"
      Reject
      initTx {outputs = [elementOut regAddr regCs 2_000_000 (regNode opA) (rootDatum Nothing)], mint = hubMint 1 <> [(regCs, regNode opA, 1)]}
  , mintCase
      "Init: a second registered name minted"
      Reject
      initTx
        { outputs = [regRootOut Nothing, TxOut wallet (value 2_000_000 [(regCs, regNode opA, 1)]) NoOutputDatum Nothing]
        , mint = hubMint 1 <> [(regCs, regRoot, 1), (regCs, regNode opA, 1)]
        }
  , mintCase
      "Init: the root holds another token"
      Reject
      ( initWith (TxOut regAddr (value 2_000_000 [(regCs, regRoot, 1), (otherCs, TokenName "x", 1)]) (inline (rootDatum Nothing)) Nothing))
  , mintCase
      "Init: the root datum by hash"
      Reject
      ( (initWith (TxOut regAddr (value 2_000_000 [(regCs, regRoot, 1)]) (OutputDatumHash datumHash) Nothing))
          {datums = [(datumHash, Datum (dataToBuiltinData (rootDatum Nothing)))]}
      )
  , mintCase "Init: output index -1" Reject (withRegRedeemer (Constr 0 [I (-1)]) initTx)
  , mintCase "Init: output index past the end" Reject (withRegRedeemer (Constr 0 [I 1]) initTx)
  , mintCase
      "Init with an extra field"
      (ShapeOnly "the extra field is read by no script and reaches no output; the output index is read and checked")
      (withRegRedeemer (Constr 0 [I 0, I 1]) initTx)
  ]

-- | The hub token held where it can be spent: no reader of the hub accepts it there.
hubHolderIn :: TxInInfo
hubHolderIn = TxInInfo walletRef (TxOut wallet (value 2_000_000 [(hubCs, hubName, 1), (hubCs, lockName, 1)]) NoOutputDatum Nothing)

deinitTx :: Tx
deinitTx =
  emptyTx
    { inputs = [hubHolderIn, TxInInfo rootRef (regRootOut Nothing)]
    , outputs = [walletOut]
    , mint = hubMint (-1) <> [(regCs, regRoot, -1)]
    , redeemers = [(Minting regCs, Constr 1 []), (Minting hubCs, Constr 1 []), (Spending rootRef, Constr 0 [])]
    }

deinitCases :: [Case]
deinitCases =
  [ mintCase "Deinit the empty root with the hub-oracle burn" Accept deinitTx
  , mintCase "Deinit: the root links to a node" Reject deinitTx {inputs = [hubHolderIn, TxInInfo rootRef (regRootOut (Just opA))]}
  , mintCase
      "Deinit without the hub-oracle burn"
      Reject
      deinitTx {mint = [(regCs, regRoot, -1)], redeemers = [(Minting regCs, Constr 1 []), (Spending rootRef, Constr 0 [])]}
  , mintCase "Deinit with the hub-oracle mint" Reject deinitTx {mint = hubMint 1 <> [(regCs, regRoot, -1)]}
  , mintCase
      "Deinit with a node spent too"
      Reject
      deinitTx
        { inputs = [hubHolderIn, TxInInfo rootRef (regRootOut Nothing), TxInInfo nodeRef (regNodeOut opA opA Nothing)]
        , mint = hubMint (-1) <> [(regCs, regRoot, -1), (regCs, regNode opA, -1)]
        , redeemers = deinitTx.redeemers <> [(Spending nodeRef, Constr 0 [])]
        }
  , mintCase
      "Deinit of a node"
      Reject
      deinitTx {inputs = [hubHolderIn, TxInInfo rootRef (regNodeOut opA opA Nothing)], mint = hubMint (-1) <> [(regCs, regNode opA, -1)]}
  , mintCase "Deinit: no list input" Reject deinitTx {inputs = [hubHolderIn], redeemers = [(Minting regCs, Constr 1 []), (Minting hubCs, Constr 1 [])]}
  , mintCase
      "Deinit: spent root datum with an extra field"
      (ShapeOnly "a spent datum is read by position (D1); the root is burned, and the extra field is read by no script and reaches no output")
      deinitTx {inputs = [hubHolderIn, TxInInfo rootRef (elementOut regAddr regCs 2_000_000 regRoot (Constr 0 [Constr 0 [B ""], link Nothing, I 9]))]}
  , mintCase "Deinit with an extra field" (ShapeOnly "the constructor has no field to read; the extra field is read by no script and reaches no output") (withRegRedeemer (Constr 1 [I 0]) deinitTx)
  ]

-- Mint: RegisterOperator -----------------------------------------------------------

-- | The inclusive upper bound of 'range 1_000_000 1_100_000' plus the registration duration.
newTime :: Integer
newTime = 1_099_999 + 30_000

newKey, kHigh, kLow :: BuiltinByteString
newKey = be newTime
kHigh = be 1_500_000
kLow = be 1_050_000

registerBase :: Tx
registerBase =
  emptyTx
    { inputs = [TxInInfo rootRef (regRootOut Nothing)]
    , referenceInputs = [TxInInfo hubRef hubOut, TxInInfo activeElRef (activeRootOut Nothing), TxInInfo retElRef (retRootOut Nothing)]
    , outputs = [regRootOut (Just newKey), regNodeOut newKey opA Nothing]
    , mint = [(regCs, regNode newKey, 1)]
    , validRange = range 1_000_000 1_100_000
    , signatories = [PubKeyHash opA]
    }

registerOf :: BuiltinByteString -> Integer -> Integer -> Tx -> Data
registerOf op rootOut nodeOut t =
  Constr 2 [bData op, I rootOut, I nodeOut, I (refIndex t hubRef), I (refIndex t activeElRef), I (refIndex t retElRef)]

withOwn :: (Tx -> Data) -> Tx -> Tx
withOwn own = tie (\t -> (Minting regCs, own t) : listSpends t)

registerTx :: Tx
registerTx = withOwn (registerOf opA 0 1) registerBase

registerWith :: (Tx -> Tx) -> Tx
registerWith f = withOwn (registerOf opA 0 1) (f registerBase)

registerOutputs :: [TxOut] -> Tx
registerOutputs os = registerWith (\t -> t {outputs = os})

registerRefs :: TxOut -> TxOut -> Tx
registerRefs active retired =
  registerWith (\t -> t {referenceInputs = [TxInInfo hubRef hubOut, TxInInfo activeElRef active, TxInInfo retElRef retired]})

-- | 'registerTx' by operator B.
registerByB :: Tx
registerByB =
  withOwn
    (registerOf opB 0 1)
    registerBase {outputs = [regRootOut (Just newKey), regNodeOut newKey opB Nothing], signatories = [PubKeyHash opB]}

datumHash :: DatumHash
datumHash = DatumHash (bytes 32 0x0b)

-- | A new node datum for the operator, its link and payload given.
newNode :: Data -> Maybe BuiltinByteString -> TxOut
newNode payload l = regNodeAt regAddr 900_000_000 newKey (nodeDatum payload l)

registerCases :: [Case]
registerCases =
  [ mintCase "RegisterOperator the first node after the root" Accept registerTx
  , mintCase
      "RegisterOperator before an earlier node, the node at a staked address, the root gaining lovelace"
      Accept
      ( withOwn
          (registerOf opA 1 0)
          registerBase
            { inputs = [TxInInfo rootRef (regRootOut (Just kLow))]
            , outputs =
                [ regNodeAt (stakedAt regAddr) 900_000_000 newKey (nodeDatum (regData opA) (Just kLow))
                , elementOut regAddr regCs 2_500_000 regRoot (rootDatum (Just newKey))
                ]
            }
      )
  , mintCase
      "RegisterOperator between two nodes, among other inputs, a range from negative infinity"
      Accept
      ( withOwn
          (registerOf opA 1 2)
          registerBase
            { inputs = [walletIn walletRef, TxInInfo nodeRef (regNodeOut kHigh opB (Just kLow)), walletIn laterRef]
            , referenceInputs =
                [ TxInInfo retElRef (retNodeOut opLow (Just opC) 900_000_000 5)
                , TxInInfo hubRef hubOut
                , TxInInfo activeElRef (activeNodeOut opLow (Just opB))
                ]
            , outputs = [walletOut, regNodeOut kHigh opB (Just newKey), regNodeOut newKey opA (Just kLow)]
            , validRange = Interval (LowerBound NegInf True) (UpperBound (Finite (POSIXTime 1_100_000)) False)
            , signatories = [PubKeyHash opC, PubKeyHash opA]
            }
      )
  , mintCase
      "RegisterOperator with an inclusive upper bound"
      Accept
      (registerWith (\t -> t {validRange = Interval (LowerBound (Finite (POSIXTime 1_000_000)) True) (UpperBound (Finite (POSIXTime 1_099_999)) True)}))
  , mintCase
      "RegisterOperator by another operator"
      Accept
      registerByB
  , mintCase "RegisterOperator: not signed by the operator" Reject (registerWith (\t -> t {signatories = [PubKeyHash opB]}))
  , mintCase
      "RegisterOperator: the hub index names the active element"
      Reject
      (withOwn (\t -> Constr 2 [bData opA, I 0, I 1, I (refIndex t activeElRef), I (refIndex t activeElRef), I (refIndex t retElRef)]) registerBase)
  , mintCase
      "RegisterOperator: the hub index is -1"
      Reject
      (withOwn (\t -> Constr 2 [bData opA, I 0, I 1, I (-1), I (refIndex t activeElRef), I (refIndex t retElRef)]) registerBase)
  , mintCase
      "RegisterOperator: the hub oracle at another script"
      Reject
      (registerWith (\t -> t {referenceInputs = [TxInInfo hubRef hubOut {txOutAddress = scriptAddress otherHash}, TxInInfo activeElRef (activeRootOut Nothing), TxInInfo retElRef (retRootOut Nothing)]}))
  , mintCase
      "RegisterOperator: the hub oracle holds another token"
      Reject
      ( registerWith
          ( \t ->
              t
                { referenceInputs =
                    [ TxInInfo hubRef hubOut {txOutValue = value 2_000_000 [(hubCs, hubName, 1), (otherCs, TokenName "x", 1)]}
                    , TxInInfo activeElRef (activeRootOut Nothing)
                    , TxInInfo retElRef (retRootOut Nothing)
                    ]
                }
          )
      )
  , mintCase
      "RegisterOperator: the hub reference has no inline datum"
      Reject
      (registerWith (\t -> t {referenceInputs = [TxInInfo hubRef hubOut {txOutDatum = NoOutputDatum}, TxInInfo activeElRef (activeRootOut Nothing), TxInInfo retElRef (retRootOut Nothing)]}))
  , mintCase
      "RegisterOperator: the active element outside its namespace"
      Reject
      (registerRefs (elementOut activeAddr activeCs 900_000_000 (TokenName ("MACX" <> opLow)) (nodeDatum (Constr 0 [I 0]) (Just opB))) (retRootOut Nothing))
  , mintCase
      "RegisterOperator: the retired element outside its namespace"
      Reject
      (registerRefs (activeRootOut Nothing) (elementOut retAddr retCs 900_000_000 (TokenName ("MREX" <> opLow)) (nodeDatum (Constr 0 [I 5]) (Just opB))))
  , mintCase
      "RegisterOperator: the active element a root under a node name"
      Reject
      (registerRefs (elementOut activeAddr activeCs 2_000_000 (activeNode opLow) (rootDatum (Just opB))) (retRootOut Nothing))
  , mintCase "RegisterOperator: the operator is an active node" Reject (registerRefs (activeNodeOut opA Nothing) (retRootOut Nothing))
  , mintCase "RegisterOperator: the active element links to the operator" Reject (registerRefs (activeRootOut (Just opA)) (retRootOut Nothing))
  , mintCase "RegisterOperator: the active element's key is above the operator" Reject (registerRefs (activeNodeOut opB Nothing) (retRootOut Nothing))
  , mintCase "RegisterOperator: the active element is the retired root" Reject (registerRefs (retRootOut Nothing) (retRootOut Nothing))
  , mintCase
      "RegisterOperator: the hub names another active policy"
      Reject
      ( registerWith
          ( \t ->
              t
                { referenceInputs =
                    [ TxInInfo hubRef hubOut {txOutDatum = inline (hubDatumWith otherHash sqHash)}
                    , TxInInfo activeElRef (activeRootOut Nothing)
                    , TxInInfo retElRef (retRootOut Nothing)
                    ]
                }
          )
      )
  , mintCase "RegisterOperator: the retired element links to the operator" Reject (registerRefs (activeRootOut Nothing) (retRootOut (Just opA)))
  , mintCase "RegisterOperator: the operator is a retired node" Reject (registerRefs (activeRootOut Nothing) (retNodeOut opA Nothing 900_000_000 5))
  , mintCase "RegisterOperator: the retired element is the active root" Reject (registerRefs (activeRootOut Nothing) (activeRootOut Nothing))
  , mintCase
      "RegisterOperator: the retired index is -1"
      Reject
      (withOwn (\t -> Constr 2 [bData opA, I 0, I 1, I (refIndex t hubRef), I (refIndex t activeElRef), I (-1)]) registerBase)
  , mintCase "RegisterOperator: the root loses lovelace" Reject (registerOutputs [elementOut regAddr regCs 1_999_999 regRoot (rootDatum (Just newKey)), regNodeOut newKey opA Nothing])
  , mintCase "RegisterOperator: the node holds one lovelace over the bond" Reject (registerOutputs [regRootOut (Just newKey), regNodeAt regAddr 900_000_001 newKey (nodeDatum (regData opA) Nothing)])
  , mintCase "RegisterOperator: the node holds one lovelace under the bond" Reject (registerOutputs [regRootOut (Just newKey), regNodeAt regAddr 899_999_999 newKey (nodeDatum (regData opA) Nothing)])
  , mintCase
      "RegisterOperator: the key is one millisecond late"
      Reject
      ( registerWith
          ( \t ->
              t
                { outputs = [regRootOut (Just (be (newTime + 1))), regNodeOut (be (newTime + 1)) opA Nothing]
                , mint = [(regCs, regNode (be (newTime + 1)), 1)]
                }
          )
      )
  , mintCase
      "RegisterOperator: the key has a leading zero byte"
      Reject
      ( registerWith
          ( \t ->
              t
                { outputs = [regRootOut (Just (bytes 1 0 <> newKey)), regNodeOut (bytes 1 0 <> newKey) opA Nothing]
                , mint = [(regCs, regNode (bytes 1 0 <> newKey), 1)]
                }
          )
      )
  , mintCase
      "RegisterOperator: a range with no upper bound"
      Reject
      (registerWith (\t -> t {validRange = Interval (LowerBound (Finite (POSIXTime 1_000_000)) True) (UpperBound PosInf True)}))
  , mintCase
      "RegisterOperator: a range whose lower bound meets the upper"
      Reject
      (registerWith (\t -> t {validRange = Interval (LowerBound (Finite (POSIXTime 1_099_999)) True) (UpperBound (Finite (POSIXTime 1_099_999)) True)}))
  , mintCase
      "RegisterOperator: a range from positive infinity"
      Reject
      (registerWith (\t -> t {validRange = Interval (LowerBound PosInf True) (UpperBound (Finite (POSIXTime 1_100_000)) False)}))
  , mintCase
      "RegisterOperator: the new node holds another token"
      Reject
      (registerOutputs [regRootOut (Just newKey), TxOut regAddr (value 900_000_000 [(regCs, regNode newKey, 1), (otherCs, TokenName "x", 1)]) (inline (nodeDatum (regData opA) Nothing)) Nothing])
  , mintCase
      "RegisterOperator: the continued root holds another token"
      Reject
      (registerOutputs [TxOut regAddr (value 2_000_000 [(regCs, regRoot, 1), (otherCs, TokenName "x", 1)]) (inline (rootDatum (Just newKey))) Nothing, regNodeOut newKey opA Nothing])
  , mintCase
      "RegisterOperator: a node anchor outside the namespace"
      Reject
      ( withOwn
          (registerOf opA 0 1)
          registerBase
            { inputs = [TxInInfo nodeRef (elementOut regAddr regCs 900_000_000 (TokenName ("MREX" <> kHigh)) (nodeDatum (regData opB) (Just kLow)))]
            , outputs = [elementOut regAddr regCs 900_000_000 (TokenName ("MREX" <> kHigh)) (nodeDatum (regData opB) (Just newKey)), regNodeOut newKey opA (Just kLow)]
            }
      )
  , mintCase "RegisterOperator: the node names another operator" Reject (registerOutputs [regRootOut (Just newKey), regNodeOut newKey opB Nothing])
  , mintCase "RegisterOperator: the node data with an extra field" Reject (registerOutputs [regRootOut (Just newKey), newNode (Constr 0 [bData opA, I 0]) Nothing])
  , mintCase "RegisterOperator: the node data of another constructor" Reject (registerOutputs [regRootOut (Just newKey), newNode (Constr 1 [bData opA]) Nothing])
  , mintCase
      "RegisterOperator: the node element with an extra field"
      Reject
      (registerOutputs [regRootOut (Just newKey), regNodeAt regAddr 900_000_000 newKey (Constr 0 [Constr 1 [regData opA], link Nothing, I 0])])
  , mintCase
      "RegisterOperator: the node link with an extra field"
      Reject
      (registerOutputs [regRootOut (Just newKey), regNodeAt regAddr 900_000_000 newKey (Constr 0 [Constr 1 [regData opA], Constr 1 [I 0]])])
  , mintCase
      "RegisterOperator: the node datum is a root"
      Reject
      (registerOutputs [regRootOut (Just newKey), regNodeAt regAddr 900_000_000 newKey (Constr 0 [Constr 0 [regData opA], link Nothing])])
  , mintCase
      "RegisterOperator: the node at another script"
      Reject
      (registerOutputs [regRootOut (Just newKey), regNodeAt (scriptAddress otherHash) 900_000_000 newKey (nodeDatum (regData opA) Nothing)])
  , mintCase
      "RegisterOperator: the continued root at a staked address"
      Reject
      (registerOutputs [elementOut (stakedAt regAddr) regCs 2_000_000 regRoot (rootDatum (Just newKey)), regNodeOut newKey opA Nothing])
  , mintCase
      "RegisterOperator: the continued root's data changed"
      Reject
      (registerOutputs [elementOut regAddr regCs 2_000_000 regRoot (Constr 0 [Constr 0 [B "x"], link (Just newKey)]), regNodeOut newKey opA Nothing])
  , mintCase
      "RegisterOperator: the continued root link with an extra field"
      Reject
      (registerOutputs [elementOut regAddr regCs 2_000_000 regRoot (Constr 0 [Constr 0 [B ""], Constr 0 [bData newKey, I 0]]), regNodeOut newKey opA Nothing])
  , mintCase "RegisterOperator: the continued root keeps no link" Reject (registerOutputs [regRootOut Nothing, regNodeOut newKey opA Nothing])
  , mintCase "RegisterOperator: the node links where the root did not" Reject (registerOutputs [regRootOut (Just newKey), regNodeOut newKey opA (Just kLow)])
  , mintCase
      "RegisterOperator: the key below the old first node"
      Reject
      (registerWith (\t -> t {inputs = [TxInInfo rootRef (regRootOut (Just kHigh))], outputs = [regRootOut (Just newKey), regNodeOut newKey opA (Just kHigh)]}))
  , mintCase
      "RegisterOperator: the key equal to the old first node"
      Reject
      (registerWith (\t -> t {inputs = [TxInInfo rootRef (regRootOut (Just newKey))], outputs = [regRootOut (Just newKey), regNodeOut newKey opA (Just newKey)]}))
  , mintCase
      "RegisterOperator: the key above the node anchor"
      Reject
      (registerWith (\t -> t {inputs = [TxInInfo nodeRef (regNodeOut kLow opB Nothing)], outputs = [regNodeOut kLow opB (Just newKey), regNodeOut newKey opA Nothing]}))
  , mintCase
      "RegisterOperator: the node under a name outside the namespace"
      Reject
      ( registerWith
          ( \t ->
              t
                { outputs = [regRootOut (Just newKey), elementOut regAddr regCs 900_000_000 (TokenName ("MREX" <> newKey)) (nodeDatum (regData opA) Nothing)]
                , mint = [(regCs, TokenName ("MREX" <> newKey), 1)]
                }
          )
      )
  , mintCase
      "RegisterOperator: the root anchor under a node name"
      Reject
      ( registerWith
          ( \t ->
              t
                { inputs = [TxInInfo rootRef (elementOut regAddr regCs 2_000_000 (regNode kHigh) (rootDatum Nothing))]
                , outputs = [elementOut regAddr regCs 2_000_000 (regNode kHigh) (rootDatum (Just newKey)), regNodeOut newKey opA Nothing]
                }
          )
      )
  , mintCase
      "RegisterOperator: a second registered name minted"
      Reject
      ( registerWith
          ( \t ->
              t
                { outputs = [regRootOut (Just newKey), regNodeOut newKey opA Nothing, TxOut wallet (value 2_000_000 [(regCs, regNode kLow, 1)]) NoOutputDatum Nothing]
                , mint = [(regCs, regNode newKey, 1), (regCs, regNode kLow, 1)]
                }
          )
      )
  , mintCase
      "RegisterOperator: two list elements spent"
      Reject
      ( registerWith
          ( \t ->
              t
                { inputs = [TxInInfo rootRef (regRootOut Nothing), TxInInfo nodeRef (regNodeOut kLow opB Nothing)]
                , outputs = [regRootOut (Just newKey), regNodeOut newKey opA Nothing, regNodeOut kLow opB Nothing]
                }
          )
      )
  , mintCase "RegisterOperator: no list input" Reject (registerWith (\t -> t {inputs = [walletIn walletRef]}))
  , mintCase "RegisterOperator: the root output index is -1" Reject (withOwn (registerOf opA (-1) 1) registerBase)
  , mintCase "RegisterOperator: the node output index is past the end" Reject (withOwn (registerOf opA 0 2) registerBase)
  , mintCase
      "RegisterOperator with an extra field"
      (ShapeOnly "the extra field is read by no script and reaches no output; the six fields are read and checked")
      (withOwn (\t -> Constr 2 [bData opA, I 0, I 1, I (refIndex t hubRef), I (refIndex t activeElRef), I (refIndex t retElRef), I 0]) registerBase)
  , mintCase
      "RegisterOperator: the hub datum with an extra field"
      (ShapeOnly "the hub datum is read by position (D1); field 1, the active policy, is read and checked; the extra field is read by no script and reaches no output")
      (registerWith (\t -> t {referenceInputs = [TxInInfo hubRef hubOut {txOutDatum = inline (Constr 0 (hubFieldsWith activeHash sqHash <> [I 0]))}, TxInInfo activeElRef (activeRootOut Nothing), TxInInfo retElRef (retRootOut Nothing)]}))
  , mintCase
      "RegisterOperator: a hub address field of the wrong kind"
      (ShapeOnly "the hub datum is read by position (D1); no script of a registration reads its addresses, and nothing of it reaches an output")
      ( registerWith
          ( \t ->
              t
                { referenceInputs =
                    [ TxInInfo hubRef hubOut {txOutDatum = inline (Constr 0 (take 10 (hubFieldsWith activeHash sqHash) <> [I 0] <> drop 11 (hubFieldsWith activeHash sqHash)))}
                    , TxInInfo activeElRef (activeRootOut Nothing)
                    , TxInInfo retElRef (retRootOut Nothing)
                    ]
                }
          )
      )
  , mintCase
      "RegisterOperator: the spent anchor datum with an extra field"
      (ShapeOnly "a spent datum is read by position (D1); the extra field is read by no script, and the continued anchor and the new node are written in full without it")
      (registerWith (\t -> t {inputs = [TxInInfo rootRef (elementOut regAddr regCs 2_000_000 regRoot (Constr 0 [Constr 0 [B ""], link Nothing, I 9]))]}))
  , mintCase
      "RegisterOperator: the referenced active element datum with an extra field"
      (ShapeOnly "a referenced element is read by position (D1); its NFT, kind and link are read and checked; the extra field is read by no script and reaches no output")
      (registerRefs (elementOut activeAddr activeCs 2_000_000 activeRoot (Constr 0 [Constr 0 [B ""], link Nothing, I 9])) (retRootOut Nothing))
  ]

-- Mint: ActivateOperator -----------------------------------------------------------

actKey, kLowest :: BuiltinByteString
actKey = be 900_000
kLowest = be 800_000

activeActivate :: BuiltinByteString -> Data -> Tx -> Data
activeActivate op wasEmpty t = Constr 2 [bData op, I 0, I 1, I (redeemerIndex t (Minting regCs)), wasEmpty]

activateOf :: BuiltinByteString -> TxOutRef -> Integer -> Tx -> Data
activateOf op anchor out t =
  Constr 3 [bData op, toData anchor, I out, I (refIndex t hubRef), I (refIndex t retElRef), I (redeemerIndex t (Minting activeCs))]

withActivate :: (Tx -> Data) -> (Tx -> Data) -> Tx -> Tx
withActivate own active = tie (\t -> [(Minting regCs, own t), (Minting activeCs, active t)] <> listSpends t)

activateBase :: Tx
activateBase =
  emptyTx
    { inputs = [TxInInfo rootRef (regRootOut (Just actKey)), TxInInfo nodeRef (regNodeOut actKey opA Nothing)]
    , referenceInputs = [TxInInfo hubRef hubOut, TxInInfo retElRef (retRootOut Nothing)]
    , outputs = [regRootOut Nothing]
    , mint = [(regCs, regNode actKey, -1), (activeCs, activeNode opA, 1)]
    , validRange = range 1_000_000 1_100_000
    }

activateTx :: Tx
activateTx = withActivate (activateOf opA rootRef 0) (activeActivate opA (bool False)) activateBase

activateWith :: (Tx -> Tx) -> Tx
activateWith f = withActivate (activateOf opA rootRef 0) (activeActivate opA (bool False)) (f activateBase)

-- | Before the activation time: only the liveness rule can accept.
earlyRange :: POSIXTimeRange
earlyRange = range 800_000 850_000

activateEarly :: Data -> Tx -> Tx
activateEarly wasEmpty tx = withActivate (activateOf opA rootRef 0) (activeActivate opA wasEmpty) tx {validRange = earlyRange}

activateCases :: [Case]
activateCases =
  [ mintCase "ActivateOperator once the activation time has passed" Accept activateTx
  , mintCase
      "ActivateOperator early: the earliest node, the active set empty"
      Accept
      (activateEarly (bool True) activateBase)
  , mintCase
      "ActivateOperator a node between two nodes, among other inputs, an exclusive lower bound at the activation time"
      Accept
      ( withActivate
          (activateOf opA laterRef 1)
          (activeActivate opA (bool False))
          activateBase
            { inputs =
                [ walletIn walletRef
                , TxInInfo nodeRef (regNodeOut actKey opA (Just kLowest))
                , TxInInfo laterRef (regNodeOut kHigh opB (Just actKey))
                ]
            , outputs = [walletOut, regNodeOut kHigh opB (Just kLowest)]
            , validRange = Interval (LowerBound (Finite (POSIXTime 900_000)) False) (UpperBound PosInf True)
            }
      )
  , mintCase
      "ActivateOperator: an inclusive lower bound at the activation time"
      Reject
      (activateWith (\t -> t {validRange = range 900_000 1_000_000}))
  , mintCase "ActivateOperator early with the active set not empty" Reject (activateEarly (bool False) activateBase)
  , mintCase
      "ActivateOperator early, the set empty, but the node has a link"
      Reject
      ( activateEarly
          (bool True)
          activateBase
            { inputs = [TxInInfo rootRef (regRootOut (Just actKey)), TxInInfo nodeRef (regNodeOut actKey opA (Just kLowest))]
            , outputs = [regRootOut (Just kLowest)]
            }
      )
  , mintCase
      "ActivateOperator: a range from negative infinity, the set not empty"
      Reject
      (activateWith (\t -> t {validRange = Interval (LowerBound NegInf True) (UpperBound (Finite (POSIXTime 1_100_000)) False)}))
  , mintCase
      "ActivateOperator: the active redeemer is RetireOperator"
      Reject
      (withActivate (activateOf opA rootRef 0) (\_ -> Constr 3 [bData opA, I 0, toData rootRef, I 0, I 0, bool False, Constr 0 [I 0]]) activateBase)
  , mintCase
      "ActivateOperator: the active redeemer names another operator"
      Reject
      (withActivate (activateOf opA rootRef 0) (activeActivate opB (bool False)) activateBase)
  , mintCase
      "ActivateOperator: the index names an ActivateOperator of another policy"
      Reject
      ( tie
          ( \t ->
              [ (Minting regCs, Constr 3 [bData opA, toData rootRef, I 0, I (refIndex t hubRef), I (refIndex t retElRef), I (redeemerIndex t (Minting otherCs))])
              , (Minting activeCs, activeActivate opA (bool False) t)
              , (Minting otherCs, activeActivate opA (bool False) t)
              ]
                <> listSpends t
          )
          activateBase {mint = [(regCs, regNode actKey, -1), (activeCs, activeNode opA, 1), (otherCs, TokenName "x", 1)]}
      )
  , mintCase
      "ActivateOperator: the active redeemer index is -1"
      Reject
      (withActivate (\t -> Constr 3 [bData opA, toData rootRef, I 0, I (refIndex t hubRef), I (refIndex t retElRef), I (-1)]) (activeActivate opA (bool False)) activateBase)
  , mintCase
      "ActivateOperator: the active redeemer index is past the end"
      Reject
      (withActivate (\t -> Constr 3 [bData opA, toData rootRef, I 0, I (refIndex t hubRef), I (refIndex t retElRef), I 4]) (activeActivate opA (bool False)) activateBase)
  , mintCase
      "ActivateOperator: the hub names another active policy"
      Reject
      (activateWith (\t -> t {referenceInputs = [TxInInfo hubRef hubOut {txOutDatum = inline (hubDatumWith otherHash sqHash)}, TxInInfo retElRef (retRootOut Nothing)]}))
  , mintCase
      "ActivateOperator: the hub index names the retired element"
      Reject
      (withActivate (\t -> Constr 3 [bData opA, toData rootRef, I 0, I (refIndex t retElRef), I (refIndex t retElRef), I (redeemerIndex t (Minting activeCs))]) (activeActivate opA (bool False)) activateBase)
  , mintCase
      "ActivateOperator: the operator has retired"
      Reject
      (activateWith (\t -> t {referenceInputs = [TxInInfo hubRef hubOut, TxInInfo retElRef (retRootOut (Just opA))]}))
  , mintCase
      "ActivateOperator: the removed node holds another operator"
      Reject
      (activateWith (\t -> t {inputs = [TxInInfo rootRef (regRootOut (Just actKey)), TxInInfo nodeRef (regNodeOut actKey opB Nothing)]}))
  , mintCase
      "ActivateOperator: the anchor does not link to the node"
      Reject
      (activateWith (\t -> t {inputs = [TxInInfo rootRef (regRootOut (Just kHigh)), TxInInfo nodeRef (regNodeOut actKey opA Nothing)]}))
  , mintCase "ActivateOperator: the continued anchor keeps the link" Reject (activateWith (\t -> t {outputs = [regRootOut (Just actKey)]}))
  , mintCase
      "ActivateOperator: the continued anchor's data changed"
      Reject
      (activateWith (\t -> t {outputs = [elementOut regAddr regCs 2_000_000 regRoot (Constr 0 [Constr 0 [B "x"], link Nothing])]}))
  , mintCase "ActivateOperator: the anchor loses lovelace" Reject (activateWith (\t -> t {outputs = [elementOut regAddr regCs 1_999_999 regRoot (rootDatum Nothing)]}))
  , mintCase
      "ActivateOperator: the continued anchor at another script"
      Reject
      (activateWith (\t -> t {outputs = [elementOut (scriptAddress otherHash) regCs 2_000_000 regRoot (rootDatum Nothing)]}))
  , mintCase
      "ActivateOperator: the continued anchor link with an extra field"
      Reject
      (activateWith (\t -> t {outputs = [elementOut regAddr regCs 2_000_000 regRoot (Constr 0 [Constr 0 [B ""], Constr 1 [I 0]])]}))
  , mintCase
      "ActivateOperator: the removed element is a root"
      Reject
      (activateWith (\t -> t {inputs = [TxInInfo rootRef (regRootOut (Just actKey)), TxInInfo nodeRef (elementOut regAddr regCs 900_000_000 (regNode actKey) (Constr 0 [Constr 0 [regData opA], link Nothing]))]}))
  , mintCase
      "ActivateOperator: the removed node under a name outside the namespace"
      Reject
      ( activateWith
          ( \t ->
              t
                { inputs = [TxInInfo rootRef (regRootOut (Just actKey)), TxInInfo nodeRef (elementOut regAddr regCs 900_000_000 (TokenName ("MREX" <> actKey)) (nodeDatum (regData opA) Nothing))]
                , mint = [(regCs, TokenName ("MREX" <> actKey), -1), (activeCs, activeNode opA, 1)]
                }
          )
      )
  , mintCase
      "ActivateOperator: the two list inputs at different payment credentials"
      Reject
      ( tie
          (\t -> [(Minting regCs, activateOf opA rootRef 0 t), (Minting activeCs, activeActivate opA (bool False) t), (Spending nodeRef, Constr 0 [])] <> listSpends t)
          activateBase {inputs = [TxInInfo rootRef (regRootOut (Just actKey)), TxInInfo nodeRef (regNodeAt (scriptAddress otherHash) 900_000_000 actKey (nodeDatum (regData opA) Nothing))]}
      )
  , mintCase "ActivateOperator: a second registered name burned" Reject (activateWith (\t -> t {mint = [(regCs, regNode actKey, -1), (regCs, regNode kHigh, -1), (activeCs, activeNode opA, 1)]}))
  , mintCase
      "ActivateOperator: the node's token minted, not burned"
      Reject
      (activateWith (\t -> t {outputs = [regRootOut Nothing, TxOut wallet (value 2_000_000 [(regCs, regNode actKey, 2)]) NoOutputDatum Nothing], mint = [(regCs, regNode actKey, 1), (activeCs, activeNode opA, 1)]}))
  , mintCase "ActivateOperator: the anchor reference names the node" Reject (withActivate (activateOf opA nodeRef 0) (activeActivate opA (bool False)) activateBase)
  , mintCase
      "ActivateOperator: a third list element spent"
      Reject
      (activateWith (\t -> t {inputs = t.inputs <> [TxInInfo laterRef (regNodeOut kLowest opC Nothing)]}))
  , mintCase "ActivateOperator: the anchor output index is -1" Reject (withActivate (activateOf opA rootRef (-1)) (activeActivate opA (bool False)) activateBase)
  , mintCase
      "ActivateOperator with an extra field"
      (ShapeOnly "the extra field is read by no script and reaches no output; the six fields are read and checked")
      (withActivate (\t -> Constr 3 [bData opA, toData rootRef, I 0, I (refIndex t hubRef), I (refIndex t retElRef), I (redeemerIndex t (Minting activeCs)), I 0]) (activeActivate opA (bool False)) activateBase)
  , mintCase
      "ActivateOperator: the anchor reference with an extra field"
      (ShapeOnly "the reference is compared by transaction id and index, which name the same input; the extra field is read by no script and reaches no output")
      (withActivate (\t -> Constr 3 [bData opA, Constr 0 [bData (getTxId (txOutRefId rootRef)), I 0, I 0], I 0, I (refIndex t hubRef), I (refIndex t retElRef), I (redeemerIndex t (Minting activeCs))]) (activeActivate opA (bool False)) activateBase)
  , mintCase
      "ActivateOperator: the active redeemer has an extra field"
      (ShapeOnly "fields 0 and 4 are read and checked, with the meaning the active policy gives them; the extra field is read by no script and reaches no output")
      (withActivate (activateOf opA rootRef 0) (\t -> Constr 2 [bData opA, I 0, I 1, I (redeemerIndex t (Minting regCs)), bool False, I 0]) activateBase)
  , mintCase
      "ActivateOperator: the flag of constructor 7 once the activation time has passed"
      (ShapeOnly "once the activation time has passed this policy does not read the flag and decides nothing by it; it reaches no output")
      (withActivate (activateOf opA rootRef 0) (activeActivate opA (Constr 7 [])) activateBase)
  , mintCase
      "ActivateOperator early: the active set's flag True with a field"
      (ShapeOnly "the flag is read by its constructor, True, here and by the active policy; its field is read by no script and reaches no output")
      (activateEarly (Constr 1 [I 0]) activateBase)
  , mintCase
      "ActivateOperator: the removed node data with an extra field"
      (ShapeOnly "a spent datum is read by position (D1); the operator is read and checked, the extra field is read by no script, and the node is burned")
      (activateWith (\t -> t {inputs = [TxInInfo rootRef (regRootOut (Just actKey)), TxInInfo nodeRef (regNodeAt regAddr 900_000_000 actKey (nodeDatum (Constr 0 [bData opA, I 0]) Nothing))]}))
  ]

-- Mint: DeregisterOperator -----------------------------------------------------------

deregisterOf :: BuiltinByteString -> TxOutRef -> Integer -> Data
deregisterOf op anchor out = Constr 4 [bData op, toData anchor, I out]

deregisterBase :: Tx
deregisterBase =
  emptyTx
    { inputs = [TxInInfo rootRef (regRootOut (Just actKey)), TxInInfo nodeRef (regNodeOut actKey opA Nothing)]
    , outputs = [regRootOut Nothing]
    , mint = [(regCs, regNode actKey, -1)]
    , signatories = [PubKeyHash opA]
    }

deregisterTx :: Tx
deregisterTx = withOwn (const (deregisterOf opA rootRef 0)) deregisterBase

deregisterCases :: [Case]
deregisterCases =
  [ mintCase "DeregisterOperator removes the only node" Accept deregisterTx
  , mintCase
      "DeregisterOperator a node after a node anchor, among other inputs"
      Accept
      ( withOwn
          (const (deregisterOf opA laterRef 1))
          deregisterBase
            { inputs = [walletIn walletRef, TxInInfo nodeRef (regNodeOut actKey opA (Just kLowest)), TxInInfo laterRef (regNodeOut kHigh opB (Just actKey))]
            , outputs = [walletOut, elementOut regAddr regCs 950_000_000 (regNode kHigh) (nodeDatum (regData opB) (Just kLowest))]
            , signatories = [PubKeyHash opA, PubKeyHash opC]
            }
      )
  , mintCase "DeregisterOperator: not signed by the operator" Reject deregisterTx {signatories = [PubKeyHash opB]}
  , mintCase "DeregisterOperator: another operator's node" Reject (withOwn (const (deregisterOf opB rootRef 0)) deregisterBase {signatories = [PubKeyHash opB]})
  , mintCase "DeregisterOperator: the continued anchor keeps the link" Reject deregisterTx {outputs = [regRootOut (Just actKey)]}
  , mintCase "DeregisterOperator: the anchor loses lovelace" Reject deregisterTx {outputs = [elementOut regAddr regCs 1_000_000 regRoot (rootDatum Nothing)]}
  , mintCase "DeregisterOperator: the anchor output index is past the end" Reject (withOwn (const (deregisterOf opA rootRef 1)) deregisterBase)
  , mintCase
      "DeregisterOperator with an extra field"
      (ShapeOnly "the extra field is read by no script and reaches no output; the three fields are read and checked")
      (withOwn (const (Constr 4 [bData opA, toData rootRef, I 0, I 0])) deregisterBase)
  ]

-- Mint: SlashDuplicateOperator --------------------------------------------------------

kDup :: BuiltinByteString
kDup = be 1_200_000

slashOf :: BuiltinByteString -> Integer -> (Tx -> Data) -> BuiltinByteString -> Tx -> Data
slashOf op out status payee t = Constr 5 [bData op, toData rootRef, I out, I (refIndex t proofRef), status t, bData payee]

slashBase :: Tx
slashBase =
  emptyTx
    { inputs = [TxInInfo rootRef (regRootOut (Just kDup)), TxInInfo nodeRef (regNodeOut kDup opA (Just actKey))]
    , referenceInputs = [TxInInfo hubRef hubOut, TxInInfo proofRef (regNodeOut actKey opA Nothing)]
    , outputs = [regRootOut (Just actKey), bountyOut claimant 400_000_000]
    , fee = 500_000_000
    , mint = [(regCs, regNode kDup, -1)]
    , signatories = [PubKeyHash claimant]
    }

registeredStatus, retiredStatus, activeStatus :: Tx -> Data
registeredStatus _ = Constr 0 []
activeStatus t = Constr 1 [I (refIndex t hubRef)]
retiredStatus _ = Constr 2 []

slashTx :: Tx
slashTx = withOwn (slashOf opA 0 registeredStatus claimant) slashBase

slashWith :: (Tx -> Tx) -> Tx
slashWith f = withOwn (slashOf opA 0 registeredStatus claimant) (f slashBase)

slashProof :: (Tx -> Data) -> TxOut -> Tx
slashProof status proof = withOwn (slashOf opA 0 status claimant) slashBase {referenceInputs = [TxInInfo hubRef hubOut, TxInInfo proofRef proof]}

slashOutputs :: [TxOut] -> Tx
slashOutputs os = slashWith (\t -> t {outputs = os})

slashCases :: [Case]
slashCases =
  [ mintCase "SlashDuplicateOperator: the duplicate is registered" Accept slashTx
  , mintCase
      "SlashDuplicateOperator: the duplicate is active, the bounty first among other outputs"
      Accept
      ( withOwn
          (slashOf opA 2 activeStatus claimant)
          slashBase
            { referenceInputs = [TxInInfo proofRef (activeNodeOut opA (Just opB)), TxInInfo hubRef hubOut]
            , outputs = [bountyOut claimant 400_000_000, walletOut, regRootOut (Just actKey)]
            }
      )
  , mintCase "SlashDuplicateOperator: the duplicate is retired" Accept (slashProof retiredStatus (retNodeOut opA Nothing 800_000_000 5))
  , mintCase "SlashDuplicateOperator: the fee one lovelace over" Reject (slashWith (\t -> t {fee = 500_000_001}))
  , mintCase "SlashDuplicateOperator: the fee one lovelace under" Reject (slashWith (\t -> t {fee = 499_999_999}))
  , mintCase "SlashDuplicateOperator: the claimant has not signed" Reject (slashWith (\t -> t {signatories = [PubKeyHash opA]}))
  , mintCase "SlashDuplicateOperator: no bounty output" Reject (slashOutputs [regRootOut (Just actKey), walletOut])
  , mintCase "SlashDuplicateOperator: the bounty one lovelace short" Reject (slashOutputs [regRootOut (Just actKey), bountyOut claimant 399_999_999])
  , mintCase
      "SlashDuplicateOperator: the bounty carries a token"
      Reject
      (slashOutputs [regRootOut (Just actKey), TxOut (keyAddress claimant) (value 400_000_000 [(otherCs, TokenName "x", 1)]) NoOutputDatum Nothing])
  , mintCase
      "SlashDuplicateOperator: the bounty carries a datum"
      Reject
      (slashOutputs [regRootOut (Just actKey), TxOut (keyAddress claimant) (adaValue 400_000_000) (inline (I 0)) Nothing])
  , mintCase
      "SlashDuplicateOperator: the bounty carries a reference script"
      Reject
      (slashOutputs [regRootOut (Just actKey), withReferenceScript (bountyOut claimant 400_000_000)])
  , mintCase
      "SlashDuplicateOperator: a second output to the claimant"
      Reject
      (slashOutputs [regRootOut (Just actKey), bountyOut claimant 400_000_000, bountyOut claimant 2_000_000])
  , mintCase
      "SlashDuplicateOperator: the bounty at the claimant's staked address"
      Reject
      (slashOutputs [regRootOut (Just actKey), TxOut (stakedAt (keyAddress claimant)) (adaValue 400_000_000) NoOutputDatum Nothing])
  , mintCase
      "SlashDuplicateOperator: the retired policy burns alongside"
      Reject
      ( tie
          (\t -> [(Minting regCs, slashOf opA 0 registeredStatus claimant t), (Minting retCs, Constr 3 [])] <> listSpends t)
          slashBase {mint = [(regCs, regNode kDup, -1), (retCs, retNode opB, -1)]}
      )
  , mintCase "SlashDuplicateOperator: the registered proof names another operator" Reject (slashProof registeredStatus (regNodeOut actKey opB Nothing))
  , mintCase "SlashDuplicateOperator: the registered proof is the root" Reject (slashProof registeredStatus (regRootOut (Just actKey)))
  , mintCase "SlashDuplicateOperator: the registered proof is an active node" Reject (slashProof registeredStatus (activeNodeOut opA Nothing))
  , mintCase "SlashDuplicateOperator: the active proof is another operator" Reject (slashProof activeStatus (activeNodeOut opB Nothing))
  , mintCase "SlashDuplicateOperator: the active proof is the root" Reject (slashProof activeStatus (activeRootOut (Just opA)))
  , mintCase "SlashDuplicateOperator: the active proof is a retired node" Reject (slashProof activeStatus (retNodeOut opA Nothing 800_000_000 5))
  , mintCase "SlashDuplicateOperator: the active status's hub index names the proof" Reject (slashProof (\t -> Constr 1 [I (refIndex t proofRef)]) (activeNodeOut opA Nothing))
  , mintCase
      "SlashDuplicateOperator: the active status's hub at another script"
      Reject
      ( withOwn
          (slashOf opA 0 activeStatus claimant)
          slashBase {referenceInputs = [TxInInfo hubRef hubOut {txOutAddress = scriptAddress otherHash}, TxInInfo proofRef (activeNodeOut opA Nothing)]}
      )
  , mintCase
      "SlashDuplicateOperator: the removed node under a name outside the namespace"
      Reject
      ( slashWith
          ( \t ->
              t
                { inputs = [TxInInfo rootRef (regRootOut (Just kDup)), TxInInfo nodeRef (elementOut regAddr regCs 900_000_000 (TokenName ("MREX" <> kDup)) (nodeDatum (regData opA) (Just actKey)))]
                , mint = [(regCs, TokenName ("MREX" <> kDup), -1)]
                }
          )
      )
  , mintCase
      "SlashDuplicateOperator: the continued anchor under another name"
      Reject
      (slashOutputs [elementOut regAddr regCs 2_000_000 (regNode kHigh) (rootDatum (Just actKey)), bountyOut claimant 400_000_000])
  , mintCase
      "SlashDuplicateOperator: the anchor does not link to the removed node"
      Reject
      (slashWith (\t -> t {inputs = [TxInInfo rootRef (regRootOut (Just kHigh)), TxInInfo nodeRef (regNodeOut kDup opA (Just actKey))]}))
  , mintCase "SlashDuplicateOperator: the retired proof is another operator" Reject (slashProof retiredStatus (retNodeOut opB Nothing 800_000_000 5))
  , mintCase "SlashDuplicateOperator: the retired proof is a registered node" Reject (slashProof retiredStatus (regNodeOut actKey opA Nothing))
  , mintCase "SlashDuplicateOperator: status constructor 3" Reject (slashProof (const (Constr 3 [])) (regNodeOut actKey opA Nothing))
  , mintCase "SlashDuplicateOperator: the proof index is -1" Reject (withOwn (const (Constr 5 [bData opA, toData rootRef, I 0, I (-1), Constr 0 [], bData claimant])) slashBase)
  , mintCase "SlashDuplicateOperator: the proof index is past the end" Reject (withOwn (const (Constr 5 [bData opA, toData rootRef, I 0, I 2, Constr 0 [], bData claimant])) slashBase)
  , mintCase
      "SlashDuplicateOperator: the removed node holds another operator"
      Reject
      (slashWith (\t -> t {inputs = [TxInInfo rootRef (regRootOut (Just kDup)), TxInInfo nodeRef (regNodeOut kDup opB (Just actKey))]}))
  , mintCase
      "SlashDuplicateOperator with an extra field"
      (ShapeOnly "the extra field is read by no script and reaches no output; the six fields are read and checked")
      (withOwn (\t -> Constr 5 [bData opA, toData rootRef, I 0, I (refIndex t proofRef), Constr 0 [], bData claimant, I 0]) slashBase)
  , mintCase
      "SlashDuplicateOperator: DuplicateIsRegistered with a field"
      (ShapeOnly "the status is read by its constructor; its field is read by no script and reaches no output")
      (slashProof (const (Constr 0 [I 0])) (regNodeOut actKey opA Nothing))
  , mintCase
      "SlashDuplicateOperator: DuplicateIsActive with an extra field"
      (ShapeOnly "the hub index is read and checked; the extra field is read by no script and reaches no output")
      (slashProof (\t -> Constr 1 [I (refIndex t hubRef), I 0]) (activeNodeOut opA Nothing))
  , mintCase
      "SlashDuplicateOperator: the registered proof's data with an extra field"
      (ShapeOnly "a referenced element is read by position (D1); its NFT, namespace and operator are read and checked; the extra field is read by no script and reaches no output")
      (slashProof registeredStatus (regNodeAt regAddr 900_000_000 actKey (nodeDatum (Constr 0 [bData opA, I 0]) Nothing)))
  ]

-- Mint: purposes -------------------------------------------------------------------

mintElseCases :: [Case]
mintElseCases =
  [ Case {name = "spending purpose", params = mintParams, scriptContext = spendingContext deregisterTx rootRef, expect = Reject}
  , Case
      { name = "rewarding purpose"
      , params = mintParams
      , scriptContext = rewardingContext deregisterTx {withdrawals = [(regCred, 0)], redeemers = (Rewarding regCred, deregisterOf opA rootRef 0) : deregisterTx.redeemers} regCred
      , expect = Reject
      }
  , Case
      { name = "certifying purpose"
      , params = mintParams
      , scriptContext = certifyingContext deregisterTx {certs = [regCert], redeemers = (Certifying 0 regCert, deregisterOf opA rootRef 0) : deregisterTx.redeemers} 0
      , expect = Reject
      }
  ]
  where
    regCred = ScriptCredential (ScriptHash regHash)
    regCert = TxCertRegStaking regCred Nothing

mintCases :: [Case]
mintCases =
  initCases
    <> deinitCases
    <> registerCases
    <> activateCases
    <> deregisterCases
    <> slashCases
    <> [mintCase "mint redeemer constructor 6" Reject (withRegRedeemer (Constr 6 []) deregisterTx)]

-- Allow list (port only) -----------------------------------------------------------

{- | The blueprint's profile has no allow list, so the Aiken build cannot be
compared. The port is built with one admitting operator A and evaluated as
'Testing.Differential' evaluates a script.
-}
allowListTests :: TestTree
allowListTests =
  testGroup
    "registered_operators.mint with the allow list [operator A], port only"
    [ testCase "RegisterOperator by the admitted operator is accepted" (assertBool "rejected" (accepts registerTx))
    , testCase "RegisterOperator by another operator is rejected" (assertBool "accepted" (not (accepts registerByB)))
    ]
  where
    script = compiled (registeredOperatorsMint preprodTesting {operatorAllowList = Just [fromBuiltin opA]})
    limit = ExBudget (ExCPU 1_000_000_000_000) (ExMemory 1_000_000_000_000)
    accepts tx =
      case evalScript' limit (applyArguments script (mintParams <> [toData (mintingContext tx regCs)])) of
        (Right (Script (UPLC.Program _ _ (UPLC.Constant _ (PLC.Some (PLC.ValueOf PLC.DefaultUniUnit ()))))), _, _) -> True
        _ -> False
