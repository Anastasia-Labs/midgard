module Validators.OperatorDirectory.RetiredOperators (tests) where

import Data.ByteString qualified as BS
import PlutusLedgerApi.V3
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx
import Validators.ProtocolParams (policyParam, withParams)
import Validators.OperatorDirectory.RegisteredOperators (
  activeCs,
  activeHash,
  activeNode,
  bData,
  bool,
  bountyOut,
  bytes,
  claimant,
  elementOut,
  hash28,
  hubCs,
  hubDatumWith,
  hubHash,
  hubMint,
  hubOut,
  hubRef,
  inline,
  inputIndex,
  link,
  listSpends,
  opA,
  opB,
  opC,
  opLow,
  otherCs,
  otherHash,
  range,
  redeemerIndex,
  refAt,
  refIndex,
  retAddr,
  retCs,
  retHash,
  retNode,
  retNodeOut,
  retRoot,
  retRootOut,
  rootDatum,
  scriptAddress,
  sqCs,
  sqHash,
  stakedAt,
  tie,
  wallet,
  walletIn,
  walletOut,
 )

receiptHash :: BuiltinByteString
receiptHash = hash28 0x66

receiptCs :: CurrencySymbol
receiptCs = CurrencySymbol receiptHash

spendParams, mintParams :: [Data]
spendParams = [bData retHash]
mintParams = [bData hubHash, bData receiptHash, policyParam]

rootRef, nodeRef, walletRef, laterRef, receiptRef :: TxOutRef
walletRef = refAt 0x20 0
receiptRef = refAt 0x30 0
rootRef = refAt 0x60 0
nodeRef = refAt 0x70 1
laterRef = refAt 0xf0 0

mintCase :: String -> Expect -> Tx -> Case
mintCase label verdict tx =
  Case {name = label, params = mintParams, scriptContext = mintingContext tx retCs, expect = verdict}

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "retired_operators"
    [ differentialPort ledger "operator_directory/retired_operators.spend.spend" spendCases
    , differentialPort ledger "operator_directory/retired_operators.spend.else" spendElseCases
    , differentialPort ledger "operator_directory/retired_operators.mint.mint" mintCases
    , differentialPort ledger "operator_directory/retired_operators.mint.else" mintElseCases
    ]

-- Spend -------------------------------------------------------------------------------

spendCase :: String -> Expect -> TxOutRef -> Tx -> Case
spendCase label verdict ref tx =
  Case {name = label, params = spendParams, scriptContext = spendingContext tx ref, expect = verdict}

spendCases :: [Case]
spendCases =
  [ spendCase "a retired-list token is minted" Accept rootRef retireTx
  , spendCase "a retired-list token is burned among other policies" Accept nodeRef slashTx
  , spendCase
      "only another directory's token in the mint"
      Reject
      rootRef
      retireTx {mint = [(activeCs, activeNode opA, -1)], redeemers = [(Spending rootRef, Constr 0 []), (Minting activeCs, Constr 3 [])]}
  ]

spendElseCases :: [Case]
spendElseCases =
  [Case {name = "minting purpose", params = spendParams, scriptContext = mintingContext retireTx retCs, expect = Reject}]

-- Mint: Init and Deinit -------------------------------------------------------------------

withRetRedeemer :: Data -> Tx -> Tx
withRetRedeemer r tx = tx {redeemers = (Minting retCs, r) : [p | p@(purpose, _) <- tx.redeemers, purpose /= Minting retCs]}

initTx :: Tx
initTx =
  emptyTx
    { inputs = [walletIn walletRef]
    , outputs = [retRootOut Nothing]
    , mint = hubMint 1 <> [(retCs, retRoot, 1)]
    , redeemers = [(Minting retCs, Constr 0 [I 0]), (Minting hubCs, Constr 0 [])]
    }

-- | The hub token held where it can be spent: no reader of the hub accepts it there.
hubHolderIn :: TxInInfo
hubHolderIn = TxInInfo walletRef (TxOut wallet (value 2_000_000 [(hubCs, TokenName "MIDGARD_HUB_ORACLE", 1), (hubCs, TokenName "MIDGARD_CORRECTION_LOCK", 1)]) NoOutputDatum Nothing)

deinitTx :: Tx
deinitTx =
  emptyTx
    { inputs = [hubHolderIn, TxInInfo rootRef (retRootOut Nothing)]
    , outputs = [walletOut]
    , mint = hubMint (-1) <> [(retCs, retRoot, -1)]
    , redeemers = [(Minting retCs, Constr 1 []), (Minting hubCs, Constr 1 []), (Spending rootRef, Constr 0 [])]
    }

initDeinitCases :: [Case]
initDeinitCases =
  [ mintCase "Init the root with the hub-oracle mint" Accept initTx
  , mintCase "Init without the hub-oracle mint" Reject initTx {mint = [(retCs, retRoot, 1)], redeemers = [(Minting retCs, Constr 0 [I 0])]}
  , mintCase "Init: root links to a node" Reject initTx {outputs = [retRootOut (Just opA)]}
  , mintCase "Init: root under the registered root's name" Reject initTx {outputs = [elementOut retAddr retCs 2_000_000 (TokenName "MIDGARD_REGISTERED_OPERATORS") (rootDatum Nothing)], mint = hubMint 1 <> [(retCs, TokenName "MIDGARD_REGISTERED_OPERATORS", 1)]}
  , mintCase "Init with an extra field" (ShapeOnly "the extra field is read by no script and reaches no output; the output index is read and checked") (withRetRedeemer (Constr 0 [I 0, I 0]) initTx)
  , mintCase "Deinit the empty root with the hub-oracle burn" Accept deinitTx
  , mintCase "Deinit: the root links to a node" Reject deinitTx {inputs = [hubHolderIn, TxInInfo rootRef (retRootOut (Just opA))]}
  , mintCase "Deinit without the hub-oracle burn" Reject deinitTx {mint = [(retCs, retRoot, -1)], redeemers = [(Minting retCs, Constr 1 []), (Spending rootRef, Constr 0 [])]}
  ]

-- Mint: RetireOperator --------------------------------------------------------------------

unlock :: Integer
unlock = 5_000_000

-- | The active-operators anchor the retirement removes the operator after.
activeAnchorRef :: TxOutRef
activeAnchorRef = refAt 0x50 0

retireOf :: BuiltinByteString -> Integer -> Integer -> Integer -> Tx -> Data
retireOf op time anchorOut insertedOut t =
  Constr 2 [bData op, I time, I (refIndex t hubRef), I anchorOut, I insertedOut, I (redeemerIndex t (Minting activeCs))]

activeRetireWith :: BuiltinByteString -> Data -> Tx -> Data
activeRetireWith op penalize t =
  Constr 3 [bData op, I (refIndex t hubRef), toData activeAnchorRef, I 0, I (redeemerIndex t (Minting retCs)), penalize, Constr 0 [I 0]]

withRetire :: (Tx -> Data) -> (Tx -> Data) -> Tx -> Tx
withRetire own active = tie (\t -> [(Minting retCs, own t), (Minting activeCs, active t)] <> listSpends t)

retireBase :: Tx
retireBase =
  emptyTx
    { inputs = [TxInInfo rootRef (retRootOut Nothing)]
    , referenceInputs = [TxInInfo hubRef hubOut]
    , outputs = [retRootOut (Just opA), retNodeOut opA Nothing 900_000_000 unlock]
    , mint = [(activeCs, activeNode opA, -1), (retCs, retNode opA, 1)]
    }

retireTx :: Tx
retireTx = withRetire (retireOf opA unlock 0 1) (activeRetireWith opA (bool False)) retireBase

retireWith :: (Tx -> Tx) -> Tx
retireWith f = withRetire (retireOf opA unlock 0 1) (activeRetireWith opA (bool False)) (f retireBase)

retireOutputs :: [TxOut] -> Tx
retireOutputs os = retireWith (\t -> t {outputs = os})

retireCases :: [Case]
retireCases =
  [ mintCase "RetireOperator the first node after the root, the full bond" Accept retireTx
  , mintCase
      "RetireOperator penalised, between two nodes, among other inputs"
      Accept
      ( withRetire
          (retireOf opA unlock 0 2)
          (activeRetireWith opA (bool True))
          retireBase
            { inputs = [walletIn walletRef, TxInInfo nodeRef (retNodeOut opLow (Just opC) 800_000_000 3)]
            , outputs = [retNodeOut opLow (Just opA) 800_000_000 3, walletOut, retNodeOut opA (Just opC) 800_000_000 unlock]
            }
      )
  , mintCase
      "RetireOperator before the first node, the node at a staked address"
      Accept
      ( retireWith
          ( \t ->
              t
                { inputs = [TxInInfo rootRef (retRootOut (Just opB))]
                , outputs = [retRootOut (Just opA), elementOut (stakedAt retAddr) retCs 900_000_000 (retNode opA) (Constr 0 [Constr 1 [Constr 0 [I unlock]], link (Just opB)])]
                }
          )
      )
  , mintCase "RetireOperator: the full bond with the penalty" Reject (withRetire (retireOf opA unlock 0 1) (activeRetireWith opA (bool True)) retireBase)
  , mintCase "RetireOperator: the penalised bond without the penalty" Reject (retireOutputs [retRootOut (Just opA), retNodeOut opA Nothing 800_000_000 unlock])
  , mintCase "RetireOperator: the penalty flag of constructor 2" Reject (withRetire (retireOf opA unlock 0 1) (activeRetireWith opA (Constr 2 [])) retireBase)
  , mintCase "RetireOperator: the active redeemer names another operator" Reject (withRetire (retireOf opA unlock 0 1) (activeRetireWith opB (bool False)) retireBase)
  , mintCase
      "RetireOperator: the active redeemer is SlashOperator"
      Reject
      (withRetire (retireOf opA unlock 0 1) (\_ -> Constr 4 [Constr 0 [bData opA, I 0, toData activeAnchorRef, I 0, Constr 0 [I 0]], Constr 0 [I 0]]) retireBase)
  , mintCase
      "RetireOperator: the index names a RetireOperator of another policy"
      Reject
      ( tie
          ( \t ->
              [ (Minting retCs, Constr 2 [bData opA, I unlock, I (refIndex t hubRef), I 0, I 1, I (redeemerIndex t (Minting otherCs))])
              , (Minting activeCs, activeRetireWith opA (bool False) t)
              , (Minting otherCs, activeRetireWith opA (bool False) t)
              ]
                <> listSpends t
          )
          retireBase {mint = [(activeCs, activeNode opA, -1), (retCs, retNode opA, 1), (otherCs, TokenName "x", 1)]}
      )
  , mintCase
      "RetireOperator: the active redeemer index is -1"
      Reject
      (withRetire (\t -> Constr 2 [bData opA, I unlock, I (refIndex t hubRef), I 0, I 1, I (-1)]) (activeRetireWith opA (bool False)) retireBase)
  , mintCase
      "RetireOperator: the hub names another active policy"
      Reject
      (retireWith (\t -> t {referenceInputs = [TxInInfo hubRef hubOut {txOutDatum = inline (hubDatumWith otherHash sqHash)}]}))
  , mintCase "RetireOperator: the unlock time differs from the redeemer" Reject (retireOutputs [retRootOut (Just opA), retNodeOut opA Nothing 900_000_000 (unlock + 1)])
  , mintCase
      "RetireOperator: the node data with an extra field"
      Reject
      (retireOutputs [retRootOut (Just opA), elementOut retAddr retCs 900_000_000 (retNode opA) (Constr 0 [Constr 1 [Constr 0 [I unlock, I 0]], link Nothing])])
  , mintCase
      "RetireOperator: the node data of another constructor"
      Reject
      (retireOutputs [retRootOut (Just opA), elementOut retAddr retCs 900_000_000 (retNode opA) (Constr 0 [Constr 1 [Constr 1 [I unlock]], link Nothing])])
  , mintCase
      "RetireOperator: the node is not the operator's"
      Reject
      (withRetire (retireOf opB unlock 0 1) (activeRetireWith opB (bool False)) retireBase)
  , mintCase
      "RetireOperator: the key above the old first node"
      Reject
      (retireWith (\t -> t {inputs = [TxInInfo rootRef (retRootOut (Just opLow))], outputs = [retRootOut (Just opA), retNodeOut opA (Just opLow) 900_000_000 unlock]}))
  , mintCase
      "RetireOperator: the key below the node anchor"
      Reject
      (retireWith (\t -> t {inputs = [TxInInfo nodeRef (retNodeOut opB Nothing 900_000_000 3)], outputs = [retNodeOut opB (Just opA) 900_000_000 3, retNodeOut opA Nothing 900_000_000 unlock]}))
  , mintCase "RetireOperator: the anchor loses lovelace" Reject (retireOutputs [elementOut retAddr retCs 1_999_999 retRoot (rootDatum (Just opA)), retNodeOut opA Nothing 900_000_000 unlock])
  , mintCase
      "RetireOperator: the node at another script"
      Reject
      (retireOutputs [retRootOut (Just opA), elementOut (scriptAddress otherHash) retCs 900_000_000 (retNode opA) (Constr 0 [Constr 1 [Constr 0 [I unlock]], link Nothing])])
  , mintCase "RetireOperator: no list input" Reject (retireWith (\t -> t {inputs = [walletIn walletRef]}))
  , mintCase
      "RetireOperator: two list inputs"
      Reject
      ( retireWith
          ( \t ->
              t
                { inputs = [TxInInfo rootRef (retRootOut Nothing), TxInInfo nodeRef (retNodeOut opC Nothing 900_000_000 3)]
                , outputs = [retRootOut (Just opA), retNodeOut opA Nothing 900_000_000 unlock, retNodeOut opC Nothing 900_000_000 3]
                }
          )
      )
  , mintCase
      "RetireOperator: the continued anchor's data changed"
      Reject
      (retireOutputs [elementOut retAddr retCs 2_000_000 retRoot (Constr 0 [Constr 0 [B "x"], link (Just opA)]), retNodeOut opA Nothing 900_000_000 unlock])
  , mintCase "RetireOperator: the continued anchor links elsewhere" Reject (retireOutputs [retRootOut (Just opB), retNodeOut opA Nothing 900_000_000 unlock])
  , mintCase
      "RetireOperator: the node under a name outside the namespace"
      Reject
      ( retireWith
          ( \t ->
              t
                { outputs = [retRootOut (Just opA), elementOut retAddr retCs 900_000_000 (TokenName ("MREX" <> opA)) (Constr 0 [Constr 1 [Constr 0 [I unlock]], link Nothing])]
                , mint = [(activeCs, activeNode opA, -1), (retCs, TokenName ("MREX" <> opA), 1)]
                }
          )
      )
  , mintCase
      "RetireOperator: a second retired name minted"
      Reject
      ( retireWith
          ( \t ->
              t
                { outputs = [retRootOut (Just opA), retNodeOut opA Nothing 900_000_000 unlock, TxOut wallet (value 2_000_000 [(retCs, retNode opB, 1)]) NoOutputDatum Nothing]
                , mint = [(activeCs, activeNode opA, -1), (retCs, retNode opA, 1), (retCs, retNode opB, 1)]
                }
          )
      )
  , mintCase
      "RetireOperator: the hub index is -1"
      Reject
      (withRetire (\t -> Constr 2 [bData opA, I unlock, I (-1), I 0, I 1, I (redeemerIndex t (Minting activeCs))]) (activeRetireWith opA (bool False)) retireBase)
  , mintCase
      "RetireOperator: the hub at another script"
      Reject
      (retireWith (\t -> t {referenceInputs = [TxInInfo hubRef hubOut {txOutAddress = scriptAddress otherHash}]}))
  , mintCase
      "RetireOperator: the active redeemer index is past the end"
      Reject
      (withRetire (\t -> Constr 2 [bData opA, I unlock, I (refIndex t hubRef), I 0, I 1, I 3]) (activeRetireWith opA (bool False)) retireBase)
  , mintCase "RetireOperator: the inserted output index is past the end" Reject (withRetire (retireOf opA unlock 0 2) (activeRetireWith opA (bool False)) retireBase)
  , mintCase
      "RetireOperator with an extra field"
      (ShapeOnly "the extra field is read by no script and reaches no output; the six fields are read and checked")
      (withRetire (\t -> Constr 2 [bData opA, I unlock, I (refIndex t hubRef), I 0, I 1, I (redeemerIndex t (Minting activeCs)), I 0]) (activeRetireWith opA (bool False)) retireBase)
  , mintCase
      "RetireOperator: the active redeemer has an extra field"
      (ShapeOnly "fields 0 and 5 are read and checked, with the meaning the active policy gives them; the extra field is read by no script and reaches no output")
      (withRetire (retireOf opA unlock 0 1) (\t -> Constr 3 [bData opA, I (refIndex t hubRef), toData activeAnchorRef, I 0, I (redeemerIndex t (Minting retCs)), bool False, Constr 0 [I 0], I 0]) retireBase)
  , mintCase
      "RetireOperator: the spent anchor datum with an extra field"
      (ShapeOnly "a spent datum is read by position (D1); the extra field is read by no script, and the continued anchor and the new node are written in full without it")
      (retireWith (\t -> t {inputs = [TxInInfo rootRef (elementOut retAddr retCs 2_000_000 retRoot (Constr 0 [Constr 0 [B ""], link Nothing, I 9]))]}))
  ]

-- Mint: RecoverOperatorBond ---------------------------------------------------------------

recoverOf :: BuiltinByteString -> TxOutRef -> Integer -> Data
recoverOf op anchor out = Constr 3 [bData op, toData anchor, I out]

recoverBase :: Tx
recoverBase =
  emptyTx
    { inputs = [TxInInfo rootRef (retRootOut (Just opA)), TxInInfo nodeRef (retNodeOut opA Nothing 900_000_000 unlock)]
    , outputs = [retRootOut Nothing]
    , mint = [(retCs, retNode opA, -1)]
    , validRange = range 6_000_000 6_100_000
    , signatories = [PubKeyHash opA]
    }

withOwn :: Data -> Tx -> Tx
withOwn own = tie (\t -> (Minting retCs, own) : listSpends t)

recoverTx :: Tx
recoverTx = withOwn (recoverOf opA rootRef 0) recoverBase

recoverCases :: [Case]
recoverCases =
  [ mintCase "RecoverOperatorBond after the unlock time" Accept recoverTx
  , mintCase
      "RecoverOperatorBond after a node anchor, among other inputs, an exclusive lower bound at the unlock time"
      Accept
      ( withOwn
          (recoverOf opA nodeRef 1)
          recoverBase
            { inputs = [walletIn walletRef, TxInInfo nodeRef (retNodeOut opLow (Just opA) 800_000_000 3), TxInInfo laterRef (retNodeOut opA (Just opC) 900_000_000 unlock)]
            , outputs = [walletOut, retNodeOut opLow (Just opC) 800_000_000 3]
            , validRange = Interval (LowerBound (Finite (POSIXTime unlock)) False) (UpperBound PosInf True)
            }
      )
  , mintCase "RecoverOperatorBond: not signed by the operator" Reject recoverTx {signatories = [PubKeyHash opB]}
  , mintCase "RecoverOperatorBond: an inclusive lower bound at the unlock time" Reject recoverTx {validRange = range unlock 6_100_000}
  , mintCase
      "RecoverOperatorBond: a range from negative infinity"
      Reject
      recoverTx {validRange = Interval (LowerBound NegInf True) (UpperBound (Finite (POSIXTime 6_100_000)) False)}
  , mintCase "RecoverOperatorBond: another operator's node" Reject (withOwn (recoverOf opB rootRef 0) recoverBase {signatories = [PubKeyHash opB]})
  , mintCase "RecoverOperatorBond: the anchor loses lovelace" Reject recoverTx {outputs = [elementOut retAddr retCs 1_000_000 retRoot (rootDatum Nothing)]}
  , mintCase
      "RecoverOperatorBond: the removed node under a name outside the namespace"
      Reject
      ( withOwn
          (recoverOf opA rootRef 0)
          recoverBase
            { inputs = [TxInInfo rootRef (retRootOut (Just opA)), TxInInfo nodeRef (elementOut retAddr retCs 900_000_000 (TokenName ("MREX" <> opA)) (Constr 0 [Constr 1 [Constr 0 [I unlock]], link Nothing]))]
            , mint = [(retCs, TokenName ("MREX" <> opA), -1)]
            }
      )
  , mintCase
      "RecoverOperatorBond: the continued anchor under another name"
      Reject
      recoverTx {outputs = [elementOut retAddr retCs 2_000_000 (retNode opC) (rootDatum Nothing)]}
  , mintCase
      "RecoverOperatorBond: the anchor does not link to the removed node"
      Reject
      recoverTx {inputs = [TxInInfo rootRef (retRootOut (Just opB)), TxInInfo nodeRef (retNodeOut opA Nothing 900_000_000 unlock)]}
  , mintCase "RecoverOperatorBond: the continued anchor keeps the link" Reject recoverTx {outputs = [retRootOut (Just opA)]}
  , mintCase
      "RecoverOperatorBond with an extra field"
      (ShapeOnly "the extra field is read by no script and reaches no output; the three fields are read and checked")
      (withOwn (Constr 3 [bData opA, toData rootRef, I 0, I 0]) recoverBase)
  , mintCase
      "RecoverOperatorBond: the removed node data with an extra field"
      (ShapeOnly "a spent datum is read by position (D1); the unlock time is read and checked, the extra field is read by no script, and the node is burned")
      recoverTx {inputs = [TxInInfo rootRef (retRootOut (Just opA)), TxInInfo nodeRef (elementOut retAddr retCs 900_000_000 (retNode opA) (Constr 0 [Constr 1 [Constr 0 [I unlock, I 0]], link Nothing]))]}
  ]

-- Mint: SlashOperator -----------------------------------------------------------------------

blockName :: TokenName
blockName = TokenName ("MBLC" <> bytes 28 0x0d)

-- | `SlashOperator { SlashingArguments { slashed_operator, hub index, anchor, output index, reason } }`.
slashOf :: BuiltinByteString -> (Tx -> Data) -> Tx -> Data
slashOf op reason t = slashAt (refIndex t hubRef) op reason t

-- | 'slashOf' with the hub index given.
slashAt :: Integer -> BuiltinByteString -> (Tx -> Data) -> Tx -> Data
slashAt hubIndex op reason t = Constr 4 [Constr 0 [bData op, I hubIndex, toData rootRef, I 0, reason t]]

badState :: Tx -> Data
badState t = Constr 0 [I (redeemerIndex t (Minting sqCs))]

-- | `RemoveFraudulentBlockHeader` naming the operator, with the given slashing approach.
removeFraud :: BuiltinByteString -> Data -> Data
removeFraud op approach = Constr 3 [I 0, bData op, B (BS.replicate 32 0x0f), approach, I 0, Constr 0 [Constr 0 [B (BS.replicate 32 0x40), I 0], I 0]]

slashRetired :: Tx -> Data
slashRetired t = Constr 1 [I (redeemerIndex t (Minting retCs))]

withSlash :: (Tx -> Data) -> (Tx -> Data) -> Tx -> Tx
withSlash own sq = tie (\t -> [(Minting retCs, own t), (Minting sqCs, sq t)] <> listSpends t)

slashBase :: Tx
slashBase =
  emptyTx
    { inputs = [TxInInfo rootRef (retRootOut (Just opA)), TxInInfo nodeRef (retNodeOut opA Nothing 900_000_000 unlock)]
    , referenceInputs = [TxInInfo hubRef hubOut]
    , outputs = [retRootOut Nothing]
    , fee = 500_000_000
    , mint = [(sqCs, blockName, -1), (retCs, retNode opA, -1)]
    }

slashTx :: Tx
slashTx = withSlash (slashOf opA badState) (removeFraud opA . slashRetired) slashBase

slashWith :: (Tx -> Tx) -> Tx
slashWith f = withSlash (slashOf opA badState) (removeFraud opA . slashRetired) (f slashBase)

-- | The slashed node holding the given lovelace, with the given fee.
slashHolding :: Integer -> Integer -> Tx
slashHolding lovelace fee = slashWith (\t -> t {inputs = [TxInInfo rootRef (retRootOut (Just opA)), TxInInfo nodeRef (retNodeOut opA Nothing lovelace unlock)], fee = fee})

-- Lost defense

caseId :: BuiltinByteString
caseId = bytes 32 0xca

receiptName :: BuiltinByteString -> TokenName
receiptName defender = TokenName (Builtins.blake2b_256 (caseId <> defender))

receiptDatum :: BuiltinByteString -> Data -> Data
receiptDatum defender outcome = Constr 0 [bData caseId, bData defender, outcome, bData claimant]

challengerWins, neitherClaimValid :: Data
challengerWins = Constr 1 []
neitherClaimValid = Constr 2 []

receiptIn :: TokenName -> Data -> TxInInfo
receiptIn name datum = TxInInfo receiptRef (TxOut (scriptAddress otherHash) (value 2_000_000 [(receiptCs, name, 1)]) (inline datum) Nothing)

-- | A 27-byte operator key.
op27 :: BuiltinByteString
op27 = bytes 27 0xa1

receiptHashOfDatum :: DatumHash
receiptHashOfDatum = DatumHash (bytes 32 0x0c)

lostDefense :: Tx -> Data
lostDefense t = Constr 1 [I (inputIndex t receiptRef)]

lostBase :: Tx
lostBase =
  slashBase
    { inputs = [receiptIn (receiptName opA) (receiptDatum opA challengerWins), TxInInfo rootRef (retRootOut (Just opA)), TxInInfo nodeRef (retNodeOut opA Nothing 900_000_000 unlock)]
    , outputs = [retRootOut Nothing, bountyOut claimant 400_000_000]
    , mint = [(retCs, retNode opA, -1), (receiptCs, receiptName opA, -1)]
    }

withLost :: (Tx -> Data) -> Tx -> Tx
withLost own = tie (\t -> [(Minting retCs, own t), (Minting receiptCs, Constr 0 []), (Spending receiptRef, Constr 0 [])] <> listSpends t)

lostTx :: Tx
lostTx = withLost (slashOf opA lostDefense) lostBase

lostWith :: (Tx -> Tx) -> Tx
lostWith f = withLost (slashOf opA lostDefense) (f lostBase)

lostReceipt :: TokenName -> Data -> Tx
lostReceipt name datum = lostWith (\t -> t {inputs = receiptIn name datum : drop 1 t.inputs})

treasury :: Address
treasury = scriptAddress (hash28 0x88)

neitherTx :: Address -> Tx
neitherTx payee = lostWith $ \t ->
  t
    { inputs = receiptIn (receiptName opA) (receiptDatum opA neitherClaimValid) : drop 1 t.inputs
    , outputs = [retRootOut Nothing, TxOut payee (adaValue 400_000_000) NoOutputDatum Nothing]
    }

slashCases :: [Case]
slashCases =
  [ mintCase "SlashOperator for a bad state, the full bond" Accept slashTx
  , mintCase "SlashOperator for a bad state, the penalised tranche" Accept (slashHolding 800_000_000 400_000_000)
  , mintCase "SlashOperator for a bad state, the tranche with an excess" Accept (slashHolding 850_000_000 450_000_000)
  , mintCase "SlashOperator for a bad state, more than the bond" Accept (slashHolding 1_000_000_000 500_000_000)
  , mintCase "SlashOperator for a lost defense, the bounty to the claimant" Accept lostTx
  , mintCase "SlashOperator neither claim valid pays script" Accept (withParams treasury Nothing (neitherTx treasury))
  , mintCase "SlashOperator neither claim valid pays key" Accept (withParams wallet Nothing (neitherTx wallet))
  , mintCase "SlashOperator neither claim valid refuses old treasury" Reject (withParams wallet Nothing (neitherTx treasury))
  , mintCase "SlashOperator neither claim valid needs parameters" Reject (neitherTx treasury)
  , mintCase
      "SlashOperator for a lost defense with no hub oracle at the index"
      (ShapeOnly "the retired directory's LostDefense arm reads its receipt policy from a validator parameter, not the hub oracle, so hub_oracle_ref_input_index is unused (D1)")
      (withLost (slashAt 0 opA lostDefense) lostBase {referenceInputs = []})
  , mintCase "SlashOperator: the fee one lovelace over" Reject (slashHolding 900_000_000 500_000_001)
  , mintCase "SlashOperator: the penalised tranche's fee one lovelace under" Reject (slashHolding 800_000_000 399_999_999)
  , mintCase "SlashOperator: the node below the penalised tranche" Reject (slashHolding 799_999_999 399_999_999)
  , mintCase "SlashOperator: the removed node is another operator's" Reject (withSlash (slashOf opB badState) (removeFraud opB . slashRetired) slashBase)
  , mintCase
      "SlashOperator: the state-queue redeemer is another arm"
      Reject
      (withSlash (slashOf opA badState) (const (Constr 4 [I 0, bData opA, B (BS.replicate 32 0x0f), Constr 1 [I 0], I 0, Constr 0 [Constr 0 [B (BS.replicate 32 0x40), I 0], I 0]])) slashBase)
  , mintCase "SlashOperator: the state queue names another operator" Reject (withSlash (slashOf opA badState) (removeFraud opB . slashRetired) slashBase)
  , mintCase "SlashOperator: the state queue slashes an active operator" Reject (withSlash (slashOf opA badState) (const (removeFraud opA (Constr 0 [I 0]))) slashBase)
  , mintCase "SlashOperator: the state queue slashes nothing" Reject (withSlash (slashOf opA badState) (const (removeFraud opA (Constr 2 [I 0, I 0]))) slashBase)
  , mintCase
      "SlashOperator: the index names a fraud removal of another policy"
      Reject
      ( tie
          ( \t ->
              [ (Minting retCs, slashOf opA (\t' -> Constr 0 [I (redeemerIndex t' (Minting otherCs))]) t)
              , (Minting sqCs, removeFraud opA (slashRetired t))
              , (Minting otherCs, removeFraud opA (slashRetired t))
              ]
                <> listSpends t
          )
          slashBase {mint = [(sqCs, blockName, -1), (retCs, retNode opA, -1), (otherCs, TokenName "x", 1)]}
      )
  , mintCase "SlashOperator: the state-queue redeemer index is -1" Reject (withSlash (slashOf opA (const (Constr 0 [I (-1)]))) (removeFraud opA . slashRetired) slashBase)
  , mintCase
      "SlashOperator: the hub names another state queue"
      Reject
      (slashWith (\t -> t {referenceInputs = [TxInInfo hubRef hubOut {txOutDatum = inline (hubDatumWith activeHash otherHash)}]}))
  , mintCase "SlashOperator: a bad-state slash with no hub oracle" Reject (withSlash (slashAt 0 opA badState) (removeFraud opA . slashRetired) slashBase {referenceInputs = []})
  , mintCase "SlashOperator: reason constructor 2" Reject (withSlash (slashOf opA (const (Constr 2 [I 0]))) (removeFraud opA . slashRetired) slashBase)
  , mintCase "SlashOperator: the anchor loses lovelace" Reject (slashWith (\t -> t {outputs = [elementOut retAddr retCs 1_999_999 retRoot (rootDatum Nothing)]}))
  , mintCase
      "SlashOperator: the receipt is not burned"
      Reject
      (tie (\t -> [(Minting retCs, slashOf opA lostDefense t), (Spending receiptRef, Constr 0 [])] <> listSpends t) lostBase {mint = [(retCs, retNode opA, -1)]})
  , mintCase
      "SlashOperator: the receipt names another defender"
      Reject
      ( lostWith
          ( \t ->
              t
                { inputs = receiptIn (receiptName opB) (receiptDatum opB challengerWins) : drop 1 t.inputs
                , mint = [(retCs, retNode opA, -1), (receiptCs, receiptName opB, -1)]
                }
          )
      )
  , mintCase
      "SlashOperator: the defender is not 28 bytes"
      Reject
      ( withLost
          (slashOf op27 lostDefense)
          lostBase
            { inputs = [receiptIn (receiptName op27) (receiptDatum op27 challengerWins), TxInInfo rootRef (retRootOut (Just op27)), TxInInfo nodeRef (retNodeOut op27 Nothing 900_000_000 unlock)]
            , mint = [(retCs, retNode op27, -1), (receiptCs, receiptName op27, -1)]
            }
      )
  , mintCase
      "SlashOperator: the receipt datum by hash"
      Reject
      ( lostWith
          ( \t ->
              t
                { inputs = TxInInfo receiptRef (TxOut (scriptAddress otherHash) (value 2_000_000 [(receiptCs, receiptName opA, 1)]) (OutputDatumHash receiptHashOfDatum) Nothing) : drop 1 t.inputs
                , datums = [(receiptHashOfDatum, Datum (dataToBuiltinData (receiptDatum opA challengerWins)))]
                }
          )
      )
  , mintCase
      "SlashOperator: the receipt input holds two receipt tokens"
      Reject
      (lostWith (\t -> t {inputs = TxInInfo receiptRef (TxOut (scriptAddress otherHash) (value 2_000_000 [(receiptCs, receiptName opA, 2)]) (inline (receiptDatum opA challengerWins)) Nothing) : drop 1 t.inputs}))
  , mintCase "SlashOperator: the receipt token under another name" Reject (lostReceipt (receiptName opB) (receiptDatum opA challengerWins))
  , mintCase "SlashOperator: the receipt's case id is short" Reject (lostReceipt (receiptName opA) (Constr 0 [bData (bytes 31 0xca), bData opA, challengerWins, bData claimant]))
  , mintCase "SlashOperator: the lost-defense bounty missing" Reject (lostWith (\t -> t {outputs = [retRootOut Nothing, walletOut]}))
  , mintCase
      "SlashOperator: neither claim valid, the bounty to the claimant"
      Reject
      (withParams treasury Nothing (lostReceipt (receiptName opA) (receiptDatum opA neitherClaimValid)))
  , mintCase "SlashOperator: the receipt index is -1" Reject (withLost (slashOf opA (const (Constr 1 [I (-1)]))) lostBase)
  , mintCase
      "SlashOperator with an extra field"
      (ShapeOnly "the extra field is read by no script and reaches no output; the slashing arguments are read and checked")
      (withSlash (\t -> Constr 4 [Constr 0 [bData opA, I (refIndex t hubRef), toData rootRef, I 0, badState t], I 0]) (removeFraud opA . slashRetired) slashBase)
  , mintCase
      "SlashOperator: the slashing arguments with an extra field"
      (ShapeOnly "the five fields are read and checked, fields 0 and 4 with the meaning the state-queue removal yield gives them; the extra field is read by no script and reaches no output")
      (withSlash (\t -> Constr 4 [Constr 0 [bData opA, I (refIndex t hubRef), toData rootRef, I 0, badState t, I 0]]) (removeFraud opA . slashRetired) slashBase)
  , mintCase
      "SlashOperator: the state-queue redeemer with an extra field"
      (ShapeOnly "fields 1 and 3 are read and checked, with the meaning the state queue gives them; the extra field is read by no script and reaches no output")
      (withSlash (slashOf opA badState) (\t -> Constr 3 [I 0, bData opA, B (BS.replicate 32 0x0f), slashRetired t, I 0, Constr 0 [Constr 0 [B (BS.replicate 32 0x40), I 0], I 0], I 0]) slashBase)
  , mintCase
      "SlashOperator: the receipt datum with an extra field"
      (ShapeOnly "a spent datum is read by position (D1); its four fields are read and checked, the extra field is read by no script, and the receipt is burned")
      (lostReceipt (receiptName opA) (Constr 0 [bData caseId, bData opA, challengerWins, bData claimant, I 0]))
  ]

-- Mint: purposes -------------------------------------------------------------------

mintElseCases :: [Case]
mintElseCases =
  [ Case {name = "spending purpose", params = mintParams, scriptContext = spendingContext recoverTx rootRef, expect = Reject}
  , Case
      { name = "rewarding purpose"
      , params = mintParams
      , scriptContext = rewardingContext recoverTx {withdrawals = [(retCred, 0)], redeemers = (Rewarding retCred, recoverOf opA rootRef 0) : recoverTx.redeemers} retCred
      , expect = Reject
      }
  ]
  where
    retCred = ScriptCredential (ScriptHash retHash)

mintCases :: [Case]
mintCases =
  initDeinitCases
    <> retireCases
    <> recoverCases
    <> slashCases
    <> [mintCase "mint redeemer constructor 5" Reject (withRetRedeemer (Constr 5 []) recoverTx)]
