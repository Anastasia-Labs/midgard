module Validators.FeeAccounts (tests) where

import Data.ByteString qualified as BS
import Data.List (elemIndex, nub, sort)
import Data.Maybe (fromMaybe)
import Data.Word (Word8)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx

-- Names and addresses ------------------------------------------------------------

bytes :: Int -> Word8 -> BuiltinByteString
bytes n w = toBuiltin (BS.replicate n w)

hash28 :: Word8 -> BuiltinByteString
hash28 = bytes 28

bData :: BuiltinByteString -> Data
bData = B . fromBuiltin

feeHash, feeSpendHash, sqHash, hubHash, reserveHash, otherHash :: BuiltinByteString
feeHash = hash28 0x33
feeSpendHash = hash28 0x35
sqHash = hash28 0x22
hubHash = hash28 0x11
reserveHash = hash28 0x44
otherHash = hash28 0x55

feeCs, sqCs, hubCs, otherCs :: CurrencySymbol
feeCs = CurrencySymbol feeHash
sqCs = CurrencySymbol sqHash
hubCs = CurrencySymbol hubHash
otherCs = CurrencySymbol otherHash

opA, opB, opC :: BuiltinByteString
opA = hash28 0xa1
opB = hash28 0xb2
opC = hash28 0xc3

rootName, hubName, lockName, blockName :: TokenName
rootName = TokenName "MIDGARD_FEE_ACCOUNTS"
hubName = TokenName "MIDGARD_HUB_ORACLE"
lockName = TokenName "MIDGARD_CORRECTION_LOCK"
blockName = TokenName ("MBLC" <> bytes 28 0x0d)

nodeName :: BuiltinByteString -> TokenName
nodeName op = TokenName ("MFEE" <> op)

-- | A fee-list NFT name outside both the root key and the node namespace.
outsideName :: TokenName
outsideName = outsideNameOf opA

-- | 'nodeName' with a prefix one byte off, which @bytearray.drop@ still strips to the key.
outsideNameOf :: BuiltinByteString -> TokenName
outsideNameOf op = TokenName ("MFEX" <> op)

scriptAddress :: BuiltinByteString -> Address
scriptAddress h = Address (ScriptCredential (ScriptHash h)) Nothing

feeAddr, stakedFeeAddr, wallet :: Address
feeAddr = scriptAddress feeSpendHash
stakedFeeAddr = Address (ScriptCredential (ScriptHash feeSpendHash)) (Just (StakingHash (PubKeyCredential (PubKeyHash opB))))
wallet = Address (PubKeyCredential (PubKeyHash (hash28 0x77))) Nothing

refAt :: Word8 -> Integer -> TxOutRef
refAt w = TxOutRef (TxId (bytes 32 w))

inline :: Data -> OutputDatum
inline d = OutputDatum (Datum (dataToBuiltinData d))

-- Elements -----------------------------------------------------------------------

link :: Maybe BuiltinByteString -> Data
link = maybe (Constr 1 []) (\k -> Constr 0 [bData k])

rootDatum :: Maybe BuiltinByteString -> Data
rootDatum l = Constr 0 [Constr 0 [B ""], link l]

nodeData :: Integer -> Data
nodeData n = Constr 0 [I n]

nodeDatum :: Maybe BuiltinByteString -> Integer -> Data
nodeDatum l n = Constr 0 [Constr 1 [nodeData n], link l]

elementOutAt :: Address -> Integer -> TokenName -> Data -> TxOut
elementOutAt address lovelace name datum = TxOut address (value lovelace [(feeCs, name, 1)]) (inline datum) Nothing

elementOut :: Integer -> TokenName -> Data -> TxOut
elementOut = elementOutAt feeAddr

rootOut :: Maybe BuiltinByteString -> TxOut
rootOut l = elementOut 2_000_000 rootName (rootDatum l)

nodeOut :: BuiltinByteString -> Maybe BuiltinByteString -> Integer -> TxOut
nodeOut op l n = elementOut 2_000_000 (nodeName op) (nodeDatum l n)

withReferenceScript :: TxOut -> TxOut
withReferenceScript o = o {txOutReferenceScript = Just (ScriptHash otherHash)}

walletOut :: TxOut
walletOut = TxOut wallet (adaValue 3_000_000) NoOutputDatum Nothing

walletIn :: TxOutRef -> TxInInfo
walletIn ref = TxInInfo ref (TxOut wallet (adaValue 5_000_000) NoOutputDatum Nothing)

-- A state-queue block input, as a merge spends it: not a fee-list element.
blockIn :: TxOutRef -> TxInInfo
blockIn ref = TxInInfo ref (TxOut (scriptAddress sqHash) (value 3_000_000 [(sqCs, blockName, 1)]) (inline (Constr 0 [])) Nothing)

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

-- | Sets the redeemers from the finished transaction, so they can name indices in it.
tie :: (Tx -> [(ScriptPurpose, Data)]) -> Tx -> Tx
tie f tx = let t = tx {redeemers = f t} in t

-- Redeemers --------------------------------------------------------------------------

mergeRedeemer :: [Data] -> Data
mergeRedeemer credits = Constr 5 [I 0, B "\x02\x03", I 9, I 9, Constr 1 [], List credits]

creditExisting :: Integer -> Integer -> Data
creditExisting i r = Constr 0 [I i, I r]

createCredit :: Integer -> Data
createCredit r = Constr 1 [I r]

listStateTransition :: Data
listStateTransition = Constr 0 []

creditFees :: Integer -> Integer -> Integer -> Data
creditFees amount out sq = Constr 1 [I amount, I out, I sq]

claimFees :: Integer -> Data
claimFees out = Constr 2 [I out]

claimL2Fees :: Integer -> Integer -> Data
claimL2Fees input authorized = Constr 2 [I 0, I input, I 1, I authorized, List [I 1]]

initR :: Integer -> Data
initR i = Constr 0 [I i]

deinitR :: Data
deinitR = Constr 1 []

createAndCredit :: BuiltinByteString -> Integer -> Integer -> Integer -> Integer -> Data
createAndCredit op amount anchor inserted sq = Constr 2 [bData op, I amount, I anchor, I inserted, I sq]

closeEmpty :: TxOutRef -> Integer -> Data
closeEmpty ref out = Constr 3 [toData ref, I out]

-- Cases ------------------------------------------------------------------------------

spendParams, mintParams :: [Data]
spendParams = [bData feeHash, bData sqHash, bData reserveHash]
mintParams = [bData hubHash, bData sqHash]

feeRef, rootRef, nodeRef, walletRef, blockRef, laterRef, earlyRef :: TxOutRef
earlyRef = refAt 0x10 0
feeRef = refAt 0x66 0
rootRef = refAt 0x60 0
nodeRef = refAt 0x70 1
walletRef = refAt 0x20 0
blockRef = refAt 0x40 2
laterRef = refAt 0xf0 0

spendCase :: String -> Expect -> Tx -> Case
spendCase label verdict tx =
  Case {name = label, params = spendParams, scriptContext = spendingContext tx feeRef, expect = verdict}

mintCase :: String -> Expect -> Tx -> Case
mintCase label verdict tx =
  Case {name = label, params = mintParams, scriptContext = mintingContext tx feeCs, expect = verdict}

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "fee_accounts"
    [ differentialPort ledger "fee_accounts.spend.spend" spendCases
    , differentialPort ledger "fee_accounts.mint.mint" mintCases
    , differentialPort ledger "fee_accounts.spend.else" spendPurposeCases
    , differentialPort ledger "fee_accounts.mint.else" mintPurposeCases
    ]

-- Spend: CreditFees ---------------------------------------------------------------------

-- | The merge's redeemers for a credit of the node at 'feeRef'.
creditRedeemers :: (Tx -> Data) -> (Tx -> [Data]) -> Tx -> [(ScriptPurpose, Data)]
creditRedeemers own credits t =
  [ (Minting sqCs, mergeRedeemer (credits t))
  , (Spending feeRef, own t)
  ]

ownCredit :: Tx -> [Data]
ownCredit t = [creditExisting (inputIndex t feeRef) (redeemerIndex t (Spending feeRef))]

creditOf :: Integer -> Integer -> Tx -> Data
creditOf amount out t = creditFees amount out (redeemerIndex t (Minting sqCs))

creditBase :: Tx
creditBase =
  emptyTx
    { inputs = [TxInInfo feeRef (nodeOut opA Nothing 10_000)]
    , outputs = [nodeOut opA Nothing 17_500]
    , mint = [(sqCs, blockName, -1)]
    }

creditTx :: Tx
creditTx = tie (creditRedeemers (creditOf 7_500 0) ownCredit) creditBase

-- | The credit transaction with other outputs, its redeemers as in 'creditTx'.
creditWithOutputs :: [TxOut] -> Tx
creditWithOutputs os = tie (creditRedeemers (creditOf 7_500 0) ownCredit) creditBase {outputs = os}

-- | A merge with two producers: another node is credited first, then this one.
creditTwoTx :: Tx
creditTwoTx =
  tie
    ( creditRedeemers
        (creditOf 7_500 1)
        ( \t ->
            [ creditExisting (inputIndex t nodeRef) (redeemerIndex t (Spending nodeRef))
            , creditExisting (inputIndex t feeRef) (redeemerIndex t (Spending feeRef))
            ]
        )
        <> (\t -> [(Spending nodeRef, creditFees 1_000 0 (redeemerIndex t (Minting sqCs)))])
    )
    creditBase
      { inputs =
          [ walletIn walletRef
          , blockIn blockRef
          , TxInInfo feeRef (nodeOut opB (Just opC) 10_000)
          , TxInInfo nodeRef (nodeOut opA (Just opB) 4)
          ]
      , outputs = [nodeOut opA (Just opB) 1_004, nodeOut opB (Just opC) 17_500, walletOut]
      , withdrawals = [(ScriptCredential (ScriptHash otherHash), 0)]
      }

-- | A merge with two producers: this node is credited first, then the node it links to.
creditFirstTx :: Tx
creditFirstTx =
  tie
    ( creditRedeemers
        (creditOf 7_500 0)
        ( \t ->
            [ creditExisting (inputIndex t feeRef) (redeemerIndex t (Spending feeRef))
            , creditExisting (inputIndex t nodeRef) (redeemerIndex t (Spending nodeRef))
            ]
        )
        <> (\t -> [(Spending nodeRef, creditFees 1_000 1 (redeemerIndex t (Minting sqCs)))])
    )
    creditBase
      { inputs = [TxInInfo feeRef (nodeOut opA (Just opB) 10_000), TxInInfo nodeRef (nodeOut opB Nothing 4)]
      , outputs = [nodeOut opA (Just opB) 17_500, nodeOut opB Nothing 1_004]
      }

creditCases :: [Case]
creditCases =
  [ spendCase "CreditFees adds the credit to the only node" Accept creditTx
  , spendCase "CreditFees as the second of two credits, among other inputs and outputs" Accept creditTwoTx
  , spendCase "CreditFees as the first of two credits" Accept creditFirstTx
  , spendCase
      "CreditFees with more lovelace on the continued node"
      Accept
      (creditWithOutputs [elementOut 2_500_000 (nodeName opA) (nodeDatum Nothing 17_500)])
  , spendCase
      "CreditFees: the state-queue redeemer index names the own spend redeemer"
      Reject
      (tie (creditRedeemers (\t -> creditFees 7_500 0 (redeemerIndex t (Spending feeRef))) ownCredit) creditBase)
  , spendCase
      "CreditFees: state-queue redeemer index -1"
      Reject
      (tie (creditRedeemers (const (creditFees 7_500 0 (-1))) ownCredit) creditBase)
  , spendCase
      "CreditFees: state-queue redeemer index past the end"
      Reject
      (tie (creditRedeemers (const (creditFees 7_500 0 2)) ownCredit) creditBase)
  , spendCase
      "CreditFees: the index names a merge redeemer of another policy"
      Reject
      ( tie
          ( \t ->
              [ (Minting sqCs, mergeRedeemer (ownCredit t))
              , (Minting otherCs, mergeRedeemer (ownCredit t))
              , (Spending feeRef, creditFees 7_500 0 (redeemerIndex t (Minting otherCs)))
              ]
          )
          creditBase {mint = [(sqCs, blockName, -1), (otherCs, TokenName "x", 1)]}
      )
  , spendCase
      "CreditFees: the state-queue redeemer is not a merge"
      Reject
      ( tie
          (\t -> [(Minting sqCs, Constr 2 [I 0, I 0, I 0, bData opA, I 0, I 0]), (Spending feeRef, creditOf 7_500 0 t)])
          creditBase
      )
  , spendCase
      "CreditFees: the only credit names another input"
      Reject
      ( tie
          (creditRedeemers (creditOf 7_500 0) (\t -> [creditExisting (inputIndex t walletRef) 0]))
          creditBase {inputs = [walletIn walletRef, TxInInfo feeRef (nodeOut opA Nothing 10_000)]}
      )
  , spendCase
      "CreditFees: the only credit creates an account"
      Reject
      (tie (creditRedeemers (creditOf 7_500 0) (const [createCredit 0])) creditBase)
  , spendCase
      "CreditFees: no credit"
      Reject
      (tie (creditRedeemers (creditOf 7_500 0) (const [])) creditBase)
  , spendCase
      "CreditFees: the credit names the own input by index -1"
      Reject
      (tie (creditRedeemers (creditOf 7_500 0) (const [creditExisting (-1) 1])) creditBase)
  , spendCase
      "CreditFees: a credit's input index past the end comes first"
      Reject
      (tie (creditRedeemers (creditOf 7_500 0) (\t -> creditExisting 5 0 : ownCredit t)) creditBase)
  , spendCase
      "CreditFees: a fee-list token is minted"
      Reject
      ( tie
          (creditRedeemers (creditOf 7_500 0) ownCredit <> const [(Minting feeCs, Constr 0 [I 1])])
          creditBase {mint = [(sqCs, blockName, -1), (feeCs, nodeName opB, 1)]}
      )
  , spendCase "CreditFees: output index -1" Reject (tie (creditRedeemers (creditOf 7_500 (-1)) ownCredit) creditBase)
  , spendCase "CreditFees: output index past the end" Reject (tie (creditRedeemers (creditOf 7_500 1) ownCredit) creditBase)
  , spendCase "CreditFees: the output index names a wallet output" Reject (creditWithOutputs [walletOut, nodeOut opA Nothing 17_500])
  , spendCase "CreditFees: balance one too high" Reject (creditWithOutputs [nodeOut opA Nothing 17_501])
  , spendCase "CreditFees: balance unchanged" Reject (creditWithOutputs [nodeOut opA Nothing 10_000])
  , spendCase
      "CreditFees: continued node data with an extra field"
      Reject
      (creditWithOutputs [elementOut 2_000_000 (nodeName opA) (Constr 0 [Constr 1 [Constr 0 [I 17_500, I 0]], link Nothing])])
  , spendCase
      "CreditFees: continued element with an extra field"
      Reject
      (creditWithOutputs [elementOut 2_000_000 (nodeName opA) (Constr 0 [Constr 1 [nodeData 17_500], link Nothing, I 0])])
  , spendCase
      "CreditFees: continued link with an extra field"
      Reject
      (creditWithOutputs [elementOut 2_000_000 (nodeName opA) (Constr 0 [Constr 1 [nodeData 17_500], Constr 1 [I 0]])])
  , spendCase "CreditFees: continued node links elsewhere" Reject (creditWithOutputs [nodeOut opA (Just opB) 17_500])
  , spendCase
      "CreditFees: continued element is a root"
      Reject
      (creditWithOutputs [elementOut 2_000_000 (nodeName opA) (Constr 0 [Constr 0 [nodeData 17_500], link Nothing])])
  , spendCase
      "CreditFees: continued node under another NFT"
      Reject
      (creditWithOutputs [elementOut 2_000_000 (nodeName opB) (nodeDatum Nothing 17_500)])
  , spendCase
      "CreditFees: continued node at a staked address"
      Reject
      (creditWithOutputs [elementOutAt stakedFeeAddr 2_000_000 (nodeName opA) (nodeDatum Nothing 17_500)])
  , spendCase
      "CreditFees: continued node at another script"
      Reject
      (creditWithOutputs [elementOutAt (scriptAddress otherHash) 2_000_000 (nodeName opA) (nodeDatum Nothing 17_500)])
  , spendCase
      "CreditFees: continued node with less lovelace"
      Reject
      (creditWithOutputs [elementOut 1_999_999 (nodeName opA) (nodeDatum Nothing 17_500)])
  , spendCase
      "CreditFees: continued node with a reference script"
      Reject
      (creditWithOutputs [withReferenceScript (nodeOut opA Nothing 17_500)])
  , spendCase
      "CreditFees: continued node holds another token"
      Reject
      (creditWithOutputs [TxOut feeAddr (value 2_000_000 [(feeCs, nodeName opA, 1), (otherCs, TokenName "x", 1)]) (inline (nodeDatum Nothing 17_500)) Nothing])
  , spendCase
      "CreditFees: continued node with a datum hash"
      Reject
      ( (creditWithOutputs [TxOut feeAddr (value 2_000_000 [(feeCs, nodeName opA, 1)]) (OutputDatumHash datumHash) Nothing])
          {datums = [(datumHash, Datum (dataToBuiltinData (nodeDatum Nothing 17_500)))]}
      )
  , spendCase
      "CreditFees on the root"
      Reject
      ( tie
          (creditRedeemers (creditOf 7_500 0) ownCredit)
          creditBase {inputs = [TxInInfo feeRef (rootOut Nothing)], outputs = [rootOut Nothing]}
      )
  , spendCase
      "CreditFees on an input without the list NFT"
      Reject
      ( tie
          (creditRedeemers (creditOf 7_500 0) ownCredit)
          creditBase
            { inputs = [TxInInfo feeRef (TxOut feeAddr (adaValue 2_000_000) (inline (nodeDatum Nothing 10_000)) Nothing)]
            , outputs = [TxOut feeAddr (adaValue 2_000_000) (inline (nodeDatum Nothing 17_500)) Nothing]
            }
      )
  , spendCase
      "CreditFees on a root element holding NodeData"
      Accept
      ( tie
          (creditRedeemers (creditOf 7_500 0) ownCredit)
          creditBase
            { inputs = [TxInInfo feeRef (elementOut 2_000_000 rootName (rootHolding 10_000))]
            , outputs = [elementOut 2_000_000 rootName (rootHolding 17_500)]
            }
      )
  , spendCase
      "CreditFees: a root element under a node name"
      Reject
      ( tie
          (creditRedeemers (creditOf 7_500 0) ownCredit)
          creditBase
            { inputs = [TxInInfo feeRef (elementOut 2_000_000 (nodeName opA) (rootHolding 10_000))]
            , outputs = [elementOut 2_000_000 (nodeName opA) (rootHolding 17_500)]
            }
      )
  , spendCase
      "CreditFees: a node under a name outside the namespace"
      Reject
      ( tie
          (creditRedeemers (creditOf 7_500 0) ownCredit)
          creditBase
            { inputs = [TxInInfo feeRef (elementOut 2_000_000 outsideName (nodeDatum Nothing 10_000))]
            , outputs = [elementOut 2_000_000 outsideName (nodeDatum Nothing 17_500)]
            }
      )
  , spendCase
      "CreditFees: the credit's redeemer index of the wrong kind"
      (ShapeOnly "the merge yield reads that index as an integer and refuses it; it is not read here")
      (tie (creditRedeemers (creditOf 7_500 0) (\t -> [Constr 0 [I (inputIndex t feeRef), B ""]])) creditBase)
  , spendCase
      "CreditFees with an extra field"
      (ShapeOnly "the extra field is never read; the three fields are read and checked")
      (tie (creditRedeemers (\t -> Constr 1 [I 7_500, I 0, I (redeemerIndex t (Minting sqCs)), I 0]) ownCredit) creditBase)
  , spendCase
      "CreditFees: the merge redeemer has an extra field"
      (ShapeOnly "state_queue.mint, which runs with this redeemer (L17), and the merge yield read it; the fee credits are read here")
      ( tie
          (\t -> [(Minting sqCs, Constr 5 [I 0, B "\x02\x03", I 9, I 9, Constr 1 [], List (ownCredit t), I 0]), (Spending feeRef, creditOf 7_500 0 t)])
          creditBase
      )
  , spendCase
      "CreditFees: an unknown credit before the own one"
      (ShapeOnly "the merge yield, which validates every credit, refuses a credit of any other constructor")
      (tie (creditRedeemers (creditOf 7_500 0) (\t -> Constr 7 [] : ownCredit t)) creditBase)
  , spendCase
      "CreditFees: spent node datum with an extra field"
      (ShapeOnly "a spent datum is read by position (D1); the continued node is checked in full")
      ( tie
          (creditRedeemers (creditOf 7_500 0) ownCredit)
          creditBase {inputs = [TxInInfo feeRef (elementOut 2_000_000 (nodeName opA) (Constr 0 [Constr 1 [nodeData 10_000], link Nothing, I 9]))]}
      )
  ]

datumHash :: DatumHash
datumHash = DatumHash (bytes 32 0x0b)

{- | A root element whose data is @NodeData@: no list holds one (@Init@ writes
@B ""@), but it isolates the root-key check of the data update.
-}
rootHolding :: Integer -> Data
rootHolding n = Constr 0 [Constr 0 [nodeData n], link Nothing]

-- Spend: ClaimFees --------------------------------------------------------------------

reserveCredential, keyCredential :: Credential
reserveCredential = ScriptCredential (ScriptHash reserveHash)
keyCredential = PubKeyCredential (PubKeyHash reserveHash)

claimRedeemers :: (Tx -> Data) -> Data -> Tx -> [(ScriptPurpose, Data)]
claimRedeemers observer own t = [(Rewarding reserveCredential, observer t), (Spending feeRef, own)]

ownClaim :: Integer -> Tx -> Data
ownClaim authorized t = claimL2Fees (inputIndex t feeRef) authorized

claimBase :: Tx
claimBase =
  emptyTx
    { inputs = [TxInInfo feeRef (nodeOut opA Nothing 25_000_000)]
    , outputs = [nodeOut opA Nothing 0]
    , withdrawals = [(reserveCredential, 0)]
    , signatories = [PubKeyHash opA]
    }

claimTx :: Tx
claimTx = tie (claimRedeemers (ownClaim 25_000_000) (claimFees 0)) claimBase

claimWith :: Tx -> Tx
claimWith = tie (claimRedeemers (ownClaim 25_000_000) (claimFees 0))

claimCases :: [Case]
claimCases =
  [ spendCase "ClaimFees sweeps the balance to zero" Accept claimTx
  , spendCase
      "ClaimFees among other inputs, the node continued second, more lovelace"
      Accept
      ( tie
          (claimRedeemers (ownClaim 25_000_000) (claimFees 1))
          claimBase
            { inputs = [walletIn walletRef, TxInInfo feeRef (nodeOut opA (Just opC) 25_000_000), walletIn laterRef]
            , outputs = [walletOut, elementOut 2_100_000 (nodeName opA) (nodeDatum (Just opC) 0)]
            , withdrawals = [(ScriptCredential (ScriptHash otherHash), 0), (reserveCredential, 0)]
            , signatories = [PubKeyHash opC, PubKeyHash opA]
            }
      )
  , spendCase "ClaimFees: authorised amount differs" Reject (tie (claimRedeemers (ownClaim 24_999_999) (claimFees 0)) claimBase)
  , spendCase "ClaimFees: continued balance not zero" Reject (claimWith claimBase {outputs = [nodeOut opA Nothing 1]})
  , spendCase
      "ClaimFees: the observer names another input"
      Reject
      ( tie
          (claimRedeemers (\t -> claimL2Fees (inputIndex t walletRef) 25_000_000) (claimFees 0))
          claimBase {inputs = [walletIn walletRef, TxInInfo feeRef (nodeOut opA Nothing 25_000_000)]}
      )
  , spendCase "ClaimFees: observer input index -1" Reject (tie (claimRedeemers (const (claimL2Fees (-1) 25_000_000)) (claimFees 0)) claimBase)
  , spendCase "ClaimFees: observer input index past the end" Reject (tie (claimRedeemers (const (claimL2Fees 1 25_000_000)) (claimFees 0)) claimBase)
  , spendCase "ClaimFees: output index -1" Reject (tie (claimRedeemers (ownClaim 25_000_000) (claimFees (-1))) claimBase)
  , spendCase "ClaimFees: continued node links elsewhere" Reject (claimWith claimBase {outputs = [nodeOut opA (Just opB) 0]})
  , spendCase
      "ClaimFees: continued node at another script"
      Reject
      (claimWith claimBase {outputs = [elementOutAt (scriptAddress otherHash) 2_000_000 (nodeName opA) (nodeDatum Nothing 0)]})
  , spendCase
      "ClaimFees: continued node under another NFT"
      Reject
      (claimWith claimBase {outputs = [elementOut 2_000_000 (nodeName opB) (nodeDatum Nothing 0)]})
  , spendCase
      "ClaimFees: continued node data with an extra field"
      Reject
      (claimWith claimBase {outputs = [elementOut 2_000_000 (nodeName opA) (Constr 0 [Constr 1 [Constr 0 [I 0, I 0]], link Nothing])]})
  , spendCase "ClaimFees: operator has not signed" Reject (claimWith claimBase {signatories = [PubKeyHash opB]})
  , spendCase
      "ClaimFees on the root"
      Reject
      (claimWith claimBase {inputs = [TxInInfo feeRef (rootOut Nothing)], outputs = [rootOut Nothing]})
  , spendCase
      "ClaimFees: zero balance"
      Reject
      (tie (claimRedeemers (ownClaim 0) (claimFees 0)) claimBase {inputs = [TxInInfo feeRef (nodeOut opA Nothing 0)]})
  , spendCase
      "ClaimFees: negative balance"
      Reject
      (tie (claimRedeemers (ownClaim (-5)) (claimFees 0)) claimBase {inputs = [TxInInfo feeRef (nodeOut opA Nothing (-5))]})
  , spendCase
      "ClaimFees: no reserve observer redeemer"
      Reject
      ( tie
          (\_ -> [(Spending feeRef, claimFees 0), (Rewarding (ScriptCredential (ScriptHash otherHash)), claimL2Fees 0 25_000_000)])
          claimBase {withdrawals = [(ScriptCredential (ScriptHash otherHash), 0)]}
      )
  , spendCase
      "ClaimFees: the claim is the redeemer of a key credential with the observer's hash"
      (ProvenRedundant "L17: only a withdrawal from a Plutus script has a redeemer, so no Withdraw(PubKey) purpose is in txInfoRedeemers")
      ( tie
          (\t -> [(Rewarding keyCredential, ownClaim 25_000_000 t), (Spending feeRef, claimFees 0)])
          claimBase {withdrawals = [(keyCredential, 0)]}
      )
  , spendCase
      "ClaimFees: the observer redeemer is another arm"
      Reject
      (tie (claimRedeemers (\t -> Constr 1 [I 0, I (inputIndex t feeRef), I 25_000_000, List []]) (claimFees 0)) claimBase)
  , spendCase
      "ClaimFees: a fee-list token is minted"
      Reject
      ( tie
          (claimRedeemers (ownClaim 25_000_000) (claimFees 0) <> const [(Minting feeCs, Constr 0 [I 1])])
          claimBase {mint = [(feeCs, nodeName opB, 1)]}
      )
  , spendCase "ClaimFees: continued node with a reference script" Reject (claimWith claimBase {outputs = [withReferenceScript (nodeOut opA Nothing 0)]})
  , spendCase
      "ClaimFees: continued node with less lovelace"
      Reject
      (claimWith claimBase {outputs = [elementOut 1_000_000 (nodeName opA) (nodeDatum Nothing 0)]})
  , spendCase "ClaimFees: output index past the end" Reject (tie (claimRedeemers (ownClaim 25_000_000) (claimFees 1)) claimBase)
  , spendCase "ClaimFees: output index of the wrong kind" Reject (tie (claimRedeemers (ownClaim 25_000_000) (Constr 2 [B ""])) claimBase)
  , spendCase
      "ClaimFees with an extra field"
      (ShapeOnly "the extra field is never read; the output index is read and checked")
      (tie (claimRedeemers (ownClaim 25_000_000) (Constr 2 [I 0, I 0])) claimBase)
  , spendCase
      "ClaimFees: the observer redeemer has an extra field"
      (ShapeOnly "the reserve observer runs with this redeemer (L17) and reads it; the input index and amount are read here")
      (tie (claimRedeemers (\t -> Constr 2 [I 0, I (inputIndex t feeRef), I 1, I 25_000_000, List [I 1], I 0]) (claimFees 0)) claimBase)
  , spendCase
      "ClaimFees: the observer's hub index of the wrong kind"
      (ShapeOnly "the reserve observer runs with this redeemer (L17) and reads that index as an integer; it is not read here")
      (tie (claimRedeemers (\t -> Constr 2 [B "", I (inputIndex t feeRef), I 1, I 25_000_000, List [I 1]]) (claimFees 0)) claimBase)
  , spendCase
      "ClaimFees: spent node data of another constructor"
      (ShapeOnly "a spent datum is read by position (D1); the continued node is checked in full")
      (claimWith claimBase {inputs = [TxInInfo feeRef (elementOut 2_000_000 (nodeName opA) (Constr 0 [Constr 1 [Constr 3 [I 25_000_000]], link Nothing]))]})
  ]

-- Spend: ListStateTransition and purposes -------------------------------------------

listTx :: Tx
listTx =
  emptyTx
    { inputs = [TxInInfo feeRef (rootOut Nothing)]
    , outputs = [rootOut (Just opA), nodeOut opA Nothing 5]
    , mint = [(feeCs, nodeName opA, 1)]
    , redeemers = [(Spending feeRef, listStateTransition), (Minting feeCs, Constr 2 [])]
    }

otherSpendCases :: [Case]
otherSpendCases =
  [ spendCase "ListStateTransition with a fee-list mint" Accept listTx
  , spendCase
      "ListStateTransition with a fee-list burn among other policies"
      Accept
      listTx
        { mint = [(sqCs, blockName, -1), (feeCs, nodeName opA, -1)]
        , redeemers = [(Spending feeRef, listStateTransition), (Minting feeCs, Constr 3 []), (Minting sqCs, Constr 5 [])]
        }
  , spendCase
      "ListStateTransition with no fee-list mint"
      Reject
      listTx {mint = [(otherCs, TokenName "x", 1)], redeemers = [(Spending feeRef, listStateTransition), (Minting otherCs, Constr 0 [])]}
  , spendCase
      "ListStateTransition with an extra field"
      (ShapeOnly "the constructor has no field to read; the mint check is unchanged")
      listTx {redeemers = [(Spending feeRef, Constr 0 [I 1]), (Minting feeCs, Constr 2 [])]}
  , spendCase "spend redeemer constructor 3" Reject listTx {redeemers = [(Spending feeRef, Constr 3 []), (Minting feeCs, Constr 2 [])]}
  ]

{- | The accepted list transition with, beside it, what another purpose needs
of the spend script (a mint under its hash, a withdrawal or a certificate of
its credential) under the spend's redeemer: the purpose alone differs.
-}
spendPurposeCases :: [Case]
spendPurposeCases =
  [ Case "minting purpose" spendParams (mintingContext mintTx spendCs) Reject
  , Case "rewarding purpose" spendParams (rewardingContext rewardTx credential) Reject
  , Case "certifying purpose" spendParams (certifyingContext certTx 0) Reject
  ]
  where
    spendCs = CurrencySymbol feeSpendHash
    credential = ScriptCredential (ScriptHash feeSpendHash)
    cert = TxCertRegStaking credential Nothing
    mintTx = listTx {mint = (spendCs, TokenName "x", 1) : listTx.mint, redeemers = (Minting spendCs, listStateTransition) : listTx.redeemers}
    rewardTx = listTx {withdrawals = [(credential, 0)], redeemers = (Rewarding credential, listStateTransition) : listTx.redeemers}
    certTx = listTx {certs = [cert], redeemers = (Certifying 0 cert, listStateTransition) : listTx.redeemers}

spendCases :: [Case]
spendCases = creditCases <> claimCases <> otherSpendCases

-- Mint: Init and Deinit ---------------------------------------------------------------

hubMint :: Integer -> [(CurrencySymbol, TokenName, Integer)]
hubMint q = [(hubCs, hubName, q), (hubCs, lockName, q)]

initTx :: Tx
initTx =
  emptyTx
    { inputs = [walletIn walletRef]
    , outputs = [rootOut Nothing]
    , mint = hubMint 1 <> [(feeCs, rootName, 1)]
    , redeemers = [(Minting feeCs, initR 0), (Minting hubCs, Constr 0 [])]
    }

initWith :: TxOut -> Tx
initWith o = initTx {outputs = [o]}

withFeeRedeemer :: Data -> Tx -> Tx
withFeeRedeemer r tx = tx {redeemers = (Minting feeCs, r) : [p | p@(purpose, _) <- tx.redeemers, purpose /= Minting feeCs]}

initCases :: [Case]
initCases =
  [ mintCase "Init the root with the hub-oracle mint" Accept initTx
  , mintCase
      "Init the root second of two outputs, at another script"
      Accept
      (withFeeRedeemer (initR 1) initTx {outputs = [walletOut, elementOutAt (scriptAddress otherHash) 5_000_000 rootName (rootDatum Nothing)]})
  , mintCase
      "Init without the hub-oracle mint"
      Reject
      initTx {mint = [(feeCs, rootName, 1)], redeemers = [(Minting feeCs, initR 0)]}
  , mintCase "Init with the hub-oracle burn" Reject initTx {mint = hubMint (-1) <> [(feeCs, rootName, 1)]}
  , mintCase "Init: root with a reference script" Reject (initWith (withReferenceScript (rootOut Nothing)))
  , mintCase
      "Init: root holds another token"
      Reject
      (initWith (TxOut feeAddr (value 2_000_000 [(feeCs, rootName, 1), (otherCs, TokenName "x", 1)]) (inline (rootDatum Nothing)) Nothing))
  , mintCase "Init: root at a staked address" Reject (initWith (elementOutAt stakedFeeAddr 2_000_000 rootName (rootDatum Nothing)))
  , mintCase "Init: root at a key address" Reject (initWith (elementOutAt wallet 2_000_000 rootName (rootDatum Nothing)))
  , mintCase "Init: root links to a node" Reject (initWith (rootOut (Just opA)))
  , mintCase "Init: root data not empty" Reject (initWith (elementOut 2_000_000 rootName (Constr 0 [Constr 0 [B "x"], link Nothing])))
  , mintCase "Init: root data an integer" Reject (initWith (elementOut 2_000_000 rootName (Constr 0 [Constr 0 [I 0], link Nothing])))
  , mintCase "Init: root datum is a node" Reject (initWith (elementOut 2_000_000 rootName (Constr 0 [Constr 1 [B ""], link Nothing])))
  , mintCase "Init: root datum with an extra field" Reject (initWith (elementOut 2_000_000 rootName (Constr 0 [Constr 0 [B ""], link Nothing, I 0])))
  , mintCase
      "Init: root under a node name"
      Reject
      initTx {outputs = [elementOut 2_000_000 (nodeName opA) (rootDatum Nothing)], mint = hubMint 1 <> [(feeCs, nodeName opA, 1)]}
  , mintCase
      "Init: root under a node name, the root key minted"
      Reject
      (initWith (elementOut 2_000_000 (nodeName opA) (rootDatum Nothing)))
  , mintCase
      "Init: a second fee-list name minted"
      Reject
      initTx
        { outputs = [rootOut Nothing, TxOut wallet (value 2_000_000 [(feeCs, nodeName opA, 1)]) NoOutputDatum Nothing]
        , mint = hubMint 1 <> [(feeCs, rootName, 1), (feeCs, nodeName opA, 1)]
        }
  , mintCase "Init: output index -1" Reject (withFeeRedeemer (initR (-1)) initTx)
  , mintCase "Init: output index past the end" Reject (withFeeRedeemer (initR 1) initTx)
  , mintCase
      "Init with an extra field"
      (ShapeOnly "the extra field is never read; the output index is read and checked")
      (withFeeRedeemer (Constr 0 [I 0, I 1]) initTx)
  ]

deinitTx :: Tx
deinitTx =
  emptyTx
    { inputs = [walletIn walletRef, TxInInfo rootRef (rootOut Nothing)]
    , outputs = [walletOut]
    , mint = hubMint (-1) <> [(feeCs, rootName, -1)]
    , redeemers = [(Minting feeCs, deinitR), (Minting hubCs, Constr 1 []), (Spending rootRef, listStateTransition)]
    }

deinitCases :: [Case]
deinitCases =
  [ mintCase "Deinit the empty root with the hub-oracle burn" Accept deinitTx
  , mintCase "Deinit: the root links to a node" Reject deinitTx {inputs = [walletIn walletRef, TxInInfo rootRef (rootOut (Just opA))]}
  , mintCase
      "Deinit without the hub-oracle burn"
      Reject
      deinitTx {mint = [(feeCs, rootName, -1)], redeemers = [(Minting feeCs, deinitR), (Spending rootRef, listStateTransition)]}
  , mintCase "Deinit with the hub-oracle mint" Reject deinitTx {mint = hubMint 1 <> [(feeCs, rootName, -1)]}
  , mintCase
      "Deinit with a node spent too"
      Reject
      deinitTx
        { inputs = [walletIn walletRef, TxInInfo rootRef (rootOut Nothing), TxInInfo nodeRef (nodeOut opA Nothing 0)]
        , mint = hubMint (-1) <> [(feeCs, rootName, -1), (feeCs, nodeName opA, -1)]
        , redeemers = deinitTx.redeemers <> [(Spending nodeRef, listStateTransition)]
        }
  , mintCase
      "Deinit: a second fee-list name burned"
      Reject
      deinitTx
        { inputs =
            [ TxInInfo walletRef (TxOut wallet (value 5_000_000 [(feeCs, nodeName opA, 1), (otherCs, TokenName "x", 1)]) NoOutputDatum Nothing)
            , TxInInfo rootRef (rootOut Nothing)
            ]
        , mint = hubMint (-1) <> [(feeCs, rootName, -1), (feeCs, nodeName opA, -1)]
        }
  , mintCase
      "Deinit of a node"
      Reject
      deinitTx
        { inputs = [walletIn walletRef, TxInInfo rootRef (nodeOut opA Nothing 0)]
        , mint = hubMint (-1) <> [(feeCs, nodeName opA, -1)]
        }
  , mintCase
      "Deinit: the root under a node name, that name burned"
      Reject
      deinitTx
        { inputs = [walletIn walletRef, TxInInfo rootRef (elementOut 2_000_000 (nodeName opA) (rootDatum Nothing))]
        , mint = hubMint (-1) <> [(feeCs, nodeName opA, -1)]
        }
  , mintCase
      "Deinit: the root under a node name, the root key burned"
      Reject
      deinitTx {inputs = [walletIn walletRef, TxInInfo rootRef (elementOut 2_000_000 (nodeName opA) (rootDatum Nothing))]}
  , mintCase
      "Deinit: no list input"
      Reject
      deinitTx {inputs = [walletIn walletRef], redeemers = [(Minting feeCs, deinitR), (Minting hubCs, Constr 1 [])]}
  , mintCase
      "Deinit: spent root datum with an extra field"
      (ShapeOnly "a spent datum is read by position (D1); the root is burned, nothing of it remains")
      deinitTx {inputs = [walletIn walletRef, TxInInfo rootRef (elementOut 2_000_000 rootName (Constr 0 [Constr 0 [B ""], link Nothing, I 9]))]}
  , mintCase
      "Deinit with an extra field"
      (ShapeOnly "the constructor has no field to read")
      (withFeeRedeemer (Constr 1 [I 0]) deinitTx)
  ]

-- Mint: CreateAndCredit -------------------------------------------------------------------

-- | The merge's redeemers, with a list spend for every input at the list address.
createRedeemers :: (Tx -> [Data]) -> (Tx -> Data) -> Tx -> [(ScriptPurpose, Data)]
createRedeemers credits own t =
  [ (Minting sqCs, mergeRedeemer (credits t))
  , (Minting feeCs, own t)
  ]
    <> [(Spending (txInInfoOutRef i), listStateTransition) | i <- t.inputs, txOutAddress (txInInfoResolved i) == feeAddr]

createCreditOf :: Tx -> [Data]
createCreditOf t = [createCredit (redeemerIndex t (Minting feeCs))]

createOf :: BuiltinByteString -> Integer -> Integer -> Integer -> Tx -> Data
createOf op amount anchor inserted t = createAndCredit op amount anchor inserted (redeemerIndex t (Minting sqCs))

createBase :: Tx
createBase =
  emptyTx
    { inputs = [TxInInfo rootRef (rootOut Nothing)]
    , outputs = [rootOut (Just opA), nodeOut opA Nothing 5_000]
    , mint = [(sqCs, blockName, -1), (feeCs, nodeName opA, 1)]
    }

createTx :: Tx
createTx = tie (createRedeemers createCreditOf (createOf opA 5_000 0 1)) createBase

createWith :: [TxOut] -> Tx
createWith os = tie (createRedeemers createCreditOf (createOf opA 5_000 0 1)) createBase {outputs = os}

-- | opB inserted after the node opA, which linked to opC; the anchor is the
-- third input.
createAfterNodeTx :: Tx
createAfterNodeTx =
  tie
    (createRedeemers createCreditOf (createOf opB 9 2 0))
    emptyTx
      { inputs = [walletIn walletRef, blockIn blockRef, TxInInfo nodeRef (nodeOut opA (Just opC) 3)]
      , outputs = [nodeOut opB (Just opC) 9, walletOut, nodeOut opA (Just opB) 3]
      , mint = [(sqCs, blockName, -1), (feeCs, nodeName opB, 1)]
      , withdrawals = [(ScriptCredential (ScriptHash otherHash), 0)]
      }

createCases :: [Case]
createCases =
  [ mintCase "CreateAndCredit the first node after the root" Accept createTx
  , mintCase "CreateAndCredit a node between two nodes, among other inputs" Accept createAfterNodeTx
  , mintCase
      "CreateAndCredit before the first node, the root gaining lovelace"
      Accept
      ( tie
          (createRedeemers createCreditOf (createOf opA 5_000 1 0))
          createBase
            { inputs = [TxInInfo rootRef (rootOut (Just opC))]
            , outputs = [nodeOut opA (Just opC) 5_000, elementOut 2_100_000 rootName (rootDatum (Just opA))]
            }
      )
  , mintCase
      "CreateAndCredit: inserted node at a staked address"
      Reject
      (createWith [rootOut (Just opA), elementOutAt stakedFeeAddr 2_000_000 (nodeName opA) (nodeDatum Nothing 5_000)])
  , mintCase
      "CreateAndCredit: inserted node at another script"
      Reject
      (createWith [rootOut (Just opA), elementOutAt (scriptAddress otherHash) 2_000_000 (nodeName opA) (nodeDatum Nothing 5_000)])
  , mintCase
      "CreateAndCredit: root and node both moved to another script"
      Reject
      ( createWith
          [ elementOutAt (scriptAddress otherHash) 2_000_000 rootName (rootDatum (Just opA))
          , elementOutAt (scriptAddress otherHash) 2_000_000 (nodeName opA) (nodeDatum Nothing 5_000)
          ]
      )
  , mintCase "CreateAndCredit: wrong initial balance" Reject (createWith [rootOut (Just opA), nodeOut opA Nothing 5_001])
  , mintCase
      "CreateAndCredit: node data with an extra field"
      Reject
      (createWith [rootOut (Just opA), elementOut 2_000_000 (nodeName opA) (Constr 0 [Constr 1 [Constr 0 [I 5_000, I 0]], link Nothing])])
  , mintCase
      "CreateAndCredit: node datum is a root"
      Reject
      (createWith [rootOut (Just opA), elementOut 2_000_000 (nodeName opA) (Constr 0 [Constr 0 [nodeData 5_000], link Nothing])])
  , mintCase
      "CreateAndCredit: node element with an extra field"
      Reject
      (createWith [rootOut (Just opA), elementOut 2_000_000 (nodeName opA) (Constr 0 [Constr 1 [nodeData 5_000], link Nothing, I 0])])
  , mintCase
      "CreateAndCredit: node link with an extra field"
      Reject
      (createWith [rootOut (Just opA), elementOut 2_000_000 (nodeName opA) (Constr 0 [Constr 1 [nodeData 5_000], Constr 1 [I 0]])])
  , mintCase
      "CreateAndCredit: the node is not the operator's"
      Reject
      (tie (createRedeemers createCreditOf (createOf opB 5_000 0 1)) createBase)
  , mintCase
      "CreateAndCredit: key above the old first node"
      Reject
      ( tie
          (createRedeemers createCreditOf (createOf opC 5_000 0 1))
          createBase
            { inputs = [TxInInfo rootRef (rootOut (Just opB))]
            , outputs = [rootOut (Just opC), nodeOut opC (Just opB) 5_000]
            , mint = [(sqCs, blockName, -1), (feeCs, nodeName opC, 1)]
            }
      )
  , mintCase
      "CreateAndCredit: key equal to the old first node"
      Reject
      ( tie
          (createRedeemers createCreditOf (createOf opA 5_000 0 1))
          createBase {inputs = [TxInInfo rootRef (rootOut (Just opA))], outputs = [rootOut (Just opA), nodeOut opA (Just opA) 5_000]}
      )
  , mintCase
      "CreateAndCredit: key below the node anchor"
      Reject
      ( tie
          (createRedeemers createCreditOf (createOf opA 9 1 0))
          emptyTx
            { inputs = [TxInInfo nodeRef (nodeOut opB Nothing 3)]
            , outputs = [nodeOut opA Nothing 9, nodeOut opB (Just opA) 3]
            , mint = [(sqCs, blockName, -1), (feeCs, nodeName opA, 1)]
            }
      )
  , mintCase
      "CreateAndCredit: two credits"
      Reject
      (tie (createRedeemers (\t -> createCreditOf t <> createCreditOf t) (createOf opA 5_000 0 1)) createBase)
  , mintCase
      "CreateAndCredit: the credit is for an existing account"
      Reject
      (tie (createRedeemers (const [creditExisting 0 0]) (createOf opA 5_000 0 1)) createBase)
  , mintCase
      "CreateAndCredit: no credit"
      Reject
      (tie (createRedeemers (const []) (createOf opA 5_000 0 1)) createBase)
  , mintCase
      "CreateAndCredit: the state-queue redeemer is not a merge"
      Reject
      ( tie
          (\t -> [(Minting sqCs, Constr 4 [I 0, B "", B "", List []]), (Minting feeCs, createOf opA 5_000 0 1 t), (Spending rootRef, listStateTransition)])
          createBase
      )
  , mintCase
      "CreateAndCredit: the state-queue index names the root's spend redeemer"
      Reject
      ( tie
          (createRedeemers createCreditOf (\t -> createAndCredit opA 5_000 0 1 (redeemerIndex t (Spending rootRef))))
          createBase
      )
  , mintCase
      "CreateAndCredit: the index names a merge redeemer of another policy"
      Reject
      ( tie
          ( \t ->
              [ (Minting sqCs, mergeRedeemer (createCreditOf t))
              , (Minting otherCs, mergeRedeemer (createCreditOf t))
              , (Minting feeCs, createAndCredit opA 5_000 0 1 (redeemerIndex t (Minting otherCs)))
              , (Spending rootRef, listStateTransition)
              ]
          )
          createBase {mint = [(sqCs, blockName, -1), (feeCs, nodeName opA, 1), (otherCs, TokenName "x", 1)]}
      )
  , mintCase
      "CreateAndCredit: continued root under another name"
      Reject
      (createWith [elementOut 2_000_000 (nodeName opC) (rootDatum (Just opA)), nodeOut opA Nothing 5_000])
  , mintCase
      "CreateAndCredit: a node anchor under a name outside the namespace"
      Reject
      ( tie
          (createRedeemers createCreditOf (createOf opB 9 1 0))
          emptyTx
            { inputs = [TxInInfo nodeRef (elementOut 2_000_000 outsideName (nodeDatum Nothing 3))]
            , outputs = [nodeOut opB Nothing 9, elementOut 2_000_000 outsideName (nodeDatum (Just opB) 3)]
            , mint = [(sqCs, blockName, -1), (feeCs, nodeName opB, 1)]
            }
      )
  , mintCase
      "CreateAndCredit: key above a node anchor's old successor"
      Reject
      ( tie
          (createRedeemers createCreditOf (createOf opC 9 1 0))
          emptyTx
            { inputs = [TxInInfo nodeRef (nodeOut opA (Just opB) 3)]
            , outputs = [nodeOut opC (Just opB) 9, nodeOut opA (Just opC) 3]
            , mint = [(sqCs, blockName, -1), (feeCs, nodeName opC, 1)]
            }
      )
  , mintCase
      "CreateAndCredit: no list input"
      Reject
      (tie (createRedeemers createCreditOf (createOf opA 5_000 0 1)) createBase {inputs = [walletIn walletRef]})
  , mintCase
      "CreateAndCredit: spent anchor datum with an extra field"
      (ShapeOnly "a spent datum is read by position (D1); the continued anchor is checked in full")
      ( tie
          (createRedeemers createCreditOf (createOf opA 5_000 0 1))
          createBase {inputs = [TxInInfo rootRef (elementOut 2_000_000 rootName (Constr 0 [Constr 0 [B ""], link Nothing, I 9]))]}
      )
  , mintCase
      "CreateAndCredit: state-queue index past the end"
      Reject
      (tie (createRedeemers createCreditOf (const (createAndCredit opA 5_000 0 1 3))) createBase)
  , mintCase
      "CreateAndCredit: inserted node under a name outside the namespace"
      Reject
      ( tie
          (createRedeemers createCreditOf (createOf opA 5_000 0 1))
          createBase
            { outputs = [rootOut (Just opA), elementOut 2_000_000 outsideName (nodeDatum Nothing 5_000)]
            , mint = [(sqCs, blockName, -1), (feeCs, outsideName, 1)]
            }
      )
  , mintCase
      "CreateAndCredit: the root anchor under a node name"
      Reject
      ( tie
          (createRedeemers createCreditOf (createOf opA 5_000 0 1))
          createBase
            { inputs = [TxInInfo rootRef (elementOut 2_000_000 (nodeName opC) (rootDatum Nothing))]
            , outputs = [elementOut 2_000_000 (nodeName opC) (rootDatum (Just opA)), nodeOut opA Nothing 5_000]
            }
      )
  , mintCase
      "CreateAndCredit: state-queue index -1"
      Reject
      (tie (createRedeemers createCreditOf (const (createAndCredit opA 5_000 0 1 (-1)))) createBase)
  , mintCase "CreateAndCredit: root loses lovelace" Reject (createWith [elementOut 1_999_999 rootName (rootDatum (Just opA)), nodeOut opA Nothing 5_000])
  , mintCase
      "CreateAndCredit: root data changed"
      Reject
      (createWith [elementOut 2_000_000 rootName (Constr 0 [Constr 0 [B "x"], link (Just opA)]), nodeOut opA Nothing 5_000])
  , mintCase "CreateAndCredit: root does not link to the node" Reject (createWith [rootOut (Just opB), nodeOut opA Nothing 5_000])
  , mintCase "CreateAndCredit: root keeps no link" Reject (createWith [rootOut Nothing, nodeOut opA Nothing 5_000])
  , mintCase "CreateAndCredit: node links elsewhere" Reject (createWith [rootOut (Just opA), nodeOut opA (Just opC) 5_000])
  , mintCase
      "CreateAndCredit: root with a reference script"
      Reject
      (createWith [withReferenceScript (rootOut (Just opA)), nodeOut opA Nothing 5_000])
  , mintCase
      "CreateAndCredit: node with a reference script"
      Reject
      (createWith [rootOut (Just opA), withReferenceScript (nodeOut opA Nothing 5_000)])
  , mintCase
      "CreateAndCredit: a second fee-list name minted"
      Reject
      ( tie
          (createRedeemers createCreditOf (createOf opA 5_000 0 1))
          createBase
            { outputs = [rootOut (Just opA), nodeOut opA Nothing 5_000, TxOut wallet (value 2_000_000 [(feeCs, nodeName opB, 1)]) NoOutputDatum Nothing]
            , mint = [(sqCs, blockName, -1), (feeCs, nodeName opA, 1), (feeCs, nodeName opB, 1)]
            }
      )
  , mintCase
      "CreateAndCredit: two list elements spent"
      Reject
      ( tie
          (createRedeemers createCreditOf (createOf opA 5_000 0 1))
          createBase
            { inputs = [TxInInfo rootRef (rootOut Nothing), TxInInfo nodeRef (nodeOut opC Nothing 1)]
            , outputs = [rootOut (Just opA), nodeOut opA Nothing 5_000, nodeOut opC Nothing 1]
            }
      )
  , mintCase "CreateAndCredit: anchor output index -1" Reject (tie (createRedeemers createCreditOf (createOf opA 5_000 (-1) 1)) createBase)
  , mintCase "CreateAndCredit: inserted output index past the end" Reject (tie (createRedeemers createCreditOf (createOf opA 5_000 0 2)) createBase)
  , mintCase
      "CreateAndCredit with an extra field"
      (ShapeOnly "the extra field is never read; the five fields are read and checked")
      (tie (createRedeemers createCreditOf (\t -> Constr 2 [bData opA, I 5_000, I 0, I 1, I (redeemerIndex t (Minting sqCs)), I 0])) createBase)
  , mintCase
      "CreateAndCredit: the credit's index of the wrong kind"
      (ShapeOnly "the merge yield reads that index as an integer and refuses it; it is not read here")
      (tie (createRedeemers (const [Constr 1 [B ""]]) (createOf opA 5_000 0 1)) createBase)
  , mintCase
      "CreateAndCredit: the merge's yield index of the wrong kind"
      (ShapeOnly "state_queue.mint, which runs with this redeemer (L17), reads that index as an integer and refuses it; it is not read here")
      ( tie
          ( \t ->
              [ (Minting sqCs, Constr 5 [B "", B "\x02\x03", I 9, I 9, Constr 1 [], List (createCreditOf t)])
              , (Minting feeCs, createOf opA 5_000 0 1 t)
              , (Spending rootRef, listStateTransition)
              ]
          )
          createBase
      )
  ]

-- Mint: CloseEmptyAccount ------------------------------------------------------------------

closeTx :: Tx
closeTx =
  emptyTx
    { inputs = [TxInInfo rootRef (rootOut (Just opA)), TxInInfo nodeRef (nodeOut opA Nothing 0)]
    , outputs = [rootOut Nothing]
    , mint = [(feeCs, nodeName opA, -1)]
    , signatories = [PubKeyHash opA]
    , redeemers =
        [ (Minting feeCs, closeEmpty rootRef 0)
        , (Spending rootRef, listStateTransition)
        , (Spending nodeRef, listStateTransition)
        ]
    }

closeWith :: [TxOut] -> Tx
closeWith os = closeTx {outputs = os}

-- | opB removed from between opA and opC: the anchor opA sorts after it.
closeNodeTx :: Tx
closeNodeTx =
  emptyTx
    { inputs =
        [ walletIn walletRef
        , TxInInfo rootRef (nodeOut opB (Just opC) 0)
        , TxInInfo nodeRef (nodeOut opA (Just opB) 7)
        , walletIn laterRef
        ]
    , outputs = [walletOut, nodeOut opA (Just opC) 7]
    , mint = [(feeCs, nodeName opB, -1)]
    , signatories = [PubKeyHash opA, PubKeyHash opB]
    , redeemers =
        [ (Minting feeCs, closeEmpty nodeRef 1)
        , (Spending rootRef, listStateTransition)
        , (Spending nodeRef, listStateTransition)
        ]
    }

closeCases :: [Case]
closeCases =
  [ mintCase "CloseEmptyAccount removes the only node" Accept closeTx
  , mintCase "CloseEmptyAccount removes a node after a node anchor that sorts after it" Accept closeNodeTx
  , mintCase
      "CloseEmptyAccount with the root gaining lovelace"
      Accept
      (closeWith [elementOut 4_000_000 rootName (rootDatum Nothing)])
  , mintCase "CloseEmptyAccount: operator has not signed" Reject closeTx {signatories = [PubKeyHash opB]}
  , mintCase
      "CloseEmptyAccount: balance not zero"
      Reject
      closeTx {inputs = [TxInInfo rootRef (rootOut (Just opA)), TxInInfo nodeRef (nodeOut opA Nothing 1)]}
  , mintCase
      "CloseEmptyAccount: the anchor does not link to the node"
      Reject
      closeTx {inputs = [TxInInfo rootRef (rootOut (Just opB)), TxInInfo nodeRef (nodeOut opA Nothing 0)]}
  , mintCase "CloseEmptyAccount: continued root keeps the link" Reject (closeWith [rootOut (Just opA)])
  , mintCase
      "CloseEmptyAccount: continued root data changed"
      Reject
      (closeWith [elementOut 2_000_000 rootName (Constr 0 [Constr 0 [B "x"], link Nothing])])
  , mintCase
      "CloseEmptyAccount: continued root link with an extra field"
      Reject
      (closeWith [elementOut 2_000_000 rootName (Constr 0 [Constr 0 [B ""], Constr 1 [I 0]])])
  , mintCase
      "CloseEmptyAccount: continued root at another script"
      Reject
      (closeWith [elementOutAt (scriptAddress otherHash) 2_000_000 rootName (rootDatum Nothing)])
  , mintCase "CloseEmptyAccount: root loses lovelace" Reject (closeWith [elementOut 1_000_000 rootName (rootDatum Nothing)])
  , mintCase "CloseEmptyAccount: root with a reference script" Reject (closeWith [withReferenceScript (rootOut Nothing)])
  , mintCase
      "CloseEmptyAccount: continued root under a node name"
      Reject
      (closeWith [elementOut 2_000_000 (nodeName opC) (rootDatum Nothing)])
  , mintCase
      "CloseEmptyAccount: the removed node under a name outside the namespace"
      Reject
      closeTx
        { inputs = [TxInInfo rootRef (rootOut (Just opA)), TxInInfo nodeRef (elementOut 2_000_000 outsideName (nodeDatum Nothing 0))]
        , mint = [(feeCs, outsideName, -1)]
        }
  , mintCase
      "CloseEmptyAccount: a root anchor under a node name"
      Reject
      closeTx
        { inputs = [TxInInfo rootRef (elementOut 2_000_000 (nodeName opC) (rootDatum (Just opA))), TxInInfo nodeRef (nodeOut opA Nothing 0)]
        , outputs = [elementOut 2_000_000 (nodeName opC) (rootDatum Nothing)]
        }
  , mintCase
      "CloseEmptyAccount: a node anchor under a name outside the namespace"
      Reject
      closeNodeTx
        { inputs =
            [ walletIn walletRef
            , TxInInfo rootRef (nodeOut opB (Just opC) 0)
            , TxInInfo nodeRef (elementOut 2_000_000 (outsideNameOf opA) (nodeDatum (Just opB) 7))
            , walletIn laterRef
            ]
        , outputs = [walletOut, elementOut 2_000_000 (outsideNameOf opA) (nodeDatum (Just opC) 7)]
        }
  , mintCase
      "CloseEmptyAccount: the removed element is a root"
      Reject
      closeTx {inputs = [TxInInfo rootRef (rootOut (Just opA)), TxInInfo nodeRef (elementOut 2_000_000 (nodeName opA) (rootDatum Nothing))]}
  , mintCase
      "CloseEmptyAccount: the node NFT minted, not burned"
      Reject
      closeTx
        { outputs = [rootOut Nothing, TxOut wallet (value 2_000_000 [(feeCs, nodeName opA, 2)]) NoOutputDatum Nothing]
        , mint = [(feeCs, nodeName opA, 1)]
        }
  , mintCase
      "CloseEmptyAccount: a second fee-list name burned"
      Reject
      closeTx {mint = [(feeCs, nodeName opA, -1), (feeCs, nodeName opB, -1)]}
  , mintCase "CloseEmptyAccount: the anchor names a wallet input" Reject (withFeeRedeemer (closeEmpty walletRef 0) closeTx)
  , mintCase "CloseEmptyAccount: the anchor names the node" Reject (withFeeRedeemer (closeEmpty nodeRef 0) closeTx)
  , mintCase
      "CloseEmptyAccount: a third list element at the list address"
      Reject
      closeTx
        { inputs = [TxInInfo earlyRef (nodeOut opC Nothing 0), TxInInfo rootRef (rootOut (Just opA)), TxInInfo nodeRef (nodeOut opA Nothing 0)]
        , redeemers = closeTx.redeemers <> [(Spending earlyRef, listStateTransition)]
        }
  , mintCase
      "CloseEmptyAccount: an input without a token at the list address"
      Reject
      closeTx
        { inputs =
            [ TxInInfo walletRef (TxOut feeAddr (adaValue 2_000_000) NoOutputDatum Nothing)
            , TxInInfo rootRef (rootOut (Just opA))
            , TxInInfo nodeRef (nodeOut opA Nothing 0)
            ]
        , redeemers = closeTx.redeemers <> [(Spending walletRef, listStateTransition)]
        }
  , mintCase "CloseEmptyAccount: output index past the end" Reject (withFeeRedeemer (closeEmpty rootRef 1) closeTx)
  , mintCase "CloseEmptyAccount: output index -1" Reject (withFeeRedeemer (closeEmpty rootRef (-1)) closeTx)
  , mintCase
      "CloseEmptyAccount with an extra field"
      (ShapeOnly "the extra field is never read; both fields are read and checked")
      (withFeeRedeemer (Constr 3 [toData rootRef, I 0, I 0]) closeTx)
  , mintCase
      "CloseEmptyAccount: anchor reference with an extra field"
      (ShapeOnly "the reference is compared by transaction id and index, which name the same input")
      (withFeeRedeemer (Constr 3 [Constr 0 [bData (getTxId (txOutRefId rootRef)), I 0, I 0], I 0]) closeTx)
  , mintCase
      "CloseEmptyAccount: removed node data with an extra field"
      (ShapeOnly "a spent datum is read by position (D1); the removed node is burned, nothing of it remains")
      closeTx {inputs = [TxInInfo rootRef (rootOut (Just opA)), TxInInfo nodeRef (elementOut 2_000_000 (nodeName opA) (Constr 0 [Constr 1 [Constr 0 [I 0, I 5]], link Nothing]))]}
  ]

-- Mint: purposes ------------------------------------------------------------------------

{- | The accepted close with, beside it, what another purpose needs of the
mint script (an input at its address, a withdrawal or a certificate of its
credential) under the mint's redeemer: the purpose alone differs.
-}
mintPurposeCases :: [Case]
mintPurposeCases =
  [ Case "spending purpose" mintParams (spendingContext spendTx laterRef) Reject
  , Case "rewarding purpose" mintParams (rewardingContext rewardTx credential) Reject
  , Case "certifying purpose" mintParams (certifyingContext certTx 0) Reject
  ]
  where
    redeemer = closeEmpty rootRef 0
    credential = ScriptCredential (ScriptHash feeHash)
    cert = TxCertRegStaking credential Nothing
    spendTx =
      closeTx
        { inputs = closeTx.inputs <> [TxInInfo laterRef (TxOut (scriptAddress feeHash) (adaValue 2_000_000) (inline (I 0)) Nothing)]
        , redeemers = (Spending laterRef, redeemer) : closeTx.redeemers
        }
    rewardTx = closeTx {withdrawals = [(credential, 0)], redeemers = (Rewarding credential, redeemer) : closeTx.redeemers}
    certTx = closeTx {certs = [cert], redeemers = (Certifying 0 cert, redeemer) : closeTx.redeemers}

mintCases :: [Case]
mintCases = initCases <> deinitCases <> createCases <> closeCases <> [mintCase "mint redeemer constructor 4" Reject (withFeeRedeemer (Constr 4 []) closeTx)]
