module Validators.DaParamsGovernor (tests) where

import Data.ByteString qualified as BS
import Data.Word (Word8)
import PlutusLedgerApi.V3
import PlutusTx.Builtins (blake2b_256)
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx

bytes :: Int -> Word8 -> BuiltinByteString
bytes n w = toBuiltin (BS.replicate n w)

govHash, otherHash :: BuiltinByteString
govHash = bytes 28 0x7a
otherHash = bytes 28 0x44

govCs, otherCs :: CurrencySymbol
govCs = CurrencySymbol govHash
otherCs = CurrencySymbol otherHash

paramsName :: TokenName
paramsName = TokenName "MIDGARD_DA_PARAMS"

refAt :: Word8 -> Integer -> TxOutRef
refAt w = TxOutRef (TxId (bytes 32 w))

initRef, walletRef, laterRef, govRef :: TxOutRef
initRef = refAt 0x55 1
walletRef = refAt 0x22 0
laterRef = refAt 0xf0 3
govRef = refAt 0x66 0

scriptAddress :: BuiltinByteString -> Address
scriptAddress h = Address (ScriptCredential (ScriptHash h)) Nothing

govAddress, stakedGovAddress, wallet :: Address
govAddress = scriptAddress govHash
stakedGovAddress = Address (ScriptCredential (ScriptHash govHash)) (Just (StakingHash (PubKeyCredential (ownerHash 1))))
wallet = Address (PubKeyCredential (PubKeyHash (bytes 28 0x77))) Nothing

inline :: Data -> OutputDatum
inline d = OutputDatum (Datum (dataToBuiltinData d))

walletOut :: TxOut
walletOut = TxOut wallet (adaValue 3_000_000) NoOutputDatum Nothing

walletIn :: TxOutRef -> TxInInfo
walletIn ref = TxInInfo ref (TxOut wallet (adaValue 5_000_000) NoOutputDatum Nothing)

-- | Committee keys and owner hashes ascend with their index.
committeeKey :: Word8 -> BS.ByteString
committeeKey i = BS.replicate 31 0 <> BS.singleton i

committee :: [Word8] -> BS.ByteString
committee = foldMap committeeKey

ownerHash :: Word8 -> PubKeyHash
ownerHash i = PubKeyHash (toBuiltin (BS.replicate 27 0 <> BS.singleton i))

stranger :: PubKeyHash
stranger = PubKeyHash (bytes 28 0x99)

ownerData :: PubKeyHash -> Data
ownerData (PubKeyHash h) = B (fromBuiltin h)

datumFrom :: BS.ByteString -> Integer -> [Data] -> Integer -> Data
datumFrom keys daThreshold owners updateThreshold =
  Constr 0 [B keys, B (fromBuiltin (blake2b_256 (toBuiltin keys))), I daThreshold, List owners, I updateThreshold]

{- | A datum of @committeeSize@ keys and @ownerCount@ owners with the given
thresholds.
-}
paramsDatum :: Word8 -> Integer -> Word8 -> Integer -> Data
paramsDatum committeeSize daThreshold ownerCount =
  datumFrom (committee [1 .. committeeSize]) daThreshold (ownerData . ownerHash <$> [1 .. ownerCount])

nftValue :: Integer -> Value
nftValue lovelace = value lovelace [(govCs, paramsName, 1)]

paramsOutAt :: Address -> Data -> TxOut
paramsOutAt address d = TxOut address (nftValue 2_000_000) (inline d) Nothing

paramsOut :: Data -> TxOut
paramsOut = paramsOutAt govAddress

parametersWith :: Integer -> Integer -> [Data]
parametersWith maxCommittee maxOwners = [toData initRef, I maxCommittee, I maxOwners]

parameters :: [Data]
parameters = parametersWith 16 16

datumHash :: DatumHash
datumHash = DatumHash (bytes 32 0x0d)

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "da_params_governor"
    [ differentialPort ledger "da_params_governor.da_params_governor.mint" mintCases
    , differentialPort ledger "da_params_governor.da_params_governor.spend" spendCases
    , differentialPort ledger "da_params_governor.da_params_governor.else" purposeCases
    ]

-- Mint ------------------------------------------------------------------------

mintTx :: Tx
mintTx =
  emptyTx
    { inputs = [walletIn initRef]
    , outputs = [paramsOut (paramsDatum 6 4 3 2)]
    , mint = [(govCs, paramsName, 1)]
    , redeemers = [(Minting govCs, I 0)]
    }

mintCaseWith :: [Data] -> String -> Expect -> Tx -> Case
mintCaseWith ps label verdict tx =
  Case {name = label, params = ps, scriptContext = mintingContext tx govCs, expect = verdict}

mintCase :: String -> Expect -> Tx -> Case
mintCase = mintCaseWith parameters

minting :: String -> Data -> Case
minting label d = mintCase label Reject mintTx {outputs = [paramsOut d]}

mintCases :: [Case]
mintCases =
  [ mintCase "mints params at the floor" Accept mintTx
  , mintCase
      "mints one key and one owner, second output, staked, init among others"
      Accept
      mintTx
        { inputs = [walletIn walletRef, walletIn initRef, walletIn laterRef]
        , outputs = [walletOut, paramsOutAt stakedGovAddress (paramsDatum 1 1 1 1), walletOut]
        , mint = [(govCs, paramsName, 1), (otherCs, TokenName "x", 5)]
        }
  , mintCase "mints the largest sets" Accept mintTx {outputs = [paramsOut (paramsDatum 16 11 16 11)]}
  , mintCaseWith
      (parametersWith 0 0)
      "one key and one owner pass maxima of zero"
      Accept
      mintTx {outputs = [paramsOut (paramsDatum 1 1 1 1)]}
  , mintCaseWith
      (parametersWith 1 1)
      "two keys exceed a maximum of one"
      Reject
      mintTx {outputs = [paramsOut (paramsDatum 2 2 1 1)]}
  , mintCase
      "mints two params NFTs"
      Reject
      mintTx
        { outputs = [paramsOut (paramsDatum 6 4 3 2), TxOut wallet (nftValue 2_000_000) NoOutputDatum Nothing]
        , mint = [(govCs, paramsName, 2)]
        }
  , mintCase
      "mints a second asset name"
      Reject
      mintTx
        { outputs = [paramsOut (paramsDatum 6 4 3 2), TxOut wallet (value 2_000_000 [(govCs, TokenName "OTHER", 1)]) NoOutputDatum Nothing]
        , mint = [(govCs, TokenName "OTHER", 1), (govCs, paramsName, 1)]
        }
  , mintCase "mints without spending init_ref" Reject mintTx {inputs = [walletIn walletRef]}
  , mintCase "params output at another script" Reject mintTx {outputs = [paramsOutAt (scriptAddress otherHash) (paramsDatum 6 4 3 2)]}
  , mintCase "params output at a key address" Reject mintTx {outputs = [paramsOutAt wallet (paramsDatum 6 4 3 2)]}
  , mintCase
      "params output with a reference script"
      Reject
      mintTx {outputs = [(paramsOut (paramsDatum 6 4 3 2)) {txOutReferenceScript = Just (ScriptHash otherHash)}]}
  , mintCase
      "params output with a datum hash"
      Reject
      mintTx
        { outputs = [(paramsOut (paramsDatum 6 4 3 2)) {txOutDatum = OutputDatumHash datumHash}]
        , datums = [(datumHash, Datum (dataToBuiltinData (paramsDatum 6 4 3 2)))]
        }
  , minting
      "committee hash of other bytes"
      (Constr 0 [B (committee [1 .. 6]), B (BS.replicate 32 0), I 4, List (ownerData . ownerHash <$> [1, 2, 3]), I 2])
  , minting "committee keys out of order" (datumFrom (committee [1, 3, 2, 4, 5, 6]) 4 (ownerData . ownerHash <$> [1, 2, 3]) 2)
  , minting "committee key repeated" (datumFrom (committee [1, 2, 3, 3, 5, 6]) 4 (ownerData . ownerHash <$> [1, 2, 3]) 2)
  , minting "committee not a whole number of keys" (datumFrom (committee [1 .. 6] <> "x") 4 (ownerData . ownerHash <$> [1, 2, 3]) 2)
  , minting "committee shorter than a key" (datumFrom (BS.replicate 31 1) 1 (ownerData . ownerHash <$> [1, 2, 3]) 2)
  , minting "empty committee" (datumFrom "" 0 (ownerData . ownerHash <$> [1, 2, 3]) 2)
  , minting "committee past the maximum" (paramsDatum 17 12 3 2)
  , minting "da threshold below the floor" (paramsDatum 6 3 3 2)
  , minting "da threshold above the committee" (paramsDatum 6 7 3 2)
  , minting "no owners" (paramsDatum 6 4 0 1)
  , minting "owner hash of 27 bytes" (datumFrom (committee [1 .. 6]) 4 [ownerData (ownerHash 1), B (BS.replicate 27 2), ownerData (ownerHash 3)] 2)
  , minting "owners out of order" (datumFrom (committee [1 .. 6]) 4 (ownerData . ownerHash <$> [1, 3, 2]) 2)
  , minting "owner repeated" (datumFrom (committee [1 .. 6]) 4 (ownerData . ownerHash <$> [1, 2, 2]) 2)
  , minting "owners past the maximum" (paramsDatum 6 4 17 12)
  , minting "update threshold below the floor" (paramsDatum 6 4 3 1)
  , minting "update threshold above the owners" (paramsDatum 6 4 3 4)
  , minting "owner of the wrong kind" (datumFrom (committee [1 .. 6]) 4 [ownerData (ownerHash 1), I 2, ownerData (ownerHash 3)] 2)
  , minting "da threshold of the wrong kind" (Constr 0 [B (committee [1 .. 6]), B (fromBuiltin (blake2b_256 (toBuiltin (committee [1 .. 6])))), B "4", List (ownerData . ownerHash <$> [1, 2, 3]), I 2])
  , minting "datum with an extra field" (Constr 0 [B (committee [1 .. 6]), B (fromBuiltin (blake2b_256 (toBuiltin (committee [1 .. 6])))), I 4, List (ownerData . ownerHash <$> [1, 2, 3]), I 2, I 0])
  , minting "datum of constructor 1" (Constr 1 [B (committee [1 .. 6]), B (fromBuiltin (blake2b_256 (toBuiltin (committee [1 .. 6])))), I 4, List (ownerData . ownerHash <$> [1, 2, 3]), I 2])
  ]

-- Spend -----------------------------------------------------------------------

govIn :: Data -> TxInInfo
govIn d = TxInInfo govRef (paramsOut d)

spendTx :: Tx
spendTx =
  emptyTx
    { inputs = [govIn (paramsDatum 6 4 3 2), walletIn walletRef]
    , outputs = [paramsOut (paramsDatum 6 5 3 2)]
    , signatories = [ownerHash 1, ownerHash 2]
    , redeemers = [(Spending govRef, I 0)]
    }

spendCase :: String -> Expect -> Tx -> Case
spendCase label verdict tx =
  Case {name = label, params = parameters, scriptContext = spendingContext tx govRef, expect = verdict}

withInputDatum :: Data -> Tx -> Tx
withInputDatum d tx = tx {inputs = [govIn d, walletIn walletRef]}

spendCases :: [Case]
spendCases =
  [ spendCase "quorum updates the params" Accept spendTx
  , spendCase
      "quorum with a stranger, more lovelace, an extra token kept, params second"
      Accept
      spendTx
        { inputs =
            [ walletIn walletRef
            , TxInInfo govRef (TxOut govAddress (value 2_000_000 [(govCs, paramsName, 1), (otherCs, TokenName "x", 3)]) (inline (paramsDatum 6 4 3 2)) Nothing)
            ]
        , outputs =
            [ walletOut
            , TxOut govAddress (value 2_500_000 [(govCs, paramsName, 1), (otherCs, TokenName "x", 3)]) (inline (paramsDatum 3 2 1 1)) Nothing
            ]
        , signatories = [ownerHash 2, ownerHash 3, stranger]
        }
  , spendCase
      "an owner listed twice counts twice"
      Accept
      (withInputDatum (datumFrom (committee [1 .. 6]) 4 (ownerData . ownerHash <$> [1, 1, 2]) 2) spendTx) {signatories = [ownerHash 1]}
  , spendCase
      "threshold zero and no signer"
      Accept
      (withInputDatum (paramsDatum 6 4 3 0) spendTx) {signatories = []}
  , spendCase
      "no owners and threshold zero"
      Accept
      (withInputDatum (paramsDatum 6 4 0 0) spendTx) {signatories = []}
  , spendCase
      "spent datum with an owner of the wrong kind past the quorum"
      Accept
      (withInputDatum (datumFrom (committee [1 .. 6]) 4 [ownerData (ownerHash 1), ownerData (ownerHash 2), I 7] 2) spendTx)
  , spendCase
      "spent datum with an extra field"
      Accept
      ( withInputDatum
          (Constr 0 [B (committee [1 .. 6]), B "", I 4, List (ownerData . ownerHash <$> [1, 2, 3]), I 2, I 0])
          spendTx
      )
  , spendCase "one of two signers" Reject spendTx {signatories = [ownerHash 1]}
  , spendCase "no signer" Reject spendTx {signatories = []}
  , spendCase "no owners and threshold one" Reject (withInputDatum (paramsDatum 6 4 0 1) spendTx)
  , spendCase
      "spent datum with an owner of the wrong kind before the quorum"
      Reject
      (withInputDatum (datumFrom (committee [1 .. 6]) 4 [I 7, ownerData (ownerHash 1), ownerData (ownerHash 2)] 2) spendTx)
  , spendCase
      "spent input lacks the NFT"
      Reject
      spendTx
        { inputs = [TxInInfo govRef (TxOut govAddress (adaValue 2_000_000) (inline (paramsDatum 6 4 3 2)) Nothing), walletIn walletRef]
        , outputs = [TxOut govAddress (adaValue 2_000_000) (inline (paramsDatum 6 5 3 2)) Nothing]
        }
  , spendCase
      "spent input with a reference script"
      (ProvenRedundant "S1: MIDGARD_DA_PARAMS is minted and updated only via pvalidParamsOutput, which forbids reference scripts (docs/cross-validator-facts.md)")
      spendTx {inputs = [TxInInfo govRef (paramsOut (paramsDatum 6 4 3 2)) {txOutReferenceScript = Just (ScriptHash otherHash)}, walletIn walletRef]}
  , spendCase
      "spent input datum by hash"
      Reject
      spendTx
        { inputs = [TxInInfo govRef (paramsOut (paramsDatum 6 4 3 2)) {txOutDatum = OutputDatumHash datumHash}, walletIn walletRef]
        , datums = [(datumHash, Datum (dataToBuiltinData (paramsDatum 6 4 3 2)))]
        }
  , spendCase "output at another script" Reject spendTx {outputs = [paramsOutAt (scriptAddress otherHash) (paramsDatum 6 5 3 2)]}
  , spendCase "output gains a stake credential" Reject spendTx {outputs = [paramsOutAt stakedGovAddress (paramsDatum 6 5 3 2)]}
  , spendCase
      "output drops the stake credential"
      Reject
      spendTx {inputs = [TxInInfo govRef (paramsOutAt stakedGovAddress (paramsDatum 6 4 3 2)), walletIn walletRef]}
  , spendCase
      "staked params keep their stake credential"
      Accept
      spendTx
        { inputs = [TxInInfo govRef (paramsOutAt stakedGovAddress (paramsDatum 6 4 3 2)), walletIn walletRef]
        , outputs = [paramsOutAt stakedGovAddress (paramsDatum 6 5 3 2)]
        }
  , spendCase
      "output with a reference script"
      Reject
      spendTx {outputs = [(paramsOut (paramsDatum 6 5 3 2)) {txOutReferenceScript = Just (ScriptHash otherHash)}]}
  , spendCase
      "output datum by hash"
      Reject
      spendTx
        { outputs = [(paramsOut (paramsDatum 6 5 3 2)) {txOutDatum = OutputDatumHash datumHash}]
        , datums = [(datumHash, Datum (dataToBuiltinData (paramsDatum 6 5 3 2)))]
        }
  , spendCase "output datum below the floor" Reject spendTx {outputs = [paramsOut (paramsDatum 6 3 3 2)]}
  , spendCase
      "output datum with an extra field"
      Reject
      spendTx {outputs = [paramsOut (Constr 0 [B (committee [1 .. 6]), B (fromBuiltin (blake2b_256 (toBuiltin (committee [1 .. 6])))), I 4, List (ownerData . ownerHash <$> [1, 2, 3]), I 2, I 0])]}
  , spendCase "output loses one lovelace" Reject spendTx {outputs = [TxOut govAddress (nftValue 1_999_999) (inline (paramsDatum 6 5 3 2)) Nothing]}
  , spendCase
      "output drops a token the input held"
      Reject
      spendTx
        { inputs =
            [ TxInInfo govRef (TxOut govAddress (value 2_000_000 [(govCs, paramsName, 1), (otherCs, TokenName "x", 3)]) (inline (paramsDatum 6 4 3 2)) Nothing)
            , walletIn walletRef
            ]
        , outputs = [paramsOut (paramsDatum 6 5 3 2), TxOut wallet (value 2_000_000 [(otherCs, TokenName "x", 3)]) NoOutputDatum Nothing]
        }
  , spendCase
      "output gains a token"
      Reject
      spendTx
        { inputs = [govIn (paramsDatum 6 4 3 2), TxInInfo walletRef (TxOut wallet (value 5_000_000 [(otherCs, TokenName "x", 3)]) NoOutputDatum Nothing)]
        , outputs = [TxOut govAddress (value 2_000_000 [(govCs, paramsName, 1), (otherCs, TokenName "x", 3)]) (inline (paramsDatum 6 5 3 2)) Nothing]
        }
  ]

-- Purposes the validator does not handle ---------------------------------------

{- | The accepting mint and the accepting update, each with, beside it, a
withdrawal or a certificate of this script's credential under the handler's
redeemer: the purpose alone differs.
-}
purposeCases :: [Case]
purposeCases =
  [ Case "rewarding purpose, beside the mint" parameters (rewardingContext (rewardTx mintTx) credential) Reject
  , Case "rewarding purpose, beside the update" parameters (rewardingContext (rewardTx spendTx) credential) Reject
  , Case "certifying purpose, beside the mint" parameters (certifyingContext (certTx mintTx) 0) Reject
  , Case "certifying purpose, beside the update" parameters (certifyingContext (certTx spendTx) 0) Reject
  ]
  where
    credential = ScriptCredential (ScriptHash govHash)
    cert = TxCertRegStaking credential Nothing
    rewardTx, certTx :: Tx -> Tx
    rewardTx tx = tx {withdrawals = [(credential, 0)], redeemers = (Rewarding credential, I 0) : tx.redeemers}
    certTx tx = tx {certs = [cert], redeemers = (Certifying 0 cert, I 0) : tx.redeemers}
