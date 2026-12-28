module Validators.ProtocolParams (tests) where

import Data.ByteString qualified as BS
import Data.Word (Word8)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx

bytes :: Int -> Word8 -> BuiltinByteString
bytes n w = toBuiltin (BS.replicate n w)

ppHash, updaterHash, newUpdaterHash, otherHash, treasuryScriptHash, treasuryKeyHash :: BuiltinByteString
ppHash = bytes 28 0x71
updaterHash = bytes 28 0x52
newUpdaterHash = bytes 28 0x63
otherHash = bytes 28 0x44
treasuryScriptHash = bytes 28 0x88
treasuryKeyHash = bytes 28 0x89

ppCs, otherCs :: CurrencySymbol
ppCs = CurrencySymbol ppHash
otherCs = CurrencySymbol otherHash

paramsName :: TokenName
paramsName = TokenName "MIDGARD_PROTOCOL_PARAMS"

word64Bound :: Integer
word64Bound = 18_446_744_073_709_551_616

refAt :: Word8 -> Integer -> TxOutRef
refAt w = TxOutRef (TxId (bytes 32 w))

initRef, walletRef, laterRef, ppRef :: TxOutRef
initRef = refAt 0x55 1
walletRef = refAt 0x22 0
laterRef = refAt 0xf0 3
ppRef = refAt 0x66 0

scriptAddress :: BuiltinByteString -> Address
scriptAddress h = Address (ScriptCredential (ScriptHash h)) Nothing

ppAddress, stakedPpAddress, newSpendAddress, wallet :: Address
ppAddress = scriptAddress ppHash
stakedPpAddress = Address (ScriptCredential (ScriptHash ppHash)) (Just (StakingHash (PubKeyCredential (ownerHash 1))))
newSpendAddress = scriptAddress otherHash
wallet = Address (PubKeyCredential (PubKeyHash (bytes 28 0x77))) Nothing

updaterCred, otherCred :: Credential
updaterCred = ScriptCredential (ScriptHash updaterHash)
otherCred = ScriptCredential (ScriptHash otherHash)

inline :: Data -> OutputDatum
inline d = OutputDatum (Datum (dataToBuiltinData d))

datumHash :: DatumHash
datumHash = DatumHash (bytes 32 0x0d)

walletOut :: TxOut
walletOut = TxOut wallet (adaValue 3_000_000) NoOutputDatum Nothing

walletIn :: TxOutRef -> TxInInfo
walletIn ref = TxInInfo ref (TxOut wallet (adaValue 5_000_000) NoOutputDatum Nothing)

ownerHash :: Word8 -> PubKeyHash
ownerHash i = PubKeyHash (toBuiltin (BS.replicate 27 0 <> BS.singleton i))

opHash :: Word8 -> PubKeyHash
opHash i = PubKeyHash (toBuiltin (BS.replicate 27 0x10 <> BS.singleton i))

stranger :: PubKeyHash
stranger = PubKeyHash (bytes 28 0x99)

pkhData :: PubKeyHash -> Data
pkhData (PubKeyHash h) = B (fromBuiltin h)

multisigConfig :: [Word8] -> Integer -> Data
multisigConfig owners threshold =
  Constr 0 [List (pkhData . ownerHash <$> owners), I threshold]

scheduledFee :: Integer -> Integer -> Integer -> Data
scheduledFee a b activatesAt = Constr 0 [I a, I b, I activatesAt]

someD :: Data -> Data
someD x = Constr 0 [x]

noneD :: Data
noneD = Constr 1 []

scriptCredD :: BuiltinByteString -> Data
scriptCredD h = Constr 1 [B (fromBuiltin h)]

keyCredD :: BuiltinByteString -> Data
keyCredD h = Constr 0 [B (fromBuiltin h)]

allowListSome :: [Word8] -> Data
allowListSome ops = someD (List (pkhData . opHash <$> ops))

datumWith ::
  BuiltinByteString ->
  Data ->
  Integer ->
  Integer ->
  Data ->
  Data ->
  Data ->
  Data
datumWith updHash updData feeA feeB pending treasury allowList =
  Constr
    0
    [ B (fromBuiltin updHash)
    , updData
    , I feeA
    , I feeB
    , pending
    , slotConfig 0 0 1_000
    , treasury
    , allowList
    ]

slotConfig :: Integer -> Integer -> Integer -> Data
slotConfig time slot len = Constr 0 [I time, I slot, I len]

withSlots :: Data -> Data -> Data
withSlots cfg (Constr 0 fs) = Constr 0 (take 5 fs <> [cfg] <> drop 6 fs)
withSlots _ _ = error "expected protocol parameters"

defaultDatum :: Data
defaultDatum =
  datumWith
    updaterHash
    (multisigConfig [1, 2, 3] 2)
    1
    2_000
    noneD
    (scriptCredD treasuryScriptHash)
    (allowListSome [1, 2])

nftValue :: Integer -> Value
nftValue lovelace = value lovelace [(ppCs, paramsName, 1)]

paramsOutAt :: Address -> Integer -> Data -> TxOut
paramsOutAt address lovelace d = TxOut address (nftValue lovelace) (inline d) Nothing

paramsOut :: Data -> TxOut
paramsOut = paramsOutAt ppAddress 2_000_000

paramsIn :: Data -> TxInInfo
paramsIn d = TxInInfo ppRef (paramsOut d)

ppParams :: [Data]
ppParams = [toData initRef]

updaterDelay :: Integer
updaterDelay = 3_600_000

updaterParamsWith :: Integer -> [Data]
updaterParamsWith delay = [B (fromBuiltin ppHash), I delay]

updaterParams :: [Data]
updaterParams = updaterParamsWith updaterDelay

updateRedeemer, activateRedeemer, fullUpgradeRedeemer :: Data
updateRedeemer = Constr 0 []
activateRedeemer = Constr 1 []
fullUpgradeRedeemer = Constr 2 []

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "protocol_params"
    [ differentialPort ledger "protocol_params.protocol_params.mint" mintCases
    , differentialPort ledger "protocol_params.protocol_params.spend" spendCases
    , differentialPort ledger "protocol_params.protocol_params.else" ppPurposeCases
    , differentialPort ledger "protocol_params_updater.multisig.withdraw" updaterCases
    , differentialPort ledger "protocol_params_updater.multisig.else" updaterPurposeCases
    ]

-- protocol_params.mint --------------------------------------------------------

mintTx :: Tx
mintTx =
  emptyTx
    { inputs = [walletIn initRef]
    , outputs = [paramsOut defaultDatum]
    , mint = [(ppCs, paramsName, 1)]
    , redeemers = [(Minting ppCs, I 0)]
    }

mintCase :: String -> Expect -> Tx -> Case
mintCase label verdict tx =
  Case {name = label, params = ppParams, scriptContext = mintingContext tx ppCs, expect = verdict}

mintingDatum :: String -> Expect -> Data -> Case
mintingDatum label verdict d = mintCase label verdict mintTx {outputs = [paramsOut d]}

mintCases :: [Case]
mintCases =
  [ mintCase "mints singleton protocol params NFT with valid datum" Accept mintTx
  , mintingDatum "maximum slot fields" Accept $
      withSlots (slotConfig (word64Bound - 1) (word64Bound - 1) (word64Bound - 1)) defaultDatum
  , mintingDatum "negative zero_time" Reject (withSlots (slotConfig (-1) 0 1) defaultDatum)
  , mintingDatum "zero_time overflow" Reject (withSlots (slotConfig word64Bound 0 1) defaultDatum)
  , mintingDatum "negative zero_slot" Reject (withSlots (slotConfig 0 (-1) 1) defaultDatum)
  , mintingDatum "zero_slot overflow" Reject (withSlots (slotConfig 0 word64Bound 1) defaultDatum)
  , mintingDatum "negative slot_length" Reject (withSlots (slotConfig 0 0 (-1)) defaultDatum)
  , mintingDatum "zero slot_length" Reject (withSlots (slotConfig 0 0 0) defaultDatum)
  , mintingDatum "slot_length overflow" Reject (withSlots (slotConfig 0 0 word64Bound) defaultDatum)
  , mintingDatum "wrong slot constructor" Reject (withSlots (Constr 1 [I 0, I 0, I 1]) defaultDatum)
  , mintingDatum "missing slot field" Reject (withSlots (Constr 0 [I 0, I 0]) defaultDatum)
  , mintingDatum "extra slot field" Reject (withSlots (Constr 0 [I 0, I 0, I 1, I 0]) defaultDatum)
  , mintCase
      "mints staked, second output, extra policy minted, permissionless allowlist, key treasury, pending fee"
      Accept
      mintTx
        { inputs = [walletIn walletRef, walletIn initRef, walletIn laterRef]
        , outputs =
            [ walletOut
            , paramsOutAt
                stakedPpAddress
                2_500_000
                ( datumWith
                    updaterHash
                    (I 42)
                    0
                    (word64Bound - 1)
                    (someD (scheduledFee (word64Bound - 1) 0 10_000))
                    (keyCredD treasuryKeyHash)
                    noneD
                )
            , walletOut
            ]
        , mint = [(ppCs, paramsName, 1), (otherCs, TokenName "x", 5)]
        }
  , mintingDatum
      "mints with Some([]) allowlist (paused registrations)"
      Accept
      (datumWith updaterHash (multisigConfig [1] 1) 1 2_000 noneD (scriptCredD treasuryScriptHash) (allowListSome []))
  , mintCase
      "mints two params NFTs"
      Reject
      mintTx
        { outputs = [paramsOut defaultDatum, TxOut wallet (nftValue 2_000_000) NoOutputDatum Nothing]
        , mint = [(ppCs, paramsName, 2)]
        }
  , mintCase
      "mints wrong asset name"
      Reject
      mintTx
        { outputs = [TxOut ppAddress (value 2_000_000 [(ppCs, TokenName "OTHER", 1)]) (inline defaultDatum) Nothing]
        , mint = [(ppCs, TokenName "OTHER", 1)]
        }
  , mintCase
      "mints a second asset name under own policy"
      Reject
      mintTx
        { outputs = [paramsOut defaultDatum, TxOut wallet (value 2_000_000 [(ppCs, TokenName "OTHER", 1)]) NoOutputDatum Nothing]
        , mint = [(ppCs, TokenName "OTHER", 1), (ppCs, paramsName, 1)]
        }
  , mintCase
      "burns instead of minting"
      Reject
      mintTx
        { inputs = [paramsIn defaultDatum, walletIn initRef]
        , outputs = [walletOut]
        , mint = [(ppCs, paramsName, -1)]
        }
  , mintCase "mints without spending init_ref" Reject mintTx {inputs = [walletIn walletRef]}
  , mintCase "output at another script" Reject mintTx {outputs = [paramsOutAt (scriptAddress otherHash) 2_000_000 defaultDatum]}
  , mintCase "output at a key address" Reject mintTx {outputs = [paramsOutAt wallet 2_000_000 defaultDatum]}
  , mintCase
      "output carries a reference script"
      Reject
      mintTx {outputs = [(paramsOut defaultDatum) {txOutReferenceScript = Just (ScriptHash otherHash)}]}
  , mintCase
      "output carries extra non-Ada token"
      Reject
      mintTx {outputs = [TxOut ppAddress (value 2_000_000 [(ppCs, paramsName, 1), (otherCs, TokenName "x", 1)]) (inline defaultDatum) Nothing]}
  , mintCase
      "output uses datum hash instead of inline datum"
      Reject
      mintTx
        { outputs = [(paramsOut defaultDatum) {txOutDatum = OutputDatumHash datumHash}]
        , datums = [(datumHash, Datum (dataToBuiltinData defaultDatum))]
        }
  , mintCase
      "two outputs hold the params NFT"
      Reject
      mintTx {outputs = [paramsOut defaultDatum, paramsOut defaultDatum]}
  , mintingDatum "datum of constructor 1" Reject $
      case defaultDatum of
        Constr _ fs -> Constr 1 fs
        other -> other
  , mintingDatum "datum with extra ninth field" Reject $
      case defaultDatum of
        Constr 0 fs -> Constr 0 (fs <> [I 0])
        other -> other
  , mintingDatum "datum with only seven fields" Reject $
      case defaultDatum of
        Constr 0 fs -> Constr 0 (take 7 fs)
        other -> other
  , mintingDatum
      "updater_script_hash of 27 bytes"
      Reject
      (datumWith (bytes 27 0x52) (multisigConfig [1] 1) 1 2_000 noneD (scriptCredD treasuryScriptHash) noneD)
  , mintingDatum
      "updater_script_hash of 29 bytes"
      Reject
      (datumWith (bytes 29 0x52) (multisigConfig [1] 1) 1 2_000 noneD (scriptCredD treasuryScriptHash) noneD)
  , mintingDatum
      "min_fee_a negative"
      Reject
      (datumWith updaterHash (multisigConfig [1] 1) (-1) 2_000 noneD (scriptCredD treasuryScriptHash) noneD)
  , mintingDatum
      "min_fee_a at 2^64"
      Reject
      (datumWith updaterHash (multisigConfig [1] 1) word64Bound 2_000 noneD (scriptCredD treasuryScriptHash) noneD)
  , mintingDatum
      "min_fee_b negative"
      Reject
      (datumWith updaterHash (multisigConfig [1] 1) 1 (-1) noneD (scriptCredD treasuryScriptHash) noneD)
  , mintingDatum
      "min_fee_b at 2^64"
      Reject
      (datumWith updaterHash (multisigConfig [1] 1) 1 word64Bound noneD (scriptCredD treasuryScriptHash) noneD)
  , mintingDatum
      "pending_fee_update negative min_fee_a"
      Reject
      (datumWith updaterHash (multisigConfig [1] 1) 1 2_000 (someD (scheduledFee (-1) 0 100)) (scriptCredD treasuryScriptHash) noneD)
  , mintingDatum
      "pending_fee_update min_fee_b at 2^64"
      Reject
      (datumWith updaterHash (multisigConfig [1] 1) 1 2_000 (someD (scheduledFee 0 word64Bound 100)) (scriptCredD treasuryScriptHash) noneD)
  , mintingDatum
      "pending_fee_update negative activates_at"
      Reject
      (datumWith updaterHash (multisigConfig [1] 1) 1 2_000 (someD (scheduledFee 1 2_000 (-1))) (scriptCredD treasuryScriptHash) noneD)
  , mintingDatum
      "pending_fee_update activates_at at 2^64"
      Reject
      (datumWith updaterHash (multisigConfig [1] 1) 1 2_000 (someD (scheduledFee 1 2_000 word64Bound)) (scriptCredD treasuryScriptHash) noneD)
  , mintingDatum
      "pending_fee_update scheduled constructor 1"
      Reject
      (datumWith updaterHash (multisigConfig [1] 1) 1 2_000 (someD (Constr 1 [I 1, I 2, I 3])) (scriptCredD treasuryScriptHash) noneD)
  , mintingDatum
      "pending_fee_update extra field in None"
      Reject
      (datumWith updaterHash (multisigConfig [1] 1) 1 2_000 (Constr 1 [I 0]) (scriptCredD treasuryScriptHash) noneD)
  , mintingDatum
      "pending_fee_update option tag 2"
      Reject
      (datumWith updaterHash (multisigConfig [1] 1) 1 2_000 (Constr 2 []) (scriptCredD treasuryScriptHash) noneD)
  , mintingDatum
      "treasury credential tag 2"
      Reject
      (datumWith updaterHash (multisigConfig [1] 1) 1 2_000 noneD (Constr 2 [B (fromBuiltin treasuryScriptHash)]) noneD)
  , mintingDatum
      "treasury credential 27-byte hash"
      Reject
      (datumWith updaterHash (multisigConfig [1] 1) 1 2_000 noneD (scriptCredD (bytes 27 0x88)) noneD)
  , mintingDatum
      "treasury credential extra field"
      Reject
      (datumWith updaterHash (multisigConfig [1] 1) 1 2_000 noneD (Constr 1 [B (fromBuiltin treasuryScriptHash), I 0]) noneD)
  , mintingDatum
      "operator_allow_list unsorted"
      Reject
      (datumWith updaterHash (multisigConfig [1] 1) 1 2_000 noneD (scriptCredD treasuryScriptHash) (allowListSome [2, 1]))
  , mintingDatum
      "operator_allow_list duplicate key"
      Reject
      (datumWith updaterHash (multisigConfig [1] 1) 1 2_000 noneD (scriptCredD treasuryScriptHash) (allowListSome [1, 1]))
  , mintingDatum
      "operator_allow_list 27-byte key"
      Reject
      (datumWith updaterHash (multisigConfig [1] 1) 1 2_000 noneD (scriptCredD treasuryScriptHash) (someD (List [B (BS.replicate 27 0x10)])))
  , mintingDatum
      "operator_allow_list wrong element kind"
      Reject
      (datumWith updaterHash (multisigConfig [1] 1) 1 2_000 noneD (scriptCredD treasuryScriptHash) (someD (List [I 7])))
  , mintingDatum
      "operator_allow_list None with extra field"
      Reject
      (datumWith updaterHash (multisigConfig [1] 1) 1 2_000 noneD (scriptCredD treasuryScriptHash) (Constr 1 [I 0]))
  ]

-- protocol_params.spend (pure withdraw-zero yield) ----------------------------

spendTx :: Tx
spendTx =
  emptyTx
    { inputs = [paramsIn defaultDatum, walletIn walletRef]
    , outputs = [paramsOut defaultDatum]
    , withdrawals = [(updaterCred, 0)]
    , redeemers = [(Spending ppRef, I 0), (Rewarding updaterCred, updateRedeemer)]
    }

spendCase :: String -> Expect -> Tx -> Case
spendCase label verdict tx =
  Case {name = label, params = ppParams, scriptContext = spendingContext tx ppRef, expect = verdict}

spendCases :: [Case]
spendCases =
  [ spendCase "yields cleanly to active updater_script_hash zero withdrawal" Accept spendTx
  , spendCase
      "accepts non-zero reward withdrawal so accrued rewards never brick params"
      Accept
      spendTx {withdrawals = [(updaterCred, 1_500_000)]}
  , spendCase
      "accepts alongside other script and key withdrawals and arbitrary spend redeemer"
      Accept
      spendTx
        { withdrawals =
            [ (otherCred, 0)
            , (updaterCred, 0)
            , (PubKeyCredential (ownerHash 1), 500_000)
            ]
        , redeemers =
            [ (Spending ppRef, Constr 9 [B "ignored"])
            , (Rewarding otherCred, I 0)
            , (Rewarding updaterCred, updateRedeemer)
            ]
        }
  , spendCase
      "pure yield allows FullUpgrade moving NFT to a new spending script when updater withdraws"
      Accept
      spendTx {outputs = [paramsOutAt newSpendAddress 2_000_000 (Constr 7 [I 99])]}
  , spendCase
      "missing updater withdrawal"
      Reject
      spendTx {withdrawals = [], redeemers = [(Spending ppRef, I 0)]}
  , spendCase
      "withdrawal of a different script hash"
      Reject
      spendTx
        { withdrawals = [(otherCred, 0)]
        , redeemers = [(Spending ppRef, I 0), (Rewarding otherCred, updateRedeemer)]
        }
  , spendCase
      "PubKeyCredential withdrawal with the same 28-byte hash is rejected"
      Reject
      spendTx
        { withdrawals = [(PubKeyCredential (PubKeyHash updaterHash), 0)]
        , redeemers = [(Spending ppRef, I 0)]
        }
  , spendCase
      "spent input lacks the params NFT"
      Reject
      spendTx
        { inputs = [TxInInfo ppRef (TxOut ppAddress (adaValue 2_000_000) (inline defaultDatum) Nothing), walletIn walletRef]
        }
  , spendCase
      "spent input carries datum hash instead of inline datum"
      Reject
      spendTx
        { inputs = [TxInInfo ppRef ((paramsOut defaultDatum) {txOutDatum = OutputDatumHash datumHash}), walletIn walletRef]
        , datums = [(datumHash, Datum (dataToBuiltinData defaultDatum))]
        }
  , spendCase
      "spent input has no datum"
      Reject
      spendTx
        { inputs = [TxInInfo ppRef ((paramsOut defaultDatum) {txOutDatum = NoOutputDatum}), walletIn walletRef]
        }
  ]

ppPurposeCases :: [Case]
ppPurposeCases =
  [ Case "rewarding purpose rejected" ppParams (rewardingContext (rewardTx spendTx) cred) Reject
  , Case "certifying purpose rejected" ppParams (certifyingContext (certTx mintTx) 0) Reject
  ]
  where
    cred = ScriptCredential (ScriptHash ppHash)
    cert = TxCertRegStaking cred Nothing
    rewardTx tx = tx {withdrawals = (cred, 0) : tx.withdrawals, redeemers = (Rewarding cred, I 0) : tx.redeemers}
    certTx tx = tx {certs = [cert], redeemers = (Certifying 0 cert, I 0) : tx.redeemers}

-- protocol_params_updater.multisig.withdraw -----------------------------------

updaterTx :: Data -> Data -> Data -> Tx
updaterTx inD outD red =
  emptyTx
    { inputs = [paramsIn inD, walletIn walletRef]
    , outputs = [paramsOut outD]
    , withdrawals = [(updaterCred, 0)]
    , signatories = [ownerHash 1, ownerHash 2]
    , redeemers = [(Spending ppRef, I 0), (Rewarding updaterCred, red)]
    }

updaterCaseWith :: [Data] -> String -> Expect -> Tx -> Case
updaterCaseWith ps label verdict tx =
  Case {name = label, params = ps, scriptContext = rewardingContext tx updaterCred, expect = verdict}

updaterCase :: String -> Expect -> Tx -> Case
updaterCase = updaterCaseWith updaterParams

pendingDatum :: Data
pendingDatum =
  datumWith
    updaterHash
    (multisigConfig [1, 2, 3] 2)
    1
    2_000
    (someD (scheduledFee 2 5_000 10_000_000))
    (scriptCredD treasuryScriptHash)
    (allowListSome [1, 2])

promotedDatum :: Data
promotedDatum =
  datumWith
    updaterHash
    (multisigConfig [1, 2, 3] 2)
    2
    5_000
    noneD
    (scriptCredD treasuryScriptHash)
    (allowListSome [1, 2])

updaterCases :: [Case]
updaterCases =
  -- UpdateParameters happy paths
  [ updaterCase
      "UpdateParameters: rotates owners/threshold, treasury, and allowlist to permissionless (None)"
      Accept
      ( updaterTx
          defaultDatum
          (datumWith updaterHash (multisigConfig [2, 3, 4, 5] 3) 1 2_000 noneD (keyCredD treasuryKeyHash) noneD)
          updateRedeemer
      )
  , updaterCase
      "UpdateParameters: adjusts lovelace down for smaller datum while keeping NFT-only value"
      Accept
      (updaterTx defaultDatum (datumWith updaterHash (multisigConfig [1] 1) 1 2_000 noneD (scriptCredD treasuryScriptHash) noneD) updateRedeemer)
        { outputs = [paramsOutAt ppAddress 1_500_000 (datumWith updaterHash (multisigConfig [1] 1) 1 2_000 noneD (scriptCredD treasuryScriptHash) noneD)] }
  , updaterCase
      "UpdateParameters: keeps staked address unchanged"
      Accept
      (updaterTx defaultDatum defaultDatum updateRedeemer)
        { inputs = [TxInInfo ppRef (paramsOutAt stakedPpAddress 2_000_000 defaultDatum), walletIn walletRef]
        , outputs = [paramsOutAt stakedPpAddress 2_500_000 defaultDatum]
        }
  , updaterCase
      "UpdateParameters: upgrades updater_script_hash with arbitrary non-multisig updater_data and NO co-withdrawal"
      Accept
      ( updaterTx
          defaultDatum
          (datumWith newUpdaterHash (Constr 4 [B "dao-state", I 999]) 1 2_000 noneD (scriptCredD treasuryScriptHash) (allowListSome [1, 2]))
          updateRedeemer
      )
  , updaterCase
      "UpdateParameters: schedules pending fee update at exact upper + delay"
      Accept
      (updaterTx defaultDatum pendingDatum updateRedeemer)
        { validRange = Interval (LowerBound NegInf True) (UpperBound (Finite (POSIXTime (10_000_000 - updaterDelay))) True) }
  , updaterCase
      "UpdateParameters: schedules pending fee update with exclusive upper bound"
      Accept
      (updaterTx defaultDatum pendingDatum updateRedeemer)
        { validRange = Interval (LowerBound (Finite 1_000) True) (UpperBound (Finite (POSIXTime (10_000_000 - updaterDelay + 1))) False) }
  , updaterCase
      "UpdateParameters: keeps untouched pending fee update without validity range"
      Accept
      ( updaterTx
          pendingDatum
          (datumWith updaterHash (multisigConfig [1, 2, 3] 2) 1 2_000 (someD (scheduledFee 2 5_000 10_000_000)) (keyCredD treasuryKeyHash) noneD)
          updateRedeemer
      )
  , updaterCase
      "UpdateParameters: cancels pending fee update without validity range"
      Accept
      (updaterTx pendingDatum defaultDatum updateRedeemer)
  , updaterCase
      "UpdateParameters: replaces pending fee update with fresh delay"
      Accept
      ( updaterTx
          pendingDatum
          (datumWith updaterHash (multisigConfig [1, 2, 3] 2) 1 2_000 (someD (scheduledFee 3 6_000 20_000_000)) (scriptCredD treasuryScriptHash) (allowListSome [1, 2]))
          updateRedeemer
      )
        { validRange = Interval (LowerBound NegInf True) (UpperBound (Finite (POSIXTime (20_000_000 - updaterDelay))) True) }
  , updaterCase
      "UpdateParameters: promotes matured pending fee update at exact activates_at == lower"
      Accept
      (updaterTx pendingDatum promotedDatum updateRedeemer)
        { validRange = Interval (LowerBound (Finite 10_000_000) True) (UpperBound PosInf True) }
  , updaterCase
      "UpdateParameters: promotes matured pending fee update AND schedules next pending update atomically"
      Accept
      ( updaterTx
          pendingDatum
          (datumWith updaterHash (multisigConfig [1, 2, 3] 2) 2 5_000 (someD (scheduledFee 4 8_000 20_000_000)) (scriptCredD treasuryScriptHash) (allowListSome [1, 2]))
          updateRedeemer
      )
        { validRange = Interval (LowerBound (Finite 10_000_000) True) (UpperBound (Finite (POSIXTime (20_000_000 - updaterDelay))) True) }
  , updaterCaseWith
      (updaterParamsWith 0)
      "UpdateParameters: delay == 0 allows immediate active fee change without validity range"
      Accept
      (updaterTx defaultDatum promotedDatum updateRedeemer)
  , -- UpdateParameters adversarial rejections
    updaterCase
      "UpdateParameters: rejects insufficient multisig quorum (1 of 2)"
      Reject
      (updaterTx defaultDatum defaultDatum updateRedeemer) {signatories = [ownerHash 1, stranger]}
  , updaterCase
      "UpdateParameters: rejects zero signers"
      Reject
      (updaterTx defaultDatum defaultDatum updateRedeemer) {signatories = []}
  , updaterCase
      "UpdateParameters: rejects threshold == 0 in spent updater_data (fail-closed)"
      Reject
      (updaterTx (datumWith updaterHash (multisigConfig [1, 2] 0) 1 2_000 noneD (scriptCredD treasuryScriptHash) noneD) defaultDatum updateRedeemer)
        {signatories = []}
  , updaterCase
      "UpdateParameters: rejects superseded updater (inUpdaterHash /= ownHash)"
      Reject
      (updaterTx (datumWith newUpdaterHash (multisigConfig [1, 2, 3] 2) 1 2_000 noneD (scriptCredD treasuryScriptHash) noneD) defaultDatum updateRedeemer)
  , updaterCase
      "UpdateParameters: rejects missing params NFT input"
      Reject
      (updaterTx defaultDatum defaultDatum updateRedeemer)
        { inputs = [TxInInfo ppRef (TxOut ppAddress (adaValue 2_000_000) (inline defaultDatum) Nothing), walletIn walletRef] }
  , updaterCase
      "UpdateParameters: rejects moving NFT to another script address"
      Reject
      (updaterTx defaultDatum defaultDatum updateRedeemer)
        { outputs = [paramsOutAt newSpendAddress 2_000_000 defaultDatum] }
  , updaterCase
      "UpdateParameters: rejects adding stake credential to unstaked params"
      Reject
      (updaterTx defaultDatum defaultDatum updateRedeemer)
        { outputs = [paramsOutAt stakedPpAddress 2_000_000 defaultDatum] }
  , updaterCase
      "UpdateParameters: rejects output carrying a reference script"
      Reject
      (updaterTx defaultDatum defaultDatum updateRedeemer)
        { outputs = [(paramsOut defaultDatum) {txOutReferenceScript = Just (ScriptHash otherHash)}] }
  , updaterCase
      "UpdateParameters: rejects output carrying extra native token"
      Reject
      (updaterTx defaultDatum defaultDatum updateRedeemer)
        { outputs = [TxOut ppAddress (value 2_000_000 [(ppCs, paramsName, 1), (otherCs, TokenName "x", 1)]) (inline defaultDatum) Nothing] }
  , updaterCase
      "UpdateParameters: rejects empty owners when staying on multisig updater"
      Reject
      (updaterTx defaultDatum (datumWith updaterHash (multisigConfig [] 0) 1 2_000 noneD (scriptCredD treasuryScriptHash) noneD) updateRedeemer)
  , updaterCase
      "UpdateParameters: rejects threshold == 0 when staying on multisig updater"
      Reject
      (updaterTx defaultDatum (datumWith updaterHash (multisigConfig [1, 2] 0) 1 2_000 noneD (scriptCredD treasuryScriptHash) noneD) updateRedeemer)
  , updaterCase
      "UpdateParameters: rejects threshold > len(owners) when staying on multisig updater"
      Reject
      (updaterTx defaultDatum (datumWith updaterHash (multisigConfig [1, 2] 3) 1 2_000 noneD (scriptCredD treasuryScriptHash) noneD) updateRedeemer)
  , updaterCase
      "UpdateParameters: rejects unsorted owners when staying on multisig updater"
      Reject
      (updaterTx defaultDatum (datumWith updaterHash (multisigConfig [2, 1] 1) 1 2_000 noneD (scriptCredD treasuryScriptHash) noneD) updateRedeemer)
  , updaterCase
      "UpdateParameters: rejects duplicate owner when staying on multisig updater"
      Reject
      (updaterTx defaultDatum (datumWith updaterHash (multisigConfig [1, 1] 1) 1 2_000 noneD (scriptCredD treasuryScriptHash) noneD) updateRedeemer)
  , updaterCase
      "UpdateParameters: rejects 27-byte owner when staying on multisig updater"
      Reject
      (updaterTx defaultDatum (datumWith updaterHash (Constr 0 [List [B (BS.replicate 27 1)], I 1]) 1 2_000 noneD (scriptCredD treasuryScriptHash) noneD) updateRedeemer)
  , updaterCase
      "UpdateParameters: rejects non-MultisigConfig updater_data when staying on multisig updater"
      Reject
      (updaterTx defaultDatum (datumWith updaterHash (Constr 1 [I 1]) 1 2_000 noneD (scriptCredD treasuryScriptHash) noneD) updateRedeemer)
  , updaterCase
      "UpdateParameters: rejects upgrading updater_script_hash to 27 bytes"
      Reject
      (updaterTx defaultDatum (datumWith (bytes 27 0x63) (I 0) 1 2_000 noneD (scriptCredD treasuryScriptHash) noneD) updateRedeemer)
  , updaterCase
      "UpdateParameters: rejects direct active fee jump bypassing timelock (delay > 0)"
      Reject
      (updaterTx defaultDatum promotedDatum updateRedeemer)
  , updaterCase
      "UpdateParameters: rejects scheduling pending fee 1 ms too early"
      Reject
      (updaterTx defaultDatum pendingDatum updateRedeemer)
        { validRange = Interval (LowerBound NegInf True) (UpperBound (Finite (POSIXTime (10_000_000 - updaterDelay + 1))) True) }
  , updaterCase
      "UpdateParameters: rejects scheduling pending fee with PosInf upper bound"
      Reject
      (updaterTx defaultDatum pendingDatum updateRedeemer)
        { validRange = Interval (LowerBound (Finite 1_000) True) (UpperBound PosInf True) }
  , updaterCase
      "UpdateParameters: rejects scheduling with empty validity interval (lower == upper)"
      Reject
      (updaterTx defaultDatum pendingDatum updateRedeemer)
        { validRange = Interval (LowerBound (Finite 1_000) True) (UpperBound (Finite 1_000) True) }
  , updaterCase
      "UpdateParameters: rejects promoting pending fee 1 ms before activates_at"
      Reject
      (updaterTx pendingDatum promotedDatum updateRedeemer)
        { validRange = Interval (LowerBound (Finite 9_999_999) True) (UpperBound PosInf True) }
  , updaterCase
      "UpdateParameters: rejects promoting pending fee with NegInf lower bound"
      Reject
      (updaterTx pendingDatum promotedDatum updateRedeemer)
        { validRange = Interval (LowerBound NegInf True) (UpperBound (Finite 20_000_000) True) }
  , updaterCase
      "UpdateParameters: rejects promoting wrong min_fee_a"
      Reject
      ( updaterTx
          pendingDatum
          (datumWith updaterHash (multisigConfig [1, 2, 3] 2) 99 5_000 noneD (scriptCredD treasuryScriptHash) (allowListSome [1, 2]))
          updateRedeemer
      )
        { validRange = Interval (LowerBound (Finite 10_000_000) True) (UpperBound PosInf True) }
  , updaterCase
      "UpdateParameters: rejects promoting while keeping stale inPending without fresh delay"
      Reject
      ( updaterTx
          pendingDatum
          (datumWith updaterHash (multisigConfig [1, 2, 3] 2) 2 5_000 (someD (scheduledFee 2 5_000 10_000_000)) (scriptCredD treasuryScriptHash) (allowListSome [1, 2]))
          updateRedeemer
      )
        { validRange = Interval (LowerBound (Finite 10_000_000) True) (UpperBound (Finite 10_000_001) True) }
  , updaterCase
      "UpdateParameters: rejects replacing pending fee without full delay"
      Reject
      ( updaterTx
          pendingDatum
          (datumWith updaterHash (multisigConfig [1, 2, 3] 2) 1 2_000 (someD (scheduledFee 3 6_000 10_000_000)) (scriptCredD treasuryScriptHash) (allowListSome [1, 2]))
          updateRedeemer
      )
        { validRange = Interval (LowerBound NegInf True) (UpperBound (Finite (POSIXTime (10_000_000 - updaterDelay + 1))) True) }
  , updaterCaseWith
      (updaterParamsWith 0)
      "UpdateParameters: delay == 0 still requires finite upper bound when scheduling pending fee"
      Reject
      (updaterTx defaultDatum pendingDatum updateRedeemer)
        { validRange = always }
  , updaterCase "UpdateParameters: multisig changes slot mapping" Accept
      (updaterTx defaultDatum (withSlots (slotConfig 10_000 5 500) defaultDatum) updateRedeemer)
  , updaterCase "UpdateParameters: refuses invalid slot length" Reject
      (updaterTx defaultDatum (withSlots (slotConfig 10_000 5 0) defaultDatum) updateRedeemer)
  , updaterCase "UpdateParameters: slot change requires quorum" Reject
      (updaterTx defaultDatum (withSlots (slotConfig 10_000 5 500) defaultDatum) updateRedeemer) {signatories = [ownerHash 1]}
  , updaterCase "ActivatePendingFeeUpdate: rejects slot mapping change" Reject
      (updaterTx pendingDatum (withSlots (slotConfig 10_000 5 500) promotedDatum) activateRedeemer)
        { signatories = []
        , validRange = Interval (LowerBound (Finite 10_000_000) True) (UpperBound PosInf True)
        }
  , -- ActivatePendingFeeUpdate (permissionless crank)
    updaterCase
      "ActivatePendingFeeUpdate: permissionless crank succeeds with zero signers at exact activates_at"
      Accept
      (updaterTx pendingDatum promotedDatum activateRedeemer)
        { signatories = []
        , validRange = Interval (LowerBound (Finite 10_000_000) True) (UpperBound PosInf True)
        }
  , updaterCase
      "ActivatePendingFeeUpdate: allows topping up lovelace on staked address"
      Accept
      (updaterTx pendingDatum promotedDatum activateRedeemer)
        { inputs = [TxInInfo ppRef (paramsOutAt stakedPpAddress 2_000_000 pendingDatum), walletIn walletRef]
        , outputs = [paramsOutAt stakedPpAddress 2_500_000 promotedDatum]
        , signatories = []
        , validRange = Interval (LowerBound (Finite 10_000_000) True) (UpperBound (Finite 10_001_000) True)
        }
  , updaterCase
      "ActivatePendingFeeUpdate: rejects when pending_fee_update is None"
      Reject
      (updaterTx defaultDatum defaultDatum activateRedeemer)
        { signatories = []
        , validRange = Interval (LowerBound (Finite 10_000_000) True) (UpperBound PosInf True)
        }
  , updaterCase
      "ActivatePendingFeeUpdate: rejects 1 ms before activates_at"
      Reject
      (updaterTx pendingDatum promotedDatum activateRedeemer)
        { signatories = []
        , validRange = Interval (LowerBound (Finite 9_999_999) True) (UpperBound PosInf True)
        }
  , updaterCase
      "ActivatePendingFeeUpdate: rejects NegInf lower bound"
      Reject
      (updaterTx pendingDatum promotedDatum activateRedeemer)
        { signatories = []
        , validRange = always
        }
  , updaterCase
      "ActivatePendingFeeUpdate: rejects draining even 1 lovelace"
      Reject
      (updaterTx pendingDatum promotedDatum activateRedeemer)
        { outputs = [paramsOutAt ppAddress 1_999_999 promotedDatum]
        , signatories = []
        , validRange = Interval (LowerBound (Finite 10_000_000) True) (UpperBound PosInf True)
        }
  , updaterCase
      "ActivatePendingFeeUpdate: rejects mutating updater_script_hash"
      Reject
      ( updaterTx
          pendingDatum
          (datumWith newUpdaterHash (multisigConfig [1, 2, 3] 2) 2 5_000 noneD (scriptCredD treasuryScriptHash) (allowListSome [1, 2]))
          activateRedeemer
      )
        { signatories = []
        , validRange = Interval (LowerBound (Finite 10_000_000) True) (UpperBound PosInf True)
        }
  , updaterCase
      "ActivatePendingFeeUpdate: rejects mutating updater_data"
      Reject
      ( updaterTx
          pendingDatum
          (datumWith updaterHash (multisigConfig [1] 1) 2 5_000 noneD (scriptCredD treasuryScriptHash) (allowListSome [1, 2]))
          activateRedeemer
      )
        { signatories = []
        , validRange = Interval (LowerBound (Finite 10_000_000) True) (UpperBound PosInf True)
        }
  , updaterCase
      "ActivatePendingFeeUpdate: rejects mutating protocol_treasury_credential"
      Reject
      ( updaterTx
          pendingDatum
          (datumWith updaterHash (multisigConfig [1, 2, 3] 2) 2 5_000 noneD (keyCredD treasuryKeyHash) (allowListSome [1, 2]))
          activateRedeemer
      )
        { signatories = []
        , validRange = Interval (LowerBound (Finite 10_000_000) True) (UpperBound PosInf True)
        }
  , updaterCase
      "ActivatePendingFeeUpdate: rejects mutating operator_allow_list"
      Reject
      ( updaterTx
          pendingDatum
          (datumWith updaterHash (multisigConfig [1, 2, 3] 2) 2 5_000 noneD (scriptCredD treasuryScriptHash) noneD)
          activateRedeemer
      )
        { signatories = []
        , validRange = Interval (LowerBound (Finite 10_000_000) True) (UpperBound PosInf True)
        }
  , updaterCase
      "ActivatePendingFeeUpdate: rejects failing to clear pending_fee_update"
      Reject
      ( updaterTx
          pendingDatum
          (datumWith updaterHash (multisigConfig [1, 2, 3] 2) 2 5_000 (someD (scheduledFee 2 5_000 10_000_000)) (scriptCredD treasuryScriptHash) (allowListSome [1, 2]))
          activateRedeemer
      )
        { signatories = []
        , validRange = Interval (LowerBound (Finite 10_000_000) True) (UpperBound PosInf True)
        }
  , updaterCase
      "ActivatePendingFeeUpdate: rejects wrong promoted fee"
      Reject
      ( updaterTx
          pendingDatum
          (datumWith updaterHash (multisigConfig [1, 2, 3] 2) 2 5_001 noneD (scriptCredD treasuryScriptHash) (allowListSome [1, 2]))
          activateRedeemer
      )
        { signatories = []
        , validRange = Interval (LowerBound (Finite 10_000_000) True) (UpperBound PosInf True)
        }
  , updaterCase
      "ActivatePendingFeeUpdate: rejects extra native token on output"
      Reject
      (updaterTx pendingDatum promotedDatum activateRedeemer)
        { outputs = [TxOut ppAddress (value 2_000_000 [(ppCs, paramsName, 1), (otherCs, TokenName "x", 1)]) (inline promotedDatum) Nothing]
        , signatories = []
        , validRange = Interval (LowerBound (Finite 10_000_000) True) (UpperBound PosInf True)
        }
  , updaterCase
      "ActivatePendingFeeUpdate: rejects changing output address"
      Reject
      (updaterTx pendingDatum promotedDatum activateRedeemer)
        { outputs = [paramsOutAt newSpendAddress 2_000_000 promotedDatum]
        , signatories = []
        , validRange = Interval (LowerBound (Finite 10_000_000) True) (UpperBound PosInf True)
        }
  , updaterCase
      "ActivatePendingFeeUpdate: rejects attaching reference script"
      Reject
      (updaterTx pendingDatum promotedDatum activateRedeemer)
        { outputs = [(paramsOut promotedDatum) {txOutReferenceScript = Just (ScriptHash otherHash)}]
        , signatories = []
        , validRange = Interval (LowerBound (Finite 10_000_000) True) (UpperBound PosInf True)
        }
  , -- FullUpgrade (multisig escape hatch to migrate NFT to new spending validator)
    updaterCase
      "FullUpgrade: migrates NFT to a brand-new spending validator with arbitrary datum"
      Accept
      (updaterTx defaultDatum defaultDatum fullUpgradeRedeemer)
        { outputs = [paramsOutAt newSpendAddress 2_000_000 (Constr 5 [B "v2-params"])] }
  , updaterCase
      "FullUpgrade: rejects insufficient quorum"
      Reject
      (updaterTx defaultDatum defaultDatum fullUpgradeRedeemer)
        { outputs = [paramsOutAt newSpendAddress 2_000_000 (Constr 5 [B "v2-params"])]
        , signatories = [ownerHash 1]
        }
  , updaterCase
      "FullUpgrade: rejects superseded updater (inUpdaterHash /= ownHash)"
      Reject
      (updaterTx (datumWith newUpdaterHash (multisigConfig [1, 2, 3] 2) 1 2_000 noneD (scriptCredD treasuryScriptHash) noneD) defaultDatum fullUpgradeRedeemer)
        { outputs = [paramsOutAt newSpendAddress 2_000_000 (Constr 5 [B "v2-params"])] }
  , updaterCase
      "FullUpgrade: rejects unknown redeemer arm (Constr 3)"
      Reject
      (updaterTx defaultDatum defaultDatum (Constr 3 []))
  ]

updaterPurposeCases :: [Case]
updaterPurposeCases =
  [ Case "minting purpose rejected" updaterParams (mintingContext (mintPurposeTx baseTx) (CurrencySymbol updaterHash)) Reject
  , Case "spending purpose rejected" updaterParams (spendingContext (spendPurposeTx baseTx) walletRef) Reject
  , Case "certifying RegStaking rejected" updaterParams (certifyingContext (certTx (TxCertRegStaking updaterCred Nothing) baseTx) 0) Reject
  , Case "certifying UnRegStaking rejected (prevents stake deregistration DoS)" updaterParams (certifyingContext (certTx (TxCertUnRegStaking updaterCred Nothing) baseTx) 0) Reject
  ]
  where
    baseTx = updaterTx defaultDatum defaultDatum updateRedeemer
    mintPurposeTx tx =
      tx
        { mint = [(CurrencySymbol updaterHash, TokenName "x", 1)]
        , redeemers = (Minting (CurrencySymbol updaterHash), updateRedeemer) : tx.redeemers
        }
    spendPurposeTx tx =
      tx
        { inputs =
            [ paramsIn defaultDatum
            , TxInInfo walletRef (TxOut (scriptAddress updaterHash) (adaValue 2_000_000) NoOutputDatum Nothing)
            ]
        , redeemers = (Spending walletRef, updateRedeemer) : tx.redeemers
        }
    certTx cert tx =
      tx
        { certs = [cert]
        , redeemers = (Certifying 0 cert, updateRedeemer) : tx.redeemers
        }
