module Validators.HubOracle (tests) where

import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx

ownPolicy :: CurrencySymbol
ownPolicy = CurrencySymbol "\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa\xaa"

lowerPolicy, higherPolicy :: CurrencySymbol
lowerPolicy = CurrencySymbol "\x01\x01\x01\x01\x01\x01\x01\x01\x01\x01\x01\x01\x01\x01\x01\x01\x01\x01\x01\x01\x01\x01\x01\x01\x01\x01\x01\x01"
higherPolicy = CurrencySymbol "\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff\xff"

hubName, lockName :: TokenName
hubName = TokenName "MIDGARD_HUB_ORACLE"
lockName = TokenName "MIDGARD_CORRECTION_LOCK"

txIdOf :: BuiltinByteString -> TxId
txIdOf = TxId

initRef, otherRef, laterRef :: TxOutRef
initRef = TxOutRef (txIdOf "\x55\x55\x55\x55\x55\x55\x55\x55\x55\x55\x55\x55\x55\x55\x55\x55\x55\x55\x55\x55\x55\x55\x55\x55\x55\x55\x55\x55\x55\x55\x55\x55") 1
otherRef = TxOutRef (txIdOf "\x22\x22\x22\x22\x22\x22\x22\x22\x22\x22\x22\x22\x22\x22\x22\x22\x22\x22\x22\x22\x22\x22\x22\x22\x22\x22\x22\x22\x22\x22\x22\x22") 0
laterRef = TxOutRef (txIdOf "\x99\x99\x99\x99\x99\x99\x99\x99\x99\x99\x99\x99\x99\x99\x99\x99\x99\x99\x99\x99\x99\x99\x99\x99\x99\x99\x99\x99\x99\x99\x99\x99") 3

wallet :: Address
wallet = Address (PubKeyCredential (PubKeyHash "\x77\x77\x77\x77\x77\x77\x77\x77\x77\x77\x77\x77\x77\x77\x77\x77\x77\x77\x77\x77\x77\x77\x77\x77\x77\x77\x77\x77")) Nothing

walletInput :: TxOutRef -> TxInInfo
walletInput ref = TxInInfo ref (TxOut wallet (adaValue 5_000_000) NoOutputDatum Nothing)

mintTx :: [TxOutRef] -> [(CurrencySymbol, TokenName, Integer)] -> Tx
mintTx spent minted =
  emptyTx
    { inputs = walletInput <$> spent
    , mint = minted
    , redeemers = [(Minting ownPolicy, toData ())]
    }

both :: Integer -> [(CurrencySymbol, TokenName, Integer)]
both q = [(ownPolicy, lockName, q), (ownPolicy, hubName, q)]

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "hub_oracle"
    [ differentialPort ledger "hub_oracle.mint.mint" mintCases
    , differentialPort ledger "hub_oracle.mint.else" otherPurposes
    ]

parameters :: [Data]
parameters = [toData initRef, toData hubName]

{- | The accepting mint with, beside it, what another purpose needs of this
script (an input at its address, a withdrawal or a certificate of its
credential) under the mint's redeemer: the purpose alone differs.
-}
elseSpendTx, elseRewardTx, elseCertTx :: Tx
elseSpendTx =
  acceptedMint
    { inputs = acceptedMint.inputs <> [TxInInfo otherRef (TxOut (Address ownCredential Nothing) (adaValue 2_000_000) (OutputDatum (Datum (toBuiltinData ()))) Nothing)]
    , redeemers = (Spending otherRef, toData ()) : acceptedMint.redeemers
    }
elseRewardTx = acceptedMint {withdrawals = [(ownCredential, 0)], redeemers = (Rewarding ownCredential, toData ()) : acceptedMint.redeemers}
elseCertTx = acceptedMint {certs = [ownCert], redeemers = (Certifying 0 ownCert, toData ()) : acceptedMint.redeemers}

acceptedMint :: Tx
acceptedMint = mintTx [initRef] (both 1)

ownCredential :: Credential
ownCredential = ScriptCredential (ScriptHash (unCurrencySymbol ownPolicy))

ownCert :: TxCert
ownCert = TxCertRegStaking ownCredential Nothing

otherPurposes :: [Case]
otherPurposes =
  [ Case "spending purpose" parameters (spendingContext elseSpendTx otherRef) Reject
  , Case "rewarding purpose" parameters (rewardingContext elseRewardTx ownCredential) Reject
  , Case "certifying purpose" parameters (certifyingContext elseCertTx 0) Reject
  ]

mintCases :: [Case]
mintCases =
    [ minting "mints both tokens by spending the init output" Accept [initRef] (both 1)
    , minting "mints with the init output last of three inputs" Accept [otherRef, initRef, laterRef] (both 1)
    , minting
        "mints beside other policies"
        Accept
        [otherRef, initRef]
        ((lowerPolicy, TokenName "a", 2) : (higherPolicy, TokenName "b", -1) : both 1)
    , minting "burns both tokens" Accept [otherRef] (both (-1))
    , minting "mint without the init output" Reject [otherRef, laterRef] (both 1)
    , minting "mint with the init transaction but another index" Reject [TxOutRef (txOutRefId initRef) 0] (both 1)
    , minting "mints two of each" Reject [initRef] (both 2)
    , minting "burns two of each" Reject [otherRef] (both (-2))
    , minting "mints the hub token alone" Reject [initRef] [(ownPolicy, hubName, 1)]
    , minting "mints the correction lock alone" Reject [initRef] [(ownPolicy, lockName, 1)]
    , minting "mints a third asset name" Reject [initRef] ((ownPolicy, TokenName "EXTRA", 1) : both 1)
    , minting
        "mints the lock and burns the hub token"
        Reject
        [initRef]
        [(ownPolicy, lockName, 1), (ownPolicy, hubName, -1)]
    , minting
        "mints unequal quantities"
        Reject
        [initRef]
        [(ownPolicy, lockName, 2), (ownPolicy, hubName, 1)]
    , minting
        "mints a differently named hub token"
        Reject
        [initRef]
        [(ownPolicy, lockName, 1), (ownPolicy, TokenName "MIDGARD_HUB_ORACLF", 1)]
    ]
  where
    minting label verdict spent minted =
      Case
        { name = label
        , params = parameters
        , scriptContext = mintingContext (mintTx spent minted) ownPolicy
        , expect = verdict
        }
