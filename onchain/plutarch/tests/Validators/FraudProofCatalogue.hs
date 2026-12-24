module Validators.FraudProofCatalogue (tests) where

import Data.ByteString qualified as BS
import Data.Word (Word8)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx

policyBytes :: Word8 -> BS.ByteString
policyBytes = BS.replicate 28

policy :: Word8 -> CurrencySymbol
policy = CurrencySymbol . toBuiltin . policyBytes

-- | The catalogue policy under test, the hub oracle policy the validator is
-- applied to, and policies that sort below and above the catalogue's.
own, hub, below, above :: CurrencySymbol
own = policy 0xaa
hub = policy 0x33
below = policy 0x01
above = policy 0xff

hubName, catalogueName :: TokenName
hubName = TokenName "MIDGARD_HUB_ORACLE"
catalogueName = TokenName "MIDGARD_FRAUD_PROOF_CATALOGUE"

type Minted = [(CurrencySymbol, TokenName, Integer)]

genesis :: CurrencySymbol -> Minted
genesis hubPolicy = [(hubPolicy, hubName, 1), (own, catalogueName, 1)]

-- | The mint redeemer of Aiken's own tests: the integer 0.
unit :: Data
unit = I 0

mintTx :: Data -> Minted -> Tx
mintTx redeemer minted = emptyTx {mint = minted, redeemers = [(Minting own, redeemer)]}

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "fraud_proof_catalogue"
    [ differentialPort ledger "fraud_proof_catalogue.mint.mint" mintCases
    , differentialPort ledger "fraud_proof_catalogue.mint.else" otherPurposes
    ]

parameters :: CurrencySymbol -> [Data]
parameters (CurrencySymbol b) = [B (fromBuiltin b)]

{- | An accepting mint with, beside it, what another purpose needs of this
script (an input at its address, a withdrawal or a certificate of its
credential) under the mint's redeemer: the purpose alone differs.
-}
otherPurposes :: [Case]
otherPurposes =
  [ Case "spending purpose" (parameters hub) (spendingContext spendTx spendRef) Reject
  , Case "rewarding purpose" (parameters hub) (rewardingContext rewardTx credential) Reject
  , Case "certifying purpose" (parameters hub) (certifyingContext certTx 0) Reject
  ]
  where
    accepted = mintTx unit (genesis hub)
    credential = ScriptCredential (ScriptHash (toBuiltin (policyBytes 0xaa)))
    spendRef = TxOutRef (TxId (toBuiltin (BS.replicate 32 0x44))) 0
    spendTx =
      accepted
        { inputs = [TxInInfo spendRef (TxOut (Address credential Nothing) (adaValue 2_000_000) NoOutputDatum Nothing)]
        , redeemers = (Spending spendRef, unit) : accepted.redeemers
        }
    rewardTx = accepted {withdrawals = [(credential, 0)], redeemers = (Rewarding credential, unit) : accepted.redeemers}
    cert = TxCertRegStaking credential Nothing
    certTx = accepted {certs = [cert], redeemers = (Certifying 0 cert, unit) : accepted.redeemers}

mintCases :: [Case]
mintCases =
    [ minting "genesis, hub oracle policy below the catalogue's" Accept hub (genesis hub)
    , minting "genesis, hub oracle policy above the catalogue's" Accept above (genesis above)
    , minting
        "genesis beside unrelated policies"
        Accept
        hub
        ((below, TokenName "a", 3) : (above, TokenName "b", -2) : genesis hub)
    , Case
        { name = "redeemer is not read"
        , params = parameters hub
        , scriptContext = mintingContext (mintTx (Constr 7 [I 1, B "x"]) (genesis hub)) own
        , expect = Accept
        }
    , minting "standalone catalogue mint" Reject hub [(own, catalogueName, 1)]
    , minting "hub oracle token without the catalogue token" Reject hub [(hub, hubName, 1)]
    , minting "hub oracle token burned" Reject hub [(hub, hubName, -1), (own, catalogueName, 1)]
    , minting "two hub oracle tokens" Reject hub [(hub, hubName, 2), (own, catalogueName, 1)]
    , minting "two catalogue tokens" Reject hub [(hub, hubName, 1), (own, catalogueName, 2)]
    , minting "catalogue token burned" Reject hub [(hub, hubName, 1), (own, catalogueName, -1)]
    , minting
        "catalogue token under another name"
        Reject
        hub
        [(hub, hubName, 1), (own, TokenName "MIDGARD_FRAUD_PROOF_CATALOGUF", 1)]
    , minting
        "a second asset under the catalogue policy"
        Reject
        hub
        ((own, TokenName "EXTRA", 1) : genesis hub)
    , minting
        "hub oracle token under another name"
        Reject
        hub
        [(hub, TokenName "MIDGARD_HUB_ORACLF", 1), (own, catalogueName, 1)]
    , minting
        "hub oracle policy is the catalogue's own"
        Reject
        own
        [(own, hubName, 1), (own, catalogueName, 1)]
    , Case
        { name = "mint names another hub oracle policy than the parameter"
        , params = parameters (policy 0x34)
        , scriptContext = mintingContext (mintTx unit (genesis hub)) own
        , expect = Reject
        }
    ]
  where
    minting label verdict hubPolicy minted =
      Case
        { name = label
        , params = parameters hubPolicy
        , scriptContext = mintingContext (mintTx unit minted) own
        , expect = verdict
        }
