module Validators.Scheduler (tests) where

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

-- | The scheduler policy under test, the hub oracle policy the validator is
-- applied to, and policies that sort below and above them.
own, hub, below, above :: CurrencySymbol
own = policy 0xaa
hub = policy 0x33
below = policy 0x01
above = policy 0xff

hubName, schedulerName :: TokenName
hubName = TokenName "MIDGARD_HUB_ORACLE"
schedulerName = TokenName "MIDGARD_SCHEDULER"

type Minted = [(CurrencySymbol, TokenName, Integer)]

-- | Both tokens, each in this quantity.
pair :: CurrencySymbol -> Integer -> Minted
pair hubPolicy q = [(hubPolicy, hubName, q), (own, schedulerName, q)]

initRedeemer, deinitRedeemer :: Data
initRedeemer = Constr 0 []
deinitRedeemer = Constr 1 []

mintTx :: Data -> Minted -> Tx
mintTx redeemer minted = emptyTx {mint = minted, redeemers = [(Minting own, redeemer)]}

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "scheduler.mint"
    [ differentialPort ledger "scheduler.mint.mint" mintCases
    , differentialPort ledger "scheduler.mint.else" otherPurposes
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
    accepted = mintTx initRedeemer (pair hub 1)
    credential = ScriptCredential (ScriptHash (toBuiltin (policyBytes 0xaa)))
    spendRef = TxOutRef (TxId (toBuiltin (BS.replicate 32 0x44))) 0
    spendTx =
      accepted
        { inputs = [TxInInfo spendRef (TxOut (Address credential Nothing) (adaValue 2_000_000) NoOutputDatum Nothing)]
        , redeemers = (Spending spendRef, initRedeemer) : accepted.redeemers
        }
    rewardTx = accepted {withdrawals = [(credential, 0)], redeemers = (Rewarding credential, initRedeemer) : accepted.redeemers}
    cert = TxCertRegStaking credential Nothing
    certTx = accepted {certs = [cert], redeemers = (Certifying 0 cert, initRedeemer) : accepted.redeemers}

mintCases :: [Case]
mintCases =
    [ minting "Init, hub oracle policy below the scheduler's" Accept hub initRedeemer (pair hub 1)
    , minting "Init, hub oracle policy above the scheduler's" Accept above initRedeemer (pair above 1)
    , minting
        "Init beside unrelated policies"
        Accept
        hub
        initRedeemer
        ((below, TokenName "a", 3) : (above, TokenName "b", -2) : pair hub 1)
    , minting "Deinit, hub oracle policy below the scheduler's" Accept hub deinitRedeemer (pair hub (-1))
    , minting "Deinit, hub oracle policy above the scheduler's" Accept above deinitRedeemer (pair above (-1))
    , minting
        "Deinit beside unrelated policies"
        Accept
        hub
        deinitRedeemer
        ((below, TokenName "a", 3) : (above, TokenName "b", -2) : pair hub (-1))
    , minting "Init without the hub oracle token" Reject hub initRedeemer [(own, schedulerName, 1)]
    , minting "Init with the hub oracle token burned" Reject hub initRedeemer [(hub, hubName, -1), (own, schedulerName, 1)]
    , minting "Init with two hub oracle tokens" Reject hub initRedeemer [(hub, hubName, 2), (own, schedulerName, 1)]
    , minting "Init with two scheduler tokens" Reject hub initRedeemer [(hub, hubName, 1), (own, schedulerName, 2)]
    , minting "Init with the scheduler token burned" Reject hub initRedeemer [(hub, hubName, 1), (own, schedulerName, -1)]
    , minting
        "Init with a second asset under the scheduler policy"
        Reject
        hub
        initRedeemer
        ((own, TokenName "EXTRA", 1) : pair hub 1)
    , minting
        "Init with the scheduler token under another name"
        Reject
        hub
        initRedeemer
        [(hub, hubName, 1), (own, TokenName "MIDGARD_SCHEDULEQ", 1)]
    , minting
        "Init with the hub oracle token under another name"
        Reject
        hub
        initRedeemer
        [(hub, TokenName "MIDGARD_HUB_ORACLF", 1), (own, schedulerName, 1)]
    , minting "Deinit without the hub oracle token" Reject hub deinitRedeemer [(own, schedulerName, -1)]
    , minting "Deinit with the hub oracle token minted" Reject hub deinitRedeemer [(hub, hubName, 1), (own, schedulerName, -1)]
    , minting "Deinit with two hub oracle tokens burned" Reject hub deinitRedeemer [(hub, hubName, -2), (own, schedulerName, -1)]
    , minting "Deinit with two scheduler tokens burned" Reject hub deinitRedeemer [(hub, hubName, -1), (own, schedulerName, -2)]
    , minting "Deinit with the scheduler token minted" Reject hub deinitRedeemer [(hub, hubName, -1), (own, schedulerName, 1)]
    , minting "Init redeemer on a burn" Reject hub initRedeemer (pair hub (-1))
    , minting "Deinit redeemer on a mint" Reject hub deinitRedeemer (pair hub 1)
    , minting "a constructor that is neither arm" Reject hub (Constr 2 []) (pair hub 1)
    , minting "a redeemer that is not a constructor" Reject hub (I 0) (pair hub 1)
    , Case
        { name = "mint names another hub oracle policy than the parameter"
        , params = parameters (policy 0x34)
        , scriptContext = mintingContext (mintTx initRedeemer (pair hub 1)) own
        , expect = Reject
        }
    , minting
        "Init with a field"
        (ShapeOnly "the arm has no fields to read; the redeemer is read by this script alone")
        hub
        (Constr 0 [I 5])
        (pair hub 1)
    , minting
        "Deinit with a field of another kind"
        (ShapeOnly "the arm has no fields to read; the redeemer is read by this script alone")
        hub
        (Constr 1 [B "junk"])
        (pair hub (-1))
    ]
  where
    minting label verdict hubPolicy redeemer minted =
      Case
        { name = label
        , params = parameters hubPolicy
        , scriptContext = mintingContext (mintTx redeemer minted) own
        , expect = verdict
        }
