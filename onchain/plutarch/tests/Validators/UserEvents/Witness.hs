module Validators.UserEvents.Witness (tests) where

import Data.ByteString qualified as BS
import Data.Word (Word8)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx

hashBytes :: Int -> Word8 -> BS.ByteString
hashBytes = BS.replicate

-- | The event nonce the validator is applied to: a Blake2b-256 hash.
nonceBytes :: BS.ByteString
nonceBytes = hashBytes 32 0x5e

nonceName :: TokenName
nonceName = TokenName (toBuiltin nonceBytes)

policy :: Word8 -> CurrencySymbol
policy = CurrencySymbol . toBuiltin . hashBytes 28

-- | The policy the nonce token is minted under, and another one.
targetBytes, otherTargetBytes :: BS.ByteString
targetBytes = hashBytes 28 0x77
otherTargetBytes = hashBytes 28 0x78

target, otherTarget :: CurrencySymbol
target = CurrencySymbol (toBuiltin targetBytes)
otherTarget = CurrencySymbol (toBuiltin otherTargetBytes)

scriptHash :: Word8 -> ScriptHash
scriptHash = ScriptHash . toBuiltin . hashBytes 28

-- | Credentials: the witness's own script, another script, and a key with the
-- same hash as the first script (the constructor tag alone tells them apart).
credA, credB, keyA :: Credential
credA = ScriptCredential (scriptHash 0xaa)
credB = ScriptCredential (scriptHash 0xbb)
keyA = PubKeyCredential (PubKeyHash (toBuiltin (hashBytes 28 0xaa)))

registration, deregistration :: Credential -> TxCert
registration c = TxCertRegStaking c Nothing
deregistration c = TxCertUnRegStaking c Nothing

registrationWithDeposit, deregistrationWithRefund :: Credential -> TxCert
registrationWithDeposit c = TxCertRegStaking c (Just 2_000_000)
deregistrationWithRefund c = TxCertUnRegStaking c (Just 2_000_000)

delegation :: Credential -> TxCert
delegation c = TxCertDelegStaking c (DelegStake (PubKeyHash (toBuiltin (hashBytes 28 0x01))))

poolRetirement :: TxCert
poolRetirement = TxCertPoolRetire (PubKeyHash (toBuiltin (hashBytes 28 0x02))) 9

mintOrBurn :: BS.ByteString -> Data
mintOrBurn p = Constr 0 [B p]

registerRedeemer, unregisterRedeemer :: Integer -> Data
registerRedeemer i = Constr 1 [I i]
unregisterRedeemer i = Constr 2 [I i]

type Minted = [(CurrencySymbol, TokenName, Integer)]

hugeIndex :: Integer
hugeIndex = 2 ^ (70 :: Int)

-- | The witness publishing the certificate at @ix@ with the given redeemer.
publish :: String -> Expect -> [TxCert] -> Integer -> Data -> Minted -> Case
publish label verdict cs ix redeemer minted =
  Case
    { name = label
    , params = [B nonceBytes]
    , scriptContext = certifyingContext (publishTx cs ix redeemer minted) ix
    , expect = verdict
    }

publishTx :: [TxCert] -> Integer -> Data -> Minted -> Tx
publishTx cs ix redeemer minted =
  emptyTx {certs = cs, mint = minted, redeemers = [(Certifying ix (cs !! fromInteger ix), redeemer)]}

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "user_events/witness"
    [ differentialPort ledger "user_events/witness.main.publish" publishCases
    , differentialPort ledger "user_events/witness.main.else" otherPurposes
    ]

{- | An accepting publication with, beside it, what another purpose needs of
this script (an input at its address, a mint under its hash, a withdrawal of
its credential) under the publication's redeemer: the purpose alone differs.
-}
otherPurposes :: [Case]
otherPurposes =
  [ Case "spending purpose" params (spendingContext spendTx spendRef) Reject
  , Case "minting purpose" params (mintingContext mintTx (policy 0xaa)) Reject
  , Case "rewarding purpose" params (rewardingContext rewardTx credA) Reject
  ]
  where
    params = [B nonceBytes]
    redeemer = mintOrBurn targetBytes
    accepted = publishTx [registration credA] 0 redeemer [(target, nonceName, 1)]
    spendRef = TxOutRef (TxId (toBuiltin (BS.replicate 32 0x44))) 0
    spendTx =
      accepted
        { inputs = [TxInInfo spendRef (TxOut (Address credA Nothing) (adaValue 2_000_000) NoOutputDatum Nothing)]
        , redeemers = (Spending spendRef, redeemer) : accepted.redeemers
        }
    mintTx = accepted {mint = (policy 0xaa, TokenName "x", 1) : accepted.mint, redeemers = (Minting (policy 0xaa), redeemer) : accepted.redeemers}
    rewardTx = accepted {withdrawals = [(credA, 0)], redeemers = (Rewarding credA, redeemer) : accepted.redeemers}

publishCases :: [Case]
publishCases =
    mintOrBurnCases <> registerCases <> unregisterCases <> shapeCases
  where
    minted q = [(target, nonceName, q)]
    mob = mintOrBurn targetBytes

    mintOrBurnCases =
      [ publish "MintOrBurn: registration mints the nonce token" Accept [registration credA] 0 mob (minted 1)
      , publish "MintOrBurn: registration with a deposit" Accept [registrationWithDeposit credA] 0 mob (minted 1)
      , publish "MintOrBurn: deregistration burns the nonce token" Accept [deregistration credA] 0 mob (minted (-1))
      , publish "MintOrBurn: deregistration with a refund" Accept [deregistrationWithRefund credA] 0 mob (minted (-1))
      , publish
          "MintOrBurn: beside other certificates and other mints"
          Accept
          [delegation credB, poolRetirement, registration credA, deregistration credB]
          2
          mob
          [(policy 0x01, TokenName "a", 4), (target, TokenName (toBuiltin (BS.pack [0x00])), 2), (target, nonceName, 1), (policy 0xff, nonceName, 5)]
      , publish "MintOrBurn: registration burns the token" Reject [registration credA] 0 mob (minted (-1))
      , publish "MintOrBurn: deregistration mints the token" Reject [deregistration credA] 0 mob (minted 1)
      , publish "MintOrBurn: registration mints two tokens" Reject [registration credA] 0 mob (minted 2)
      , publish "MintOrBurn: deregistration burns two tokens" Reject [deregistration credA] 0 mob (minted (-2))
      , publish "MintOrBurn: registration with nothing minted" Reject [registration credA] 0 mob []
      , publish "MintOrBurn: the token has another name" Reject [registration credA] 0 mob [(target, TokenName "other", 1)]
      , publish "MintOrBurn: the token is under another policy" Reject [registration credA] 0 mob [(otherTarget, nonceName, 1)]
      , publish "MintOrBurn: the redeemer names another policy" Reject [registration credA] 0 (mintOrBurn otherTargetBytes) (minted 1)
      , publish "MintOrBurn: a delegation certificate" Reject [delegation credA] 0 mob (minted 1)
      , publish "MintOrBurn: a pool retirement certificate" Reject [poolRetirement] 0 mob (minted 1)
      ]

    -- Each case's registration is at the index the redeemer names, unless a
    -- case says otherwise; the certificate being published is at @ix@.
    registerCases =
      [ publish "Register: a registration followed by its deregistration" Accept [registration credA, deregistration credA] 0 (registerRedeemer 0) []
      , publish
          "Register: the pair sits among other certificates"
          Accept
          [delegation credB, poolRetirement, registration credA, deregistration credA, delegation credA]
          2
          (registerRedeemer 2)
          []
      , publish
          "Register: the pair is the last two certificates"
          Accept
          [registration credB, deregistration credB, registration credA, deregistration credA]
          2
          (registerRedeemer 2)
          []
      , publish "Register: both with deposits" Accept [registrationWithDeposit credA, deregistrationWithRefund credA] 0 (registerRedeemer 0) []
      , publish "Register: only the deregistration has a refund" Accept [registration credA, deregistrationWithRefund credA] 0 (registerRedeemer 0) []
      , publish "Register: a negative index drops nothing" Accept [registration credA, deregistration credA] 0 (registerRedeemer (-1)) []
      , publish "Register: a very negative index drops nothing" Accept [registration credA, deregistration credA] 0 (registerRedeemer (-hugeIndex)) []
      , publish "Register: the registration is last" Reject [deregistration credA, registration credA] 1 (registerRedeemer 1) []
      , publish "Register: the registration is alone" Reject [registration credA] 0 (registerRedeemer 0) []
      , publish "Register: the index is past the end" Reject [registration credA, deregistration credA] 0 (registerRedeemer 2) []
      , publish "Register: the index is far past the end" Reject [registration credA, deregistration credA] 0 (registerRedeemer hugeIndex) []
      , publish
          "Register: the index names another pair"
          Reject
          [registration credB, deregistration credB, registration credA, deregistration credA]
          2
          (registerRedeemer 0)
          []
      , publish "Register: the deregistration is of another credential" Reject [registration credA, deregistration credB] 0 (registerRedeemer 0) []
      , publish "Register: the deregistration is of a key with the same hash" Reject [registration credA, deregistration keyA] 0 (registerRedeemer 0) []
      , publish "Register: the next certificate is another registration" Reject [registration credA, registration credB] 0 (registerRedeemer 0) []
      , publish "Register: the next certificate is a delegation" Reject [registration credA, delegation credA] 0 (registerRedeemer 0) []
      , publish "Register: the next certificate is a pool retirement" Reject [registration credA, poolRetirement] 0 (registerRedeemer 0) []
      , publish "Register: the published certificate is the deregistration" Reject [registration credA, deregistration credA] 1 (registerRedeemer 0) []
      , publish "Register: the published certificate is a delegation" Reject [registration credA, deregistration credA, delegation credA] 2 (registerRedeemer 0) []
      , publish
          "Register: the published registration differs from the indexed one in its deposit"
          Reject
          [registration credA, deregistration credA, registrationWithDeposit credA]
          2
          (registerRedeemer 0)
          []
      , publish
          "Register: the published registration has no deposit, the indexed one has"
          Reject
          [registrationWithDeposit credA, deregistration credA, registration credA]
          2
          (registerRedeemer 0)
          []
      , publish
          "Register: the published registration has another deposit"
          Reject
          [registrationWithDeposit credA, deregistration credA, TxCertRegStaking credA (Just 3_000_000)]
          2
          (registerRedeemer 0)
          []
      , publish
          "Register: the published registration is of another credential"
          Reject
          [registration credA, deregistration credA, registration credB]
          2
          (registerRedeemer 0)
          []
      ]

    unregisterCases =
      [ publish "Unregister: a deregistration of a registered credential" Accept [registration credA, deregistration credA] 1 (unregisterRedeemer 0) []
      , publish
          "Unregister: the registration is not adjacent"
          Accept
          [delegation credB, registration credA, poolRetirement, deregistration credA]
          3
          (unregisterRedeemer 1)
          []
      , publish
          "Unregister: the deregistration comes first of two pairs"
          Accept
          [registration credA, registration credB, deregistration credA, deregistration credB]
          2
          (unregisterRedeemer 0)
          []
      , publish "Unregister: with a refund" Accept [registration credA, deregistrationWithRefund credA] 1 (unregisterRedeemer 0) []
      , publish "Unregister: the registration has a deposit" Accept [registrationWithDeposit credA, deregistration credA] 1 (unregisterRedeemer 0) []
      , publish "Unregister: a negative index drops nothing" Accept [registration credA, deregistration credA] 1 (unregisterRedeemer (-1)) []
      , publish "Unregister: a very negative index drops nothing" Accept [registration credA, deregistration credA] 1 (unregisterRedeemer (-hugeIndex)) []
      , publish "Unregister: the published certificate is a registration" Reject [registration credA, deregistration credA] 0 (unregisterRedeemer 0) []
      , publish "Unregister: the published certificate is a delegation" Reject [registration credA, delegation credA] 1 (unregisterRedeemer 0) []
      , publish "Unregister: the index names a deregistration" Reject [registration credA, deregistration credA] 1 (unregisterRedeemer 1) []
      , publish "Unregister: the index names a delegation" Reject [delegation credA, deregistration credA] 1 (unregisterRedeemer 0) []
      , publish "Unregister: the registration is of another credential" Reject [registration credB, deregistration credA] 1 (unregisterRedeemer 0) []
      , publish "Unregister: the registration is of a key with the same hash" Reject [registration keyA, deregistration credA] 1 (unregisterRedeemer 0) []
      , publish "Unregister: the index is past the end" Reject [registration credA, deregistration credA] 1 (unregisterRedeemer 2) []
      , publish "Unregister: the index is far past the end" Reject [registration credA, deregistration credA] 1 (unregisterRedeemer hugeIndex) []
      ]

    shapeCases =
      [ publish "no arm: constructor 3" Reject [registration credA] 0 (Constr 3 [I 0]) (minted 1)
      , publish "no arm: not a constructor" Reject [registration credA] 0 (I 0) (minted 1)
      , publish
          "MintOrBurn with a second field"
          (ShapeOnly "only the policy is read; the redeemer is read by this script alone")
          [registration credA]
          0
          (Constr 0 [B targetBytes, I 3])
          (minted 1)
      , publish
          "Register with a second field of another kind"
          (ShapeOnly "only the index is read; the redeemer is read by this script alone")
          [registration credA, deregistration credA]
          0
          (Constr 1 [I 0, B "junk"])
          []
      , publish
          "Unregister with a second field"
          (ShapeOnly "only the index is read; the redeemer is read by this script alone")
          [registration credA, deregistration credA]
          1
          (Constr 2 [I 0, I 1])
          []
      ]
