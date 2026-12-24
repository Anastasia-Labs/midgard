module Validators.FraudProof (tests) where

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

-- | The fraud proof policy under test, and computation thread policies that
-- sort below and above it.
own, lowThread, highThread :: CurrencySymbol
own = policy 0xaa
lowThread = policy 0x01
highThread = policy 0xff

nameBytes, otherNameBytes :: BS.ByteString
nameBytes = "\x00\x00\x00\x06" <> BS.replicate 32 0x5a
otherNameBytes = "\x00\x00\x00\x06" <> BS.replicate 32 0x5b

assetName, otherAssetName :: TokenName
assetName = TokenName (toBuiltin nameBytes)
otherAssetName = TokenName (toBuiltin otherNameBytes)

type Minted = [(CurrencySymbol, TokenName, Integer)]

-- | The computation thread token burned and the fraud proof token minted.
terminal :: CurrencySymbol -> Minted
terminal thread = [(thread, assetName, -1), (own, assetName, 1)]

-- | The thread's redeemers: @Init@, @Success@ and @BurnForCancellation@.
success, cancellation :: BS.ByteString -> Data
success n = Constr 1 [B n]
cancellation n = Constr 2 [B n]

-- | The fraud proof redeemer: the thread token's asset name and the position
-- of the thread's redeemer among the transaction's redeemers.
proofRedeemer :: BS.ByteString -> Integer -> Data
proofRedeemer n index = Constr 0 [B n, I index]

spendRef :: TxOutRef
spendRef = TxOutRef (TxId (toBuiltin (BS.replicate 32 0x44))) 0

scriptCredential :: Credential
scriptCredential = ScriptCredential (ScriptHash (toBuiltin (policyBytes 0xaa)))

-- | A script input with its redeemer, which sorts before every minting
-- redeemer.
spendInput :: TxInInfo
spendInput = TxInInfo spendRef (TxOut (Address scriptCredential Nothing) (adaValue 2_000_000) NoOutputDatum Nothing)

-- | A transaction minting @minted@ in which the thread (when it has a
-- redeemer) and the fraud proof policy each run with their redeemer.
proofTx :: CurrencySymbol -> Maybe Data -> Data -> Minted -> Tx
proofTx thread threadRedeemer ownRedeemer minted =
  emptyTx
    { mint = minted
    , redeemers = [(Minting thread, r) | Just r <- [threadRedeemer]] <> [(Minting own, ownRedeemer)]
    }

withSpending :: Tx -> Tx
withSpending tx =
  tx {inputs = [spendInput], redeemers = (Spending spendRef, I 0) : tx.redeemers}

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "fraud_proof.mint"
    [ differentialPort ledger "fraud_proof.mint.mint" mintCases
    , differentialPort ledger "fraud_proof.mint.else" otherPurposes
    ]

parameters :: CurrencySymbol -> [Data]
parameters (CurrencySymbol b) = [B (fromBuiltin b)]

{- | An accepting mint with, beside it, what another purpose needs of this
script (an input at its address, a withdrawal or a certificate of its
credential) under the mint's redeemer: the purpose alone differs.
The spending redeemer sorts first, so there the thread's redeemer is at 1.
-}
otherPurposes :: [Case]
otherPurposes =
  [ Case "spending purpose" (parameters lowThread) (spendingContext spendTx spendRef) Reject
  , Case "rewarding purpose" (parameters lowThread) (rewardingContext rewardTx scriptCredential) Reject
  , Case "certifying purpose" (parameters lowThread) (certifyingContext certTx 0) Reject
  ]
  where
    accepted index = proofTx lowThread (Just (success nameBytes)) (proofRedeemer nameBytes index) (terminal lowThread)
    redeemer = proofRedeemer nameBytes 0
    spendTx = (accepted 1) {inputs = [spendInput], redeemers = (Spending spendRef, proofRedeemer nameBytes 1) : (accepted 1).redeemers}
    rewardTx = (accepted 0) {withdrawals = [(scriptCredential, 0)], redeemers = (Rewarding scriptCredential, redeemer) : (accepted 0).redeemers}
    cert = TxCertRegStaking scriptCredential Nothing
    certTx = (accepted 0) {certs = [cert], redeemers = (Certifying 0 cert, redeemer) : (accepted 0).redeemers}

mintCases :: [Case]
mintCases =
    [ -- The thread policy sorts below the proof policy: its redeemer is first.
      proof "burns the thread token, thread policy below" Accept lowThread (proofTx lowThread (Just (success nameBytes)) (proofRedeemer nameBytes 0) (terminal lowThread))
    , proof "burns the thread token, thread policy above" Accept highThread (proofTx highThread (Just (success nameBytes)) (proofRedeemer nameBytes 1) (terminal highThread))
    , proof
        "the thread redeemer follows a spending redeemer"
        Accept
        lowThread
        (withSpending (proofTx lowThread (Just (success nameBytes)) (proofRedeemer nameBytes 1) (terminal lowThread)))
    , proof
        "the thread redeemer is last, after a spending redeemer"
        Accept
        highThread
        (withSpending (proofTx highThread (Just (success nameBytes)) (proofRedeemer nameBytes 2) (terminal highThread)))
    , -- Mint.
      proof
        "the thread token is not burned"
        Reject
        lowThread
        (proofTx lowThread Nothing (proofRedeemer nameBytes 0) [(own, assetName, 1)])
    , proof "the thread token is minted, not burned" Reject lowThread (proofTx lowThread (Just (success nameBytes)) (proofRedeemer nameBytes 0) [(lowThread, assetName, 1), (own, assetName, 1)])
    , proof "two thread tokens are burned" Reject lowThread (proofTx lowThread (Just (success nameBytes)) (proofRedeemer nameBytes 0) [(lowThread, assetName, -2), (own, assetName, 1)])
    , proof "two proof tokens are minted" Reject lowThread (proofTx lowThread (Just (success nameBytes)) (proofRedeemer nameBytes 0) [(lowThread, assetName, -1), (own, assetName, 2)])
    , proof "the proof token is burned" Reject lowThread (proofTx lowThread (Just (success nameBytes)) (proofRedeemer nameBytes 0) [(lowThread, assetName, -1), (own, assetName, -1)])
    , proof "the proof token has another name" Reject lowThread (proofTx lowThread (Just (success nameBytes)) (proofRedeemer nameBytes 0) [(lowThread, assetName, -1), (own, otherAssetName, 1)])
    , proof "the burned thread token has another name" Reject lowThread (proofTx lowThread (Just (success nameBytes)) (proofRedeemer nameBytes 0) [(lowThread, otherAssetName, -1), (own, assetName, 1)])
    , proof "the redeemer names another asset" Reject lowThread (proofTx lowThread (Just (success nameBytes)) (proofRedeemer otherNameBytes 0) (terminal lowThread))
    , proof
        "a second asset under the thread policy"
        Reject
        lowThread
        (proofTx lowThread (Just (success nameBytes)) (proofRedeemer nameBytes 0) ((lowThread, otherAssetName, 1) : terminal lowThread))
    , proof
        "a second asset under the proof policy"
        Reject
        lowThread
        (proofTx lowThread (Just (success nameBytes)) (proofRedeemer nameBytes 0) ((own, otherAssetName, 1) : terminal lowThread))
    , proof
        "an unrelated policy is minted as well"
        Reject
        lowThread
        (proofTx lowThread (Just (success nameBytes)) (proofRedeemer nameBytes 0) ((policy 0x55, assetName, 1) : terminal lowThread))
    , -- The thread's redeemer.
      proof "the thread runs BurnForCancellation" Reject lowThread (proofTx lowThread (Just (cancellation nameBytes)) (proofRedeemer nameBytes 0) (terminal lowThread))
    , proof "the thread runs Init" Reject lowThread (proofTx lowThread (Just (Constr 0 [I 0])) (proofRedeemer nameBytes 0) (terminal lowThread))
    , proof "the thread redeemer is not a constructor" Reject lowThread (proofTx lowThread (Just (I 1)) (proofRedeemer nameBytes 0) (terminal lowThread))
    , -- The redeemer index.
      proof "the index names the proof policy's own redeemer" Reject lowThread (proofTx lowThread (Just (success nameBytes)) (proofRedeemer nameBytes 1) (terminal lowThread))
    , proof
        "the index names a spending redeemer"
        Reject
        lowThread
        (withSpending (proofTx lowThread (Just (success nameBytes)) (proofRedeemer nameBytes 0) (terminal lowThread)))
    , proof "the index is past the last redeemer" Reject lowThread (proofTx lowThread (Just (success nameBytes)) (proofRedeemer nameBytes 2) (terminal lowThread))
    , proof "the index is far past the last redeemer" Reject lowThread (proofTx lowThread (Just (success nameBytes)) (proofRedeemer nameBytes (2 ^ (70 :: Int))) (terminal lowThread))
    , proof "the index is negative" Reject lowThread (proofTx lowThread (Just (success nameBytes)) (proofRedeemer nameBytes (-1)) (terminal lowThread))
    , proof "the index is far below zero" Reject lowThread (proofTx lowThread (Just (success nameBytes)) (proofRedeemer nameBytes (-(2 ^ (70 :: Int)))) (terminal lowThread))
    , Case
        { name = "parameter names another thread policy"
        , params = parameters (policy 0x02)
        , scriptContext = mintingContext (proofTx lowThread (Just (success nameBytes)) (proofRedeemer nameBytes 0) (terminal lowThread)) own
        , expect = Reject
        }
    , -- Redeemer shapes Aiken refuses and the port does not read.
      proof
        "Success with a second field"
        (ShapeOnly "the thread script reads this redeemer too; fields past the arm are not read here")
        lowThread
        (proofTx lowThread (Just (Constr 1 [B nameBytes, I 9])) (proofRedeemer nameBytes 0) (terminal lowThread))
    , proof
        "Success whose field is not bytes"
        (ShapeOnly "the thread script reads this redeemer too; the field is not read here")
        lowThread
        (proofTx lowThread (Just (Constr 1 [I 5])) (proofRedeemer nameBytes 0) (terminal lowThread))
    , proof
        "a proof redeemer with a third field"
        (ShapeOnly "only the first two fields are read; the redeemer is read by this script alone")
        lowThread
        (proofTx lowThread (Just (success nameBytes)) (Constr 0 [B nameBytes, I 0, I 9]) (terminal lowThread))
    , proof
        "a proof redeemer with another constructor index"
        (ShapeOnly "a one-constructor record has no arm to select; the redeemer is read by this script alone")
        lowThread
        (proofTx lowThread (Just (success nameBytes)) (Constr 3 [B nameBytes, I 0]) (terminal lowThread))
    ]
  where
    proof label verdict thread tx =
      Case
        { name = label
        , params = parameters thread
        , scriptContext = mintingContext tx own
        , expect = verdict
        }
