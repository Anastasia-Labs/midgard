module Validators.AlwaysFails (tests) where

import Data.ByteString qualified as BS
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx

ownHash :: BuiltinByteString
ownHash = toBuiltin (BS.replicate 28 0x22)

ownCredential :: Credential
ownCredential = ScriptCredential (ScriptHash ownHash)

ownRef :: TxOutRef
ownRef = TxOutRef (TxId (toBuiltin (BS.replicate 32 0x44))) 0

-- | A UTxO at the script, with an inline datum.
ownInput :: TxInInfo
ownInput =
  TxInInfo
    ownRef
    (TxOut (Address ownCredential Nothing) (value 2_000_000 [(CurrencySymbol ownHash, TokenName "MIDGARD_FRAUD_PROOF", 1)]) (OutputDatum (Datum (dataToBuiltinData (Constr 0 [B "prover"])))) Nothing)

-- | Every purpose 'Testing.Tx' models; the script refuses each.
cases :: [Case]
cases =
  [ Case "spending purpose" [] (spendingContext spendTx ownRef) Reject
  , Case "spending purpose without a datum" [] (spendingContext spendNoDatumTx ownRef) Reject
  , Case "minting purpose" [] (mintingContext mintTx (CurrencySymbol ownHash)) Reject
  , Case "rewarding purpose" [] (rewardingContext rewardTx ownCredential) Reject
  , Case "certifying purpose" [] (certifyingContext certTx 0) Reject
  ]
  where
    redeemer = Constr 0 []
    spendTx = emptyTx {inputs = [ownInput], redeemers = [(Spending ownRef, redeemer)]}
    spendNoDatumTx =
      emptyTx
        { inputs = [TxInInfo ownRef (TxOut (Address ownCredential Nothing) (adaValue 2_000_000) NoOutputDatum Nothing)]
        , redeemers = [(Spending ownRef, I 0)]
        }
    mintTx = emptyTx {mint = [(CurrencySymbol ownHash, TokenName "x", 1)], redeemers = [(Minting (CurrencySymbol ownHash), redeemer)]}
    rewardTx = emptyTx {withdrawals = [(ownCredential, 0)], redeemers = [(Rewarding ownCredential, redeemer)]}
    cert = TxCertRegStaking ownCredential Nothing
    certTx = emptyTx {certs = [cert], redeemers = [(Certifying 0 cert, redeemer)]}

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "always failing spend"
    [ differentialPort ledger "fraud_proof.spend.else" cases
    , differentialPort ledger "fraud_proof_catalogue.spend.else" cases
    ]
