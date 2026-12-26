{- | Differential tests for @execution_source_script_decoding/terminal@ (P014)
against the Aiken build.
-}
module Validators.FaultProofs.ExecutionSourceScriptDecoding (tests) where

import Data.ByteString qualified as BS
import Data.Word (Word8)
import PlutusLedgerApi.V3 (Address, CurrencySymbol (CurrencySymbol), Data (B, Constr, I), fromBuiltin, toData)
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case, Ledger, differentialPort)
import Validators.FaultProofs.StepCases (Closing (..), Roles (..), bytes, cancelCases, finalizeCases, purposeCases, roles, some)

blueprintOrder :: Roles -> [Data]
blueprintOrder r = [symbol r.proofPolicy, toData (r.proofAddress :: Address), symbol r.threadPolicy]
  where
    symbol (CurrencySymbol b) = B (fromBuiltin b)

named :: [Word8] -> BS.ByteString
named cat4 = BS.pack cat4 <> bytes 28 0x5a

txId :: BS.ByteString
txId = bytes 32 0xd1

-- | @EventSelectedV1 { subject, header, compact_cbor, step_index }@.
eventSelected :: Data -> Data
eventSelected subject = Constr 0 [subject, Constr 0 [], B "", I 0]

forcedRejected :: Data -> Data
forcedRejected reason =
  Constr 0 [I 1, I 1, I 1, B txId, B "\x81", some reason]

closing :: Closing
closing =
  Closing
    { parameters = blueprintOrder
    , threadName = named [0, 0, 0, 35]
    , established =
        [ ("arm 35: ExecutionNativeScriptMalformed", eventSelected (forcedRejected (Constr 35 [I 0, I 0])))
        , ("arm 36: ExecutionNativeScriptNodeLimit", eventSelected (forcedRejected (Constr 36 [I 1, I 2])))
        , ("arm 37: ExecutionNativeScriptDepthLimit", eventSelected (forcedRejected (Constr 37 [I 2, I 3])))
        ]
    , refused =
        [ ("accepted subject (None reason)", eventSelected (Constr 0 [I 1, I 0, I 0, B txId, B "", Constr 1 []]))
        , ("forced valid subject (None reason)", eventSelected (Constr 0 [I 1, I 0, I 1, B txId, B "\x81", Constr 1 []]))
        , ("adjacent arm 34 (UnusedRedeemer)", eventSelected (forcedRejected (Constr 34 [I 0])))
        , ("adjacent arm 38 (ExecutionNativeScriptFalse)", eventSelected (forcedRejected (Constr 38 [I 0, I 0])))
        , ("other arm 2 (EmptyInputs)", eventSelected (forcedRejected (Constr 2 [])))
        , ("non-canonical: direction 0 with reason 35", eventSelected (Constr 0 [I 1, I 0, I 1, B txId, B "\x81", some (Constr 35 [I 0, I 0])]))
        , ("non-canonical: empty source_key with reason 35", eventSelected (Constr 0 [I 1, I 1, I 1, B txId, B "", some (Constr 35 [I 0, I 0])]))
        , ("non-canonical: 31-byte tx_id with reason 35", eventSelected (Constr 0 [I 1, I 1, I 1, B (bytes 31 0xd1), B "\x81", some (Constr 35 [I 0, I 0])]))
        , ("non-canonical: version 2 with reason 35", eventSelected (Constr 0 [I 2, I 1, I 1, B txId, B "\x81", some (Constr 35 [I 0, I 0])]))
        ]
    }

spendCases :: [Case]
spendCases =
  cancelCases (\thread -> closing.parameters roles {threadPolicy = thread}) closing.threadName (some (snd (head closing.established)))
    <> finalizeCases closing

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "execution_source_script_decoding"
    [ differentialPort ledger "fraud_proofs/execution_source_script_decoding/terminal.main.spend" spendCases
    , differentialPort ledger "fraud_proofs/execution_source_script_decoding/terminal.main.else" (purposeCases (closing.parameters roles))
    ]
