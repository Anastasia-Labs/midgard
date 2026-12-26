module Validators.FaultProofs.Finalizers (tests) where

import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word8)
import Midgard.FaultProof.Step (Move (..), classicStep)
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Data (pat, pconstrFields, pnonEmpty)
import Midgard.Scripts (compiled)
import Midgard.Validators.FaultProofs.Finalizers
import Plutarch.Prelude
import Plutarch.Script (serialiseScript)
import PlutusLedgerApi.V3 (Address, CurrencySymbol (CurrencySymbol), Data (B, Constr, I), fromBuiltin, toData)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)
import Testing.Differential (Case, Expect (..), Ledger, differentialPort)
import Validators.FaultProofs.StepCases

-- | Blueprint order: the proof policy, the proof address, the thread policy.
blueprintOrder :: Roles -> [Data]
blueprintOrder r = [symbol r.proofPolicy, toData (r.proofAddress :: Address), symbol r.threadPolicy]
  where
    symbol (CurrencySymbol b) = B (fromBuiltin b)

-- | A thread token's name: a fraud category id, then a 28-byte header hash.
named :: [Word8] -> BS.ByteString
named category = BS.pack category <> bytes 28 0x5a

closing :: [(String, Data)] -> [(String, Data)] -> Closing
closing established refused = Closing {parameters = blueprintOrder, threadName = named [0, 0, 0, 6], established, refused}

txId :: Data
txId = B (bytes 32 0xd1)

{- | The spent state is read by position, so states of another shape whose
read fields are sound pass in both builds; they are listed with the accepted.
-}
minAda, l2TxMistag, daHashPreimage, mintAuthorization, canonicalDecodability, committedFieldShape, valueNotPreserved :: Closing
minAda =
  closing
    [ ("the predicate is authenticated", Constr 0 [])
    , ("a state of another shape", I 7)
    ]
    []
l2TxMistag =
  closing
    [ ("validity code 1", state 1)
    , ("a negative validity code", state (-2))
    , ("a state with a third field", Constr 0 [txId, I 1, I 9])
    , ("a state under constructor 3", Constr 3 [txId, I 1])
    , ("a transaction id that is not bytes", Constr 0 [I 0, I 1])
    ]
    [ ("validity code 0", state 0)
    , ("a validity code that is not an integer", Constr 0 [txId, B ""])
    , ("a state without the code", Constr 0 [txId])
    ]
  where
    state code = Constr 0 [txId, I code]
daHashPreimage =
  closing
    [ ("malformed source", verdict 0 [])
    , ("key mismatch", verdict 1 [])
    , ("malformed proof source", verdict 2 [])
    , ("derived id mismatch", verdict 3 [])
    , -- Aiken compares the verdict with `NoViolation` as Data.
      ("a verdict past the last", verdict 5 [])
    , ("NoViolation with a field", verdict 4 [I 0])
    , ("a verdict that is an integer", Constr 0 [I 4])
    ]
    [ ("no violation", verdict 4 [])
    , ("a state without a verdict", Constr 0 [])
    ]
  where
    verdict tag fields = Constr 0 [Constr tag fields]
mintAuthorization =
  closing
    [ ("the script is absent", state 0)
    , ("the script is unsatisfied", state 1)
    , ("a policy id that is not bytes", Constr 0 [I 0, I 1])
    ]
    [ ("direction 2", state 2)
    , ("a negative direction", state (-1))
    ]
  where
    state direction = Constr 0 [B (bytes 28 0x42), I direction]
canonicalDecodability =
  closing
    [ ("trailing bytes in the outputs", fieldVerdict 2 10)
    , ("a missing array header", fieldVerdict 2 1)
    , ("the first field", fieldVerdict 0 5)
    , ("the last field", fieldVerdict 8 10)
    ]
    [ ("a grammatical field", fieldVerdict 2 0)
    , ("field index 9", fieldVerdict 9 10)
    , ("a negative field index", fieldVerdict (-1) 10)
    , ("verdict code 11", fieldVerdict 2 11)
    , ("a negative verdict code", fieldVerdict 2 (-1))
    ]
committedFieldShape =
  closing
    [ ("a wrong stride", fieldVerdict 0 3)
    , ("a wrong stride in the last field", fieldVerdict 8 3)
    , ("a field over its byte bound", fieldVerdict 2 2)
    ]
    [ ("an admissible field", fieldVerdict 0 0)
    , ("not an envelope", fieldVerdict 2 1)
    , ("field index 9", fieldVerdict 9 3)
    , ("a negative field index", fieldVerdict (-1) 3)
    , ("verdict code 4", fieldVerdict 2 4)
    , ("a negative verdict code", fieldVerdict 2 (-1))
    ]
valueNotPreserved =
  (closing
    [ ("an inflated token", fold tokenAsset inflated (-10))
    , ("a deflated token", fold tokenAsset deflated 10)
    , ("inflated Ada", fold (Constr 0 []) inflated (-500_000))
    , -- The last arm of the direction match takes every other constructor.
      ("a direction under constructor 2", fold tokenAsset (Constr 2 []) 10)
    ]
    [ ("a balanced fold claimed inflated", fold tokenAsset inflated 0)
    , ("a balanced fold claimed deflated", fold tokenAsset deflated 0)
    , ("a deflated fold claimed inflated", fold tokenAsset inflated 10)
    , ("an inflated fold claimed deflated", fold tokenAsset deflated (-10))
    ])
    { threadName = named [0, 0, 0, 0x19]
    }
  where
    inflated = Constr 0 []
    deflated = Constr 1 []
    tokenAsset = Constr 1 [B (bytes 28 0x42), B "token"]

fold :: Data -> Data -> Integer -> Data
fold asset direction delta = Constr 0 [txId, asset, direction, I delta]

-- | @State { bad_tx_id, field_index, verdict }@ of both field-shape families.
fieldVerdict :: Integer -> Integer -> Data
fieldVerdict fieldIndex verdict = Constr 0 [txId, I fieldIndex, I verdict]

-- | The thread token's name is the proof's category: another family's, or a
-- header hash of another length, cannot close here.
valueNotPreservedNames :: [Case]
valueNotPreservedNames =
  [ finalizeCase valueNotPreserved {threadName = named [0, 0, 0, 4]} "finalize: a thread of another category" Reject established
  , finalizeCase valueNotPreserved {threadName = named [0, 0, 0, 0x19] <> "x"} "finalize: a thread name one byte longer" Reject established
  , finalizeCase valueNotPreserved {threadName = BS.take 31 (named [0, 0, 0, 0x19])} "finalize: a thread name one byte shorter" Reject established
  ]
  where
    established = some (fold (Constr 0 []) (Constr 0 []) (-1))

spendCases :: Closing -> [Case]
spendCases c =
  cancelCases (\thread -> c.parameters roles {threadPolicy = thread}) c.threadName (some (snd (head c.established)))
    <> finalizeCases c

elseCases :: Closing -> [Case]
elseCases c = purposeCases (c.parameters roles)

{- | A step through 'classicStep' with the least a family can ask: the thread
stays at its script. No Aiken script is this one; it shows the builder gives a
closed script, and what the skeleton of a classic step weighs.
-}
classicProbe :: Term s (PData :--> PData :--> PUnit)
classicProbe = plam $ \threadPolicy ctx ->
  classicStep
    threadPolicy
    []
    ( \arguments continue ->
        pnonEmpty (pconstrFields arguments) $ \inputIndex afterInput ->
          continue (pasInt # inputIndex) (pasInt # pat 0 afterInput) (\move -> move.nextHash #== move.thread.ownHash)
    )
    ctx

-- | The cases of each finalizer of the table, by its title.
casesOf :: Text -> (Closing, [Case])
casesOf title =
  case lookup title table of
    Just cases -> cases
    Nothing -> error $ "no cases for the finalizer " <> Text.unpack title
  where
    table =
      [ ("fraud_proofs/canonical_decodability/step_02.main", (canonicalDecodability, []))
      , ("fraud_proofs/committed_field_shape/step_02.main", (committedFieldShape, []))
      , ("fraud_proofs/da_hash_preimage/step_02.main", (daHashPreimage, []))
      , ("fraud_proofs/l2_tx_mistag/step_02.main", (l2TxMistag, []))
      , ("fraud_proofs/min_ada/step_04.main", (minAda, []))
      , ("fraud_proofs/mint_authorization/step_05.main", (mintAuthorization, []))
      , ("fraud_proofs/value_not_preserved/step_04.main", (valueNotPreserved, valueNotPreservedNames))
      ]

tests :: Ledger -> TestTree
tests ledger =
  testGroup "fault-proof finalizers" $
    concat
      [ [ differentialPort ledger (title <> ".spend") (spendCases closed <> more)
        , differentialPort ledger (title <> ".else") (elseCases closed)
        ]
      | Finalizer title _ <- finalizers
      , let (closed, more) = casesOf title
      ]
      <> [ testCase ("a classic step builds, " <> show classicSize <> " bytes with a trivial transition") $ assertBool "a script" (classicSize > 0)
         ]
  where
    classicSize = SBS.length (serialiseScript (compiled classicProbe))
