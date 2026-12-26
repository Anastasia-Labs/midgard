module Validators.FaultProofs.MissingScriptSource (tests) where

import Data.ByteString qualified as BS
import Data.List (elemIndex, findIndex)
import Data.Word (Word8)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx
import Validators.FaultProofs.StepCases (Roles (..), bytes, cancelCases, continueCases, inline, none, ownRef, prover, purposeCases, roles, some, stepDatum)

-- Parameters and scripts ------------------------------------------------------

hash28 :: Word8 -> BS.ByteString
hash28 = bytes 28

purposeSelectHash, claimStartHash, ownScript, otherScript :: BS.ByteString
purposeSelectHash = hash28 0x1b
claimStartHash = hash28 0xfc
ownScript = hash28 0x5c
otherScript = hash28 0x5d

threadCs :: CurrencySymbol
threadCs = roles.threadPolicy

-- | Blueprint order: the purpose selection, claim start, the thread policy.
entryParams :: CurrencySymbol -> [Data]
entryParams (CurrencySymbol thread) = [B purposeSelectHash, B claimStartHash, B (fromBuiltin thread)]

-- | Blueprint order: claim start, the thread policy.
decisionParams :: CurrencySymbol -> [Data]
decisionParams (CurrencySymbol thread) = [B claimStartHash, B (fromBuiltin thread)]

tn :: BS.ByteString -> TokenName
tn = TokenName . toBuiltin

scriptAddress :: BS.ByteString -> Address
scriptAddress h = Address (ScriptCredential (ScriptHash (toBuiltin h))) Nothing

-- The family's states -----------------------------------------------------------

leafPurpose, false, true :: Data
leafPurpose = Constr 0 []
false = Constr 0 []
true = Constr 1 []

-- | @ScriptSourceMissing { purpose_kind, purpose_index }@, constructor 31.
sourceMissing :: Integer -> Integer -> Data
sourceMissing kind index = Constr 31 [I kind, I index]

-- | @RedeemerMissing@, the next constructor.
redeemerMissing :: Data
redeemerMissing = Constr 32 [I 2, I 0]

-- | @BoundV1@ of a leaf with the given @rejection_reason@ option.
boundOf :: Data -> Data
boundOf reason =
  Constr
    0
    [ Constr 0 [I 1, I 0, I 1, B (bytes 32 0x19), B (bytes 39 0xcd), reason]
    , B (bytes 300 0x84)
    , Constr 0 [false]
    , B (bytes 32 0x0e)
    ]

sourceIndex :: Data
sourceIndex = Constr 0 [B (bytes 32 0xb6), I 1]

-- | @BoundIndexV1@, the state the family entry spends.
boundIndex :: Data -> Data
boundIndex reason = Constr 0 [boundOf reason, sourceIndex]

rejected, accepted :: Data
rejected = boundIndex (some (sourceMissing 2 0))
accepted = boundIndex none

coordinate :: Data
coordinate = Constr 0 [I 2, I 0]

-- | @SourceSelectionV1@, the state the observed decision spends.
selection :: Data -> Data -> Data
selection reason source =
  Constr 0 [Constr 0 [boundOf reason, sourceIndex, coordinate, some (Constr 0 [coordinate, B (hash28 0x05), B (hash28 0x05)])], source]

absent :: Data
absent = selection none none

-- | A @SourceV1@.
plutusSource :: Data
plutusSource = Constr 0 [I 6, I 0, B "\x00", I 3, B (hash28 0x05), I 2, B (bytes 32 0x44)]

-- | @ClaimContextV1@.
context :: Data -> Data -> Data -> Data
context bound observed target = Constr 0 [bound, observed, target]

-- | @DecisionStateV1@.
decision :: Data -> Data -> Data
decision authenticated missing = Constr 0 [authenticated, missing]

-- | What the observed decision writes for a selection under the given leaf.
observedContext :: Data -> Data -> Data
observedContext reason authenticated = context (boundIndex reason) (some (decision authenticated false)) leafPurpose

-- The thread --------------------------------------------------------------------

-- | A thread token's name: a category id, then the disputed header's hash.
threadName :: BS.ByteString
threadName = BS.pack [0, 0, 0, 0x2d] <> bytes 28 0x5a

threadLovelace :: Integer
threadLovelace = 4_715_140

threadOut :: BS.ByteString -> Integer -> [(CurrencySymbol, TokenName, Integer)] -> OutputDatum -> TxOut
threadOut at lovelace assets d = TxOut (scriptAddress at) (value lovelace assets) d Nothing

token :: [(CurrencySymbol, TokenName, Integer)]
token = [(threadCs, tn threadName, 1)]

-- Moves -------------------------------------------------------------------------

-- | One move of a thread: what it spends, the arm, and what it writes where.
data Step = Step
  { parameters :: [Data]
  , spent :: Data
  -- ^ the @data@ option of the spent step datum
  , arm :: Integer
  -- ^ the constructor of the @Continue@ payload
  , next :: BS.ByteString
  , written :: Data
  -- ^ the continued step datum
  }

-- | The entry's observed route: the binding goes on unchanged.
observe :: Data -> Step
observe state = Step (entryParams threadCs) (some state) 0 purposeSelectHash (stepDatum (some state))

-- | The entry's claimed-only route.
claim :: Data -> Step
claim state = Step (entryParams threadCs) (some state) 1 claimStartHash (stepDatum (some (context state none leafPurpose)))

-- | The observed decision over a selection under a leaf of the given reason.
decide :: Data -> Data -> Step
decide reason authenticated =
  Step (decisionParams threadCs) (some authenticated) 0 claimStartHash (stepDatum (some (observedContext reason authenticated)))

writes :: Data -> Step -> Step
writes state st = st {written = stepDatum (some state)}

nextOut :: Step -> TxOut
nextOut st = threadOut st.next threadLovelace token (inline st.written)

txOf :: Step -> Tx
txOf st =
  emptyTx
    { inputs = [TxInInfo ownRef (threadOut ownScript threadLovelace token (inline (stepDatum st.spent)))]
    , outputs = [nextOut st]
    , signatories = [prover]
    }

-- | Where the ledger puts the thread, and the first output at the next script.
indices :: Step -> Tx -> (Integer, Integer)
indices st tx =
  ( maybe 0 toInteger (elemIndex ownRef (txInInfoOutRef <$> txInfoInputs (txInfo tx)))
  , maybe 0 toInteger (findIndex (\o -> txOutAddress o == scriptAddress st.next) tx.outputs)
  )

continueWith :: Step -> (Integer, Integer) -> Data
continueWith st (i, o) = Constr 1 [Constr st.arm [I i, I o]]

-- | A case whose redeemer is built from the indices of the edited transaction.
build :: String -> Expect -> Step -> (Tx -> Tx) -> ((Integer, Integer) -> Data) -> Case
build label expect st editTx redeemer =
  Case
    { name = label
    , params = st.parameters
    , scriptContext = spendingContext tx {redeemers = (Spending ownRef, redeemer (indices st tx)) : tx.redeemers} ownRef
    , expect
    }
  where
    tx = editTx (txOf st)

move :: String -> Expect -> Step -> Case
move label expect st = build label expect st id (continueWith st)

-- Cases shared by the two scripts -------------------------------------------------

-- | The continued thread, the value rule, the mover and the spent thread.
skeleton :: String -> Step -> [Case]
skeleton route st =
  continueCases route st.parameters threadCs threadName (txOf st) (\edit tx -> continueWith st (edit (indices st tx)))
    <> [ -- Redeemer shapes Aiken refuses and the port does not read.
         build
          (route <> ": the payload has a third field")
          (ShapeOnly "the two indexes are read and checked as before; the further field is not read and reaches no output")
          st
          id
          (\(i, o) -> Constr 1 [Constr st.arm [I i, I o, I 9]])
       , build
          (route <> ": Continue has a second field")
          (ShapeOnly "the payload is the first field and is read as before; the second is not read and reaches no output")
          st
          id
          (\(i, o) -> Constr 1 [Constr st.arm [I i, I o], I 9])
       , build (route <> ": the payload without an output index") Reject st id (\(i, _) -> Constr 1 [Constr st.arm [I i]])
       , build (route <> ": the output index is bytes") Reject st id (\(i, _) -> Constr 1 [Constr st.arm [I i, B ""]])
       ]

-- The family entry --------------------------------------------------------------

observeCases :: [Case]
observeCases =
  [ move "observe: an accepted leaf" Accept (observe accepted)
  , move "observe: a leaf rejected for a missing source" Accept (observe rejected)
  , move "observe: a leaf rejected for another reason" Accept (observe (boundIndex (some redeemerMissing)))
  , -- The state goes on as it is stored, whatever it is.
    move "observe: a state that is no binding" Accept (observe (I 7))
  , move "observe: the thread goes to claim start" Reject (observe accepted) {next = claimStartHash}
  , move "observe: the binding's source index is changed" Reject (writes (Constr 0 [boundOf none, Constr 0 [B (bytes 32 0xb6), I 2]]) (observe accepted))
  , move "observe: the binding's leaf is changed" Reject (writes rejected (observe accepted))
  , move "observe: the binding gains a field" Reject (writes (Constr 0 [boundOf none, sourceIndex, I 9]) (observe accepted))
  , move "observe: the claimed-only context is written" Reject (writes (context rejected none leafPurpose) (observe rejected))
  , move "observe: the thread has no state" Reject (observe accepted) {spent = none}
  , move "observe: the spent Some has a second field" Accept (observe accepted) {spent = Constr 0 [accepted, I 9]}
  ]

claimCases :: [Case]
claimCases =
  [ move "claim: a leaf rejected for a missing source" Accept (claim rejected)
  , move "claim: another purpose coordinate" Accept (claim (boundIndex (some (sourceMissing 0 7))))
  , move "claim: an accepted leaf" Reject (claim accepted)
  , move "claim: a leaf rejected for a missing redeemer" Reject (claim (boundIndex (some redeemerMissing)))
  , move "claim: a leaf rejected under constructor 30" Reject (claim (boundIndex (some (Constr 30 [I 2]))))
  , move "claim: a leaf rejected under constructor 0" Reject (claim (boundIndex (some (Constr 0 []))))
  , move "claim: the thread goes to the purpose selection" Reject (claim rejected) {next = purposeSelectHash}
  , move "claim: the thread goes to another script" Reject (claim rejected) {next = otherScript}
  , move "claim: the binding is written bare" Reject (writes rejected (claim rejected))
  , move "claim: the context is of another binding" Reject (writes (context (boundIndex (some (sourceMissing 2 1))) none leafPurpose) (claim rejected))
  , move "claim: the context carries a decision" Reject (writes (context rejected (some (decision (selection (some (sourceMissing 2 0)) none) false)) leafPurpose) (claim rejected))
  , move "claim: the context targets a redeemer pointer" Reject (writes (context rejected none (Constr 1 [I 0, coordinate])) (claim rejected))
  , move "claim: the context's None has a field" Reject (writes (context rejected (Constr 1 [I 0]) leafPurpose) (claim rejected))
  , move "claim: the context's target has a field" Reject (writes (context rejected none (Constr 0 [I 0])) (claim rejected))
  , move "claim: the context has a fourth field" Reject (writes (Constr 0 [rejected, none, leafPurpose, I 9]) (claim rejected))
  , move "claim: the context without a target" Reject (writes (Constr 0 [rejected, none]) (claim rejected))
  , move "claim: the context under constructor 1" Reject (writes (Constr 1 [rejected, none, leafPurpose]) (claim rejected))
  , move "claim: the thread has no state" Reject (claim rejected) {spent = none}
  , build "claim: a third route" Reject (claim rejected) id (\(i, o) -> Constr 1 [Constr 2 [I i, I o]])
  , -- The spent state is read by position.
    move "claim: the reason has a third field" Accept (claim (boundIndex (some (Constr 31 [I 2, I 0, I 9]))))
  , move "claim: the reason has no field" Accept (claim (boundIndex (some (Constr 31 []))))
  , move "claim: the reason's Some has a second field" Accept (claim (boundIndex (Constr 0 [sourceMissing 2 0, I 9])))
  , move "claim: the spent Some has a second field" Accept (claim rejected) {spent = Constr 0 [rejected, I 9]}
  , move "claim: the binding has a third field" Accept (claim (Constr 0 [boundOf (some (sourceMissing 2 0)), sourceIndex, I 9]))
  ]

-- The observed decision -----------------------------------------------------------

decisionCases :: [Case]
decisionCases =
  [ move "decide: no source under an accepted leaf" Accept (decide none absent)
  , move "decide: no source under a rejected leaf" Accept (decide reason (selection reason none))
  , -- The lookup proved the purpose present; this step reads only the source.
    move
      "decide: a selection without a purpose"
      Accept
      (decide none (Constr 0 [Constr 0 [boundOf none, sourceIndex, coordinate, none], none]))
  , move "decide: a source is present" Reject (decide none (selection none (some plutusSource)))
  , move "decide: the thread goes to another script" Reject (decide none absent) {next = otherScript}
  , move "decide: the decision says the redeemer is missing" Reject (writes (context accepted (some (decision absent true)) leafPurpose) (decide none absent))
  , move "decide: the claimed-only context is written" Reject (writes (context accepted none leafPurpose) (decide none absent))
  , move "decide: the selection is written bare" Reject (writes absent (decide none absent))
  , move "decide: the context is of another leaf" Reject (writes (observedContext reason absent) (decide none absent))
  , move
      "decide: the context is of another source index"
      Reject
      (writes (context (Constr 0 [boundOf none, Constr 0 [B (bytes 32 0xb6), I 2]]) (some (decision absent false)) leafPurpose) (decide none absent))
  , move "decide: the decision is of another selection" Reject (writes (context accepted (some (decision (selection reason none) false)) leafPurpose) (decide none absent))
  , move "decide: the context targets a redeemer pointer" Reject (writes (context accepted (some (decision absent false)) (Constr 1 [I 0, coordinate])) (decide none absent))
  , move "decide: the context has a fourth field" Reject (writes (Constr 0 [accepted, some (decision absent false), leafPurpose, I 9]) (decide none absent))
  , move "decide: the context under constructor 1" Reject (writes (Constr 1 [accepted, some (decision absent false), leafPurpose]) (decide none absent))
  , move "decide: the decision has a third field" Reject (writes (context accepted (some (Constr 0 [absent, false, I 9])) leafPurpose) (decide none absent))
  , move "decide: the decision's Some has a second field" Reject (writes (context accepted (Constr 0 [decision absent false, I 9]) leafPurpose) (decide none absent))
  , move "decide: the context's binding has a third field" Reject (writes (context (Constr 0 [boundOf none, sourceIndex, I 9]) (some (decision absent false)) leafPurpose) (decide none absent))
  , move "decide: the thread has no state" Reject (decide none absent) {spent = none}
  , -- The spent state is read by position.
    move "decide: the source is None with a field" Accept (decide none (selection none (Constr 1 [I 5])))
  , move "decide: the selection has a third field" Accept (decide none (Constr 0 [inner, none, I 9]))
  , move "decide: the inner selection has a fifth field" Accept (decide none (Constr 0 [Constr 0 [boundOf none, sourceIndex, coordinate, none, I 9], none]))
  , move "decide: the spent Some has a second field" Accept (decide none absent) {spent = Constr 0 [absent, I 9]}
  , build
      "decide: the arguments under constructor 1"
      (ShapeOnly "a one-constructor record has no arm to select; its two indexes are read and checked as before")
      (decide none absent)
      id
      (\(i, o) -> Constr 1 [Constr 1 [I i, I o]])
  ]
  where
    reason = some (sourceMissing 2 0)
    inner = case absent of
      Constr 0 [s, _] -> s
      _ -> error "a selection"

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "missing-script-source"
    [ differentialPort
        ledger
        "fraud_proofs/missing_script_source/family_entry.main.spend"
        (cancelCases entryParams threadName (some rejected) <> observeCases <> skeleton "observe" (observe accepted) <> claimCases <> claimSkeleton)
    , differentialPort ledger "fraud_proofs/missing_script_source/family_entry.main.else" (purposeCases (entryParams threadCs))
    , differentialPort
        ledger
        "fraud_proofs/missing_script_source/observed_decision.main.spend"
        (cancelCases decisionParams threadName (some absent) <> decisionCases <> skeleton "decide" (decide none absent))
    , differentialPort ledger "fraud_proofs/missing_script_source/observed_decision.main.else" (purposeCases (decisionParams threadCs))
    ]
  where
    -- Both builds run the skeleton before the arm is looked at: the second arm
    -- repeats only the accepting case and the payload shapes.
    claimSkeleton =
      [ c
      | c <- skeleton "claim" (claim rejected)
      , c.name `elem` ["claim: among other inputs, outputs, signers and references", "claim: the payload has a third field", "claim: Continue has a second field"]
      ]
