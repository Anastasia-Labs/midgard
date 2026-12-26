module Validators.FaultProofs.DirectScriptDerivation.ClaimTerminal (tests) where

import Data.ByteString qualified as BS
import Data.Text (Text)
import PlutusLedgerApi.V3 (Address, CurrencySymbol (CurrencySymbol), Data (B, Constr, I), fromBuiltin, toData)
import Test.Tasty (TestTree, testGroup)
import Testing.Capture (capturedCases)
import Testing.Differential (Case, Expect (..), Ledger, differentialPort)
import Validators.FaultProofs.StepCases

title :: Text
title = "fraud_proofs/direct_script_derivation/claim_terminal.main"

-- | Blueprint order: the fraud policy, the fraud address, the thread policy.
blueprintOrder :: Roles -> [Data]
blueprintOrder r = [symbol r.proofPolicy, toData (r.proofAddress :: Address), symbol r.threadPolicy]
  where
    symbol (CurrencySymbol b) = B (fromBuiltin b)

-- The final state ---------------------------------------------------------------

bool :: Bool -> Data
bool b = Constr (if b then 1 else 0) []

-- | @VerdictSubjectV1@ of an accepted direct transaction.
accepted :: Data
accepted = Constr 0 [I 1, I 0, I 0, B (bytes 32 0x19), B "", none]

-- | @VerdictSubjectV1@ of a forced transaction rejected for the reason.
rejected :: Data -> Data
rejected reason = Constr 0 [I 1, I 1, I 1, B (bytes 32 0x19), B (bytes 39 0xcd), some reason]

-- | @BoundV1@ with @body_network_mismatch@.
boundV1 :: Bool -> Data -> Data
boundV1 mismatch subject = Constr 0 [subject, B (bytes 300 0x84), Constr 0 [bool mismatch], B (bytes 32 0x0e)]

sourceIndex :: Data
sourceIndex = Constr 0 [B (bytes 32 0xb6), I 1]

-- | @BoundIndexV1@ around a @BoundV1@.
boundIndex :: Data -> Data
boundIndex bound = Constr 0 [bound, sourceIndex]

-- | @PurposeCoordinateV1@.
coord :: Integer -> Integer -> Data
coord kind index = Constr 0 [I kind, I index]

-- | A @SourceV1@ of a Plutus V3 script.
plutusSource :: Data
plutusSource = Constr 0 [I 6, I 0, B "\x00", I 3, B (bytes 28 0x05), I 2, B (bytes 32 0x44)]

-- | @SourceSelectionV1@ at a coordinate, with the source option.
selection :: Data -> Data -> Data
selection coordinate source =
  Constr 0 [Constr 0 [boundV1 False accepted, sourceIndex, coordinate, some (Constr 0 [coordinate, B (bytes 28 0x05), B (bytes 28 0x05)])], source]

-- | @DecisionStateV1@.
decision :: Data -> Bool -> Data
decision authenticated missing = Constr 0 [authenticated, bool missing]

-- | Observed routes: no source at the coordinate (@SourceRequired@), a
-- source without its redeemer (@RedeemerRequired@), or no fault.
noSource, noRedeemer, clean :: Data -> Data
noSource c = some (decision (selection c none) False)
noRedeemer c = some (decision (selection c (some plutusSource)) True)
clean c = some (decision (selection c (some plutusSource)) False)

-- | The predicate facts, one of each constructor.
notRequired, impossible, sourceAbsent, native, sourcePresent, redeemerPresent, redeemerAbsent, repeated, outOfRange :: Data
notRequired = Constr 0 []
impossible = Constr 1 [coord 2 0]
sourceAbsent = Constr 2 [selection (coord 2 0) none]
native = Constr 3 [selection (coord 2 0) (some plutusSource)]
sourcePresent = Constr 4 [selection (coord 2 0) (some plutusSource)]
redeemerPresent = Constr 5 [decision (selection (coord 2 0) (some plutusSource)) False]
redeemerAbsent = Constr 6 [decision (selection (coord 2 0) (some plutusSource)) True]
repeated = Constr 7 []
outOfRange = Constr 8 []

-- | @FinalStateV1 { context: ClaimContextV1 { bound, observed, target }, claim }@.
final :: Data -> Data -> Data -> Data -> Data
final bound observed target claim = Constr 0 [Constr 0 [boundIndex bound, observed, target], claim]

-- | A @LeafPurpose@ target.
leaf :: Data -> Data -> Data -> Data
leaf subject observed = final (boundV1 False subject) observed (Constr 0 [])

-- | A @RedeemerPointer { redeemer_index, coordinate }@ target; only the
-- unused-redeemer walk writes one, with no observed route.
pointer :: Data -> Integer -> Data -> Data
pointer subject index = final (boundV1 False subject) none (Constr 1 [I index, coord 0 0])

-- Reasons, by constructor of @RejectionReasonV1@.
sourceMissing, redeemerMissing :: Integer -> Integer -> Data
sourceMissing kind index = Constr 31 [I kind, I index]
redeemerMissing kind index = Constr 32 [I kind, I index]

unusedWitness, unusedRedeemer :: Integer -> Data
unusedWitness index = Constr 33 [I index]
unusedRedeemer index = Constr 34 [I index]

feeBelowMinimum, networkIdMismatch, plutusFailed, valueNotPreserved, redeemerMalformed, outputNonCanonical, signerMissing, assetLimit, mintItem :: Data
feeBelowMinimum = Constr 6 []
networkIdMismatch = Constr 5 []
plutusFailed = Constr 41 [I 0, I 0]
valueNotPreserved = Constr 46 []
redeemerMalformed = Constr 24 [I 0]
outputNonCanonical = Constr 25 [I 1]
signerMissing = Constr 29 [I 0]
assetLimit = Constr 30 [I 0]
mintItem = Constr 47 [I 0]

inputNotFound :: Data
inputNotFound = Constr 18 [I 0, I 1]

-- | @PlutusScriptUndecodable { item_kind, item_index, class }@.
undecodable :: Integer -> Data
undecodable kind = Constr 48 [I kind, I 0, I 0]

-- The cases ---------------------------------------------------------------------

terminal :: Closing
terminal =
  Closing
    { parameters = blueprintOrder
    , threadName = BS.pack [0, 0, 0, 0x2d] <> bytes 28 0x5a
    , established = convicting
    , refused = refusing
    }

{- | States the terminal convicts on. The first, the shape of the captured
accepted conviction, is the base of the skeleton's cases.
-}
convicting :: [(String, Data)]
convicting =
  [ ("an accepted leaf, the observed purpose has no source", leaf accepted (noSource (coord 2 0)) notRequired)
  , ("an accepted leaf, the observed source has no redeemer", leaf accepted (noRedeemer (coord 0 3)) notRequired)
  , -- The leaf path does not look at the subject's canonical form.
    ("an accepted leaf under a subject of another version", leaf (Constr 0 [I 2, I 0, I 0, B (bytes 32 0x19), B "", none]) (noSource (coord 2 0)) notRequired)
  , -- Claimed only: the fact refutes the leaf's own predicate.
    ("claimed ScriptSourceMissing, the purpose is impossible", leaf (rejected (sourceMissing 2 0)) none impossible)
  , ("claimed ScriptSourceMissing, the source is present", leaf (rejected (sourceMissing 2 0)) none sourcePresent)
  , ("claimed RedeemerMissing, the purpose is impossible", leaf (rejected (redeemerMissing 2 0)) none impossible)
  , ("claimed RedeemerMissing, the source is absent", leaf (rejected (redeemerMissing 2 0)) none sourceAbsent)
  , ("claimed RedeemerMissing, the source is native", leaf (rejected (redeemerMissing 2 0)) none native)
  , ("claimed RedeemerMissing, the redeemer is present", leaf (rejected (redeemerMissing 2 0)) none redeemerPresent)
  , -- Observed: a fault the leaf's reason comes after.
    ("a Plutus failure after an observed missing source", leaf (rejected plutusFailed) (noSource (coord 2 0)) notRequired)
  , ("ValueNotPreserved after an observed missing redeemer", leaf (rejected valueNotPreserved) (noRedeemer (coord 1 0)) notRequired)
  , ("an unused witness after an observed purpose fault", leaf (rejected (unusedWitness 0)) (noSource (coord 3 7)) notRequired)
  , ("an unused redeemer after an observed purpose fault", leaf (rejected (unusedRedeemer 1)) (noRedeemer (coord 0 0)) notRequired)
  , ("ScriptSourceMissing at a later index than the observed fault", leaf (rejected (sourceMissing 2 1)) (noSource (coord 2 0)) sourceAbsent)
  , ("ScriptSourceMissing at a later kind than the observed fault", leaf (rejected (sourceMissing 3 0)) (noRedeemer (coord 2 5)) sourceAbsent)
  , ("observed ScriptSourceMissing, the purpose is impossible", leaf (rejected (sourceMissing 2 0)) (noSource (coord 2 0)) impossible)
  , ("observed ScriptSourceMissing, the source is present", leaf (rejected (sourceMissing 2 0)) (noRedeemer (coord 2 0)) sourcePresent)
  , ("RedeemerMissing where the observed source is missing", leaf (rejected (redeemerMissing 2 0)) (noSource (coord 2 0)) redeemerAbsent)
  , ("RedeemerMissing after the observed missing redeemer", leaf (rejected (redeemerMissing 2 1)) (noRedeemer (coord 2 0)) redeemerAbsent)
  , ("RedeemerMissing at a later kind than the observed fault", leaf (rejected (redeemerMissing 3 0)) (noRedeemer (coord 2 4)) redeemerAbsent)
  , ("observed RedeemerMissing, the purpose is impossible", leaf (rejected (redeemerMissing 2 0)) (noSource (coord 1 0)) impossible)
  , ("observed RedeemerMissing, the source is absent", leaf (rejected (redeemerMissing 2 0)) (noSource (coord 2 0)) sourceAbsent)
  , ("observed RedeemerMissing, the source is native", leaf (rejected (redeemerMissing 2 0)) (noSource (coord 2 0)) native)
  , ("observed RedeemerMissing, the redeemer is present", leaf (rejected (redeemerMissing 2 0)) (noRedeemer (coord 2 1)) redeemerPresent)
  , -- Pointer: the named redeemer is refuted.
    ("pointer: the named redeemer is consumed", pointer (rejected (unusedRedeemer 3)) 3 sourcePresent)
  , ("pointer: the field has no redeemer at the named index", pointer (rejected (unusedRedeemer 3)) 3 outOfRange)
  , -- Pointer: an unused redeemer the leaf does not admit.
    ("pointer: an accepted leaf, a repeated pointer", pointer accepted 3 repeated)
  , ("pointer: an accepted leaf, an impossible purpose", pointer accepted 0 impossible)
  , ("pointer: an accepted leaf, a native purpose", pointer accepted 2 native)
  , ("pointer: an unused redeemer later than the walked one", pointer (rejected (unusedRedeemer 5)) 3 repeated)
  , ("pointer: a Plutus failure after an unused redeemer", pointer (rejected plutusFailed) 2 native)
  , -- Read by position, as in Aiken: fields past those read.
    ("a final state with a third field", Constr 0 [Constr 0 [boundIndex (boundV1 False accepted), noSource (coord 2 0), Constr 0 []], notRequired, I 9])
  , ("a fact with a second field", leaf (rejected (sourceMissing 2 0)) none (Constr 4 [I 0, I 1]))
  ]

-- | States the terminal refuses.
refusing :: [(String, Data)]
refusing =
  [ -- Accepted leaf.
    ("an accepted leaf, the observed purpose has no fault", leaf accepted (clean (coord 2 0)) notRequired)
  , ("an accepted leaf with no observed route", leaf accepted none notRequired)
  , ("an accepted leaf with a fact", leaf accepted (noSource (coord 2 0)) sourceAbsent)
  , -- `state.claim == NotRequired` compares with a constant: exact.
    ("an accepted leaf, NotRequired with a field", leaf accepted (noSource (coord 2 0)) (Constr 0 [I 0]))
  , -- Claimed only.
    ("claimed ScriptSourceMissing, the source is absent", leaf (rejected (sourceMissing 2 0)) none sourceAbsent)
  , ("claimed ScriptSourceMissing, a native source", leaf (rejected (sourceMissing 2 0)) none native)
  , ("claimed ScriptSourceMissing, NotRequired", leaf (rejected (sourceMissing 2 0)) none notRequired)
  , ("claimed ScriptSourceMissing, a redeemer fact", leaf (rejected (sourceMissing 2 0)) none redeemerAbsent)
  , ("claimed RedeemerMissing, the redeemer is absent", leaf (rejected (redeemerMissing 2 0)) none redeemerAbsent)
  , ("claimed RedeemerMissing, the source is present", leaf (rejected (redeemerMissing 2 0)) none sourcePresent)
  , ("claimed RedeemerMissing, NotRequired", leaf (rejected (redeemerMissing 2 0)) none notRequired)
  , ("claimed RedeemerMissing, a pointer fact", leaf (rejected (redeemerMissing 2 0)) none repeated)
  , ("claimed ScriptSourceMissing, the redeemer is present", leaf (rejected (sourceMissing 2 0)) none redeemerPresent)
  , ("claimed ScriptSourceMissing, a repeated pointer", leaf (rejected (sourceMissing 2 0)) none repeated)
  , ("claimed ScriptSourceMissing, out of range", leaf (rejected (sourceMissing 2 0)) none outOfRange)
  , ("claimed ScriptSourceMissing, a fact past the last constructor", leaf (rejected (sourceMissing 2 0)) none (Constr 9 []))
  , ("claimed RedeemerMissing, out of range", leaf (rejected (redeemerMissing 2 0)) none outOfRange)
  , ("claimed RedeemerMissing, a fact past the last constructor", leaf (rejected (redeemerMissing 2 0)) none (Constr 9 []))
  , ("claimed for another reason", leaf (rejected redeemerMalformed) none impossible)
  , -- Observed, no fault.
    ("a rejected leaf, the observed purpose has no fault", leaf (rejected (sourceMissing 2 0)) (clean (coord 2 0)) sourcePresent)
  , -- Observed, the reason admitted before the purpose phase.
    ("a fee fault before an observed purpose fault", leaf (rejected feeBelowMinimum) (noSource (coord 2 0)) notRequired)
  , ("an unresolved input before an observed purpose fault", leaf (rejected inputNotFound) (noRedeemer (coord 0 0)) notRequired)
  , ("a witness script undecodable before an observed purpose fault", leaf (rejected (undecodable 0)) (noSource (coord 2 0)) notRequired)
  , ("an earlier phase with a fact", leaf (rejected feeBelowMinimum) (noSource (coord 2 0)) sourceAbsent)
  , ("a later phase with a fact", leaf (rejected plutusFailed) (noSource (coord 2 0)) impossible)
  , ("an undecodable item of kind 2", leaf (rejected (undecodable 2)) (noSource (coord 2 0)) notRequired)
  , -- Observed, the purpose phase's admitted reasons.
    ("a malformed redeemer in the purpose phase", leaf (rejected redeemerMalformed) (noSource (coord 2 0)) notRequired)
  , ("a non-canonical output in the purpose phase", leaf (rejected outputNonCanonical) (noSource (coord 2 0)) notRequired)
  , ("a protected output signer in the purpose phase", leaf (rejected signerMissing) (noRedeemer (coord 2 0)) notRequired)
  , ("a declared asset limit in the purpose phase", leaf (rejected assetLimit) (noSource (coord 2 0)) notRequired)
  , ("a malformed mint item in the purpose phase", leaf (rejected mintItem) (noSource (coord 2 0)) notRequired)
  , ("an output script undecodable in the purpose phase", leaf (rejected (undecodable 1)) (noSource (coord 2 0)) notRequired)
  , ("an output reference script malformed in the purpose phase", leaf (rejected (Constr 26 [I 0])) (noSource (coord 2 0)) notRequired)
  , ("an output reference script over the node limit in the purpose phase", leaf (rejected (Constr 27 [I 0])) (noSource (coord 2 0)) notRequired)
  , ("an output reference script over the depth limit in the purpose phase", leaf (rejected (Constr 28 [I 0])) (noRedeemer (coord 2 0)) notRequired)
  , ("an unused witness with a fact", leaf (rejected (unusedWitness 0)) (noSource (coord 2 0)) impossible)
  , ("an admitted reason with a fact", leaf (rejected redeemerMalformed) (noSource (coord 2 0)) sourceAbsent)
  , ("an unused redeemer with a fact", leaf (rejected (unusedRedeemer 1)) (noSource (coord 2 0)) sourceAbsent)
  , -- `body_network_mismatch` puts NetworkIdMismatch in phase 2 or 8; both admit.
    ("NetworkIdMismatch, the network mismatches", final (boundV1 True (rejected networkIdMismatch)) (noSource (coord 2 0)) (Constr 0 []) notRequired)
  , ("NetworkIdMismatch, the network matches", final (boundV1 False (rejected networkIdMismatch)) (noSource (coord 2 0)) (Constr 0 []) notRequired)
  , -- Observed, the leaf's own predicate at its coordinate.
    ("ScriptSourceMissing before the observed fault", leaf (rejected (sourceMissing 2 0)) (noSource (coord 2 1)) sourceAbsent)
  , ("ScriptSourceMissing at the observed missing source", leaf (rejected (sourceMissing 2 0)) (noSource (coord 2 0)) sourceAbsent)
  , ("ScriptSourceMissing at the observed missing redeemer", leaf (rejected (sourceMissing 2 0)) (noRedeemer (coord 2 0)) sourceAbsent)
  , ("ScriptSourceMissing at an earlier kind", leaf (rejected (sourceMissing 1 9)) (noSource (coord 2 0)) sourceAbsent)
  , ("ScriptSourceMissing at kind 4", leaf (rejected (sourceMissing 4 0)) (noSource (coord 2 0)) sourceAbsent)
  , ("ScriptSourceMissing at a negative index", leaf (rejected (sourceMissing 2 (-1))) (noSource (coord 2 0)) sourceAbsent)
  , ("an observed fault at a negative index", leaf (rejected (sourceMissing 3 0)) (noSource (coord 2 (-1))) sourceAbsent)
  , ("an observed fault at kind 4", leaf (rejected (sourceMissing 3 0)) (noRedeemer (coord 4 0)) sourceAbsent)
  , ("observed ScriptSourceMissing, a native source", leaf (rejected (sourceMissing 2 0)) (noSource (coord 2 0)) native)
  , ("observed ScriptSourceMissing, a redeemer fact", leaf (rejected (sourceMissing 2 0)) (noSource (coord 2 0)) redeemerPresent)
  , ("observed ScriptSourceMissing, NotRequired", leaf (rejected (sourceMissing 2 0)) (noSource (coord 2 0)) notRequired)
  , ("RedeemerMissing at the observed missing redeemer", leaf (rejected (redeemerMissing 2 0)) (noRedeemer (coord 2 0)) redeemerAbsent)
  , ("RedeemerMissing before the observed fault", leaf (rejected (redeemerMissing 2 0)) (noSource (coord 2 1)) redeemerAbsent)
  , ("RedeemerMissing before an observed fault at a later kind", leaf (rejected (redeemerMissing 2 0)) (noRedeemer (coord 3 0)) redeemerAbsent)
  , ("RedeemerMissing against an observed fault at kind 4", leaf (rejected (redeemerMissing 2 0)) (noRedeemer (coord 4 0)) redeemerAbsent)
  , ("RedeemerMissing at kind 4", leaf (rejected (redeemerMissing 4 0)) (noRedeemer (coord 2 0)) redeemerAbsent)
  , ("observed RedeemerMissing, the source is present", leaf (rejected (redeemerMissing 2 0)) (noSource (coord 2 0)) sourcePresent)
  , ("observed RedeemerMissing, NotRequired", leaf (rejected (redeemerMissing 2 0)) (noSource (coord 2 0)) notRequired)
  , -- Pointer, the named redeemer.
    ("pointer: the named redeemer is repeated", pointer (rejected (unusedRedeemer 3)) 3 repeated)
  , ("pointer: the named redeemer's purpose is impossible", pointer (rejected (unusedRedeemer 3)) 3 impossible)
  , ("pointer: the named redeemer's purpose is native", pointer (rejected (unusedRedeemer 3)) 3 native)
  , ("pointer: the named redeemer's purpose has no source", pointer (rejected (unusedRedeemer 3)) 3 sourceAbsent)
  , -- `state.claim == RedeemerOutOfRange` compares with a constant: exact.
    ("pointer: RedeemerOutOfRange with a field", pointer (rejected (unusedRedeemer 3)) 3 (Constr 8 [I 0]))
  , ("pointer: the named redeemer, NotRequired", pointer (rejected (unusedRedeemer 3)) 3 notRequired)
  , -- `unused` is evaluated before the leaf is looked at.
    ("pointer: the named redeemer, a scan fact", pointer (rejected (unusedRedeemer 3)) 3 redeemerPresent)
  , ("pointer: the named redeemer, an absent-redeemer fact", pointer (rejected (unusedRedeemer 3)) 3 redeemerAbsent)
  , ("pointer: a fact past the last constructor", pointer (rejected (unusedRedeemer 3)) 3 (Constr 9 []))
  , -- Pointer, another leaf.
    ("pointer: an accepted leaf, the purpose consumes it", pointer accepted 3 sourcePresent)
  , ("pointer: an accepted leaf, the purpose has no source", pointer accepted 3 sourceAbsent)
  , ("pointer: an accepted leaf, an index out of range", pointer accepted 3 outOfRange)
  , ("pointer: an accepted leaf, NotRequired", pointer accepted 3 notRequired)
  , ("pointer: an accepted leaf, a scan fact", pointer accepted 3 redeemerPresent)
  , ("pointer: an accepted leaf, an absent-redeemer fact", pointer accepted 3 redeemerAbsent)
  , ("pointer: an accepted leaf, a fact past the last constructor", pointer accepted 3 (Constr 9 []))
  , ("pointer: an unused redeemer at a negative index", pointer (rejected (unusedRedeemer (-1))) 3 repeated)
  , ("pointer: a witness script undecodable", pointer (rejected (undecodable 0)) 3 repeated)
  , ("pointer: an output script undecodable", pointer (rejected (undecodable 1)) 3 repeated)
  , ("pointer: an undecodable item of kind 2", pointer (rejected (undecodable 2)) 3 repeated)
  , -- Canonical, the same leaf convicts ("an unused redeemer later than the walked one").
    ("pointer: a forced subject with no source key", pointer (Constr 0 [I 1, I 1, I 1, B (bytes 32 0x19), B "", some (unusedRedeemer 5)]) 3 repeated)
  , ("pointer: an unused redeemer earlier than the walked one", pointer (rejected (unusedRedeemer 2)) 3 repeated)
  , ("pointer: another unused redeemer, the purpose consumes it", pointer (rejected (unusedRedeemer 2)) 3 sourcePresent)
  , ("pointer: an unused witness before the audit", pointer (rejected (unusedWitness 9)) 3 repeated)
  , ("pointer: ScriptSourceMissing before the audit", pointer (rejected (sourceMissing 3 3)) 3 repeated)
  , ("pointer: a fee fault before the audit", pointer (rejected feeBelowMinimum) 3 native)
  , ("pointer: NetworkIdMismatch, the network mismatches", final (boundV1 True (rejected networkIdMismatch)) none (Constr 1 [I 3, coord 0 0]) repeated)
  , ("pointer: NetworkIdMismatch, the network matches", pointer (rejected networkIdMismatch) 3 repeated)
  , ("pointer: a negative index", pointer accepted (-1) repeated)
  , ("pointer: a subject of another version", pointer (Constr 0 [I 2, I 0, I 0, B (bytes 32 0x19), B "", none]) 3 repeated)
  ]

{- | The spent state is read by position. Aiken reads two parts the port does
not, on the observed route.
-}
positional :: [Case]
positional =
  [ -- `observed_fault_v1` builds the position, coordinate included, also
    -- where only its presence is asked.
    finalizeCase
      terminal
      "finalize: an accepted leaf, the observed selection has no coordinate"
      (ShapeOnly "only an accepted leaf's observed fault is asked, whether the source is absent or its redeemer missing; the selection the claim steps wrote is otherwise not read and reaches no output")
      (some (leaf accepted (some (decision (Constr 0 [Constr 0 [boundV1 False accepted, sourceIndex], none]) False)) notRequired))
  , -- `bound.network_order_context` is read for the phase of a reason.
    finalizeCase
      terminal
      "finalize: a bound with no network context"
      (ShapeOnly "the network context changes no verdict of this script (ClaimAdjudicate's header), so it is not read; nothing else of the bound is")
      (some (final (Constr 0 [rejected plutusFailed, B (bytes 300 0x84)]) (noSource (coord 2 0)) (Constr 0 []) notRequired))
  ]

{- | Option and target constructors past those written (O1, O3, O4 in
ClaimAdjudicate's header): the reason option is written by step 01, the
observed option by the observed-decision steps or claim custody, the source
option by the source lookup, the target by claim custody or the unused-redeemer
walk.
-}
constructors :: [Case]
constructors =
  [ finalizeCase terminal "finalize: a reason option under constructor 2, claimed" Accept (some (leaf (withReason (Constr 2 [sourceMissing 2 0])) none sourcePresent))
  , finalizeCase terminal "finalize: a reason option under constructor 2, pointer" Reject (some (pointer (withReason (Constr 2 [unusedRedeemer 3])) 3 sourcePresent))
  , finalizeCase terminal "finalize: an observed option under constructor 2, rejected leaf" Accept (some (leaf (rejected plutusFailed) (Constr 2 [decision (selection (coord 2 0) none) False]) notRequired))
  , finalizeCase terminal "finalize: an observed option under constructor 2, accepted leaf" Reject (some (leaf accepted (Constr 2 [decision (selection (coord 2 0) none) False]) notRequired))
  , finalizeCase terminal "finalize: a source option under constructor 2" Reject (some (leaf accepted (some (decision (selection (coord 2 0) (Constr 2 [])) False)) notRequired))
  , finalizeCase terminal "finalize: a target under constructor 2" Accept (some (final (boundV1 False accepted) none (Constr 2 [I 3, coord 0 0]) repeated))
  ]
  where
    withReason option = Constr 0 [I 1, I 1, I 1, B (bytes 32 0x19), B (bytes 39 0xcd), option]

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "direct_script_derivation claim_terminal"
    [ differentialPort
        ledger
        (title <> ".spend")
        ( cancelCases (\thread -> blueprintOrder roles {threadPolicy = thread}) terminal.threadName (some (snd (head convicting)))
            <> finalizeCases terminal
            <> positional
            <> constructors
            <> capturedCases (title <> ".spend")
        )
    , differentialPort ledger (title <> ".else") (purposeCases (blueprintOrder roles))
    ]
