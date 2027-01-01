{- | The class stakers of @onchain/aiken/validators/script-decode-v1.ak@
(@stake@ with @links_hold@): one withdraw-only script per class of decoder
controls, each built from its class's predicate and step.

A staker's redeemer is @ScriptDecodeStakeRedeemerV1 { run, links, staging,
segments }@, read by position. The staker finds the run the redeemer names,
re-binds the staged bytes to its script hash, and checks every segment: its
machine is of the class, hashes to its link's @from@, and steps to the
machine its link's @to@ hashes. Every other purpose fails.

What the staker leaves to the coordinator (@script_decode_v1.spend@, @Walk@,
"Midgard.Validators.ScriptDecode" 'pwalk' and 'pchainEnd'): that the run is
the spent run (the coordinator requires each staker redeemer's @run@ to be
exactly the spent output reference, @plinksOf@), and that the links chain
from the spent run's machine to the successor's, one position each
(@pfollow@). A staker's withdrawal is read by no other script: the fault
proofs read only the records the coordinator mints (@record_at_v1@).

C4 (@docs/cross-validator-facts.md@): in a Walk every machine a staker steps
is the initial machine or a class step's output, every frame it pops was
pushed by a class step, its base is a committed root and its script bytes are
the bound run's. Such machines carry only hashes the decoder computed, counts
within its limits and frontiers built by its own appends, so the checks Aiken
repeats on them never fail, and the port leaves them out
("Midgard.Lib.ScriptDecode.Summary", ".Sink", ".TermStep").
-}
module Midgard.Lib.ScriptDecode.Stake (
  Step,
  pstake,
) where

import Midgard.Lib.Context (pfindInput, pinlineDatum, poutput, pscriptContext)
import Midgard.Lib.Data (pat, pats, pcaseInt, pcaseList, pcheck, pconstr, pconstrFields, pguard, pisEmpty, pnonEmpty, (#&&))
import Midgard.Lib.ScriptDecode.Exec (Env, penv)
import Midgard.Lib.ScriptDecode.Machine (
  linkFrom,
  linkTo,
  machineControl,
  pmachineHash,
  pscriptHash,
  pstagedBytes,
  runByteLength,
  runFlatLength,
  runFlatStart,
  runLanguage,
  runScriptHash,
  segmentBase,
  segmentFuel,
  segmentMachine,
  segmentReveals,
  stakeLinks,
  stakeRun,
  stakeSegments,
  stakeStaging,
 )
import Plutarch.Prelude hiding ((#&&), (#||))

-- | A class step: the machine, the revealed frames, their base root and the fuel.
type Step s = Env s -> Term s PData -> Term s (PBuiltinList PData) -> Term s PByteString -> Term s PInteger -> Term s PData

{- | The staker of one class: its predicate on a control's index and its
step. The script takes the script context only.
-}
pstake :: (forall s. Term s PInteger -> Term s PBool) -> (forall s. Step s) -> Term s (PData :--> PUnit)
pstake inClass step = plam $ \ctx ->
  pscriptContext ctx $ \tx redeemer purpose _ ->
    -- `withdraw` is purpose 2; `else` fails.
    pcaseInt purpose [perror, perror, pwithdraw inClass step tx redeemer]

pwithdraw :: (Term s PInteger -> Term s PBool) -> Step s -> Term s (PBuiltinList PData) -> Term s PData -> Term s PUnit
pwithdraw inClass step tx redeemer =
  pats [0, 1] tx $ \case
    [inputsD, refsD] ->
      pats [stakeRun, stakeLinks, stakeStaging, stakeSegments] (pconstrFields redeemer) $ \case
        [runD, linksD, stagingD, segmentsD] ->
          -- The run is found by its id and index; its datum is read by
          -- position (Bind and Walk wrote it).
          poutput (pfindInput # runD # (pasList # inputsD)) $ \_ _ datum _ ->
            pats [runScriptHash, runLanguage, runFlatStart, runFlatLength, runByteLength] (pconstrFields (pinlineDatum datum)) $ \case
              [hashD, languageD, flatStartD, flatLengthD, byteLengthD] ->
                plet (pstagedBytes # (pasList # refsD) # (pasList # stagingD)) $ \bytes ->
                  pguard (pscriptHash (pasInt # languageD) bytes #== pasByteStr # hashD) $
                    penv bytes (pasInt # flatStartD) (pasInt # flatLengthD) (pasInt # byteLengthD) $ \env ->
                      pcheck (plinksHold inClass step env # (pasList # segmentsD) # (pasList # linksD))
              _ -> perror
        _ -> perror
    _ -> perror

{- | @links_hold@: one link per segment, in order, and none left over; each
segment's machine of the class, hashing to its link's @from@, and stepping to
the machine its link's @to@ hashes.
-}
plinksHold :: (Term s PInteger -> Term s PBool) -> Step s -> Env s -> Term s (PBuiltinList PData :--> PBuiltinList PData :--> PBool)
plinksHold inClass step env = pfix $ \self -> plam $ \segments links ->
  pcaseList segments (pisEmpty links) $ \segment rest ->
    pnonEmpty links $ \link more ->
      pats [segmentMachine, segmentReveals, segmentBase, segmentFuel] (pconstrFields segment) $ \case
        [machine, reveals, base, fuel] ->
          pats [linkFrom, linkTo] (pconstrFields link) $ \case
            [from, to] ->
              pconstr (pat machineControl (pconstrFields machine)) (\idx _ -> inClass idx)
                #&& pasByteStr # from #== pmachineHash machine
                #&& pasByteStr # to #== pmachineHash (step env machine (pasList # reveals) (pasByteStr # base) (pasInt # fuel))
                #&& self # rest # more
            _ -> perror
        _ -> perror
