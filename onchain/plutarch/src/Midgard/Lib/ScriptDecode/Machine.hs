{- | The parts of @onchain/aiken/lib/midgard/script-decode-v1.ak@ and
@validators/script-decode-v1.ak@ that the coordinator (@script_decode_v1@)
and the six class stakers share: the layouts of the run datum, the machine,
the staker's redeemer, its links and segments, read by position; the run
token's name; the binding of staged bytes to a script hash; and the hash that
links machine states.

Every layout is a record of the Aiken source, field positions counted from 0.
Nothing here checks a shape: the writer of each record is the one that fixes
it (the coordinator's @Bind@ and @Walk@ for the run datum, the stakers'
stepper for a machine whose hash a link carries).
-}
module Midgard.Lib.ScriptDecode.Machine (
  -- * Languages
  languagePlutusV3,
  languageMidgardV1,

  -- * The run datum, @ScriptDecodeRunV1@
  runScriptHash,
  runLanguage,
  runFlatStart,
  runFlatLength,
  runByteLength,
  runMachine,

  -- * The machine, @Machine@
  machineCursor,
  machineVersion,
  machineBinders,
  machineConstrCaseDepth,
  machineOpenTerm,
  machineStackRoot,
  machineControl,

  -- * Control constructor indices, @Control@
  controlNat,
  controlMagnitude,
  controlTerm,
  controlReturn,
  controlConsBit,
  controlConstrFold,
  controlCaseFold,
  controlTypes,
  controlValue,
  controlValueReturn,
  controlListBit,
  controlAssetOuterBit,
  controlAssetInnerBit,
  controlFiller,
  controlBytes,
  controlConstFold,
  controlData,
  controlFinal,
  controlDone,
  controlRefused,

  -- * The staker's redeemer, @ScriptDecodeStakeRedeemerV1@
  stakeRun,
  stakeLinks,
  stakeStaging,
  stakeSegments,

  -- * A link, @ScriptDecodeLinkV1@
  linkPosition,
  linkFrom,
  linkTo,

  -- * A segment, @ScriptDecodeSegmentV1@
  segmentMachine,
  segmentReveals,
  segmentBase,
  segmentFuel,

  -- * Stack roots
  stackDomain,
  emptyStackRoot,

  -- * Names and hashes
  pconsByte,
  prunTokenName,
  pscriptHash,
  pstagedBytes,
  pmachineHash,
) where

import Data.ByteString (ByteString)
import Midgard.Lib.Context (pindexFrom0, pinlineDatum, pinput, poutput)
import Midgard.Lib.Data (pcaseList, pconsByte, pconstrFields, pnonEmpty)
import Plutarch.Builtin.Crypto (pblake2b_224, pblake2b_256)
import Plutarch.Prelude
import PlutusTx.Builtins qualified as Builtins

languagePlutusV3, languageMidgardV1 :: Integer
languagePlutusV3 = 3
languageMidgardV1 = 128

runScriptHash, runLanguage, runFlatStart, runFlatLength, runByteLength, runMachine :: Integer
runScriptHash = 0
runLanguage = 1
runFlatStart = 2
runFlatLength = 3
runByteLength = 4
runMachine = 5

machineCursor, machineVersion, machineBinders, machineConstrCaseDepth, machineOpenTerm, machineStackRoot, machineControl :: Integer
machineCursor = 0
machineVersion = 1
machineBinders = 2
machineConstrCaseDepth = 3
machineOpenTerm = 4
machineStackRoot = 5
machineControl = 6

controlNat, controlMagnitude, controlTerm, controlReturn, controlConsBit, controlConstrFold, controlCaseFold :: Integer
controlNat = 0
controlMagnitude = 1
controlTerm = 2
controlReturn = 3
controlConsBit = 4
controlConstrFold = 5
controlCaseFold = 6

controlTypes, controlValue, controlValueReturn, controlListBit, controlAssetOuterBit, controlAssetInnerBit :: Integer
controlTypes = 7
controlValue = 8
controlValueReturn = 9
controlListBit = 10
controlAssetOuterBit = 11
controlAssetInnerBit = 12

controlFiller, controlBytes, controlConstFold, controlData, controlFinal, controlDone, controlRefused :: Integer
controlFiller = 13
controlBytes = 14
controlConstFold = 15
controlData = 16
controlFinal = 17
controlDone = 18
controlRefused = 19

stakeRun, stakeLinks, stakeStaging, stakeSegments :: Integer
stakeRun = 0
stakeLinks = 1
stakeStaging = 2
stakeSegments = 3

linkPosition, linkFrom, linkTo :: Integer
linkPosition = 0
linkFrom = 1
linkTo = 2

segmentMachine, segmentReveals, segmentBase, segmentFuel :: Integer
segmentMachine = 0
segmentReveals = 1
segmentBase = 2
segmentFuel = 3

-- | @stack_domain@.
stackDomain :: ByteString
stackDomain = "MidgardScriptDecodeStackV1"

-- | @empty_stack_root()@: the root of an empty frame stack.
emptyStackRoot :: ByteString
emptyStackRoot = Builtins.fromBuiltin (Builtins.blake2b_256 (Builtins.toBuiltin stackDomain))

-- | @run_token_name@: @"R" ++ script_hash@.
prunTokenName :: Term s PByteString -> Term s PByteString
prunTokenName scriptHash = pconsByte # 0x52 # scriptHash

-- | @script_hash_v1@: @blake2b_224(language ++ script_bytes)@, Cardano's script hash.
pscriptHash :: Term s PInteger -> Term s PByteString -> Term s PByteString
pscriptHash language scriptBytes = pblake2b_224 # (pconsByte # language # scriptBytes)

{- | @staged_bytes_v1@: the bytes staged in the reference inputs at the given
indices, concatenated in the order of the indices. Each input's inline datum
gives its first field, a byte string; the datum's constructor and its other
fields are not looked at (the bytes are bound by their hash). A negative
index, one past the end, or a datum that is not inline fails.
-}
pstagedBytes :: Term s (PBuiltinList PData :--> PBuiltinList PData :--> PByteString)
pstagedBytes = phoistAcyclic $ plam $ \referenceInputs staging ->
  ( pfix $ \self -> plam $ \remaining ->
      pcaseList remaining (pconstant "") $ \index rest ->
        pinput (pindexFrom0 (pasInt # index) referenceInputs) $ \_ staged ->
          poutput staged $ \_ _ datum _ ->
            pnonEmpty (pconstrFields (pinlineDatum datum)) $ \bytes _ ->
              (pasByteStr # bytes) <> (self # rest)
  )
    # staging

-- | @machine_hash_v1@: @blake2b_256@ of the machine's serialised @Data@.
pmachineHash :: Term s PData -> Term s PByteString
pmachineHash machine = pblake2b_256 # (pserialiseData # machine)
