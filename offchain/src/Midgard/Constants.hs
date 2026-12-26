module Midgard.Constants (
  hubOracleMintingScript,
  hubOracleScriptHash,
  hubOracleMintingPolicyId,
  hubOracleAssetName,
  lostDefenseReceiptPolicyId,
  shiftDuration,
  registrationDuration,
  blockMaturityDuration,
  maxValidityRangeLength,
  operatorRequiredBond,
  operatorSlashingPenalty,
  refScriptStorage,
) where

import Data.ByteString.Char8 qualified as BS8
import Data.Time.Clock (NominalDiffTime)

import Cardano.Api qualified as C
import Convex.Utils (scriptAddress)
import PlutusCore qualified as PLC
import PlutusCore.Core qualified as PLC
import PlutusLedgerApi.V3 (serialiseUPLC)
import UntypedPlutusCore qualified as UPLC

{- | A dummy script at the moment. The real hub oracle must be parameterized by a nonce UTxO
that is meant to be consumed by the same transaction.
-}
hubOracleMintingScript :: C.PlutusScript C.PlutusScriptV3
hubOracleMintingScript = C.PlutusScriptSerialised $ serialiseUPLC alwaysSucceedsUPLC

-- TODO (chase): Perhaps the storage address should be elsewhere.
refScriptStorage :: C.NetworkId -> C.AddressInEra C.ConwayEra
refScriptStorage netId = scriptAddress netId . C.PlutusScriptSerialised $ serialiseUPLC alwaysFailsUPLC

hubOracleScriptHash :: C.ScriptHash
hubOracleScriptHash = C.hashScript $ C.PlutusScript C.plutusScriptVersion hubOracleMintingScript

hubOracleMintingPolicyId :: C.PolicyId
hubOracleMintingPolicyId = C.PolicyId . C.hashScript $ C.PlutusScript C.plutusScriptVersion hubOracleMintingScript

hubOracleAssetName :: C.AssetName
hubOracleAssetName = C.UnsafeAssetName $ BS8.pack "MIDGARD_HUB_ORACLE"

lostDefenseReceiptPolicyId :: C.PolicyId
lostDefenseReceiptPolicyId = C.PolicyId . C.hashScript . C.PlutusScript C.plutusScriptVersion . C.PlutusScriptSerialised $ serialiseUPLC alwaysFailsUPLC

-- | Mimicking aiken testnet. An hour.
shiftDuration :: NominalDiffTime
shiftDuration = 60 * 60

-- | Mimicking aiken.
operatorRequiredBond :: C.Lovelace
operatorRequiredBond = 0

-- | Mimicking aiken. 30 milliseconds.
registrationDuration :: NominalDiffTime
registrationDuration = 0.030

-- | Mimicking aiken testnet (`block_maturity_duration_v1`). 15 minutes.
blockMaturityDuration :: NominalDiffTime
blockMaturityDuration = 900

-- | Mimicking aiken (`max_validity_range_length`). 8 minutes.
maxValidityRangeLength :: NominalDiffTime
maxValidityRangeLength = 480

operatorSlashingPenalty :: C.Lovelace
operatorSlashingPenalty = 3_000_000

alwaysSucceedsUPLC :: UPLC.Program UPLC.DeBruijn PLC.DefaultUni fun ()
alwaysSucceedsUPLC =
  UPLC.Program () PLC.plcVersion110 $
    UPLC.LamAbs () (UPLC.DeBruijn 0) $
      UPLC.Constant () (PLC.Some (PLC.ValueOf PLC.DefaultUniUnit ()))

alwaysFailsUPLC :: UPLC.Program UPLC.DeBruijn uni fun ()
alwaysFailsUPLC =
  UPLC.Program () PLC.plcVersion110 $
    UPLC.LamAbs () (UPLC.DeBruijn 0) $
      UPLC.Error ()
