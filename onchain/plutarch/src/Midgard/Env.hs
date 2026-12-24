{- | Deployment-profile environment for compiling Midgard Plutarch validators.

Profile constants come from "Midgard.Env.Profiles" (generated from
@config/deployments/*.yaml@). The four pure-Plutarch script pins
(@userEventsWitnessScriptPrefix@, @phasValidatorHash@, @pexcludesValidatorHash@,
@mpfChunkedVerifyValidatorHash@) are derived once from compiling Plutarch's own
leaf validators.
-}
module Midgard.Env (
  Env (..),
  defaultProfile,
  mainnet,
  preprodTesting,
  testnet,
  profileByName,
  allProfileNames,
  protocolTreasuryScriptHash,
  compiled,
  scriptHashOfBytes,
  scriptHashBytes,
  witnessScriptPrefix,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.Text qualified as Text
import Midgard.Env.Profiles (
  ProfileConfig (..),
  defaultProfileConfig,
  mainnetConfig,
  preprodTestingConfig,
  profileConfigs,
  testnetConfig,
 )
import Midgard.Validators.Mpf.ChunkedVerify (mpfChunkedVerify)
import Midgard.Validators.Mpf.Pexcludes (pexcludesExclusion)
import Midgard.Validators.Mpf.Phas (phasMembership)
import Midgard.Validators.UserEvents.Witness (witnessPublish)
import Plutarch.Evaluate (applyArguments)
import Plutarch.Internal.Term (Config (NoTracing), compile)
import Plutarch.Prelude (Term)
import Plutarch.Script (Script, serialiseScript)
import PlutusLedgerApi.V3 (Data (B))
import PlutusTx.Builtins qualified as Builtins

data Env = Env
  { maxValidityRangeLength :: Integer
  -- ^ @max_validity_range_length@, in milliseconds
  , daBondWithdrawDelayMs :: Integer
  -- ^ @da_bond_withdraw_delay_ms_v1@
  , blockMaturityDurationV1 :: Integer
  -- ^ @block_maturity_duration_v1@, in milliseconds
  , disputeSideClockMilliseconds :: Integer
  -- ^ @dispute_side_clock_milliseconds@, in milliseconds
  , disputeMaxValidityRangeMilliseconds :: Integer
  -- ^ @dispute_max_validity_range_milliseconds@, in milliseconds
  , disputeResolutionAllowanceMilliseconds :: Integer
  -- ^ @dispute_resolution_allowance_milliseconds@, in milliseconds
  , shiftDuration :: Integer
  -- ^ @shift_duration@, in milliseconds
  , userEventsNegligenceTimeout :: Integer
  -- ^ @user_events_negligence_timeout@, in milliseconds
  , newShiftInactivityGracePeriod :: Integer
  -- ^ @new_shift_inactivity_grace_period@, in milliseconds
  , fraudProverReward :: Integer
  -- ^ @fraud_prover_reward@, in lovelace
  , registrationDuration :: Integer
  -- ^ @registration_duration@, in milliseconds
  , maxBisectionRounds :: Integer
  -- ^ @max_bisection_rounds@
  , maxInactivityStrikes :: Integer
  -- ^ @max_inactivity_strikes@
  , maxDisputeMoveFeeLovelace :: Integer
  -- ^ @max_dispute_move_fee_lovelace@, in lovelace
  , fraudProofOutputLovelace :: Integer
  -- ^ @fraud_proof_output_lovelace@, in lovelace
  , requiredBond :: Integer
  -- ^ @required_bond@, in lovelace
  , slashingPenalty :: Integer
  -- ^ @slashing_penalty@, in lovelace
  , inactivitySlashingPenalty :: Integer
  -- ^ @inactivity_slashing_penalty@, in lovelace
  , smallResponseWindowMsV1 :: Integer
  -- ^ @small_response_window_ms_v1@
  , fullResponseWindowMsV1 :: Integer
  -- ^ @full_response_window_ms_v1@
  , daChallengeWindowMsV1 :: Integer
  -- ^ @da_challenge_window_ms_v1@
  , coinsPerUtxoByte :: Integer
  -- ^ @coins_per_utxo_byte@, in lovelace
  , eventWaitDuration :: Integer
  -- ^ @event_wait_duration@, in milliseconds
  , maxTokensAllowedInDeposits :: Integer
  -- ^ @max_tokens_allowed_in_deposits@
  , maxEventValidityRangeLength :: Integer
  -- ^ @max_event_validity_range_length@, in milliseconds
  , plutusVersion :: Integer
  -- ^ @plutus_version@: the language tag in a script hash's preimage
  , userEventsWitnessScriptPrefix :: ByteString
  -- ^ @user_events_witness_script_prefix@: Plutarch witness script bytes before its nonce parameter.
  , phasValidatorHash :: ByteString
  -- ^ @plutarch_phas_validator_hash@: Plutarch @phas.membership@ script hash.
  , pexcludesValidatorHash :: ByteString
  -- ^ @plutarch_pexcludes_validator_hash@: Plutarch @pexcludes.exclusion@ script hash.
  , mpfChunkedVerifyValidatorHash :: ByteString
  -- ^ @mpf_chunked_verify_validator_hash@: Plutarch @mpf_chunked_verify.verify@ script hash.
  , operatorAllowList :: Maybe [ByteString]
  -- ^ @operator_allow_list@: the key hashes that may register, or no limit
  , protocolTreasuryNativeScriptCbor :: ByteString
  -- ^ @protocol_treasury_native_script_cbor@
  , expectedNetworkId :: Integer
  -- ^ Expected Cardano network id pinned for this profile (1 = mainnet, 0 = testnet/preprod/devnet)
  }

compiled :: (forall s. Term s a) -> Script
compiled term =
  case compile NoTracing term of
    Right s -> s
    Left err -> error $ "a ported script does not compile: " <> Text.unpack err

-- | Plutus V3 script hash of CBOR-wrapped flat bytes: @blake2b_224(0x03 || bytes)@.
scriptHashOfBytes :: ByteString -> ByteString
scriptHashOfBytes bytes =
  Builtins.fromBuiltin (Builtins.blake2b_224 (Builtins.toBuiltin (BS.cons 3 bytes)))

-- | Plutus V3 script hash of a compiled 'Script'.
scriptHashBytes :: Script -> ByteString
scriptHashBytes = scriptHashOfBytes . SBS.fromShort . serialiseScript

{- | Derives @user_events_witness_script_prefix@ from a compiled witness script
by applying two distinct 32-byte nonces and asserting that the resulting
CBOR-wrapped flat program has the exact layout @prefix <> nonce <> "\x00\x01"@
expected by @apply_prehashed_param@.
-}
witnessScriptPrefix :: Script -> ByteString
witnessScriptPrefix s =
  let sentinel1 = BS.pack [0 .. 31]
      sentinel2 = BS.pack [255, 254 .. 224]
      applied1 = SBS.fromShort (serialiseScript (applyArguments s [B sentinel1]))
      applied2 = SBS.fromShort (serialiseScript (applyArguments s [B sentinel2]))
      suffix = BS.pack [0x00, 0x01]
      prefix = BS.take (BS.length applied1 - 34) applied1
   in if BS.length applied1 > 34
        && applied1 == prefix <> sentinel1 <> suffix
        && applied2 == prefix <> sentinel2 <> suffix
        then prefix
        else error "witnessScriptPrefix: applied witness script does not end with <32-byte nonce> <> 0x0001"

plutarchWitnessScriptPrefix :: ByteString
plutarchWitnessScriptPrefix = witnessScriptPrefix (compiled witnessPublish)

plutarchPhasValidatorHash :: ByteString
plutarchPhasValidatorHash = scriptHashBytes (compiled phasMembership)

plutarchPexcludesValidatorHash :: ByteString
plutarchPexcludesValidatorHash = scriptHashBytes (compiled pexcludesExclusion)

plutarchMpfChunkedVerifyValidatorHash :: ByteString
plutarchMpfChunkedVerifyValidatorHash = scriptHashBytes (compiled mpfChunkedVerify)

fromProfile :: ProfileConfig -> Env
fromProfile p =
  Env
    { maxValidityRangeLength = p.maxValidityRangeLength
    , daBondWithdrawDelayMs = p.daBondWithdrawDelayMs
    , blockMaturityDurationV1 = p.blockMaturityDurationV1
    , disputeSideClockMilliseconds = p.disputeSideClockMilliseconds
    , disputeMaxValidityRangeMilliseconds = p.disputeMaxValidityRangeMilliseconds
    , disputeResolutionAllowanceMilliseconds = p.disputeResolutionAllowanceMilliseconds
    , shiftDuration = p.shiftDuration
    , userEventsNegligenceTimeout = p.userEventsNegligenceTimeout
    , newShiftInactivityGracePeriod = p.newShiftInactivityGracePeriod
    , fraudProverReward = p.fraudProverReward
    , registrationDuration = p.registrationDuration
    , maxBisectionRounds = p.maxBisectionRounds
    , maxInactivityStrikes = p.maxInactivityStrikes
    , maxDisputeMoveFeeLovelace = p.maxDisputeMoveFeeLovelace
    , fraudProofOutputLovelace = p.fraudProofOutputLovelace
    , requiredBond = p.requiredBond
    , slashingPenalty = p.slashingPenalty
    , inactivitySlashingPenalty = p.inactivitySlashingPenalty
    , smallResponseWindowMsV1 = p.smallResponseWindowMsV1
    , fullResponseWindowMsV1 = p.fullResponseWindowMsV1
    , daChallengeWindowMsV1 = p.daChallengeWindowMsV1
    , coinsPerUtxoByte = p.coinsPerUtxoByte
    , eventWaitDuration = p.eventWaitDuration
    , maxTokensAllowedInDeposits = 10
    , maxEventValidityRangeLength = p.maxEventValidityRangeLength
    , plutusVersion = 3
    , userEventsWitnessScriptPrefix = plutarchWitnessScriptPrefix
    , phasValidatorHash = plutarchPhasValidatorHash
    , pexcludesValidatorHash = plutarchPexcludesValidatorHash
    , mpfChunkedVerifyValidatorHash = plutarchMpfChunkedVerifyValidatorHash
    , operatorAllowList = p.operatorAllowList
    , protocolTreasuryNativeScriptCbor = p.protocolTreasuryNativeScriptCbor
    , expectedNetworkId = p.expectedNetworkId
    }

defaultProfile :: Env
defaultProfile = fromProfile defaultProfileConfig

mainnet :: Env
mainnet = fromProfile mainnetConfig

preprodTesting :: Env
preprodTesting = fromProfile preprodTestingConfig

testnet :: Env
testnet = fromProfile testnetConfig

profiles :: [(String, Env)]
profiles = [(name, fromProfile cfg) | (name, cfg) <- profileConfigs]

-- | Look up a deployment profile by its @config/deployments/@ name.
profileByName :: String -> Maybe Env
profileByName name = lookup name profiles

-- | All supported deployment profile names.
allProfileNames :: [String]
allProfileNames = fmap fst profiles

{- | @protocol_treasury_script_hash@: the hash of the treasury's native script,
which is blake2b-224 of its CBOR behind the native-script tag 0.
-}
protocolTreasuryScriptHash :: Env -> ByteString
protocolTreasuryScriptHash env =
  Builtins.fromBuiltin (Builtins.blake2b_224 (Builtins.toBuiltin (BS.cons 0 env.protocolTreasuryNativeScriptCbor)))
