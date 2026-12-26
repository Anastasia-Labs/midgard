/** The profile fields compiled into Plutarch and their exact rendering. */
export const timingConstants = {
  block_maturity_ms: "blockMaturityDurationV1",
  dispute_side_clock_ms: "disputeSideClockMilliseconds",
  dispute_max_validity_range_ms: "disputeMaxValidityRangeMilliseconds",
  dispute_resolution_allowance_ms: "disputeResolutionAllowanceMilliseconds",
  operator_shift_ms: "shiftDuration",
  registration_ms: "registrationDuration",
  event_wait_ms: "eventWaitDuration",
  user_events_negligence_timeout_ms: "userEventsNegligenceTimeout",
  new_shift_inactivity_grace_period_ms: "newShiftInactivityGracePeriod",
  max_validity_range_ms: "maxValidityRangeLength",
  max_event_validity_range_ms: "maxEventValidityRangeLength",
  da_small_response_window_ms: "smallResponseWindowMsV1",
  da_full_response_window_ms: "fullResponseWindowMsV1",
  da_challenge_window_ms: "daChallengeWindowMsV1",
  da_slash_grace_ms: "da_slash_grace_ms_v1",
  da_bond_withdraw_delay_ms: "daBondWithdrawDelayMs",
};
// The pooled DA committee bond. The availability ParametersV1 carries
// these amounts on-chain; off-chain consumers must match the selected profile.
export const daBondConstants = {
  da_bond_lovelace: "da_bond_lovelace_v1",
  da_slash_penalty_lovelace: "da_slash_penalty_lovelace_v1",
  da_bond_min_top_up_lovelace: "da_bond_min_top_up_lovelace_v1",
  da_bond_pool_floor_lovelace: "da_bond_pool_floor_lovelace_v1",
  challenge_record_lovelace: "challenge_record_lovelace_v1",
};
export const economicsConstants = {
  requiredBondLovelace: "requiredBond",
  slashingPenaltyLovelace: "slashingPenalty",
  inactivitySlashingPenaltyLovelace: "inactivitySlashingPenalty",
  fraudProverRewardLovelace: "fraudProverReward",
  proverCollateralFloorLovelace: "prover_collateral_floor",
};
export const limitConstants = {
  max_bisection_rounds: "maxBisectionRounds",
  max_inactivity_strikes: "maxInactivityStrikes",
  coins_per_utxo_byte: "coinsPerUtxoByte",
  max_dispute_move_fee_lovelace: "maxDisputeMoveFeeLovelace",
  fraud_proof_output_lovelace: "fraudProofOutputLovelace",
};
// The stage-0 operator allow-list: null (every key admitted) or the
// verification key hashes the deployment admits, fixed for its life.
// Fault provers and DA challengers are permissionless.
export const allowListConstants = {
  operators: "operatorAllowList",
};

// The protocol treasury is a native script in the cardano-cli
// JSON form. The generator renders its CBOR, and Midgard.Env derives the
// script hash, blake2b_224(0x00 || CBOR), at compile time: the hash is never
// passed.
const cborHead = (major, length) => {
  if (!Number.isSafeInteger(length) || length < 0)
    throw new Error(`Native script value ${length} is not a natural number`);
  const head = (bytes) => [
    (major << 5) | { 1: 24, 2: 25, 4: 26, 8: 27 }[bytes],
    ...Array.from({ length: bytes }, (_, index) =>
      Number((BigInt(length) >> BigInt(8 * (bytes - 1 - index))) & 0xffn),
    ),
  ];
  if (length < 24) return [(major << 5) | length];
  if (length < 0x100) return head(1);
  if (length < 0x10000) return head(2);
  if (length < 0x100000000) return head(4);
  return head(8);
};
const nativeScriptTags = {
  sig: 0,
  all: 1,
  any: 2,
  atLeast: 3,
  after: 4,
  before: 5,
};
const encodeNativeScriptBytes = (script) => {
  const tag = nativeScriptTags[script?.type];
  if (tag === undefined)
    throw new Error(`Unknown native script type ${script?.type}`);
  const list = (scripts) => {
    if (!Array.isArray(scripts))
      throw new Error(`Native script ${script.type} needs a scripts list`);
    return [
      ...cborHead(4, scripts.length),
      ...scripts.flatMap(encodeNativeScriptBytes),
    ];
  };
  switch (script.type) {
    case "sig": {
      if (!/^[0-9a-f]{56}$/u.test(script.keyHash ?? ""))
        throw new Error("Native script sig needs a 28-byte keyHash");
      return [
        ...cborHead(4, 2),
        tag,
        ...cborHead(2, 28),
        ...Buffer.from(script.keyHash, "hex"),
      ];
    }
    case "all":
    case "any":
      return [...cborHead(4, 2), tag, ...list(script.scripts)];
    case "atLeast":
      return [
        ...cborHead(4, 3),
        tag,
        ...cborHead(0, script.required),
        ...list(script.scripts),
      ];
    default:
      return [...cborHead(4, 2), tag, ...cborHead(0, script.slot)];
  }
};
/** The canonical (definite-length) CBOR of a cardano-cli JSON native script. */
export const encodeNativeScript = (script) =>
  Buffer.from(encodeNativeScriptBytes(script)).toString("hex");

const PLUTARCH_PROFILE_BINDINGS = [
  ["mainnet", "mainnetConfig"],
  ["preprod-public", "preprodPublicConfig"],
  ["preprod-rehearsal", "preprodRehearsalConfig"],
  ["preprod-testing", "preprodTestingConfig"],
  ["preprod-emulator-testing", "preprodEmulatorTestingConfig"],
  ["preprod-emulator-curated", "preprodEmulatorCuratedConfig"],
  ["local-devnet-testing", "localDevnetTestingConfig"],
  ["local-devnet-dispute-testing", "localDevnetDisputeTestingConfig"],
];

const renderAllowList = (keys) => {
  if (keys === null) return "Nothing";
  if (keys.length === 1) return `Just [fromHex "${keys[0]}"]`;
  return (
    `Just\n` +
    keys
      .map(
        (entry, index) =>
          `        ${index === 0 ? "[" : ","} fromHex "${entry}"`,
      )
      .join("\n") +
    `\n        ]`
  );
};

/** Render one `ProfileConfig` Haskell binding for `Midgard.Env.Profiles`. */
export const renderProfileConfig = (bindingName, profile) => {
  const lines = [
    `${bindingName} :: ProfileConfig`,
    `${bindingName} =`,
    `  ProfileConfig`,
    `    { maxValidityRangeLength = ${profile.timing.max_validity_range_ms}`,
    `    , daBondWithdrawDelayMs = ${profile.timing.da_bond_withdraw_delay_ms}`,
    `    , blockMaturityDurationV1 = ${profile.timing.block_maturity_ms}`,
    `    , disputeSideClockMilliseconds = ${profile.timing.dispute_side_clock_ms}`,
    `    , disputeMaxValidityRangeMilliseconds = ${profile.timing.dispute_max_validity_range_ms}`,
    `    , disputeResolutionAllowanceMilliseconds = ${profile.timing.dispute_resolution_allowance_ms}`,
    `    , shiftDuration = ${profile.timing.operator_shift_ms}`,
    `    , userEventsNegligenceTimeout = ${profile.timing.user_events_negligence_timeout_ms}`,
    `    , newShiftInactivityGracePeriod = ${profile.timing.new_shift_inactivity_grace_period_ms}`,
    `    , fraudProverReward = ${profile.economics.fraudProverRewardLovelace}`,
    `    , registrationDuration = ${profile.timing.registration_ms}`,
    `    , maxBisectionRounds = ${profile.limits.max_bisection_rounds}`,
    `    , maxInactivityStrikes = ${profile.limits.max_inactivity_strikes}`,
    `    , maxDisputeMoveFeeLovelace = ${profile.limits.max_dispute_move_fee_lovelace}`,
    `    , fraudProofOutputLovelace = ${profile.limits.fraud_proof_output_lovelace}`,
    `    , requiredBond = ${profile.economics.requiredBondLovelace}`,
    `    , slashingPenalty = ${profile.economics.slashingPenaltyLovelace}`,
    `    , inactivitySlashingPenalty = ${profile.economics.inactivitySlashingPenaltyLovelace}`,
    `    , smallResponseWindowMsV1 = ${profile.timing.da_small_response_window_ms}`,
    `    , fullResponseWindowMsV1 = ${profile.timing.da_full_response_window_ms}`,
    `    , daChallengeWindowMsV1 = ${profile.timing.da_challenge_window_ms}`,
    `    , coinsPerUtxoByte = ${profile.limits.coins_per_utxo_byte}`,
    `    , eventWaitDuration = ${profile.timing.event_wait_ms}`,
    `    , maxEventValidityRangeLength = ${profile.timing.max_event_validity_range_ms}`,
    `    , operatorAllowList = ${renderAllowList(profile.allow_lists.operators)}`,
    `    , protocolTreasuryNativeScriptCbor = fromHex "${encodeNativeScript(profile.protocol_treasury_native_script)}"`,
    `    , expectedNetworkId = ${profile.network === "Mainnet" ? 1 : 0}`,
    `    }`,
  ];
  return lines.join("\n");
};

/** Render `onchain/plutarch/src/Midgard/Env/Profiles.hs` from all YAML profiles. */
export const renderPlutarchProfiles = (profiles) => {
  const blocks = PLUTARCH_PROFILE_BINDINGS.map(([name, binding]) => {
    const profile = profiles[name];
    if (!profile) {
      throw new Error(
        `Missing deployment profile ${name} for Midgard.Env.Profiles`,
      );
    }
    return renderProfileConfig(binding, profile);
  });
  return [
    `-- Generated by demo/scripts/deployment-profiles.mjs from config/deployments/*.yaml.`,
    `-- Do not edit by hand; run \`pnpm --dir demo run deployment:generate <profile>\` to regenerate.`,
    `module Midgard.Env.Profiles (`,
    `  ProfileConfig (..),`,
    `  defaultProfileConfig,`,
    `  mainnetConfig,`,
    `  preprodPublicConfig,`,
    `  preprodRehearsalConfig,`,
    `  preprodTestingConfig,`,
    `  testnetConfig,`,
    `  preprodEmulatorTestingConfig,`,
    `  preprodEmulatorCuratedConfig,`,
    `  localDevnetTestingConfig,`,
    `  localDevnetDisputeTestingConfig,`,
    `  profileConfigs,`,
    `) where`,
    ``,
    `import Data.ByteString (ByteString)`,
    `import Data.ByteString qualified as BS`,
    `import Data.Char (digitToInt)`,
    ``,
    `data ProfileConfig = ProfileConfig`,
    `  { maxValidityRangeLength :: Integer`,
    `  , daBondWithdrawDelayMs :: Integer`,
    `  , blockMaturityDurationV1 :: Integer`,
    `  , disputeSideClockMilliseconds :: Integer`,
    `  , disputeMaxValidityRangeMilliseconds :: Integer`,
    `  , disputeResolutionAllowanceMilliseconds :: Integer`,
    `  , shiftDuration :: Integer`,
    `  , userEventsNegligenceTimeout :: Integer`,
    `  , newShiftInactivityGracePeriod :: Integer`,
    `  , fraudProverReward :: Integer`,
    `  , registrationDuration :: Integer`,
    `  , maxBisectionRounds :: Integer`,
    `  , maxInactivityStrikes :: Integer`,
    `  , maxDisputeMoveFeeLovelace :: Integer`,
    `  , fraudProofOutputLovelace :: Integer`,
    `  , requiredBond :: Integer`,
    `  , slashingPenalty :: Integer`,
    `  , inactivitySlashingPenalty :: Integer`,
    `  , smallResponseWindowMsV1 :: Integer`,
    `  , fullResponseWindowMsV1 :: Integer`,
    `  , daChallengeWindowMsV1 :: Integer`,
    `  , coinsPerUtxoByte :: Integer`,
    `  , eventWaitDuration :: Integer`,
    `  , maxEventValidityRangeLength :: Integer`,
    `  , operatorAllowList :: Maybe [ByteString]`,
    `  , protocolTreasuryNativeScriptCbor :: ByteString`,
    `  , expectedNetworkId :: Integer`,
    `  }`,
    ``,
    blocks.join("\n\n"),
    ``,
    `defaultProfileConfig :: ProfileConfig`,
    `defaultProfileConfig = mainnetConfig`,
    ``,
    `testnetConfig :: ProfileConfig`,
    `testnetConfig = preprodTestingConfig`,
    ``,
    `profileConfigs :: [(String, ProfileConfig)]`,
    `profileConfigs =`,
    `  [ ("default", defaultProfileConfig)`,
    `  , ("mainnet", mainnetConfig)`,
    `  , ("preprod-public", preprodPublicConfig)`,
    `  , ("preprod-rehearsal", preprodRehearsalConfig)`,
    `  , ("preprod-testing", preprodTestingConfig)`,
    `  , ("testnet", testnetConfig)`,
    `  , ("preprod-emulator-testing", preprodEmulatorTestingConfig)`,
    `  , ("preprod-emulator-curated", preprodEmulatorCuratedConfig)`,
    `  , ("local-devnet-testing", localDevnetTestingConfig)`,
    `  , ("local-devnet-dispute-testing", localDevnetDisputeTestingConfig)`,
    `  ]`,
    ``,
    `fromHex :: String -> ByteString`,
    `fromHex (a : b : rest) = BS.cons (fromIntegral (digitToInt a * 16 + digitToInt b)) (fromHex rest)`,
    `fromHex _ = BS.empty`,
    ``,
  ].join("\n");
};

export const VERIFIER_PIN_TITLES = {
  plutarch_phas_validator_hash: "phas.membership.withdraw",
  plutarch_pexcludes_validator_hash: "pexcludes.exclusion.withdraw",
  mpf_chunked_verify_validator_hash: "mpf_chunked_verify.verify.withdraw",
};

const REQUIRED_PIN_KEYS = [
  "plutarch_phas_validator_hash",
  "plutarch_pexcludes_validator_hash",
  "mpf_chunked_verify_validator_hash",
  "user_events_witness_script_prefix",
];

/** Parse and validate `config/deployments/plutarch-pins.json`. */
export const readPlutarchPins = (pinsText) => {
  const parsed = JSON.parse(pinsText);
  if (parsed === null || typeof parsed !== "object" || Array.isArray(parsed)) {
    throw new Error(
      "config/deployments/plutarch-pins.json must be a JSON object",
    );
  }
  const keys = Object.keys(parsed);
  if (
    keys.length !== REQUIRED_PIN_KEYS.length ||
    REQUIRED_PIN_KEYS.some((key) => !Object.hasOwn(parsed, key))
  ) {
    throw new Error(
      `config/deployments/plutarch-pins.json must contain exactly ${REQUIRED_PIN_KEYS.join(", ")}`,
    );
  }
  for (const key of Object.keys(VERIFIER_PIN_TITLES)) {
    if (
      typeof parsed[key] !== "string" ||
      !/^[0-9a-f]{56}$/u.test(parsed[key])
    ) {
      throw new Error(
        `config/deployments/plutarch-pins.json.${key} must be a 28-byte lowercase hex script hash`,
      );
    }
  }
  const prefix = parsed.user_events_witness_script_prefix;
  if (
    typeof prefix !== "string" ||
    prefix.length === 0 ||
    prefix.length % 2 !== 0 ||
    !/^[0-9a-f]+$/u.test(prefix)
  ) {
    throw new Error(
      "config/deployments/plutarch-pins.json.user_events_witness_script_prefix must be non-empty even-length lowercase hex",
    );
  }
  return parsed;
};

/**
 * TypeScript exports for the pure-Plutarch constants pinned in
 * `config/deployments/plutarch-pins.json`, the same in every profile.
 */
export const renderPinExports = (pinsText) => {
  const pins = readPlutarchPins(pinsText);
  const verifierHashes = Object.fromEntries(
    Object.keys(VERIFIER_PIN_TITLES).map((name) => [name, pins[name]]),
  );
  const witnessPrefix = pins.user_events_witness_script_prefix;
  return (
    `/** \`user_events_witness_script_prefix\`, the same in every profile's Plutarch pin set. */\n` +
    `export const USER_EVENT_WITNESS_SCRIPT_PREFIX = ${JSON.stringify(witnessPrefix)};\n\n` +
    `/** The delegated verifier script hashes pinned in \`config/deployments/plutarch-pins.json\`. */\n` +
    `export const VERIFIER_SCRIPT_HASHES = Object.freeze(${JSON.stringify(verifierHashes, null, 2)} as const);\n\n`
  );
};

/** Assert a generated Plutarch blueprint matches every verifier pin in `pinsText`. */
export const verifyBlueprintVerifierPins = (blueprint, pinsText) => {
  const pins = readPlutarchPins(pinsText);
  const byTitle = new Map(
    (blueprint.validators ?? []).map((entry) => [entry.title, entry.hash]),
  );
  for (const [pinKey, title] of Object.entries(VERIFIER_PIN_TITLES)) {
    const actual = byTitle.get(title);
    if (actual !== pins[pinKey]) {
      throw new Error(
        `Blueprint ${title} hash (${String(actual)}) differs from config/deployments/plutarch-pins.json.${pinKey} (${pins[pinKey]}); run \`node scripts/update-plutarch-pins.mjs\``,
      );
    }
  }
};
