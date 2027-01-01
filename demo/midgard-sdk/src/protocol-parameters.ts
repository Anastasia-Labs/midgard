import { MIDGARD_CONSENSUS_PROFILE } from "@al-ft/midgard-core/consensus-profile";
import { SELECTED_DEPLOYMENT_PROFILE } from "@al-ft/midgard-core/deployment-profile";
import {
  type L1SlotConfig,
  parseL1SlotConfig,
} from "@al-ft/midgard-core/l1-slot-config";
import { asDataType } from "@al-ft/midgard-core/lucid-data";
import {
  credentialToAddress,
  Data,
  fromText,
  type LucidEvolution,
  Network,
  toUnit,
  type TxBuilder,
  type UTxO,
} from "@lucid-evolution/lucid";

import {
  type CredentialD,
  CredentialSchema,
  type MidgardValidators,
  PosixTimeDuration,
  PubKeyHashSchema,
  ScriptHashSchema,
} from "./common.js";
import { protocolTreasuryScriptHash } from "./fraud-proof/validation-dispute.dispute-bond-schema.js";

export const SHIFT_DURATION_MS = BigInt(
  SELECTED_DEPLOYMENT_PROFILE.timing.operator_shift_ms,
);
export const REGISTRATION_DURATION_MS = BigInt(
  SELECTED_DEPLOYMENT_PROFILE.timing.registration_ms,
);
export const MATURITY_DURATION_MS = BigInt(
  MIDGARD_CONSENSUS_PROFILE.limits.blockMaturityMs,
);
export const MIN_FEE_UPDATE_DELAY_MS = MATURITY_DURATION_MS + SHIFT_DURATION_MS;
export const USER_EVENTS_NEGLIGENCE_TIMEOUT_MS = BigInt(
  SELECTED_DEPLOYMENT_PROFILE.timing.user_events_negligence_timeout_ms,
);
export const NEW_SHIFT_INACTIVITY_GRACE_PERIOD_MS = BigInt(
  SELECTED_DEPLOYMENT_PROFILE.timing.new_shift_inactivity_grace_period_ms,
);
export const MAX_VALIDITY_RANGE_LENGTH_MS = BigInt(
  SELECTED_DEPLOYMENT_PROFILE.timing.max_validity_range_ms,
);
export const MAX_EVENT_VALIDITY_RANGE_LENGTH_MS = BigInt(
  SELECTED_DEPLOYMENT_PROFILE.timing.max_event_validity_range_ms,
);
export const MAX_INACTIVITY_STRIKES = BigInt(
  SELECTED_DEPLOYMENT_PROFILE.limits.max_inactivity_strikes,
);
export const EVENT_WAIT_DURATION_MS =
  SELECTED_DEPLOYMENT_PROFILE.timing.event_wait_ms;

export type ProtocolParameters = {
  event_wait_duration: number;
  maturity_duration: PosixTimeDuration;
  slashing_penalty: bigint;
  fraud_prover_reward: bigint;
  required_bond: bigint;
  inactivity_slashing_penalty: bigint;
};

export const getProtocolParameters = (network: Network): ProtocolParameters => {
  if (network !== SELECTED_DEPLOYMENT_PROFILE.network) {
    throw new Error("Network must match the compiled deployment profile");
  }
  const economics = SELECTED_DEPLOYMENT_PROFILE.economics;
  return {
    event_wait_duration: EVENT_WAIT_DURATION_MS,
    maturity_duration: MATURITY_DURATION_MS,
    slashing_penalty: BigInt(economics.slashingPenaltyLovelace),
    fraud_prover_reward: BigInt(economics.fraudProverRewardLovelace),
    required_bond: BigInt(economics.requiredBondLovelace),
    inactivity_slashing_penalty: BigInt(
      economics.inactivitySlashingPenaltyLovelace,
    ),
  };
};

export type ProtocolFees = Readonly<{ minFeeA: bigint; minFeeB: bigint }>;

export const ScheduledFeeUpdateSchema = Data.Object({
  min_fee_a: Data.Integer(),
  min_fee_b: Data.Integer(),
  activates_at: Data.Integer(),
});
export type ScheduledFeeUpdate = Data.Static<typeof ScheduledFeeUpdateSchema>;
export const ScheduledFeeUpdate = asDataType<ScheduledFeeUpdate>(
  ScheduledFeeUpdateSchema,
);

export const MultisigConfigSchema = Data.Object({
  owners: Data.Array(PubKeyHashSchema),
  threshold: Data.Integer(),
});
export type MultisigConfig = Data.Static<typeof MultisigConfigSchema>;
export const MultisigConfig = asDataType<MultisigConfig>(MultisigConfigSchema);

export const ProtocolParamsUpdaterRedeemerSchema = Data.Enum([
  Data.Literal("UpdateParameters"),
  Data.Literal("FullUpgrade"),
]);
export type ProtocolParamsUpdaterRedeemer = Data.Static<
  typeof ProtocolParamsUpdaterRedeemerSchema
>;
export const ProtocolParamsUpdaterRedeemer =
  asDataType<ProtocolParamsUpdaterRedeemer>(
    ProtocolParamsUpdaterRedeemerSchema,
  );

export const MidgardProtocolParamsSchema = Data.Object({
  updater_script_hash: ScriptHashSchema,
  updater_data: Data.Any(),
  min_fee_a: Data.Integer(),
  min_fee_b: Data.Integer(),
  pending_fee_update: Data.Nullable(ScheduledFeeUpdateSchema),
  l1_slot_config: Data.Object({
    zero_time: Data.Integer(),
    zero_slot: Data.Integer(),
    slot_length: Data.Integer(),
  }),
  protocol_treasury_credential: CredentialSchema,
  operator_allow_list: Data.Nullable(Data.Array(PubKeyHashSchema)),
});
export type MidgardProtocolParams = Data.Static<
  typeof MidgardProtocolParamsSchema
>;
export const MidgardProtocolParams = asDataType<MidgardProtocolParams>(
  MidgardProtocolParamsSchema,
);

export const protocolParamsUnit = (policyId: string) =>
  toUnit(policyId, fromText("MIDGARD_PROTOCOL_PARAMS"));

export const protocolParamsFromUtxo = (utxo: UTxO, policyId: string) => {
  if (utxo.assets[protocolParamsUnit(policyId)] !== 1n || !utxo.datum)
    throw new Error("Missing protocol params NFT or inline datum");
  return decodeProtocolParams(utxo.datum);
};
export const decodeProtocolParams = (datum: string) => {
  const {
    min_fee_a,
    min_fee_b,
    l1_slot_config: cfg,
    protocol_treasury_credential: protocolTreasuryCredential,
    operator_allow_list: operatorAllowList,
  } = Data.from(datum, MidgardProtocolParams);
  return {
    minFeeA: min_fee_a,
    minFeeB: min_fee_b,
    protocolTreasuryCredential,
    operatorAllowList,
    l1SlotConfig: parseL1SlotConfig({
      zeroTime: Number(cfg.zero_time),
      zeroSlot: Number(cfg.zero_slot),
      slotLength: Number(cfg.slot_length),
    }),
  };
};

export type ProtocolParams = ReturnType<typeof decodeProtocolParams>;

// Replay and fee estimation depend only on these three fields.
export type ProtocolFeesAndSlotConfig = Pick<
  ProtocolParams,
  "minFeeA" | "minFeeB" | "l1SlotConfig"
>;

export const readProtocolParams = async (
  lucid: Pick<LucidEvolution, "utxoByUnit">,
  policyId: string,
) => {
  const utxo = await lucid.utxoByUnit(protocolParamsUnit(policyId));
  return { utxo, ...protocolParamsFromUtxo(utxo, policyId) };
};

export const readProtocolSlotConfig = async (
  lucid: Pick<LucidEvolution, "utxoByUnit">,
  policyId: string,
) => {
  const { utxo, l1SlotConfig } = await readProtocolParams(lucid, policyId);
  return { utxo, l1SlotConfig };
};

export const protocolTreasuryAddressFromCredential = (
  network: Network,
  credential: CredentialD,
): string =>
  credentialToAddress(
    network,
    "ScriptCredential" in credential
      ? { type: "Script", hash: credential.ScriptCredential[0] }
      : { type: "Key", hash: credential.PublicKeyCredential[0] },
  );

export type InitialProtocolParams = ProtocolFees & {
  l1SlotConfig: L1SlotConfig;
  owners: readonly string[];
  threshold: bigint;
  protocolTreasuryCredential?: CredentialD;
  operatorAllowList?: readonly string[] | null;
};

const parseSortedUniqueKeyHashes = (
  keys: readonly string[],
  label: string,
): string[] => {
  const sorted = [...keys].map((key) => key.toLowerCase()).sort();
  if (
    sorted.some(
      (key, i) => !/^[0-9a-f]{56}$/u.test(key) || sorted[i - 1] === key,
    )
  )
    throw new Error(`Invalid ${label}: expected unique 28-byte hex key hashes`);
  return sorted;
};

export const appendProtocolParamsInitialization = (
  tx: TxBuilder,
  contracts: Pick<
    MidgardValidators,
    "protocolParams" | "protocolParamsUpdater"
  >,
  {
    owners,
    threshold,
    minFeeA,
    minFeeB,
    l1SlotConfig: initialSlotConfig,
    protocolTreasuryCredential,
    operatorAllowList = SELECTED_DEPLOYMENT_PROFILE.allow_lists.operators,
  }: InitialProtocolParams,
) => {
  const l1SlotConfig = parseL1SlotConfig(initialSlotConfig);
  const keys = parseSortedUniqueKeyHashes(owners, "protocol params owners");
  if (threshold < 1n || threshold > BigInt(keys.length))
    throw new Error("Invalid protocol params multisig quorum");
  const normalizedAllowList =
    operatorAllowList === null
      ? null
      : parseSortedUniqueKeyHashes(
          operatorAllowList,
          "protocol params operatorAllowList",
        );
  const assets = {
    [protocolParamsUnit(contracts.protocolParams.policyId)]: 1n,
  };
  const datum = Data.to(
    {
      updater_script_hash: contracts.protocolParamsUpdater.withdrawalScriptHash,
      updater_data: Data.castTo({ owners: keys, threshold }, MultisigConfig),
      min_fee_a: minFeeA,
      min_fee_b: minFeeB,
      pending_fee_update: null,
      l1_slot_config: {
        zero_time: BigInt(l1SlotConfig.zeroTime),
        zero_slot: BigInt(l1SlotConfig.zeroSlot),
        slot_length: BigInt(l1SlotConfig.slotLength),
      },
      protocol_treasury_credential: protocolTreasuryCredential ?? {
        ScriptCredential: [
          protocolTreasuryScriptHash(
            SELECTED_DEPLOYMENT_PROFILE.protocol_treasury_native_script,
          ),
        ],
      },
      operator_allow_list: normalizedAllowList,
    },
    MidgardProtocolParams,
  );
  return tx
    .mintAssets(assets, Data.void())
    .pay.ToContract(
      contracts.protocolParams.spendingScriptAddress,
      { kind: "inline", value: datum },
      assets,
    );
};

export const appendProtocolParamsUpdate = (
  tx: TxBuilder,
  contracts: Pick<
    MidgardValidators,
    "protocolParams" | "protocolParamsUpdater"
  >,
  utxo: UTxO,
  rewardAddress: string,
  changes: Partial<MidgardProtocolParams>,
  signers: readonly string[],
) => {
  if (!utxo.datum) throw new Error("Missing protocol params inline datum");
  const current = Data.from(utxo.datum, MidgardProtocolParams);
  let builder = tx
    .collectFrom([utxo], Data.void())
    .attach.SpendingValidator(contracts.protocolParams.spendingScript)
    .withdraw(
      rewardAddress,
      0n,
      Data.to("UpdateParameters", ProtocolParamsUpdaterRedeemer),
    )
    .attach.WithdrawalValidator(
      contracts.protocolParamsUpdater.withdrawalScript,
    )
    .pay.ToContract(
      utxo.address,
      {
        kind: "inline",
        value: Data.to({ ...current, ...changes }, MidgardProtocolParams),
      },
      utxo.assets,
    );
  for (const signer of signers) builder = builder.addSignerKey(signer);
  return builder;
};
