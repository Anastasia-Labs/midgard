import { MIDGARD_PROTOCOL_VERSION } from "@al-ft/midgard-core";
import {
  DEPLOYMENT_MANIFEST_ECONOMICS_BY_PROFILE,
  deploymentFamilyStepNames,
} from "@al-ft/midgard-core/deployment-manifest-identity";
import {
  type L1SlotConfig,
  NAMED_NETWORK_L1_SLOT_CONFIGS,
} from "@al-ft/midgard-core/l1-slot-config";
import {
  EMPTY_HEADER_TRANSITION_COMMITMENTS,
  EMPTY_MERKLE_TREE_ROOT,
  GENESIS_HEADER_HASH,
  Header,
  OutputReference,
} from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";

import { encodeData } from "../../../src/transition-trace/reconstruct.transition-trace-reconstruction.js";

export const SETUP_OUTPUT_INDEX = {
  stateQueueRoot: 3n,
  activeOperatorsRoot: 4n,
  retiredOperatorsRoot: 5n,
  registeredOperatorsRoot: 6n,
} as const;

export const SCHEDULER_APPOINTMENT_OUTPUT_INDEX = {
  scheduler: 0n,
} as const;

export const h32 = (byte: string): string => byte.repeat(32);

/** The deployment entries of a family's later steps, named by core's members:
 * a complete deployment records every step. */
export const laterStepEntries = (
  family: Parameters<typeof deploymentFamilyStepNames>[0],
  steps: readonly { readonly spendingScriptHash: string }[],
) => {
  const names = deploymentFamilyStepNames(family);
  if (names.length !== steps.length)
    throw new Error(`${family} fixture has ${steps.length.toString()} steps`);
  return Object.fromEntries(
    names
      .slice(1)
      .map((name, index) => [
        name,
        { scriptHash: steps[index + 1]!.spendingScriptHash },
      ]),
  );
};

/** Every step's deployment entry, the first included, from a family's chain. */
export const familyStepEntries = <
  Family extends Parameters<typeof deploymentFamilyStepNames>[0],
>(
  family: Family,
  chains: Readonly<
    Record<
      Family,
      { readonly steps: readonly { readonly spendingScriptHash: string }[] }
    >
  >,
) => {
  const { steps } = chains[family];
  return {
    [deploymentFamilyStepNames(family)[0]!]: {
      scriptHash: steps[0]!.spendingScriptHash,
    },
    ...laterStepEntries(family, steps),
  };
};

export const deploymentManifest = (
  contracts: Record<string, unknown>,
  referenceScriptAuthPolicy: Record<string, unknown> = {},
) => ({
  referenceScriptAuthPolicy,
  economics: DEPLOYMENT_MANIFEST_ECONOMICS_BY_PROFILE["bounded-acceptance-v1"],
  // The mapping the emulator families' validation-trace contexts are built
  // with (the fixtures' synthetic network is Preprod).
  l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
  contracts,
});

/**
 * The slot whose last millisecond is `blockTime` under the slot mapping the
 * deployment's commit yield was built with, as the commit requires of
 * `block_slot`. Refuses a `blockTime` that is not a slot's last millisecond
 * under that mapping.
 */
export const commitSlotForBlockTime = (
  l1SlotConfig: L1SlotConfig,
  blockTime: bigint,
): bigint => {
  const slotLength = BigInt(l1SlotConfig.slotLength);
  const elapsed = blockTime + 1n - BigInt(l1SlotConfig.zeroTime);
  if (elapsed <= 0n || elapsed % slotLength !== 0n)
    throw new Error(
      `block time ${blockTime.toString()} is not the last millisecond of a slot`,
    );
  return BigInt(l1SlotConfig.zeroSlot) + elapsed / slotLength - 1n;
};

/**
 * The slot mapping of the fault-proofs emulator deployments: their synthetic
 * network is Preprod, and each emulator starts on a whole second
 * (`alignEmulatorToWholeSecond`) so its slot boundaries fall on Preprod's.
 */
export const EMULATOR_DEPLOYMENT_L1_SLOT_CONFIG: L1SlotConfig =
  NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod;

/**
 * The block_slot a fixture header ending at `endTime` commits with on a chain
 * whose slot mapping is `l1SlotConfig` (block_time = endTime). A fixture whose
 * `endTime` is not a slot's last millisecond never commits and keeps
 * `uncommittedSlot`.
 */
export const fixtureBlockSlotUnder = (
  l1SlotConfig: L1SlotConfig,
  endTime: bigint,
  uncommittedSlot: bigint,
): bigint => {
  const elapsed = endTime + 1n - BigInt(l1SlotConfig.zeroTime);
  return elapsed > 0n && elapsed % BigInt(l1SlotConfig.slotLength) === 0n
    ? commitSlotForBlockTime(l1SlotConfig, endTime)
    : uncommittedSlot;
};

/** `fixtureBlockSlotUnder` on an emulator deployment. */
export const fixtureBlockSlot = (
  endTime: bigint,
  uncommittedSlot = 0n,
): bigint =>
  fixtureBlockSlotUnder(
    EMULATOR_DEPLOYMENT_L1_SLOT_CONFIG,
    endTime,
    uncommittedSlot,
  );

/**
 * `header` as committed at `blockTime` (default endTime): its block_slot is the
 * slot whose last millisecond is that block_time under the deployment's mapping.
 */
export const withCommitSlot = (
  l1SlotConfig: L1SlotConfig,
  header: Header,
  blockTime: bigint = header.endTime,
): Header => ({
  ...header,
  blockSlot: commitSlotForBlockTime(l1SlotConfig, blockTime),
});

export const makeHeader = (
  operatorVkey: string,
  now: number,
  transactionsRoot = EMPTY_MERKLE_TREE_ROOT,
  l2TransactionCount = 0n,
  withdrawalsRoot = EMPTY_MERKLE_TREE_ROOT,
  withdrawalCount = 0n,
): Header => {
  const totalEventCount = l2TransactionCount + withdrawalCount;
  const hasEvents = totalEventCount > 0n;
  const eventCommitmentRoot = hasEvents
    ? transactionsRoot
    : EMPTY_MERKLE_TREE_ROOT;
  return {
    prevUtxosRoot: EMPTY_MERKLE_TREE_ROOT,
    utxosRoot: EMPTY_MERKLE_TREE_ROOT,
    withdrawalsRoot,
    ...EMPTY_HEADER_TRANSITION_COMMITMENTS,
    l2TransactionCount,
    withdrawalCount,
    totalEventCount,
    transitionStepCount: totalEventCount,
    // The header pins the validation-trace pair to the empty root and zero.
    validationTraceCount: 0n,
    transactionsRoot,
    transitionTraceRoot: eventCommitmentRoot,
    eventToStepRoot: eventCommitmentRoot,
    validationTracesRoot: EMPTY_MERKLE_TREE_ROOT,
    depositsRoot: EMPTY_MERKLE_TREE_ROOT,
    startTime: BigInt(now),
    endTime: BigInt(now + 1_000),
    blockSlot: fixtureBlockSlot(BigInt(now + 1_000)),
    expectedNetworkId: 0n,
    minFeeA: 0n,
    minFeeB: 0n,
    totalFees: 0n,
    prevHeaderHash: GENESIS_HEADER_HASH,
    operatorVkey,
    protocolVersion: BigInt(MIDGARD_PROTOCOL_VERSION),
  };
};

/**
 * The event root a placeholder event stands under in fixture headers that are
 * committed but whose own events no test reads.
 */
export const PLACEHOLDER_EVENT_ROOT = h32("d5");

const withPlaceholderEvent = (
  header: Header,
  kind: "deposit" | "withdrawal",
): Header => {
  if (header.totalEventCount !== 0n)
    throw new Error("a placeholder event goes on a header with no events");
  return {
    ...header,
    ...(kind === "deposit"
      ? { depositsRoot: PLACEHOLDER_EVENT_ROOT, depositCount: 1n }
      : { withdrawalsRoot: PLACEHOLDER_EVENT_ROOT, withdrawalCount: 1n }),
    transitionTraceRoot: PLACEHOLDER_EVENT_ROOT,
    eventToStepRoot: PLACEHOLDER_EVENT_ROOT,
    totalEventCount: 1n,
    transitionStepCount: 1n,
  };
};

/**
 * `header` carrying one placeholder deposit, so a fixture block that has no
 * events of its own can be committed (a committed block carries at least one
 * event). Refuses a header that already carries events.
 */
export const withPlaceholderDeposit = (header: Header): Header =>
  withPlaceholderEvent(header, "deposit");

/** As `withPlaceholderDeposit`, with the placeholder event a withdrawal. */
export const withPlaceholderWithdrawal = (header: Header): Header =>
  withPlaceholderEvent(header, "withdrawal");

export const transitionTraceOutRef = (byte: string): OutputReference => ({
  transactionId: h32(byte),
  outputIndex: 0n,
});

export const transitionTraceDaEntry = <
  K,
  VSchema extends Parameters<typeof Data.Nullable>[0],
>({
  key,
  keySchema,
  value,
  valueSchema,
}: {
  readonly key: K;
  readonly keySchema: Parameters<typeof Data.Nullable>[0];
  readonly value: Data.Static<VSchema>;
  readonly valueSchema: VSchema;
}): [string, string] => [
  encodeData(key, keySchema).toString("hex"),
  encodeData(value, valueSchema).toString("hex"),
];
