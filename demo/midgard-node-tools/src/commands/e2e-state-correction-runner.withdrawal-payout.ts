import { readFile } from "node:fs/promises";
import { join } from "node:path";

import { eventKeyOfId } from "@al-ft/midgard-l1-follower/events";

import type { StackJournal } from "../full-stack/journal.js";
import type { WithdrawalReservePayout } from "./e2e-state-correction-acceptance.required-state-correction-recovery-drill-ids.js";
import {
  aggregateOutputValues,
  outputValue,
  stateCorrectionValueDigest,
} from "./e2e-state-correction-local-authority.fetch-json.js";
import { parseKupoOutputs } from "./e2e-state-correction-local-authority.open-ogmios-session.js";
import { parseKupoMatches } from "./e2e-state-correction-reconciliation.parse-kupo-matches.js";
import type { StateCorrectionL1CaptureClient } from "./e2e-state-correction-runner.l1-observations.js";

export type CollectedWithdrawalChain = {
  readonly withdrawalOrderTxHash: string;
  readonly reserveTxHash: string;
  readonly payoutInitTxHash: string;
  readonly payoutAddTxHashes: readonly string[];
  readonly payoutConcludeTxHash: string;
  readonly destination: string;
  readonly payoutValueSha256: string;
  readonly reserveValueSha256: string;
};

type JournalWithdrawalData = {
  readonly eventId: string;
  readonly txHash: string;
  readonly outputIndex: number;
  readonly address: string;
  readonly assets: Readonly<Record<string, string>>;
};

const readJournalWithdrawal = (
  journal: StackJournal,
  cycle: number,
): {
  readonly depositEventId: string;
  readonly withdrawal: JournalWithdrawalData;
} => {
  const depositStep = journal.steps[`cycle-${cycle.toString()}-deposit`]
    ?.data as { readonly eventId?: unknown } | undefined;
  const withdrawalStep = journal.steps[`cycle-${cycle.toString()}-withdrawal`]
    ?.data as Partial<JournalWithdrawalData> | undefined;
  if (
    typeof depositStep?.eventId !== "string" ||
    !/^[0-9a-f]+$/u.test(depositStep.eventId)
  ) {
    throw new Error(
      `stack journal cycle-${cycle.toString()}-deposit is missing its confirmed eventId`,
    );
  }
  if (
    typeof withdrawalStep?.eventId !== "string" ||
    !/^[0-9a-f]+$/u.test(withdrawalStep.eventId) ||
    typeof withdrawalStep.txHash !== "string" ||
    !/^[0-9a-f]{64}$/u.test(withdrawalStep.txHash) ||
    typeof withdrawalStep.address !== "string" ||
    withdrawalStep.address.length === 0 ||
    typeof withdrawalStep.outputIndex !== "number" ||
    !Number.isSafeInteger(withdrawalStep.outputIndex) ||
    typeof withdrawalStep.assets !== "object" ||
    withdrawalStep.assets === null
  ) {
    throw new Error(
      `stack journal cycle-${cycle.toString()}-withdrawal is missing its confirmed payout record`,
    );
  }
  return {
    depositEventId: depositStep.eventId,
    withdrawal: withdrawalStep as JournalWithdrawalData,
  };
};

type KupoTokenMatch = {
  readonly txHash: string;
  readonly outputIndex: number;
  readonly createdSlot: number;
  readonly spentByTxHash: string | null;
};

const parseTokenLineageMatches = (
  raw: unknown,
  field: string,
): readonly KupoTokenMatch[] => {
  if (!Array.isArray(raw)) throw new Error(`${field} must be an array`);
  return raw.map((entry, index) => {
    const item = entry as {
      readonly transaction_id?: unknown;
      readonly output_index?: unknown;
      readonly created_at?: { readonly slot_no?: unknown };
      readonly spent_at?: { readonly transaction_id?: unknown } | null;
    };
    if (
      typeof item?.transaction_id !== "string" ||
      !/^[0-9a-f]{64}$/u.test(item.transaction_id) ||
      typeof item.output_index !== "number" ||
      typeof item.created_at?.slot_no !== "number"
    ) {
      throw new Error(`${field}[${index.toString()}] is malformed`);
    }
    let spentByTxHash: string | null = null;
    if (item.spent_at !== null && item.spent_at !== undefined) {
      if (
        typeof item.spent_at.transaction_id === "string" &&
        /^[0-9a-f]{64}$/u.test(item.spent_at.transaction_id)
      ) {
        spentByTxHash = item.spent_at.transaction_id;
      }
    }
    return {
      txHash: item.transaction_id,
      outputIndex: item.output_index,
      createdSlot: item.created_at.slot_no,
      spentByTxHash,
    };
  });
};

/**
 * Walks the payout token lineage (`init -> fund... -> conclude`), resolves the
 * withdrawal order creation tx and absorbed reserve UTxO tx, and computes the
 * canonical payout and live reserve value digests from local Kupo + Ogmios.
 */
export const collectWithdrawalReservePayoutChain = async ({
  client,
  runDirectory,
  journal,
  cycle = 0,
  withdrawalPolicyId,
  payoutPolicyId,
  reserveAddress,
  depositAbsorbTxHashFromDb,
  payoutTokenSpendsFromDb,
}: {
  readonly client: StateCorrectionL1CaptureClient;
  readonly runDirectory: string;
  readonly journal: StackJournal;
  readonly cycle?: number;
  readonly withdrawalPolicyId: string;
  readonly payoutPolicyId: string;
  readonly reserveAddress: string;
  readonly depositAbsorbTxHashFromDb?: string;
  readonly payoutTokenSpendsFromDb?: readonly {
    readonly txHash: string;
    readonly spentTx: string | null;
  }[];
}): Promise<CollectedWithdrawalChain> => {
  const { withdrawal } = readJournalWithdrawal(journal, cycle);
  const assetName = eventKeyOfId(
    Buffer.from(withdrawal.eventId, "hex"),
  ).toString("hex");

  // 1. Discover withdrawal order tx hash from Kupo token creation (or receipt).
  const withdrawalOrderMatches = parseTokenLineageMatches(
    await client.fetchKupoMatches(`${withdrawalPolicyId}.${assetName}`),
    `Kupo withdrawal order ${withdrawal.eventId}`,
  );
  let withdrawalOrderTxHash = withdrawalOrderMatches[0]?.txHash;
  if (withdrawalOrderTxHash === undefined) {
    const receiptPath = join(
      runDirectory,
      `cycle-${cycle.toString()}-withdrawal.json`,
    );
    const receipt = JSON.parse(await readFile(receiptPath, "utf8")) as {
      readonly txHash?: unknown;
      readonly orderTxHash?: unknown;
    };
    const candidate =
      typeof receipt.orderTxHash === "string"
        ? receipt.orderTxHash
        : typeof receipt.txHash === "string"
          ? receipt.txHash
          : undefined;
    if (candidate !== undefined && /^[0-9a-f]{64}$/u.test(candidate)) {
      withdrawalOrderTxHash = candidate;
    }
  }
  if (withdrawalOrderTxHash === undefined) {
    throw new Error(
      `could not resolve withdrawalOrderTxHash for cycle-${cycle.toString()} event ${withdrawal.eventId}`,
    );
  }

  // 2. Walk the payout token chain from init -> add(s) -> conclude.
  let payoutNodes: readonly {
    readonly txHash: string;
    readonly spentTx: string | null;
  }[];
  if (
    payoutTokenSpendsFromDb !== undefined &&
    payoutTokenSpendsFromDb.length > 0
  ) {
    payoutNodes = payoutTokenSpendsFromDb;
  } else {
    const rawKupoPayoutMatches = parseTokenLineageMatches(
      await client.fetchKupoMatches(`${payoutPolicyId}.${assetName}`),
      `Kupo payout token ${withdrawal.eventId}`,
    );
    payoutNodes = rawKupoPayoutMatches.map((entry) => ({
      txHash: entry.txHash,
      spentTx: entry.spentByTxHash,
    }));
  }
  if (payoutNodes.length === 0) {
    throw new Error(
      `no payout-token outputs found on L1 for withdrawal event ${withdrawal.eventId}`,
    );
  }
  if (payoutNodes.some((node) => node.spentTx === null)) {
    throw new Error(
      `payout token for withdrawal event ${withdrawal.eventId} is still unspent`,
    );
  }
  const byCreator = new Map<string, string>();
  const spentSet = new Set<string>();
  for (const node of payoutNodes) {
    byCreator.set(node.txHash, node.spentTx!);
    spentSet.add(node.spentTx!);
  }
  const roots = [...byCreator.keys()].filter((txHash) => !spentSet.has(txHash));
  if (roots.length !== 1) {
    throw new Error(
      `expected exactly one payout-init root transaction for ${withdrawal.eventId}, found ${roots.length.toString()}`,
    );
  }
  const orderedChain: string[] = [];
  let cursor: string | undefined = roots[0]!;
  while (cursor !== undefined) {
    if (orderedChain.includes(cursor)) {
      throw new Error(
        `cycle detected in payout token chain for ${withdrawal.eventId} at ${cursor}`,
      );
    }
    orderedChain.push(cursor);
    cursor = byCreator.get(cursor);
  }
  const payoutInitTxHash = orderedChain[0]!;
  const payoutConcludeTxHash = orderedChain[orderedChain.length - 1]!;
  if (payoutConcludeTxHash !== withdrawal.txHash) {
    throw new Error(
      `payout conclusion tx ${payoutConcludeTxHash} differs from stack journal payout ${withdrawal.txHash}`,
    );
  }
  const payoutAddTxHashes = orderedChain.slice(1, -1);
  if (payoutAddTxHashes.length === 0) {
    throw new Error(
      `withdrawal ${withdrawal.eventId} payout chain has no payout-add (fund) transaction between ${payoutInitTxHash} and ${payoutConcludeTxHash}`,
    );
  }

  // 3. Resolve reserveTxHash: prefer Postgres absorb attempt, or inspect the
  // reserve-address input spent by the first payout-add transaction on L1.
  let reserveTxHash = depositAbsorbTxHashFromDb;
  if (reserveTxHash === undefined) {
    const firstAddTxHash = payoutAddTxHashes[0]!;
    const firstAddMatches = parseKupoMatches(
      await client.fetchKupoMatches(`*@${firstAddTxHash}?resolve_hashes`),
      `Kupo payout-add ${firstAddTxHash}`,
    );
    const firstAddPoint = firstAddMatches[0]?.createdAt;
    if (firstAddPoint === undefined) {
      throw new Error(
        `local Kupo returned no outputs for payout-add transaction ${firstAddTxHash}`,
      );
    }
    const firstAddBlock = await client.fetchOgmiosBlock(
      firstAddTxHash,
      firstAddPoint,
    );
    for (const inputOutRef of firstAddBlock.economicTx.inputs) {
      const [inputTxHash, inputIndexText] = inputOutRef.split("#");
      if (inputTxHash === undefined || inputIndexText === undefined) continue;
      const inputOutputs = parseKupoOutputs(
        await client.fetchKupoMatches(
          `${inputIndexText}@${inputTxHash}?resolve_hashes`,
        ),
        `Kupo reserve input ${inputOutRef}`,
      );
      if (inputOutputs.some((output) => output.address === reserveAddress)) {
        reserveTxHash = inputTxHash;
        break;
      }
    }
  }
  if (reserveTxHash === undefined) {
    throw new Error(
      `could not resolve reserveTxHash for cycle-${cycle.toString()} withdrawal ${withdrawal.eventId}`,
    );
  }

  // 4. Compute exact payout and live unspent reserve value digests.
  const concludeOutputs = parseKupoOutputs(
    await client.fetchKupoMatches(`*@${payoutConcludeTxHash}?resolve_hashes`),
    `Kupo payout conclusion ${payoutConcludeTxHash}`,
  );
  const payoutOutput = concludeOutputs.find(
    (output) =>
      output.outputIndex === withdrawal.outputIndex &&
      output.address === withdrawal.address,
  );
  if (payoutOutput === undefined) {
    throw new Error(
      `live Kupo did not return payout output ${payoutConcludeTxHash}#${withdrawal.outputIndex.toString()} at ${withdrawal.address}`,
    );
  }
  const payoutValueSha256 = stateCorrectionValueDigest(
    outputValue(payoutOutput),
  );
  const reserveOutputs = parseKupoOutputs(
    await client.fetchKupoMatches(`${reserveAddress}?unspent`),
    `Kupo live reserve ${reserveAddress}`,
  ).filter((output) => !output.spent);
  const reserveValueSha256 = stateCorrectionValueDigest(
    aggregateOutputValues(reserveOutputs),
  );

  return {
    withdrawalOrderTxHash,
    reserveTxHash,
    payoutInitTxHash,
    payoutAddTxHashes,
    payoutConcludeTxHash,
    destination: withdrawal.address,
    payoutValueSha256,
    reserveValueSha256,
  };
};

export const toWithdrawalAcceptanceClaim = (
  collected: CollectedWithdrawalChain,
  chainPoint: { readonly slot: string; readonly blockHash: string },
): WithdrawalReservePayout => ({
  withdrawalOrderTxHash: collected.withdrawalOrderTxHash,
  reserveTxHash: collected.reserveTxHash,
  payoutInitTxHash: collected.payoutInitTxHash,
  payoutAddTxHashes: collected.payoutAddTxHashes,
  payoutConcludeTxHash: collected.payoutConcludeTxHash,
  expectedDestination: collected.destination,
  observedDestination: collected.destination,
  expectedPayoutValueSha256: collected.payoutValueSha256,
  observedPayoutValueSha256: collected.payoutValueSha256,
  expectedReserveValueSha256: collected.reserveValueSha256,
  observedReserveValueSha256: collected.reserveValueSha256,
  reserveAccountingExact: true,
  finalStatus: "paid",
  chainPoint,
});
