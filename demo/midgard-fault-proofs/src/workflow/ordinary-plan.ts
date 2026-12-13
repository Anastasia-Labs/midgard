import { setImmediate } from "node:timers/promises";

import { NATIVE_MPF_OWNER_DEFAULT_CAPS } from "@al-ft/midgard-mpf-native";
import type {
  NativeBlockEventInput,
  NativeUtxoEntry,
} from "@al-ft/midgard-validation/native-validator";

import type { DecodedTransactionEntry } from "../transition-trace/reconstruct.transition-trace-reconstruction.js";
import { emptyReplayEventWindow } from "../transition-trace/replay-authority.js";
import type { CommittedL2Event } from "../validation-trace-dispute/replay.js";
import type { OrdinaryVerdictInput } from "./ordinary-verdict.js";

// Stay within a single pending block-replay batch. Larger runs use the
// existing chunked replay and its full classifier.
const MAX_BATCH_BYTES = 64 * 1024 * 1024;
const PAGE_SIZE = 2_048;

type Step = {
  readonly entry: DecodedTransactionEntry;
  readonly spends: readonly Buffer[];
  readonly created: readonly Buffer[];
  readonly postRoot: string;
  readonly holdKey: string | undefined;
};

export type OrdinaryPlan = {
  readonly steps: readonly Step[];
  readonly inputs: readonly NativeBlockEventInput[];
  readonly preState: readonly NativeUtxoEntry[];
  readonly holdKeys: readonly string[];
};

/** Structural admission ran on this opening. Narrow to the domain where
 * replaying the accepted normal transactions exhausts every event. */
export const planOrdinaryReplay = async ({
  evidence,
  context,
  parent,
  takeTransactionFields,
  holds,
}: OrdinaryVerdictInput): Promise<OrdinaryPlan | undefined> => {
  const { reconstruction: current, header } = evidence;
  const n = current.transactions.length;
  const events = context.transitionTraceEvents;
  if (
    !n ||
    n > NATIVE_MPF_OWNER_DEFAULT_CAPS.maxEvents ||
    header.protocolVersion !== 1n ||
    header.expectedNetworkId !== 0n ||
    !events ||
    emptyReplayEventWindow(events)(header) === undefined ||
    current.withdrawals.length ||
    current.deposits.length ||
    current.forcedTransactions.length ||
    current.eventToStepByFingerprint.size !== n
  )
    return undefined;

  const subjects = new Map<string, CommittedL2Event>();
  for (const event of current.sourceEvents) {
    if (event.phase !== "L2Transaction") return undefined;
    subjects.set(event.entry.txId, event);
  }
  if (subjects.size !== n) return undefined;

  const inputs: NativeBlockEventInput[] = [];
  const steps: Step[] = [];
  const holdKeys: string[] = [];
  const external = new Map<string, Buffer>();
  let ops = 0;
  let bytes = 4; // Packed event count.
  let lastYield = performance.now();

  // A clean structural scan established the one-to-one event mapping,
  // adjacent roots, fee increments and header boundaries. Native replay
  // must independently reproduce every step in this execution order.
  for (let i = 0; i < n; i++) {
    if (performance.now() - lastYield >= 8) {
      await setImmediate();
      lastYield = performance.now();
    }
    const index = BigInt(i);
    const step = current.traceByStepIndex.get(index)?.value;
    if (
      !step ||
      step.schema_version !== 1n ||
      step.phase !== "L2Transaction" ||
      !("L2TransactionEventKey" in step.event_key)
    )
      return undefined;
    const event = subjects.get(step.event_key.L2TransactionEventKey.tx_id);
    if (!event) return undefined;
    const { entry } = event;
    const fields = takeTransactionFields(entry);
    if (!fields) return undefined;
    const { spends, created, hasRedeemers } = fields;
    const holdKey = hasRedeemers
      ? evidence.headerHash + "\u0000" + event.fingerprint
      : undefined;
    if (holdKey !== undefined) {
      if (holds.remembers(holdKey)) return undefined;
      holdKeys.push(holdKey);
    }

    // The parent table spans multiple retained roots. Never seed it with
    // a block-local id. Only native replay can supply an earlier creation.
    // A lookup is not membership until the corresponding MPF delete succeeds.
    for (const ref of spends) {
      const key = ref.toString("hex");
      if (!subjects.has(key.slice(6, 70))) external.set(key, ref);
    }
    ops += spends.length + created.length;
    // Flags, tx id, two length-prefixed byte strings.
    bytes +=
      1 +
      32 +
      4 +
      entry.valueBytes.length +
      4 +
      entry.fullTransactionCbor.length;
    if (ops > NATIVE_MPF_OWNER_DEFAULT_CAPS.maxOps || bytes > MAX_BATCH_BYTES)
      return undefined;
    inputs.push({
      sourceKind: "normal",
      expectedTxId: entry.keyBytes,
      expectedL2SourceValue: entry.valueBytes,
      txCbor: entry.fullTransactionCbor,
    });
    steps.push({
      entry,
      spends,
      created,
      postRoot: step.post_utxos_root,
      holdKey,
    });
  }

  const preState: NativeUtxoEntry[] = [];
  const externalKeys = [...external.keys()];
  let resolvedBytes = 4;
  for (let start = 0; start < externalKeys.length; start += PAGE_SIZE) {
    const keys = externalKeys.slice(start, start + PAGE_SIZE);
    const values = await parent.readOutputs(keys);
    for (const [i, key] of keys.entries()) {
      const output = values[i];
      if (!output) return undefined;
      resolvedBytes += 2 + key.length / 2 + 4 + output.length;
      if (resolvedBytes > MAX_BATCH_BYTES) return undefined;
      preState.push([external.get(key)!, output]);
    }
  }
  return { steps, inputs, preState, holdKeys };
};
