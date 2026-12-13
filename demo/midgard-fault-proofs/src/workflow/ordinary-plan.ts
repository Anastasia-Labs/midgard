import { setImmediate } from "node:timers/promises";

import { encodeMidgardSpendInputItem } from "@al-ft/midgard-core";
import { NATIVE_MPF_OWNER_DEFAULT_CAPS } from "@al-ft/midgard-mpf-native";
import type {
  NativeBlockEventInput,
  NativeUtxoEntry,
} from "@al-ft/midgard-validation/native-validator";

import type { LedgerMutation } from "../ledger-store/ledger.js";
import type { DecodedTransactionEntry } from "../transition-trace/reconstruct.transition-trace-reconstruction.js";
import { emptyReplayEventWindow } from "../transition-trace/replay-authority.js";
import type { CommittedL2Event } from "../validation-trace-dispute/replay.js";
import { openOrdinaryFields } from "./ordinary-checks.js";
import type { OrdinaryVerdictInput } from "./ordinary-verdict.js";

// Stay within a single pending block-replay batch. Larger runs use the
// existing chunked replay and its full classifier.
const MAX_BATCH_BYTES = 64 * 1024 * 1024;
const PAGE_SIZE = 2_048;

type Step = {
  readonly entry: DecodedTransactionEntry;
  readonly fields: ReturnType<typeof openOrdinaryFields>;
  readonly postRoot: string;
  readonly holdKey: string | undefined;
};

export type OrdinaryPlan = {
  readonly steps: readonly Step[];
  readonly inputs: readonly NativeBlockEventInput[];
  readonly preState: readonly NativeUtxoEntry[];
  readonly operations: readonly (readonly LedgerMutation[])[];
  readonly outputs: ReadonlyMap<string, Buffer>;
  readonly spent: ReadonlySet<string>;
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
  const operations: LedgerMutation[][] = [];
  const steps: Step[] = [];
  const holdKeys: string[] = [];
  const spent = new Set<string>();
  const outputs = new Map<string, Buffer>();
  const external: Buffer[] = [];
  let fees = 0n;
  let mutationBytes = 0;
  let root = parent.root;
  let lastYield = performance.now();

  // The trie is not in execution order. The authenticated trace selects
  // each source exactly once. Its unique reverse mapping cannot name two
  // distinct indices. Structural admission already checked all root counts.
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
      step.step_index !== index ||
      step.phase !== "L2Transaction" ||
      !("L2TransactionEventKey" in step.event_key) ||
      step.pre_utxos_root !== root ||
      step.pre_fees_collected !== fees
    )
      return undefined;
    const event = subjects.get(step.event_key.L2TransactionEventKey.tx_id);
    if (!event) return undefined;
    const mapping = current.eventToStepByFingerprint.get(event.fingerprint);
    if (
      mapping?.value.phase !== "L2Transaction" ||
      mapping.value.step_index !== index
    )
      return undefined;
    const { entry } = event;
    const fields = openOrdinaryFields(entry, takeTransactionFields);
    const holdKey = fields.runsPlutus
      ? evidence.headerHash + "\u0000" + event.fingerprint
      : undefined;
    if (holdKey !== undefined) {
      if (holds.remembers(holdKey)) return undefined;
      holdKeys.push(holdKey);
    }
    fees += entry.fee;
    if (step.post_fees_collected !== fees) return undefined;

    // Unique, exact spends plus strict MPF deletes prove membership at the
    // required step. A block-local input must name an earlier, existing
    // output index. A later or missing index cannot be filled by the parent.
    const ops: LedgerMutation[] = [];
    mutationBytes += 4 + 32;
    for (const ref of fields.spends) {
      const key = ref.toString("hex");
      if (spent.has(key)) return undefined;
      spent.add(key);
      if (!outputs.has(key)) {
        // Fixed field 0 was checked above: 82 58 20, tx id, 19, uint16.
        if (subjects.has(key.slice(6, 70))) return undefined;
        external.push(ref);
      }
      ops.push({ type: "delete", outRef: ref });
      mutationBytes += 7 + ref.length;
    }
    for (const [outputIndex, output] of fields.created.entries()) {
      const outRef = encodeMidgardSpendInputItem({
        txId: entry.keyBytes,
        outputIndex,
      });
      const key = outRef.toString("hex");
      if (spent.has(key) || outputs.has(key)) return undefined;
      outputs.set(key, output);
      ops.push({ type: "insert", outRef, output });
      mutationBytes += 7 + outRef.length + output.length;
    }
    if (
      mutationBytes > MAX_BATCH_BYTES ||
      spent.size + outputs.size > NATIVE_MPF_OWNER_DEFAULT_CAPS.maxOps
    )
      return undefined;
    root = step.post_utxos_root;
    operations.push(ops);
    inputs.push({
      sourceKind: "normal",
      expectedTxId: entry.keyBytes,
      expectedL2SourceValue: entry.valueBytes,
      txCbor: entry.fullTransactionCbor,
    });
    steps.push({ fields, postRoot: root, entry, holdKey });
  }
  if (root !== header.utxosRoot || fees !== header.totalFees) return undefined;

  // Read external bytes once. Strict deletes check the exact key at the
  // retained root even though the owner's output table spans multiple roots.
  const preState: NativeUtxoEntry[] = [];
  let resolvedBytes = 0;
  for (let start = 0; start < external.length; start += PAGE_SIZE) {
    const page = external.slice(start, start + PAGE_SIZE);
    const keys = page.map((k) => k.toString("hex"));
    const values = await parent.readOutputs(keys);
    for (const [i, key] of keys.entries()) {
      const output = values[i];
      if (!output) return undefined;
      resolvedBytes += output.length;
      if (resolvedBytes > MAX_BATCH_BYTES) return undefined;
      outputs.set(key, output);
      preState.push([page[i]!, output]);
    }
  }
  return { steps, inputs, preState, operations, outputs, spent, holdKeys };
};
