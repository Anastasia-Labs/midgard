import { setImmediate } from "node:timers/promises";

import { encodeMidgardSpendInputItem } from "@al-ft/midgard-core";
import type { L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import { NATIVE_MPF_OWNER_DEFAULT_CAPS } from "@al-ft/midgard-mpf-native";
import type { Header } from "@al-ft/midgard-sdk/core";
import {
  type NativeBlockEventInput,
  type NativeBlockEventVerdict,
  type NativeBlockStepDelta,
  type NativeUtxoEntry,
  replayBlockNativeAsync,
} from "@al-ft/midgard-validation/native-validator";
import { RejectCodes } from "@al-ft/midgard-validation/types";
import { MIDGARD_COINS_PER_UTXO_BYTE } from "@al-ft/midgard-validation/value-accounting";

import { blockFault } from "../block-replay.faults.js";
import type { CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import type { TakeTransactionFields } from "../evidence/fraud-proof-evidence.js";
import { type LedgerMutation, LedgerValue } from "../ledger-store/ledger.js";
import type { BlockReplayMaterial } from "../replayed-ledger.js";
import type { ReplayFindings } from "../transaction-diagnosis.js";
import type { TransitionTraceL1Event } from "../transition-trace/l1-events.js";
import {
  type DecodedForcedTransactionEntry,
  eventKeyFingerprint,
} from "../transition-trace/reconstruct.transition-trace-reconstruction.js";
import type { CommittedL2Event } from "../validation-trace-dispute/replay.js";
import type { ValidationTraceReplayHolds } from "../validation-trace-dispute/replay-hold.js";
import { openForcedOrder, verifyForcedVerdict } from "./replay-forced-order.js";

export type ReplayInput = {
  readonly evidence: CanonicalBlockEvidence;
  readonly takeTransactionFields: TakeTransactionFields;
  readonly holds: ValidationTraceReplayHolds;
  readonly l1SlotConfig: L1SlotConfig;
  readonly findings: ReplayFindings;
  readonly holdKeys: string[];
  readonly current: () => boolean;
};

const MAX_BATCH_BYTES = 64 * 1024 * 1024;
const PAGE_SIZE = 2_048;

type Fields = NonNullable<ReturnType<TakeTransactionFields>>;
type Step = NativeBlockEventInput &
  Fields & {
    readonly expectedTxId: Buffer;
    readonly fee: bigint;
    readonly forced?: DecodedForcedTransactionEntry;
    readonly postRoot: string;
    readonly holdKey?: string;
  };

/** Resolve the spend and reference keys at one root in first-use order.
 * A page can contain keys for multiple transactions. If their output bytes
 * exceed the wire budget, stop before the first transaction that does not
 * fit. Resolve its keys again at the new root after applying this prefix.
 * Native replay owns existence, including all changes within the batch. */
export const resolveInputs = async (
  ledger: Pick<LedgerValue, "resolve">,
  inputs: readonly Pick<Fields, "spends" | "references">[],
  start: number,
  budget: number,
) => {
  const seen = new Set<string>();
  const preState: NativeUtxoEntry[] = [];
  let bytes = 4;
  let index = start;
  while (index < inputs.length) {
    const page: [string, Buffer][] = [];
    const firstUse: number[] = [];
    while (index < inputs.length && page.length < PAGE_SIZE) {
      const { spends, references } = inputs[index]!;
      if (page.length + spends.length + references.length > PAGE_SIZE) {
        if (!page.length) return { preState, end: index };
        break;
      }
      for (const keys of [spends, references]) {
        for (const ref of keys) {
          const key = ref.toString("hex");
          if (seen.has(key)) continue;
          seen.add(key);
          page.push([key, ref]);
          firstUse.push(index);
        }
      }
      index++;
    }
    const resolved = await ledger.resolve(page);
    let before = preState.length;
    for (const [i, [key, ref]] of page.entries()) {
      if (firstUse[i] !== firstUse[i - 1]) before = preState.length;
      const output = resolved.get(key);
      if (!output) continue;
      bytes += 2 + ref.byteLength + 4 + output.byteLength;
      if (bytes > budget) {
        preState.length = before;
        return { preState, end: firstUse[i]! };
      }
      preState.push([ref, output]);
    }
  }
  return { preState, end: index };
};

const strictReplayParams = (header: Header, l1SlotConfig: L1SlotConfig) => ({
  expectedNetworkId: header.expectedNetworkId,
  minFeeA: header.minFeeA,
  minFeeB: header.minFeeB,
  coinsPerUtxoByte: MIDGARD_COINS_PER_UTXO_BYTE,
  nowCardanoSlotNo: header.blockSlot,
  l1SlotConfig,
  enforceScriptBudget: true,
  skipConsensusCheck: false,
  includeStepDeltas: true,
  includeNetDeltas: false,
  failFastOnNormalReject: false,
});

/** Check the ledger effects returned by the addon against the authenticated
 * fields. Only the returned operations may be applied to the trie. */
const verifiedMutations = (
  txId: Buffer,
  spends: readonly Buffer[],
  created: readonly Buffer[],
  delta: NativeBlockStepDelta,
): LedgerMutation[] | undefined => {
  if (
    delta.deletedOutRefs.length !== spends.length ||
    delta.insertedUtxos.length !== created.length
  )
    return undefined;
  const ops: LedgerMutation[] = [];
  for (const [j, outRef] of delta.deletedOutRefs.entries()) {
    if (!outRef.equals(spends[j]!)) return undefined;
    ops.push({ type: "delete", outRef });
  }
  for (const [outputIndex, [outRef, output]] of delta.insertedUtxos.entries()) {
    if (
      !created[outputIndex]!.equals(output) ||
      !outRef.equals(encodeMidgardSpendInputItem({ txId, outputIndex }))
    )
      return undefined;
    ops.push({ type: "insert", outRef, output });
  }
  return ops;
};

const recordFindings = (
  input: ReplayInput,
  steps: readonly Step[],
  verdicts: readonly NativeBlockEventVerdict[],
) => {
  const { findings } = input;
  const validated = new Set<string>();
  const divergent = new Set<string>();
  const changed = (key: Buffer) => divergent.has(key.toString("hex"));
  // Strict replay omits rejected writes. A later verdict is reusable
  // only if its entire read set is independent of those writes. Neither
  // membership nor validity is inferred here.
  for (const [index, verdict] of verdicts.entries()) {
    const { expectedTxId, spends, references, created, holdKey, forced } =
      steps[index]!;
    if (forced) continue;
    const independent =
      !divergent.size || (!spends.some(changed) && !references.some(changed));
    if (verdict.ok) {
      if (independent) validated.add(expectedTxId.toString("hex"));
      continue;
    }
    if (independent && verdict.cekUnavailable && holdKey)
      findings.unavailable.set(holdKey, verdict.cekUnavailable);
    for (const key of spends) divergent.add(key.toString("hex"));
    for (const outputIndex of created.keys())
      divergent.add(
        encodeMidgardSpendInputItem({
          txId: expectedTxId,
          outputIndex,
        }).toString("hex"),
      );
  }
  if (input.current() && validated.size) findings.validated = validated;
};

export const replayTransactions = async (
  input: ReplayInput,
  parent: LedgerValue,
  startIndex: number,
  referencesByEvent: ReadonlyMap<string, TransitionTraceL1Event>,
  material: BlockReplayMaterial | undefined,
) => {
  const { evidence, holds, takeTransactionFields, holdKeys } = input;
  const { reconstruction: current } = evidence;
  const events = new Map<string, CommittedL2Event>();
  for (const event of current.sourceEvents)
    if (event.phase === "L2Transaction") events.set(event.entry.txId, event);
  let fees = 0n;
  let ledger = parent;
  let start = startIndex;
  let lastYield = performance.now();
  const end =
    start + current.transactions.length + current.forcedTransactions.length;

  // Structural replay has bound each source to a dense step and checked
  // adjacency, fee increments and phase order. Preserve that execution
  // order even when the input exceeds a single native batch.
  while (start < end) {
    const steps: Step[] = [];
    let bytes = 4,
      operations = 0;
    while (
      start + steps.length < end &&
      steps.length < NATIVE_MPF_OWNER_DEFAULT_CAPS.maxEvents
    ) {
      if (performance.now() - lastYield >= 8) {
        await setImmediate();
        lastYield = performance.now();
      }
      const step = current.traceByStepIndex.get(
        BigInt(start + steps.length),
      )!.value;
      if (step.schema_version !== 1n) return undefined;
      const postRoot = step.post_utxos_root;
      let transaction: Step;
      if ("L2TransactionEventKey" in step.event_key) {
        const event = events.get(step.event_key.L2TransactionEventKey.tx_id)!;
        const { entry } = event;
        const fields = takeTransactionFields(entry);
        if (!fields) return undefined;
        const holdKey = fields.redeemerCount
          ? evidence.headerHash + "\u0000" + event.fingerprint
          : undefined;
        if (holdKey) {
          if (holds.remembers(holdKey)) return undefined;
          holdKeys.push(holdKey);
        }
        transaction = {
          sourceKind: "normal",
          expectedTxId: entry.keyBytes,
          expectedL2SourceValue: entry.valueBytes,
          txCbor: entry.fullTransactionCbor,
          fee: entry.fee,
          spends: fields.spends,
          created: fields.created,
          references: fields.references,
          redeemerCount: fields.redeemerCount,
          postRoot,
          ...(holdKey ? { holdKey } : {}),
        };
      } else {
        const key = eventKeyFingerprint(step.event_key);
        const event = current.sourceEventsByFingerprint.get(key)!;
        const origin = referencesByEvent.get(key);
        if (
          event.phase !== "ForcedTransaction" ||
          origin?.kind !== "forcedTransaction" ||
          !material
        )
          return undefined;
        transaction = {
          ...openForcedOrder(event.entry, origin.utxo.datum!),
          postRoot,
        };
      }
      steps.push(transaction);
      operations += transaction.spends.length + transaction.created.length;
      bytes +=
        37 +
        transaction.txCbor.byteLength +
        (transaction.expectedL2SourceValue
          ? 4 + transaction.expectedL2SourceValue.byteLength
          : 0);
      if (
        bytes >= MAX_BATCH_BYTES ||
        operations >= NATIVE_MPF_OWNER_DEFAULT_CAPS.maxOps
      )
        break;
    }
    let offset = 0;
    while (offset < steps.length) {
      const batch = await resolveInputs(ledger, steps, offset, MAX_BATCH_BYTES);
      if (batch.end === offset) return undefined;
      const portion =
        offset === 0 && batch.end === steps.length
          ? steps
          : steps.slice(offset, batch.end);
      const applied = await applyBatch(
        input,
        ledger,
        start + offset,
        portion,
        batch.preState,
        material,
      );
      if (!applied) return undefined;
      ledger = applied.ledger;
      fees += applied.fees;
      offset = batch.end;
    }
    start += steps.length;
  }
  return { ledger, fees };
};

const applyBatch = async (
  input: ReplayInput,
  ledger: LedgerValue,
  start: number,
  steps: readonly Step[],
  preState: NativeUtxoEntry[],
  material: BlockReplayMaterial | undefined,
) => {
  const {
    evidence: { header },
    l1SlotConfig,
  } = input;
  let lastYield = performance.now();
  if (!input.current()) return undefined;
  const result = await replayBlockNativeAsync(
    steps,
    preState,
    strictReplayParams(header, l1SlotConfig),
  );
  if (result.netDeletedOutRefs.length || result.netUpsertedUtxos.length)
    return undefined;
  const mutations: LedgerMutation[][] = [];
  let charged = 0n;
  // The complete reply decoder has checked the verdict and delta indices.
  // Bind their contents to the authenticated transactions before staging.
  let deltaIndex = 0;
  for (const [i, step] of steps.entries()) {
    if (performance.now() - lastYield >= 8) {
      await setImmediate();
      lastYield = performance.now();
    }
    const { expectedTxId, fee, spends, created, redeemerCount, forced } = step;
    const verdict = result.verdicts[i]!;
    if (
      !(verdict.ok ? verdict.txId : verdict.rejection.txId).equals(expectedTxId)
    )
      return undefined;
    if (forced) await verifyForcedVerdict(forced, created, verdict, material!);
    if (!verdict.ok) {
      // An honest forced rejection is a committed no-op with its own root.
      mutations.push([]);
      continue;
    }
    if (verdict.fee !== fee || verdict.scriptExUnits.length !== redeemerCount)
      return undefined;
    charged += fee;
    const ops = verifiedMutations(
      expectedTxId,
      spends,
      created,
      result.stepDeltas[deltaIndex++]!,
    );
    if (!ops) return undefined;
    mutations.push(ops);
  }
  if (charged !== result.totalFees) return undefined;
  if (!result.blockOk) {
    recordFindings(input, steps, result.verdicts);
    const first = result.verdicts[result.firstNormalFaultIndex!]!;
    if (
      !first.ok &&
      first.rejection.code !== RejectCodes.PlutusEvaluationUnavailable
    )
      throw blockFault(
        `Accepted transaction rejected by replay at step ${start + first.eventIndex} (${first.rejection.code})`,
      );
    return undefined;
  }
  const applied = await ledger.applySteps(mutations);
  if (!(applied.ledger instanceof LedgerValue)) return undefined;
  const next = applied.ledger;
  if (
    applied.roots.length !== steps.length ||
    applied.roots.some((root, i) => root !== steps[i]!.postRoot)
  ) {
    await next.beforeAccess();
    throw blockFault("Transaction root differs from replay");
  }
  return { ledger: next, fees: charged };
};
