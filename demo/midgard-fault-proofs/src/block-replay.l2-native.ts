/**
 * Native Rust fast-path for contiguous Phase 2 (`L2Transaction`) replay inside
 * `replayBlockEvents`:
 *
 * 1. One lightweight CBOR-only `extractBatchOutRefsAsync` call extracts spend
 *    and reference out-refs and output counts (zero hashing or Ed25519).
 * 2. Chunked `ledger.read` pre-fetches every needed pre-state UTxO once.
 * 3. One Rayon-parallel `replayBlockNativeAsync` call runs Phase A (including
 *    Ed25519 and committed `L2TransactionSourceV1` preimage verification),
 *    runs Phase B over an in-memory overlay, and evaluates all Plutus V3 /
 *    Midgard V1 scripts in-process with zero per-tx JS↔Rust round-trips.
 */
import {
  extractBatchOutRefsAsync,
  replayBlockNativeAsync,
} from "@al-ft/midgard-validation/native-validator";
import { Effect } from "effect";

import {
  blockFault,
  isReplayLocalFault,
  locally,
  ReplayLocalFault,
  yieldToEventLoop,
} from "./block-replay.faults.js";
import type { BlockReplayContext } from "./block-replay.js";
import type { DecodedReplayStep } from "./block-replay.l2-batch.js";
import {
  type BlockReplayLedgerChange,
  readLedgerEntries,
} from "./block-replay.ledger.js";
import {
  type StatelessL2TxItem,
  throwStatelessL2Fault,
  validateStatelessL2Tx,
} from "./block-replay.stateless-l2.js";
import type {
  Ledger,
  LedgerEntryNotCanonical,
  LedgerMutation,
} from "./ledger-store/index.js";

// At 16 KiB per output the largest batch carries 32 MiB of output bytes,
// well inside the native owner's 256 MiB frame cap.
const READ_OUTPUTS_CHUNK_SIZE = 2_048;
const YIELD_BUDGET_MS = 8;
const LOWER_HEX_32_RE = /^[0-9a-f]{64}$/;
const LOWER_HEX_EVEN_RE = /^(?:[0-9a-f]{2})*$/;

const encodeFixedOutRefHex = (txIdHex: string, outputIndex: number): string =>
  `825820${txIdHex}19${outputIndex.toString(16).padStart(4, "0")}`;

export const prefetchLedgerOutputs = (
  startLedger: Ledger,
  needed: ReadonlySet<string> | ReadonlyMap<string, Buffer>,
) =>
  Effect.gen(function* () {
    const overlay = new Map<string, Buffer>();
    const keys = [...needed.keys()];
    const bytes =
      "get" in needed
        ? (key: string) => needed.get(key)!
        : (key: string) => Buffer.from(key, "hex");
    let lastYieldMs = performance.now();
    for (
      let offset = 0;
      offset < keys.length;
      offset += READ_OUTPUTS_CHUNK_SIZE
    ) {
      if (offset > 0 && performance.now() - lastYieldMs >= YIELD_BUDGET_MS) {
        yield* yieldToEventLoop;
        lastYieldMs = performance.now();
      }
      const chunk = keys.slice(offset, offset + READ_OUTPUTS_CHUNK_SIZE);
      const read = yield* readLedgerEntries(startLedger, chunk.map(bytes));
      for (const key of chunk) {
        const output = read.get(key)?.output;
        if (output !== undefined) overlay.set(key, output);
      }
    }
    return overlay;
  });

const asBuffer = (value: Uint8Array): Buffer =>
  Buffer.isBuffer(value) ? value : Buffer.from(value);

export const applyOverlayStepDelta = (
  overlay: Map<string, Buffer>,
  deletedOutRefs: Iterable<string | Buffer>,
  insertedEntries: Iterable<readonly [string | Uint8Array, Uint8Array]>,
): {
  readonly mutations: readonly LedgerMutation[];
  readonly applied: readonly BlockReplayLedgerChange[];
} => {
  // Equal bytes can arrive in distinct buffers. Keep the first position
  // and last value for a key touched repeatedly in one transaction.
  const after = new Map<string, { ref: string | Buffer; output?: Buffer }>();
  for (const ref of deletedOutRefs) {
    after.set(typeof ref === "string" ? ref : ref.toString("hex"), { ref });
  }
  for (const [key, value] of insertedEntries) {
    const ref = typeof key === "string" ? key : asBuffer(key);
    const hex = typeof ref === "string" ? ref : ref.toString("hex");
    after.set(hex, { ref, output: asBuffer(value) });
  }
  const mutations: LedgerMutation[] = [];
  const appliedChanges: BlockReplayLedgerChange[] = [];
  for (const [outRef, { ref, output: now }] of after) {
    const was = overlay.get(outRef);
    if (now === undefined ? was === undefined : was?.equals(now) === true) {
      continue;
    }
    const key = typeof ref === "string" ? Buffer.from(ref, "hex") : ref;
    if (was !== undefined) mutations.push({ type: "delete", outRef: key });
    if (now !== undefined) {
      mutations.push({ type: "insert", outRef: key, output: now });
    }
    if (now === undefined) overlay.delete(outRef);
    else overlay.set(outRef, now);
    appliedChanges.push({ key: outRef, output: now ?? null });
  }
  return { mutations, applied: Object.freeze(appliedChanges) };
};

export type NativeStepPendingPush = (item: {
  readonly entry: DecodedReplayStep;
  readonly priorFees: bigint;
  readonly postFees: bigint;
  readonly mutations: readonly LedgerMutation[];
  readonly applied: readonly BlockReplayLedgerChange[];
}) => Effect.Effect<void, LedgerEntryNotCanonical>;

// Check only the rejected event again to distinguish a bad transaction
// source from a ledger rejection or a failure of the local verifier.
const throwNativeRejection = (
  item: StatelessL2TxItem,
  input: BlockReplayContext,
): never => {
  const result = validateStatelessL2Tx(item, {
    expectedNetworkId: input.expectedNetworkId,
    minFeeA: input.minFeeA,
    minFeeB: input.minFeeB,
    blockTimeMs: input.blockTimeMs,
  });
  if (!result.ok) {
    // A reader unable to reproduce the check has no verdict on the block.
    if (result.kind === "incomplete" || result.kind === "verifier") {
      return locally("L2 rejection attribution", () =>
        throwStatelessL2Fault(result),
      );
    }
    return throwStatelessL2Fault(result);
  }
  throw blockFault("foreign normal transaction was rejected by replay");
};

export const replayContiguousL2StepsNative = (args: {
  readonly input: BlockReplayContext;
  readonly entries: readonly DecodedReplayStep[];
  readonly statelessItems: readonly StatelessL2TxItem[];
  readonly startLedger: Ledger;
  readonly startFees: bigint;
  readonly pushPending: NativeStepPendingPush;
  readonly flushPending: Effect.Effect<void, LedgerEntryNotCanonical>;
}) =>
  Effect.gen(function* () {
    const {
      input,
      entries,
      statelessItems,
      startLedger,
      pushPending,
      flushPending,
    } = args;

    const txBuffers = statelessItems.map((item) =>
      Buffer.from(item.preimageHex, "hex"),
    );

    const extractedOutRefs = yield* Effect.tryPromise({
      try: () =>
        extractBatchOutRefsAsync(
          txBuffers.map((txCbor) => ({ sourceKind: "normal", txCbor })),
        ),
      catch: (cause) =>
        isReplayLocalFault(cause)
          ? cause
          : new ReplayLocalFault({
              message: `native L2 outref extraction failed: ${String(cause)}`,
              cause,
              held: true,
            }),
    }).pipe(Effect.orDie);

    let firstPrefixFault: number | undefined;
    const needed = new Map<string, Buffer>();
    const producedEarlier = new Set<string>();
    let lastYieldMs = performance.now();

    for (let idx = 0; idx < statelessItems.length; idx += 1) {
      if (idx > 0 && performance.now() - lastYieldMs >= YIELD_BUDGET_MS) {
        yield* yieldToEventLoop;
        lastYieldMs = performance.now();
      }
      const item = statelessItems[idx]!;
      const extracted = extractedOutRefs[idx]!;
      if (
        !extracted.ok ||
        !LOWER_HEX_32_RE.test(item.sourceKeyHex) ||
        !LOWER_HEX_EVEN_RE.test(item.sourceValueHex)
      ) {
        firstPrefixFault = idx;
        break;
      }
      for (const outRef of extracted.spendOutRefs) {
        const hex = outRef.toString("hex");
        if (!producedEarlier.has(hex)) needed.set(hex, outRef);
      }
      for (const outRef of extracted.referenceOutRefs) {
        const hex = outRef.toString("hex");
        if (!producedEarlier.has(hex)) needed.set(hex, outRef);
      }
      const cappedOutputs = Math.min(extracted.outputCount, 0x1_0000);
      for (let outIdx = 0; outIdx < cappedOutputs; outIdx += 1) {
        producedEarlier.add(encodeFixedOutRefHex(item.sourceKeyHex, outIdx));
      }
    }

    const validPrefixLen = firstPrefixFault ?? statelessItems.length;
    const overlay = yield* prefetchLedgerOutputs(startLedger, needed);

    let runningFees = args.startFees;

    if (validPrefixLen > 0) {
      const preStateEntries: [Buffer, Buffer][] = [];
      for (const [hex, value] of overlay) {
        preStateEntries.push([needed.get(hex)!, value]);
      }
      // Normal inclusion commits acceptance. Bind both the transaction ID
      // and its SDK-derived source leaf, including the witness commitment.
      const replayEvents = new Array<{
        readonly sourceKind: "normal";
        readonly expectedTxId: Buffer;
        readonly expectedL2SourceValue: Buffer;
        readonly txCbor: Buffer;
      }>(validPrefixLen);
      for (let i = 0; i < validPrefixLen; i += 1) {
        const item = statelessItems[i]!;
        replayEvents[i] = {
          sourceKind: "normal" as const,
          expectedTxId: Buffer.from(item.sourceKeyHex, "hex"),
          expectedL2SourceValue: Buffer.from(item.sourceValueHex, "hex"),
          txCbor: txBuffers[i]!,
        };
      }

      const replayRes = yield* Effect.tryPromise({
        try: () =>
          replayBlockNativeAsync(replayEvents, preStateEntries, {
            expectedNetworkId: input.expectedNetworkId,
            minFeeA: input.minFeeA,
            minFeeB: input.minFeeB,
            nowCardanoSlotNo: input.blockSlot,
            l1SlotConfig: input.l1SlotConfig,
            includeNetDeltas: false,
            includeStepDeltas: true,
            failFastOnNormalReject: true,
          }),
        catch: (cause) =>
          isReplayLocalFault(cause)
            ? cause
            : new ReplayLocalFault({
                message: `native block replay failed locally: ${String(cause)}`,
                cause,
                held: true,
              }),
      }).pipe(Effect.orDie);

      lastYieldMs = performance.now();
      for (let i = 0; i < replayRes.verdicts.length; i += 1) {
        if (i > 0 && performance.now() - lastYieldMs >= YIELD_BUDGET_MS) {
          yield* yieldToEventLoop;
          lastYieldMs = performance.now();
        }
        const verdict = replayRes.verdicts[i]!;
        if (!verdict.ok) {
          yield* flushPending;
          return throwNativeRejection(
            statelessItems[verdict.eventIndex]!,
            input,
          );
        }
        const entry = entries[verdict.eventIndex]!;
        // Fail-fast normal replay emits one delta per accepted event.
        const stepDelta = replayRes.stepDeltas[i];
        if (
          stepDelta === undefined ||
          stepDelta.eventIndex !== verdict.eventIndex
        ) {
          throw new ReplayLocalFault({
            message: `native replay missing step delta for event ${verdict.eventIndex.toString()}`,
            cause: new Error("missing step delta"),
            held: true,
          });
        }

        const { mutations, applied } = applyOverlayStepDelta(
          overlay,
          stepDelta.deletedOutRefs,
          stepDelta.insertedUtxos,
        );
        const priorFees = runningFees;
        runningFees = priorFees + verdict.fee;
        yield* pushPending({
          entry,
          priorFees,
          postFees: runningFees,
          mutations,
          applied,
        });
      }
    }

    if (firstPrefixFault !== undefined) {
      yield* flushPending;
      return throwNativeRejection(statelessItems[firstPrefixFault]!, input);
    }

    if (statelessItems.length < entries.length) {
      yield* flushPending;
      throw blockFault(
        "foreign event lacks its canonical transaction preimage",
      );
    }

    yield* flushPending;
    return { runningFees };
  });
