/**
 * Batched replay for a contiguous Phase 2 (`L2Transaction`) run inside
 * `replayBlockEvents`:
 *
 * 1. Parallel stateless pre-validation (CBOR decode, consensus limits,
 *    committed source leaf, Phase A + libsodium Ed25519)
 *    with the native validator or worker threads.
 * 2. Batched pre-state reads and ordered validation on a ledger overlay.
 * 3. Apply the mutations in bounded batches. Verify every intermediate root,
 *    transition and event-to-step mapping in order, yielding between checks.
 */
import type * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKDa from "@al-ft/midgard-sdk/da";
import {
  hasNativeBatchValidator,
  hasNativeCommittedImport,
} from "@al-ft/midgard-validation/native-validator";
import type { MidgardCommittedScriptRun } from "@al-ft/midgard-validation/types";
import { replayValidationVerdictEvent } from "@al-ft/midgard-validation/validation-machine";
import { Effect } from "effect";

import {
  encodeEventToStepValueCbor,
  encodeTransitionStepCbor,
} from "./block-replay.encoding.js";
import {
  blockFault,
  isReplayLocalFault,
  locally,
  ReplayLocalFault,
  yieldToEventLoop,
} from "./block-replay.faults.js";
import type { BlockReplayContext } from "./block-replay.js";
import {
  applyOverlayStepDelta,
  prefetchLedgerOutputs,
  replayContiguousL2StepsNative,
} from "./block-replay.l2-native.js";
import type {
  AppliedLedgerChange,
  BlockReplayLedgerChange,
} from "./block-replay.ledger.js";
import type { ParallelScriptReplay } from "./block-replay.parallel-scripts.js";
import {
  type StatelessL2TxItem,
  throwStatelessL2Fault,
} from "./block-replay.stateless-l2.js";
import { prevalidateL2Transactions } from "./block-replay.worker-pool.js";
import type {
  Ledger,
  LedgerEntryNotCanonical,
  LedgerMutation,
} from "./ledger-store/index.js";

// The initial native apply partitions independent subtrees. Incremental
// applies are serial. Keep a typical 150k block (44 MiB of mutations) in
// that first apply. Bound larger runs by buffered bytes. The ledger engines
// chunk native requests independently at their event and operation limits.
const MPF_BATCH_BYTES = 64 * 1024 * 1024;
const YIELD_BUDGET_MS = 8;

export type DecodedReplayStep = Readonly<{
  index: number;
  step: SDK.TransitionStep;
  value: string;
  key: string;
  source: SDKDa.DaPayloadEntry;
}>;

type PendingStepApply = Readonly<{
  entry: DecodedReplayStep;
  priorFees: bigint;
  postFees: bigint;
  mutations: readonly LedgerMutation[];
  applied: readonly AppliedLedgerChange[];
}>;

const isEntryNotCanonical = (
  error: unknown,
): error is LedgerEntryNotCanonical =>
  error instanceof Error && error.name === "LedgerEntryNotCanonical";

const applyStepBatch = (
  ledger: Ledger,
  steps: readonly (readonly LedgerMutation[])[],
): Effect.Effect<
  { readonly ledger: Ledger; readonly roots: readonly string[] },
  LedgerEntryNotCanonical
> =>
  Effect.tryPromise({
    try: async () => {
      if (ledger.applySteps !== undefined) {
        return await ledger.applySteps(steps);
      }
      let current = ledger;
      const roots: string[] = [];
      for (const mutations of steps) {
        current =
          mutations.length === 0 ? current : await current.apply(mutations);
        roots.push(current.root);
      }
      return { ledger: current, roots };
    },
    catch: (cause) => cause,
  }).pipe(
    Effect.catchAll((cause) =>
      isEntryNotCanonical(cause)
        ? Effect.fail(cause)
        : Effect.die(
            isReplayLocalFault(cause)
              ? cause
              : new ReplayLocalFault({
                  message: `ledger apply failed locally: ${String(cause)}`,
                  cause,
                }),
          ),
    ),
  );

export const replayContiguousL2Steps = (args: {
  readonly input: BlockReplayContext;
  readonly entries: readonly DecodedReplayStep[];
  readonly startLedger: Ledger;
  readonly startFees: bigint;
  readonly transactionPreimages: ReadonlyMap<string, string>;
  readonly mappings: Map<string, string>;
  readonly parallelL2Scripts: boolean;
  readonly scriptReplay: ParallelScriptReplay;
  readonly blockMutations: BlockReplayLedgerChange[] | undefined;
}) =>
  Effect.gen(function* () {
    const {
      input,
      entries,
      transactionPreimages,
      mappings,
      parallelL2Scripts,
      scriptReplay,
      blockMutations,
    } = args;
    const statelessItems: StatelessL2TxItem[] = [];
    for (const entry of entries) {
      const preimageHex = transactionPreimages.get(entry.source[0]);
      if (preimageHex === undefined) break;
      statelessItems.push({
        stepIndex: entry.index,
        sourceKeyHex: entry.source[0],
        sourceValueHex: entry.source[1],
        preimageHex,
      });
    }

    let ledger = args.startLedger;
    let runningFees = args.startFees;
    let pending: PendingStepApply[] = [];
    let pendingBytes = 0;
    let lastYieldMs = performance.now();

    const flushPending = Effect.gen(function* () {
      if (pending.length === 0) return;
      const batch = pending;
      pending = [];
      pendingBytes = 0;
      let priorRoot = ledger.root;
      const applied = yield* applyStepBatch(
        ledger,
        batch.map((step) => step.mutations),
      );
      for (let i = 0; i < batch.length; i += 1) {
        if (i > 0 && performance.now() - lastYieldMs >= YIELD_BUDGET_MS) {
          yield* yieldToEventLoop;
          lastYieldMs = performance.now();
        }
        const item = batch[i]!;
        const root = applied.roots[i]!;
        if (
          item.entry.value !==
          encodeTransitionStepCbor({
            ...item.entry.step,
            pre_utxos_root: priorRoot,
            post_utxos_root: root,
            pre_fees_collected: item.priorFees,
            post_fees_collected: item.postFees,
          }).toString("hex")
        ) {
          throw blockFault(
            "foreign transition differs from deterministic replay",
          );
        }
        const expectedMapping = locally("event-to-step encoding", () =>
          encodeEventToStepValueCbor({
            step_index: BigInt(item.entry.index),
            phase: item.entry.step.phase,
          }).toString("hex"),
        );
        if (mappings.get(item.entry.key) !== expectedMapping) {
          throw blockFault("foreign event-to-step mapping mismatch");
        }
        input.onReplayedEvent?.({ mutations: item.applied, root });
        if (blockMutations !== undefined) blockMutations.push(...item.applied);
        mappings.delete(item.entry.key);
        priorRoot = root;
      }
      ledger = applied.ledger;
    });

    const pushPending = (item: PendingStepApply) =>
      Effect.gen(function* () {
        let bytes = 4 + 32;
        for (const mutation of item.mutations) {
          bytes += 7 + mutation.outRef.byteLength;
          if (mutation.type === "insert") bytes += mutation.output.byteLength;
        }
        if (pendingBytes + bytes > MPF_BATCH_BYTES) yield* flushPending;
        pending.push(item);
        pendingBytes += bytes;
      });

    if (
      statelessItems.length > 0 &&
      (input.committedVerdicts === undefined
        ? locally("native replay capability", hasNativeBatchValidator)
        : input.committedVerdicts.onScriptSummary !== undefined &&
          locally("native import capability", hasNativeCommittedImport))
    ) {
      const nativeOutcome = yield* replayContiguousL2StepsNative({
        input,
        entries,
        statelessItems,
        startLedger: args.startLedger,
        startFees: args.startFees,
        pushPending,
        flushPending,
      });
      return { ledger, runningFees: nativeOutcome.runningFees };
    }

    const prevalidated = yield* Effect.tryPromise({
      try: () =>
        prevalidateL2Transactions(statelessItems, {
          expectedNetworkId: input.expectedNetworkId,
          minFeeA: input.minFeeA,
          minFeeB: input.minFeeB,
          blockTimeMs: input.blockTimeMs,
        }),
      catch: (cause) =>
        isReplayLocalFault(cause)
          ? cause
          : new ReplayLocalFault({
              message: `parallel L2 pre-validation failed: ${String(cause)}`,
              cause,
              held: true,
            }),
    }).pipe(Effect.orDie);

    // Pre-fetch every pre-state out-ref touched or referenced across the run
    // in chunked `ledger.read` batches, eliminating per-tx JS MPF trie walks.
    const neededOutRefHexes = new Set<string>();
    const producedEarlier = new Set<string>();
    for (let idx = 0; idx < prevalidated.length; idx += 1) {
      const result = prevalidated[idx]!;
      if (!result.ok) break;
      const { graph } = result.phaseA;
      for (const outRef of graph.spentOutRefHexes) {
        if (!producedEarlier.has(outRef)) neededOutRefHexes.add(outRef);
      }
      for (const outRef of graph.referenceOutRefHexes) {
        if (!producedEarlier.has(outRef)) neededOutRefHexes.add(outRef);
      }
      for (const produced of graph.produced) {
        producedEarlier.add(produced.outref.toString("hex"));
      }
    }
    const overlay = yield* prefetchLedgerOutputs(
      args.startLedger,
      neededOutRefHexes,
    );
    lastYieldMs = performance.now();

    for (let idx = 0; idx < entries.length; idx += 1) {
      const entry = entries[idx]!;
      // Give timers and I/O a turn between sequential Phase B evaluations,
      // even when prevalidation and all overlay reads completed synchronously.
      yield* yieldToEventLoop;
      const preResult = prevalidated[idx];
      if (preResult === undefined) {
        yield* flushPending;
        throw blockFault(
          "foreign event lacks its canonical transaction preimage",
        );
      }
      if (!preResult.ok) {
        yield* flushPending;
        // Phase A exceptions use the same failure channel as sequential
        // replay. A rejected transaction is a separate block fault.
        if (preResult.kind === "incomplete")
          return yield* Effect.fail(new Error(preResult.message));
        return throwStatelessL2Fault(preResult);
      }
      const { phaseA, fee } = preResult;
      const cbor = phaseA.submission.txCbor;
      const resolvedOutputs = new Map<string, Buffer>();
      for (const outRef of phaseA.graph.spentOutRefHexes) {
        const output = overlay.get(outRef);
        if (output !== undefined) resolvedOutputs.set(outRef, output);
      }
      for (const outRef of phaseA.graph.referenceOutRefHexes) {
        const output = overlay.get(outRef);
        if (output !== undefined) resolvedOutputs.set(outRef, output);
      }
      const committed = input.committedVerdicts;
      const scriptHook =
        committed !== undefined
          ? {
              committedScriptRun: (run: MidgardCommittedScriptRun) =>
                committed.onScriptRun(run),
            }
          : parallelL2Scripts
            ? {
                evaluateScriptRun: (
                  run: Parameters<typeof scriptReplay.evaluate>[0],
                ) => scriptReplay.forkL2Script(entry.source[0], run),
              }
            : {
                evaluateScriptRun: scriptReplay.evaluate,
                bucketConcurrency: scriptReplay.concurrency,
              };
      const replay = yield* replayValidationVerdictEvent({
        canonicalTransactionCbor: cbor,
        ledgerWitnessEntries: [],
        resolvedLedgerOutputs: resolvedOutputs,
        blockTimeMs: input.blockTimeMs,
        expectedNetworkId: input.expectedNetworkId,
        minFeeA: input.minFeeA,
        minFeeB: input.minFeeB,
        blockSlot: input.blockSlot,
        l1SlotConfig: input.l1SlotConfig,
        sourceKind: "normal",
        preValidatedPhaseA: phaseA,
        ...scriptHook,
      }).pipe(
        Effect.catchAllDefect((cause) =>
          Effect.die(
            isReplayLocalFault(cause)
              ? cause
              : new ReplayLocalFault({
                  message: `event replay failed locally: ${String(cause)}`,
                  cause,
                  held: true,
                }),
          ),
        ),
      );
      if (replay.verdict !== "accepted") {
        yield* flushPending;
        throw blockFault("foreign normal transaction was rejected by replay");
      }
      committed?.onTransaction({
        transactionId: replay.transactionId,
        canonicalTransactionCbor: cbor,
        resolvedOutputs,
      });

      const { mutations, applied } = applyOverlayStepDelta(
        overlay,
        replay.statePatch.deletedOutRefs,
        replay.statePatch.upsertedOutRefs,
        committed?.onUnchangedOutRef,
      );
      const priorFees = runningFees;
      runningFees = priorFees + fee;
      yield* pushPending({
        entry,
        priorFees,
        postFees: runningFees,
        mutations,
        applied,
      });
    }
    yield* flushPending;
    return { ledger, runningFees };
  });
