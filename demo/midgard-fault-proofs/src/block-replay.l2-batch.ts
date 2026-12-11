/**
 * Batched replay for a contiguous Phase 2 (`L2Transaction`) run inside
 * `replayBlockEvents`:
 *
 * 1. Parallel stateless pre-validation (CBOR decode, consensus limits,
 *    committed source leaf, Phase A + libsodium Ed25519, validation descriptor)
 *    across worker threads (`prevalidateL2Transactions`).
 * 2. One batched `ledger.read(...)` of every pre-state out-ref referenced or
 *    touched by the run, followed by sequential Phase B over an O(1) in-memory
 *    overlay (eliminating per-tx JS MPF trie walks).
 * 3. Batched `ledger.applySteps(...)` (one Rust `ApplyEvents` RPC per 2,048
 *    steps) verifying every intermediate `post_utxos_root`, transition CBOR,
 *    and event-to-step mapping in exact step order, with time-budgeted event
 *    loop yields so HTTP servers never starve.
 */
import type * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKDa from "@al-ft/midgard-sdk/da";
import { hasNativeBatchValidator } from "@al-ft/midgard-validation/native-validator";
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
import { replayContiguousL2StepsNative } from "./block-replay.l2-native.js";
import {
  type BlockReplayLedgerChange,
  readOutputs,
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

const MPF_STEP_BATCH_SIZE = 2_048;
const READ_OUTPUTS_CHUNK_SIZE = 256;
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
  applied: readonly BlockReplayLedgerChange[];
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
  readonly descriptors: Map<string, string>;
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
      descriptors,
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
        descriptorHex: descriptors.get(entry.key),
      });
    }

    let ledger = args.startLedger;
    let runningFees = args.startFees;
    let pending: PendingStepApply[] = [];
    let lastYieldMs = performance.now();

    const flushPending = Effect.gen(function* () {
      if (pending.length === 0) return;
      const batch = pending;
      pending = [];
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

    if (
      input.committedVerdicts === undefined &&
      statelessItems.length > 0 &&
      hasNativeBatchValidator()
    ) {
      const nativeOutcome = yield* replayContiguousL2StepsNative({
        input,
        entries,
        statelessItems,
        startLedger: args.startLedger,
        startFees: args.startFees,
        descriptors,
        pushPending: (item) =>
          Effect.gen(function* () {
            pending.push(item);
            if (pending.length >= MPF_STEP_BATCH_SIZE) {
              yield* flushPending;
            }
          }),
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
    lastYieldMs = performance.now();
    const overlay = new Map<string, Buffer>();
    const neededBuffers = [...neededOutRefHexes].map((hex) =>
      Buffer.from(hex, "hex"),
    );
    for (
      let offset = 0;
      offset < neededBuffers.length;
      offset += READ_OUTPUTS_CHUNK_SIZE
    ) {
      if (offset > 0 && performance.now() - lastYieldMs >= YIELD_BUDGET_MS) {
        yield* yieldToEventLoop;
        lastYieldMs = performance.now();
      }
      const chunk = yield* readOutputs(
        args.startLedger,
        neededBuffers.slice(offset, offset + READ_OUTPUTS_CHUNK_SIZE),
      );
      for (const [key, value] of chunk) {
        if (value !== undefined) overlay.set(key, value);
      }
    }
    lastYieldMs = performance.now();

    for (let idx = 0; idx < entries.length; idx += 1) {
      const entry = entries[idx]!;
      if (performance.now() - lastYieldMs >= YIELD_BUDGET_MS) {
        yield* yieldToEventLoop;
        lastYieldMs = performance.now();
      }
      const preResult = prevalidated[idx];
      if (preResult === undefined) {
        yield* flushPending;
        throw blockFault(
          "foreign event lacks its canonical transaction preimage",
        );
      }
      if (!preResult.ok) {
        yield* flushPending;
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
      descriptors.delete(entry.key);

      const after = new Map<string, Buffer | undefined>();
      for (const outRef of replay.statePatch.deletedOutRefs) {
        after.set(outRef, undefined);
      }
      for (const [outRef, output] of replay.statePatch.upsertedOutRefs) {
        after.set(outRef, output);
      }
      const mutations: LedgerMutation[] = [];
      const appliedChanges: BlockReplayLedgerChange[] = [];
      for (const [outRef, now] of after) {
        const was = overlay.get(outRef);
        if (now === undefined ? was === undefined : was?.equals(now) === true)
          continue;
        const key = Buffer.from(outRef, "hex");
        if (was !== undefined) mutations.push({ type: "delete", outRef: key });
        if (now !== undefined)
          mutations.push({ type: "insert", outRef: key, output: now });
        if (now === undefined) overlay.delete(outRef);
        else overlay.set(outRef, now);
        appliedChanges.push({ key: outRef, output: now ?? null });
      }
      const priorFees = runningFees;
      runningFees = priorFees + fee;
      pending.push({
        entry,
        priorFees,
        postFees: runningFees,
        mutations,
        applied: Object.freeze(appliedChanges),
      });
      if (pending.length >= MPF_STEP_BATCH_SIZE) {
        yield* flushPending;
      }
    }
    yield* flushPending;
    return { ledger, runningFees };
  });
