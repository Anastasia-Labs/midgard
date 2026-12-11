/**
 * Native Rust fast-path for contiguous Phase 2 (`L2Transaction`) replay inside
 * `replayBlockEvents`:
 *
 * 1. One Rayon-parallel `checkBatchStatelessAsync` call validates Phase A +
 *    Ed25519 signatures and extracts spend/reference out-refs across all cores.
 * 2. Chunked `ledger.read` pre-fetches every needed pre-state UTxO once.
 * 3. One Rayon-parallel `replayBlockNativeAsync` call verifies committed
 *    `L2TransactionSourceV1` preimages, runs Phase B over an in-memory overlay,
 *    and evaluates all Plutus V3 / Midgard V1 scripts in-process with zero
 *    per-tx or per-script JS↔Rust round-trips.
 */
import * as SDKDa from "@al-ft/midgard-sdk/da";
import {
  checkBatchStatelessAsync,
  replayBlockNativeAsync,
} from "@al-ft/midgard-validation/native-validator";
import { Effect } from "effect";

import {
  blockFault,
  isReplayLocalFault,
  ReplayLocalFault,
  yieldToEventLoop,
} from "./block-replay.faults.js";
import type { BlockReplayContext } from "./block-replay.js";
import type { DecodedReplayStep } from "./block-replay.l2-batch.js";
import {
  type BlockReplayLedgerChange,
  readOutputs,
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

const READ_OUTPUTS_CHUNK_SIZE = 256;
const YIELD_BUDGET_MS = 8;

const encodeFixedOutRefHex = (txIdHex: string, outputIndex: number): string =>
  `825820${txIdHex}19${outputIndex.toString(16).padStart(4, "0")}`;

export type NativeStepPendingPush = (item: {
  readonly entry: DecodedReplayStep;
  readonly priorFees: bigint;
  readonly postFees: bigint;
  readonly mutations: readonly LedgerMutation[];
  readonly applied: readonly BlockReplayLedgerChange[];
}) => Effect.Effect<void, LedgerEntryNotCanonical>;

export const replayContiguousL2StepsNative = (args: {
  readonly input: BlockReplayContext;
  readonly entries: readonly DecodedReplayStep[];
  readonly statelessItems: readonly StatelessL2TxItem[];
  readonly startLedger: Ledger;
  readonly startFees: bigint;
  readonly descriptors: Map<string, string>;
  readonly pushPending: NativeStepPendingPush;
  readonly flushPending: Effect.Effect<void, LedgerEntryNotCanonical>;
}) =>
  Effect.gen(function* () {
    const {
      input,
      entries,
      statelessItems,
      startLedger,
      descriptors,
      pushPending,
      flushPending,
    } = args;

    const txBuffers = statelessItems.map((item) =>
      Buffer.from(item.preimageHex, "hex"),
    );

    const statelessResults = yield* Effect.tryPromise({
      try: () =>
        checkBatchStatelessAsync(
          txBuffers.map((txCbor) => ({ sourceKind: "normal", txCbor })),
          {
            expectedNetworkId: input.expectedNetworkId,
            minFeeA: input.minFeeA,
            minFeeB: input.minFeeB,
            includeOutrefs: true,
          },
        ),
      catch: (cause) =>
        isReplayLocalFault(cause)
          ? cause
          : new ReplayLocalFault({
              message: `native stateless L2 pre-validation failed: ${String(cause)}`,
              cause,
              held: true,
            }),
    }).pipe(Effect.orDie);

    let firstStatelessFault: number | undefined;
    const neededOutRefHexes = new Set<string>();
    const producedEarlier = new Set<string>();
    let lastYieldMs = performance.now();

    for (let idx = 0; idx < statelessItems.length; idx += 1) {
      if (idx > 0 && performance.now() - lastYieldMs >= YIELD_BUDGET_MS) {
        yield* yieldToEventLoop;
        lastYieldMs = performance.now();
      }
      const item = statelessItems[idx]!;
      const res = statelessResults[idx]!;
      if (!res.ok) {
        firstStatelessFault = idx;
        break;
      }
      const txIdHex = res.txId.toString("hex");
      if (txIdHex !== item.sourceKeyHex) {
        firstStatelessFault = idx;
        break;
      }
      if (item.descriptorHex === undefined) {
        firstStatelessFault = idx;
        break;
      }
      let descriptorOk = false;
      try {
        descriptorOk =
          SDKDa.decodeCanonicalValidationTraceDescriptorData(item.descriptorHex)
            .verdict === "accepted";
      } catch {
        descriptorOk = false;
      }
      if (!descriptorOk) {
        firstStatelessFault = idx;
        break;
      }
      for (const outRef of res.spendOutRefs ?? []) {
        const hex = outRef.toString("hex");
        if (!producedEarlier.has(hex)) neededOutRefHexes.add(hex);
      }
      for (const outRef of res.referenceOutRefs ?? []) {
        const hex = outRef.toString("hex");
        if (!producedEarlier.has(hex)) neededOutRefHexes.add(hex);
      }
      for (let outIdx = 0; outIdx < res.outputCount; outIdx += 1) {
        if (outIdx <= 0xffff) {
          producedEarlier.add(encodeFixedOutRefHex(txIdHex, outIdx));
        }
      }
    }

    const validPrefixLen = firstStatelessFault ?? statelessItems.length;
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
        startLedger,
        neededBuffers.slice(offset, offset + READ_OUTPUTS_CHUNK_SIZE),
      );
      for (const [key, value] of chunk) {
        if (value !== undefined) overlay.set(key, value);
      }
    }

    let runningFees = args.startFees;

    if (validPrefixLen > 0) {
      const preStateEntries: [Buffer, Buffer][] = [];
      for (const [hex, value] of overlay) {
        preStateEntries.push([Buffer.from(hex, "hex"), value]);
      }
      const replayEvents = new Array<{
        readonly sourceKind: "normal";
        readonly txCbor: Buffer;
        readonly expectedL2SourceValue: Buffer;
      }>(validPrefixLen);
      for (let i = 0; i < validPrefixLen; i += 1) {
        replayEvents[i] = {
          sourceKind: "normal" as const,
          txCbor: txBuffers[i]!,
          expectedL2SourceValue: Buffer.from(
            statelessItems[i]!.sourceValueHex,
            "hex",
          ),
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

      let deltaCursor = 0;
      lastYieldMs = performance.now();
      for (let i = 0; i < replayRes.verdicts.length; i += 1) {
        if (i > 0 && performance.now() - lastYieldMs >= YIELD_BUDGET_MS) {
          yield* yieldToEventLoop;
          lastYieldMs = performance.now();
        }
        const verdict = replayRes.verdicts[i]!;
        if (!verdict.ok) {
          yield* flushPending;
          if (
            verdict.rejection.detail ===
            "foreign transaction preimage source mismatch"
          ) {
            throw blockFault("foreign transaction preimage source mismatch");
          }
          throw blockFault("foreign normal transaction was rejected by replay");
        }
        const entry = entries[verdict.eventIndex]!;
        descriptors.delete(entry.key);
        const stepDelta = replayRes.stepDeltas[deltaCursor];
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
        deltaCursor += 1;

        const after = new Map<string, Buffer | undefined>();
        for (const outRef of stepDelta.deletedOutRefs) {
          after.set(outRef.toString("hex"), undefined);
        }
        for (const [outRef, output] of stepDelta.insertedUtxos) {
          after.set(
            (Buffer.isBuffer(outRef) ? outRef : Buffer.from(outRef)).toString(
              "hex",
            ),
            Buffer.isBuffer(output) ? output : Buffer.from(output),
          );
        }
        const mutations: LedgerMutation[] = [];
        const appliedChanges: BlockReplayLedgerChange[] = [];
        for (const [outRef, now] of after) {
          const was = overlay.get(outRef);
          if (
            now === undefined ? was === undefined : was?.equals(now) === true
          ) {
            continue;
          }
          const key = Buffer.from(outRef, "hex");
          if (was !== undefined)
            mutations.push({ type: "delete", outRef: key });
          if (now !== undefined) {
            mutations.push({ type: "insert", outRef: key, output: now });
          }
          if (now === undefined) overlay.delete(outRef);
          else overlay.set(outRef, now);
          appliedChanges.push({ key: outRef, output: now ?? null });
        }
        const priorFees = runningFees;
        runningFees = priorFees + verdict.fee;
        yield* pushPending({
          entry,
          priorFees,
          postFees: runningFees,
          mutations,
          applied: Object.freeze(appliedChanges),
        });
      }
    }

    if (firstStatelessFault !== undefined) {
      yield* flushPending;
      const legacyFailure = validateStatelessL2Tx(
        statelessItems[firstStatelessFault]!,
        {
          expectedNetworkId: input.expectedNetworkId,
          minFeeA: input.minFeeA,
          minFeeB: input.minFeeB,
          blockTimeMs: input.blockTimeMs,
        },
      );
      if (!legacyFailure.ok) {
        return throwStatelessL2Fault(legacyFailure);
      }
      throw blockFault("foreign normal transaction was rejected by replay");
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
