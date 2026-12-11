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
import * as SDKDa from "@al-ft/midgard-sdk/da";
import {
  extractBatchOutRefsAsync,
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
const LOWER_HEX_32_RE = /^[0-9a-f]{64}$/;
const LOWER_HEX_EVEN_RE = /^(?:[0-9a-f]{2})*$/;

const encodeFixedOutRefHex = (txIdHex: string, outputIndex: number): string =>
  `825820${txIdHex}19${outputIndex.toString(16).padStart(4, "0")}`;

export const prefetchLedgerOutputs = (
  startLedger: Ledger,
  neededOutRefHexes: ReadonlySet<string>,
) =>
  Effect.gen(function* () {
    const overlay = new Map<string, Buffer>();
    const neededBuffers = [...neededOutRefHexes].map((hex) =>
      Buffer.from(hex, "hex"),
    );
    let lastYieldMs = performance.now();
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
    return overlay;
  });

export const applyOverlayStepDelta = (
  overlay: Map<string, Buffer>,
  deletedOutRefHexes: Iterable<string>,
  insertedEntries: Iterable<readonly [string, Buffer]>,
): {
  readonly mutations: readonly LedgerMutation[];
  readonly applied: readonly BlockReplayLedgerChange[];
} => {
  const after = new Map<string, Buffer | undefined>();
  for (const outRef of deletedOutRefHexes) {
    after.set(outRef, undefined);
  }
  for (const [outRef, output] of insertedEntries) {
    after.set(outRef, output);
  }
  const mutations: LedgerMutation[] = [];
  const appliedChanges: BlockReplayLedgerChange[] = [];
  for (const [outRef, now] of after) {
    const was = overlay.get(outRef);
    if (now === undefined ? was === undefined : was?.equals(now) === true) {
      continue;
    }
    const key = Buffer.from(outRef, "hex");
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

const throwLegacyStatelessOrReplayFault = (
  item: StatelessL2TxItem,
  input: BlockReplayContext,
): never => {
  const legacyFailure = validateStatelessL2Tx(item, {
    expectedNetworkId: input.expectedNetworkId,
    minFeeA: input.minFeeA,
    minFeeB: input.minFeeB,
    blockTimeMs: input.blockTimeMs,
  });
  if (!legacyFailure.ok) {
    return throwStatelessL2Fault(legacyFailure);
  }
  throw blockFault("foreign normal transaction was rejected by replay");
};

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
    const neededOutRefHexes = new Set<string>();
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
      if (item.descriptorHex === undefined) {
        firstPrefixFault = idx;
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
        firstPrefixFault = idx;
        break;
      }
      for (const outRef of extracted.spendOutRefs) {
        const hex = outRef.toString("hex");
        if (!producedEarlier.has(hex)) neededOutRefHexes.add(hex);
      }
      for (const outRef of extracted.referenceOutRefs) {
        const hex = outRef.toString("hex");
        if (!producedEarlier.has(hex)) neededOutRefHexes.add(hex);
      }
      const cappedOutputs = Math.min(extracted.outputCount, 0x1_0000);
      for (let outIdx = 0; outIdx < cappedOutputs; outIdx += 1) {
        producedEarlier.add(encodeFixedOutRefHex(item.sourceKeyHex, outIdx));
      }
    }

    const validPrefixLen = firstPrefixFault ?? statelessItems.length;
    const overlay = yield* prefetchLedgerOutputs(
      startLedger,
      neededOutRefHexes,
    );

    let runningFees = args.startFees;

    if (validPrefixLen > 0) {
      const preStateEntries: [Buffer, Buffer][] = [];
      for (const [hex, value] of overlay) {
        preStateEntries.push([Buffer.from(hex, "hex"), value]);
      }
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
          return throwLegacyStatelessOrReplayFault(
            statelessItems[verdict.eventIndex]!,
            input,
          );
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

        const { mutations, applied } = applyOverlayStepDelta(
          overlay,
          stepDelta.deletedOutRefs.map((outRef) => outRef.toString("hex")),
          stepDelta.insertedUtxos.map(([outRef, output]) => [
            (Buffer.isBuffer(outRef) ? outRef : Buffer.from(outRef)).toString(
              "hex",
            ),
            Buffer.isBuffer(output) ? output : Buffer.from(output),
          ]),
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
      return throwLegacyStatelessOrReplayFault(
        statelessItems[firstPrefixFault]!,
        input,
      );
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
