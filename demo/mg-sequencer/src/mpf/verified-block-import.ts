import { createHash } from "node:crypto";

import { findLedgerSignatureVerifierUnavailable } from "@al-ft/midgard-core";
import { type L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import {
  type BlockReplayContext,
  type CommittedTransaction,
  isReplayLocalFault,
  locally,
  replayBlockEvents,
  yieldToEventLoop,
} from "@al-ft/midgard-fault-proofs/block-replay";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import type { CommittedScriptSummary } from "@al-ft/midgard-validation/native-validator";
import type { MidgardCommittedScriptRun } from "@al-ft/midgard-validation/types";
import { Data, Effect } from "effect";

import type * as LedgerRows from "../database/utils/ledger.js";
import { importCheckCommittedRunBytes } from "../import-check/kill.js";
import {
  computeDaPayloadRoots,
  countMismatches,
  type PayloadRootSet,
  rootMismatches,
} from "../workers/commit-block-header/da-payload.compute-da-payload-roots.js";

/**
 * The shared block replay's context, on the parent's ledger. The fee
 * schedule is the block's own: L1 bounds a header's `min_fee_a` and
 * `min_fee_b` and pins neither to the deployment, so a block that differs
 * from this node's configuration is valid, and no proof removes it.
 */
export type ImportedBlockReplayContext = Omit<
  BlockReplayContext,
  "committedVerdicts" | "onReplayedEvent" | "minFeeA" | "minFeeB"
>;

/** A block's net delta on its parent's ledger: the out-refs it spent, and
 * the outputs at out-refs the parent does not hold, each in out-ref order.
 * An out-ref names one output (its transaction id hashes the body that
 * carries it), so a touched out-ref the parent holds is either spent or
 * unchanged, and in neither set. The two never share an out-ref. */
export type LedgerDelta = Readonly<{
  /** Outrefs touched by replay but absent from the net delta. */
  transientOutrefs?: readonly Buffer[];
  spent: readonly Buffer[];
  produced: readonly LedgerRows.MinimalEntry[];
}>;

/**
 * - `missing`: the block's DA payload is not available yet;
 * - `invalid`: the block (its header, DA payload or replay) is at fault;
 * - `local_fault`: this node's own computation failed where the block's
 *   input cannot make it fail (hashing, the payload roots after their keys
 *   checked, the import's bookkeeping, a read of the parent's ledger, a
 *   runtime fault named at its origin); retried;
 * - `incomplete`: the import failed for a reason it cannot pin on the block
 *   (a ledger root, or an unclassified typed replay failure); retried.
 * - `verifier_unavailable`: this node's Ed25519 verifier could not answer
 *   (`LedgerSignatureVerifierUnavailableError`), a local fault and never the
 *   block's; retried on the driver's backoff, within a bound.
 * - `replay_held`: the block's event replay failed locally (a
 *   `ReplayLocalFault` marked `held`), which input can reach; held on the
 *   block and retried on a backoff for as long as it recurs, never bounded
 *   by an exit (`landed-blocks/replay-held.ts`).
 */
export type ForeignBlockVerificationReason =
  | "missing"
  | "invalid"
  | "local_fault"
  | "replay_held"
  | "incomplete"
  | "verifier_unavailable";

export class ForeignBlockVerificationError extends Data.TaggedError(
  "ForeignBlockVerificationError",
)<{
  readonly foreignHeaderHash: string;
  readonly reason: ForeignBlockVerificationReason;
  readonly detail: string;
}> {}

/**
 * One imported L2 transaction with script runs, which the import did not
 * evaluate: the transaction is applied by its committed verdict, and its
 * runs are checked after the import, rebuilt from the transaction and the
 * outputs it resolves. `position` is the transaction's order among the
 * block's transactions with script runs. The rest summarizes its runs: their
 * count, declared cpu, bytes (script and context per run, the context
 * estimated as the transaction and the outputs it resolves: none is built at
 * import) and distinct scripts (sha256).
 */
export type ImportScriptCheck = Readonly<{
  transactionId: Buffer;
  position: number;
  transactionCbor: Buffer;
  runs: number;
  cpu: bigint;
  runBytes: number;
  scriptHashes: readonly Buffer[];
}>;

/** What a check's runs are rebuilt with: the block's validation context. */
export type ImportCheckContext = Readonly<{
  blockTimeMs: number;
  blockSlot: bigint;
  expectedNetworkId: bigint;
  minFeeA: bigint;
  minFeeB: bigint;
  l1SlotConfig: L1SlotConfig;
}>;

/**
 * A block's checks: each transaction once, and each output a check spends
 * or references once, by out-ref (CBOR hex). Nothing grows with a
 * transaction's runs.
 */
export type ImportBlockChecks = Readonly<{
  context: ImportCheckContext;
  checks: readonly ImportScriptCheck[];
  outputs: ReadonlyMap<string, Buffer>;
}>;

/** The block's checks, built one transaction at a time as the replay goes. */
const blockChecksCollector = (context: ImportCheckContext) => {
  const checks: ImportScriptCheck[] = [];
  const outputs = new Map<string, Buffer>();
  let runs = 0;
  let cpu = 0n;
  let runBytes = 0;
  const scripts = new Map<string, Buffer>();
  return {
    committedVerdicts: {
      // The bookkeeping is this node's own: a throw from it is local.
      onScriptSummary: (summary: CommittedScriptSummary) =>
        locally("import check bookkeeping", () => {
          runs = summary.runs;
          cpu = summary.cpu;
          runBytes = summary.scriptBytes;
          for (const hash of summary.scriptHashes)
            scripts.set(hash.toString("hex"), hash);
        }),
      onScriptRun: (run: MidgardCommittedScriptRun) =>
        locally("import check bookkeeping", () => {
          runs += 1;
          cpu += run.executionBudget?.cpu ?? 0n;
          // Its context is counted once the transaction is in.
          runBytes += importCheckCommittedRunBytes(run, 0);
          const hash = createHash("sha256").update(run.scriptBytes).digest();
          scripts.set(hash.toString("hex"), hash);
        }),
      onTransaction: (transaction: CommittedTransaction) => {
        if (runs > 0) {
          locally("import check bookkeeping", () => {
            // No run's context is built at import: each is estimated as
            // the transaction and the outputs it resolves.
            let contextBytes = transaction.canonicalTransactionCbor.byteLength;
            for (const [key, output] of transaction.resolvedOutputs) {
              outputs.set(key, output);
              contextBytes += output.byteLength;
            }
            runBytes += runs * contextBytes;
          });
          checks.push({
            transactionId: transaction.transactionId,
            position: checks.length,
            transactionCbor: transaction.canonicalTransactionCbor,
            runs,
            cpu,
            runBytes,
            scriptHashes: [...scripts.values()],
          });
        }
        runs = 0;
        cpu = 0n;
        runBytes = 0;
        scripts.clear();
      },
    },
    result: (): ImportBlockChecks => ({ context, checks, outputs }),
  };
};

/** A caller callback's failure, passed through the import unchanged. */
class CallbackFailure {
  constructor(readonly cause: unknown) {}
}

/** This node's own computation failed: never the block's fault. */
class LocalFailure {
  constructor(
    readonly what: string,
    readonly cause: unknown,
  ) {}
}

/** The first payload section that names one key twice, if any: such a
 * section has no root, which is the block's fault. Keys compare as the
 * root computation reads them. */
const repeatedKeySection = (view: SDKDa.DaBlockView) =>
  Effect.gen(function* () {
    for (const [section, entries] of [
      ["withdrawals", view.withdrawals],
      ["forced_transactions", view.forced_transactions],
      ["transactions", view.transactions],
      ["deposits", view.deposits],
      ["transition_trace", view.transition_trace],
      ["event_to_step", view.event_to_step],
    ] as const) {
      // Decoded views are sorted by lower-case hex, so equal keys are
      // adjacent. Avoid a block-sized set and yield periodically to peers.
      let previous: string | undefined;
      for (let i = 0; i < entries.length; i++) {
        if (i > 0 && i % 8192 === 0) yield* yieldToEventLoop;
        const [key] = entries[i]!;
        if (key === previous) return section;
        if (
          (previous !== undefined && key < previous) ||
          key.length % 2 !== 0 ||
          /[^0-9a-f]/.test(key)
        ) {
          // A caller-supplied view can use other spellings or ordering.
          // Compare bytes across the entire section in that case.
          const seen = new Set<string>();
          for (const [raw] of entries) {
            const hex = Buffer.from(raw, "hex").toString("hex");
            if (seen.has(hex)) return section;
            seen.add(hex);
            if (seen.size % 8192 === 0) yield* yieldToEventLoop;
          }
          break;
        }
        previous = key;
      }
    }
    return undefined;
  });

const passThrough = <A>(effect: Effect.Effect<A, unknown>) =>
  Effect.mapError(effect, (cause) => new CallbackFailure(cause));

/** `verifier_unavailable` when `cause` is the Ed25519 verifier's local fault. */
const verifierUnavailable = (foreignHeaderHash: string, cause: unknown) => {
  const fault = findLedgerSignatureVerifierUnavailable(cause);
  return fault === undefined
    ? undefined
    : new ForeignBlockVerificationError({
        foreignHeaderHash,
        reason: "verifier_unavailable",
        detail: `${fault.name}: ${fault.message}`,
      });
};

/** Out-refs identify immutable outputs. Only differences in membership
 * between the parent and the final root belong in the landed delta. */
const ledgerDelta = (
  changes: ReadonlyMap<string, Buffer | null>,
): LedgerDelta => {
  const spent: Buffer[] = [];
  const produced: LedgerRows.MinimalEntry[] = [];
  for (const key of [...changes.keys()].sort()) {
    const outref = Buffer.from(key, "hex");
    const output = changes.get(key)!;
    if (output === null) spent.push(outref);
    else produced.push({ outref, output });
  }
  return { spent, produced };
};

/** Full import authentication. A caller must supply the exact canonical parent
 * and deployment observation; matching ledger roots or DA signatures do not
 * substitute for replay. No successful result is cached across observations.
 * The parent's ledger is this node's own (its root is the parent's): it is
 * read, never checked. The result is the ledger after the block, which is
 * not persisted, and the block's net delta on the parent.
 *
 * Every L2 transaction is applied by its committed verdict: the import runs
 * no script, and returns the transactions with script runs as
 * `scriptChecks` for the import checker. Every other check runs in full.
 *
 * Failures: a fault of the Ed25519 verifier, wherever it is raised (a
 * callback's included), is `verifier_unavailable`, checked first; otherwise
 * the caller's callbacks' pass through unchanged (their verdicts are the
 * caller's). A `ReplayLocalFault` defect (named where it arose, a read of
 * the parent's ledger among them) and this import's own computations are
 * `local_fault`, one marked `held` (the event replay's) `replay_held`; any
 * other defect is `invalid`: it may come from reading the block's or its
 * events' bytes, so it is never taken for a local fault.
 * Any other typed failure is `incomplete`. */
export const verifyAndImportBlock = (
  input: ImportedBlockReplayContext & {
    readonly headerHash: string;
    readonly parentHeaderHash: string;
    readonly view?: SDKDa.DaBlockView;
    readonly verifiedRoots?: PayloadRootSet;
  },
) =>
  Effect.gen(function* () {
    const fail = (reason: ForeignBlockVerificationReason, detail: string) =>
      Effect.fail(
        new ForeignBlockVerificationError({
          foreignHeaderHash: input.headerHash,
          reason,
          detail,
        }),
      );
    if (
      input.header.prevHeaderHash !== input.parentHeaderHash ||
      input.header.prevUtxosRoot !== input.parent.root
    ) {
      return yield* fail(
        "invalid",
        "foreign header does not extend the verified parent",
      );
    }
    if (
      input.header.protocolVersion !== 1n ||
      input.header.expectedNetworkId !== input.expectedNetworkId ||
      input.header.blockSlot !== input.blockSlot
    )
      return yield* fail(
        "invalid",
        "foreign header validation context differs from deployment",
      );
    if (input.view === undefined)
      return yield* fail("missing", "foreign DA payload is unavailable");
    const view = input.view;
    // A header that does not encode is the observation's fault (a throw);
    // a hash that fails on encoded bytes is this node's.
    const headerHash = yield* SDK.hashBlockHeader(input.header).pipe(
      Effect.mapError((cause) => new LocalFailure("header hashing", cause)),
    );
    if (headerHash !== input.headerHash)
      return yield* fail(
        "invalid",
        "foreign header differs from the canonical observation",
      );
    // Roots the payload's own entries cannot form (a key named twice) are
    // its fault; once its keys are distinct, a failure is this node's.
    const repeated = yield* repeatedKeySection(view);
    if (repeated !== undefined)
      return yield* fail(
        "invalid",
        `foreign DA payload names a ${repeated} key twice`,
      );
    const roots =
      input.verifiedRoots ??
      (yield* computeDaPayloadRoots(view, input.header.utxosRoot).pipe(
        Effect.mapError((cause) => new LocalFailure("payload roots", cause)),
      ));
    const mismatches = [
      ...rootMismatches(input.header, roots),
      ...countMismatches(input.header, view),
    ];
    if (view.event_to_step.length !== view.transition_trace.length)
      mismatches.push("event_to_step_count");
    if (BigInt(view.transition_trace.length) !== input.header.totalEventCount)
      mismatches.push("transition_step_count");
    if (mismatches.length > 0)
      return yield* fail(
        "invalid",
        `foreign DA commitment mismatch: ${mismatches.join(",")}`,
      );
    const { minFeeA, minFeeB } = input.header;
    const collector = blockChecksCollector({
      blockTimeMs: input.blockTimeMs,
      blockSlot: input.blockSlot,
      expectedNetworkId: input.expectedNetworkId,
      minFeeA,
      minFeeB,
      l1SlotConfig: input.l1SlotConfig,
    });
    const changes = new Map<string, Buffer | null>();
    const transient = new Set<string>();
    const replayed = yield* replayBlockEvents({
      ...input,
      minFeeA,
      minFeeB,
      view,
      replayUserEvent: (event) => passThrough(input.replayUserEvent(event)),
      verifyForcedSource: (source) =>
        passThrough(input.verifyForcedSource(source)),
      committedVerdicts: {
        ...collector.committedVerdicts,
        onUnchangedOutRef: (key) => transient.add(key),
      },
      onReplayedEvent: ({ mutations }) => {
        for (const { key, output, wasPresent } of mutations) {
          // An outstanding removal came from the parent. An outstanding
          // insertion came from this block. Opposing changes cancel.
          const previous = changes.get(key);
          const inParent =
            previous === undefined ? wasPresent : previous === null;
          if (inParent === (output !== null)) {
            changes.delete(key);
            transient.add(key);
          } else changes.set(key, output);
        }
      },
    });
    if (replayed.root !== input.header.utxosRoot)
      return yield* fail("invalid", "foreign replay UTxO root mismatch");
    // Replay compares every transition and mapping by its canonical bytes,
    // independently of the payload's internally consistent roots.
    return {
      headerHash: input.headerHash,
      after: replayed,
      ...ledgerDelta(changes),
      transientOutrefs: [...transient].map((key) => Buffer.from(key, "hex")),
      scriptChecks: collector.result(),
    };
  }).pipe(
    Effect.catchAllDefect((cause) =>
      Effect.fail(
        verifierUnavailable(input.headerHash, cause) ??
          new ForeignBlockVerificationError({
            foreignHeaderHash: input.headerHash,
            reason: isReplayLocalFault(cause)
              ? cause.held === true
                ? "replay_held"
                : "local_fault"
              : // A `BlockReplayFault`, or a throw not named local.
                "invalid",
            detail: String(cause),
          }),
      ),
    ),
    Effect.catchAll((cause: unknown) =>
      Effect.fail(
        verifierUnavailable(
          input.headerHash,
          cause instanceof CallbackFailure ? cause.cause : cause,
        ) ??
          (cause instanceof CallbackFailure
            ? cause.cause
            : cause instanceof ForeignBlockVerificationError
              ? cause
              : new ForeignBlockVerificationError({
                  foreignHeaderHash: input.headerHash,
                  reason:
                    cause instanceof LocalFailure
                      ? "local_fault"
                      : "incomplete",
                  detail:
                    cause instanceof LocalFailure
                      ? `${cause.what} failed locally: ${String(cause.cause)}`
                      : String(cause),
                })),
      ),
    ),
  );
