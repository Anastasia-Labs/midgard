/**
 * The working-ledger rebase onto the processed landed blocks:
 * after a landed block is processed (foreign or this node's own), or
 * a rollback removed one the working ledger held, the follower-change driver's recompute
 * (`services/l1-follower.recompute.ts`) moves the native MPF to the
 * target's root and recomputes `mempool_ledger` and the event statuses from
 * the target. It is rewind plus recompute; nothing is inverted.
 *
 * Native MPF: when its durable root is a root of the target chain, the
 * blocks after it are applied forward (fork, apply, promote). Otherwise it
 * is restored to the newest root of the target chain it retains, with
 *
 *   owner.restoreCanonicalRoot({
 *     recoveryId: sha256hex(REBASE_RECOVERY_DOMAIN ‖ durableRoot ‖ targetRoot),
 *     expectedRoot: durableRoot,
 *     targetRoot,
 *   })
 *
 * and the rest is applied forward. Each step is idempotent, so a crash
 * between them resumes from the root the owner holds.
 *
 * SQL, in one transaction under the driver's capability: the dead own
 * journals with an effect pending are disposed of, their members pending
 * again (`own-journals.ts`); every event a removed block, a dead journal or
 * an unknown header held goes back to `awaiting`; every event a processed block holds is
 * projected to it; the shared working-ledger recompute
 * (`working-ledger-recompute.rebuild.ts`) runs on the target's steps, at
 * the keys the target holds and the ones the working ledger may hold that
 * the target does not (a removed block's delta, a dead journal's delta, the
 * outputs a transaction an unapplied processed block included spends or
 * produces); an
 * own block the working ledger did not hold yet gets its local effects
 * (`own-blocks.ts`); removed rows are deleted (an own one's landed time
 * cleared with it), processed ones marked applied, and the ledger-store
 * root stamp moves to the target.
 *
 * Once that commits, the commit path's globals follow: a commit that
 * landed, or whose journal is dead, is no longer awaiting confirmation.
 */
import { formatUnknownError } from "@al-ft/midgard-core/error-format";
import { encodeNativeMpfEventLog } from "@al-ft/midgard-mpf-native";
import { Effect, Ref } from "effect";

import * as ImportChecksDB from "../database/importChecks.js";
import { MpfEngineStateDB } from "../database/index.js";
import { markLateArrivals } from "../database/mempoolInclusions.js";
import type { Globals } from "../services/globals.globals.js";
import {
  type NativeMpfOwnerService,
  NativeMpfRootNotRetained,
} from "../services/mpf-native-owner/protocol.js";
import { admittedTxKeys } from "../services/working-ledger-recompute.pending-txs.js";
import {
  rebuildWorkingLedger,
  type StepDelta,
} from "../services/working-ledger-recompute.rebuild.js";
import { sha256Hex } from "../sha256.js";
import { LANDED_BLOCK_REBASE_FAILED } from "./holds.js";
import { ownJournal } from "./journal.js";
import { depositOutputs } from "./ledger.js";
import { applyOwnBlocks, clearOwnLandedTimes } from "./own-blocks.js";
import { disposeJournals } from "./own-journals.js";
import {
  assignChainEvents,
  resetUnheldEvents,
  settleChainDeposits,
} from "./rebase-events.js";
import { stepEvents } from "./rebase-native-events.js";
import {
  nativeRootDrift,
  type RebaseTarget,
  targetRoot,
  targetRoots,
} from "./rebase-target.js";
import { replayDelta } from "./replay-delta.js";
import {
  LandedChainRootNotRetained,
  restoreRefusalHold,
} from "./restore-holds.js";
import { markRows } from "./settlements.js";
import { deleteRows, markApplied, prefixEvents } from "./store.js";

export const REBASE_RECOVERY_DOMAIN = "midgard/landed-block-rebase/v1";

export const REBASE_REJECTIONS = {
  direct: {
    code: "E_REBASE_SPENT_INPUT",
    detail: "A landed block spent or removed this transaction's input",
  },
  dependent: {
    code: "E_REBASE_DEPENDENT_INPUT",
    detail: "This transaction spends the output of a rejected transaction",
  },
} as const;

const promise = <A>(work: () => Promise<A>) =>
  Effect.tryPromise({ try: work, catch: (cause) => cause });

export const rebaseRecoveryId = (durableRoot: string, targetRoot: string) =>
  sha256Hex(
    Buffer.concat([
      Buffer.from(REBASE_RECOVERY_DOMAIN, "utf8"),
      Buffer.from(durableRoot, "hex"),
      Buffer.from(targetRoot, "hex"),
    ]),
  );

/** Fails once the recompute that runs the move was superseded. */
export type RebaseGuard = Readonly<{
  assertCurrent: Effect.Effect<void, unknown>;
}>;

/** Moves the native MPF to the target's last root. */
export const moveNativeRoot = (
  owner: NativeMpfOwnerService,
  target: RebaseTarget,
  preparation: RebaseGuard,
) =>
  Effect.gen(function* () {
    const drift = yield* nativeRootDrift(owner, target);
    if (drift === undefined) return;
    const { durableRoot } = drift;
    const roots = targetRoots(target);
    let from = roots.lastIndexOf(durableRoot);
    for (let index = roots.length - 1; from < 0 && index >= 0; index--) {
      yield* preparation.assertCurrent;
      const restored = yield* Effect.either(
        promise(() =>
          owner.restoreCanonicalRoot({
            recoveryId: rebaseRecoveryId(durableRoot, roots[index]!),
            expectedRoot: durableRoot,
            targetRoot: roots[index]!,
          }),
        ),
      );
      if (restored._tag === "Right") from = index;
      else if (!(restored.left instanceof NativeMpfRootNotRetained))
        return yield* Effect.fail(restored.left);
    }
    // Each fold has the store hold the new frontier's root and every
    // retention keeps it, so none is retained only when an L1 rollback
    // deeper than the window unfolded the frontier back to a root the store
    // had dropped, or the store lost them.
    if (from < 0)
      return yield* Effect.fail(
        new LandedChainRootNotRetained(durableRoot, roots[0]!),
      );
    for (let index = from + 1; index < roots.length; index++) {
      const base = roots[index - 1]!;
      const expected = roots[index]!;
      // The SQL target decides what can move. A lost or displaced native
      // delta, or a different row, still takes the full checked apply below.
      const step = target.steps[index - 1]!;
      if (step.kind === "foreign" && owner.promoteRetained !== undefined) {
        const { digest } = yield* replayDelta(base, step);
        yield* preparation.assertCurrent;
        if (
          yield* Effect.uninterruptible(
            promise(() => owner.promoteRetained!(digest)),
          )
        )
          continue;
      }
      // The step's events, from point reads of its parent's ledger.
      const events = yield* stepEvents(owner, target, index - 1);
      if (events.length === 0) {
        if (base !== expected)
          return yield* Effect.fail(
            new Error(
              `A landed block with no delta moves the root to ${expected}`,
            ),
          );
        continue;
      }
      // Fork, apply and promote run to their end or their discard: an
      // interrupt never leaves a fork behind. The preparation is still
      // re-checked between the steps.
      yield* Effect.uninterruptible(
        Effect.gen(function* () {
          yield* preparation.assertCurrent;
          const handle = yield* promise(() => owner.fork(base));
          yield* Effect.gen(function* () {
            const applied = yield* promise(() =>
              owner.applyEvents(handle, encodeNativeMpfEventLog(base, events)),
            );
            if (applied.candidateRoot !== expected)
              return yield* Effect.fail(
                new Error(
                  `A landed block's delta reaches native root ${applied.candidateRoot}, not ${expected}`,
                ),
              );
            yield* preparation.assertCurrent;
            yield* promise(() => owner.promote(handle));
          }).pipe(
            Effect.onError(() =>
              promise(() => owner.discard(handle)).pipe(Effect.ignore),
            ),
          );
        }),
      );
    }
  });

/** Recomputes the working ledger and event statuses on the target. */
export const rebaseSql = (target: RebaseTarget) =>
  Effect.gen(function* () {
    const { dispose, dead, deadCommits } = target.journals;
    // Every processed row, foreign or this node's own: one path applies
    // both.
    const chained = target.steps.flatMap((step) =>
      step.row === undefined ? [] : [step.row],
    );
    const events =
      target.prefix === undefined
        ? chained
        : [...(yield* prefixEvents(target.prefix.headers)), ...chained];
    const depositIds = [
      ...events.flatMap((row) => row.depositIds),
      ...target.live.flatMap((child) => child.depositIds),
    ];
    const deposits = yield* depositOutputs(depositIds);
    const { removed } = target;
    // The outputs the working ledger may hold that the target does not.
    const keys = new Set<string>();
    const add = (delta: StepDelta) => {
      for (const outRef of delta.spent) keys.add(outRef.toString("hex"));
      for (const entry of delta.produced)
        keys.add(entry.outref.toString("hex"));
    };
    for (const row of removed) add(row);
    // A dead journal's delta, read before its disposal.
    for (const header of dead) {
      const journal = yield* ownJournal(header.toString("hex"));
      if (journal !== undefined) add(journal);
    }
    yield* disposeJournals(dispose, dead);
    yield* resetUnheldEvents(target, [
      ...removed.map((row) => row.headerHash),
      ...dead.map((header) => header.toString("hex")),
    ]);
    // A transaction an unapplied processed row includes was marked when
    // the row was processed: its admission's outputs are in the working
    // ledger, and the block's net delta need not name them.
    const late =
      target.prefix === undefined
        ? []
        : yield* markLateArrivals(
            target.prefix.headers.map((row) => row.headerHash),
          );
    // A verified normal tx's ID binds both the spent and produced keys.
    // Replay retains the keys missing from its net edits, including outputs
    // consumed inside the block. Own journals and late prefix admissions
    // still need the admission delta.
    const included = yield* admittedTxKeys(
      chained
        .flatMap((row) => {
          if (row.applied) return [];
          if (row.kind !== "foreign" || row.transientOutrefs === undefined)
            return row.txIds;
          for (const ref of row.transientOutrefs) keys.add(ref.toString("hex"));
          return [];
        })
        .concat(late),
    );
    for (const key of included) keys.add(key);
    yield* assignChainEvents(events);
    // A processed (landed) row marks the transactions it includes in the
    // pending tables. Live children already contribute their deltas, so
    // their transactions must not be replayed as pending work.
    yield* markRows(chained.filter((row) => row.txIds.length > 0));
    const liveTxIds = new Set<string>();
    for (const child of target.live)
      for (const id of child.txIds) liveTxIds.add(id.toString("hex"));
    const rebuilt = yield* rebuildWorkingLedger({
      steps: target.steps,
      keys,
      baseDeposits: new Map(
        [...deposits].map(([outRef, { txId, eventId }]) => [
          outRef,
          { txId, sourceEventId: eventId },
        ]),
      ),
      held: target.prefix?.held,
      liveTxIds,
      codes: REBASE_REJECTIONS,
    });
    yield* settleChainDeposits(events, rebuilt.ledger, deposits);
    const landedCommits = yield* applyOwnBlocks(
      chained.filter((row) => !row.applied),
    );
    yield* clearOwnLandedTimes(removed);
    yield* deleteRows(removed.map((row) => row.headerHash));
    yield* ImportChecksDB.deleteChecksOfBlocks(
      removed.map((row) => row.headerHash),
    );
    yield* markApplied(chained.map((row) => row.headerHash));
    yield* MpfEngineStateDB.stampLedgerRoot(targetRoot(target));
    return {
      ...rebuilt,
      landedCommits: new Set(landedCommits),
      deadCommits,
    };
  });

/**
 * The commit path's globals once a rebase committed: a commit of this
 * node's that landed, or whose journal is dead, is no longer awaiting
 * confirmation.
 */
export const followJournals = (
  globals: Globals,
  outcome: Readonly<{
    landedCommits: ReadonlySet<string>;
    deadCommits: ReadonlySet<string>;
  }>,
) =>
  Effect.gen(function* () {
    const awaiting = yield* Ref.get(
      globals.UNCONFIRMED_SUBMITTED_BLOCK_TX_HASH,
    );
    if (
      awaiting === "" ||
      (!outcome.landedCommits.has(awaiting) &&
        !outcome.deadCommits.has(awaiting))
    )
      return;
    yield* Ref.set(globals.UNCONFIRMED_SUBMITTED_BLOCK_TX_HASH, "");
    yield* Ref.set(globals.UNCONFIRMED_SUBMITTED_BLOCK_SINCE_MS, 0);
  });

/**
 * A failure and the causes under it: the follower write gate reports a
 * failed step under its own message, with the step's error as its cause.
 */
const causeChain = (failure: unknown) => {
  const chain: unknown[] = [];
  let current = failure;
  for (let depth = 0; depth < 8 && current !== undefined; depth += 1) {
    chain.push(current);
    current =
      typeof current === "object" && current !== null
        ? (current as { readonly cause?: unknown }).cause
        : undefined;
  }
  return chain;
};

/**
 * The hold a failed rebase shows: its reason, the failure as detail, and
 * how long it stays raised before it escalates. A refused native restore
 * is named by its refusal (`restore-holds.ts`).
 */
export const failureHold = (failure: unknown) => {
  const chain = causeChain(failure);
  const parts: string[] = [];
  for (const part of chain.map((cause) => formatUnknownError(cause)))
    if (parts.at(-1) !== part) parts.push(part);
  const restore = restoreRefusalHold(chain);
  return {
    reason: restore?.reason ?? LANDED_BLOCK_REBASE_FAILED,
    detail: parts.join("; caused by "),
    escalateAfterMs: restore?.escalateAfterMs,
  };
};
