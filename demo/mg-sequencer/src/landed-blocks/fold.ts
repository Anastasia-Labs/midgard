/**
 * `confirmed_ledger` follows the merged queue root: every processed block
 * the root has passed is folded in, in queue
 * order, through the stored-delta fold (`confirmed-merges.ts`), and the
 * frontier names the header `confirmed_ledger` is at.
 *
 * - A block, foreign or this node's own, folds once the working-ledger
 *   rebase applied it (its events' rows are then projected to it). This
 *   is the only runtime fold; the merge fiber writes no local ledger.
 * - A fold whose base is wrong is refused and holds
 *   `confirmed_ledger_base_mismatch`, writing nothing.
 * - A root that is no longer on the frontier's lineage (a rollback undid a
 *   merge) is first rewound to: the retained folds are unfolded back to the
 *   newest header the root's lineage shares with them, by header identity,
 *   never by an equal root. Processing then walks forward from there like
 *   any other run. A root on no lineage the frontier can reach either way
 *   holds the narrowed `confirmed_ledger_behind`.
 *
 * The frontier is always set: the node's ledger install sets it
 * (`ledger-snapshot-start.ts`), and landed processing runs only after the
 * install (`hook.ts`).
 */
import type { View } from "@al-ft/midgard-l1-follower";
import { Effect, Either } from "effect";

import type { ForcedAdmissionDivergences } from "../forced-orders/admission-divergence.js";
import { type DriverHold, notRetried } from "../l1-events/driver.js";
import type { Database } from "../services/database.js";
import {
  ConfirmedLedgerBaseMismatch,
  foldMerge,
  type MergePoint,
  pruneMerges,
  retainedAncestors,
  retrieveMergeLinks,
  setMergePoints,
  unfoldFrontier,
} from "./confirmed-merges.js";
import { holdFrontierRoot } from "./frontier-root.js";
import { lineageBack, type QueueHistory } from "./history.js";
import {
  CONFIRMED_LEDGER_BASE_MISMATCH,
  CONFIRMED_LEDGER_BEHIND,
} from "./holds.js";
import { processedChain } from "./ledger.js";
import { type LandedBlockPorts, viewChecked } from "./ports.js";
import {
  Frontier,
  type HeaderRoot,
  processedChild,
  retrieveHeads,
  rowsOf,
} from "./store.js";

/** A verdict on the view: the next follower change re-reads it, no timer. */
const behind = (detail: string): DriverHold =>
  notRetried({ reason: CONFIRMED_LEDGER_BEHIND, detail });

/** On a direct advance the unique processed-parent link is the entire path.
 * Rewinds and multi-merge catch-up still need the processed chain. */
const chainToRoot = (frontier: HeaderRoot, root: HeaderRoot) =>
  Effect.gen(function* () {
    const child = yield* processedChild(frontier.headerHash, root.headerHash);
    return child === undefined
      ? processedChain(yield* retrieveHeads, frontier.headerHash)
      : [child];
  });

/** The frontier, which the install set. */
const installedFrontier = Frontier.retrieve.pipe(
  Effect.map((frontier) => frontier!),
);

/** The base mismatch `error` carries, if any (a gate may wrap the work's failure). */
const baseMismatchOf = (error: unknown) => {
  const cause = (error as { cause?: unknown } | undefined)?.cause;
  return error instanceof ConfirmedLedgerBaseMismatch
    ? error
    : cause instanceof ConfirmedLedgerBaseMismatch
      ? cause
      : undefined;
};

/** Runs a fold or unfold write: its committed result, or a refused base
 * as the named hold. */
const checkedFold = <R, A>(
  ports: LandedBlockPorts<R>,
  view: View,
  work: Effect.Effect<A, unknown, R | Database>,
) =>
  Effect.gen(function* () {
    const result = yield* Effect.either(viewChecked(ports, view, work));
    if (Either.isRight(result)) return Either.right(result.right);
    const refused = baseMismatchOf(result.left);
    if (refused === undefined) return yield* Effect.fail(result.left);
    return Either.left(
      notRetried({
        reason: CONFIRMED_LEDGER_BASE_MISMATCH,
        detail: refused.detail,
      }),
    );
  });

export type FoldOutcome =
  | Readonly<{ kind: "at_root" }>
  /** The root is not on the processed chain from the frontier. */
  | Readonly<{ kind: "off_chain"; frontier: HeaderRoot }>
  /** A block before the root, foreign or own, waits for the rebase to apply it. */
  | Readonly<{ kind: "awaiting_rebase" }>
  | Readonly<{ kind: "held"; hold: DriverHold }>;

/**
 * Folds every processed block up to the merged root in queue order.
 */
export const foldToRoot = <R>(
  ports: LandedBlockPorts<R>,
  view: View,
  root: HeaderRoot,
) =>
  Effect.gen(function* () {
    for (;;) {
      const frontier = yield* installedFrontier;
      // Before each fold and once the frontier stops: a new block whose
      // parent is the frontier may be checked on its root.
      yield* holdFrontierRoot(ports, frontier);
      if (frontier.headerHash === root.headerHash) {
        if (frontier.utxosRoot !== root.utxosRoot)
          return {
            kind: "held",
            hold: notRetried({
              reason: CONFIRMED_LEDGER_BASE_MISMATCH,
              detail: `the confirmed-ledger frontier ${frontier.headerHash} has root ${frontier.utxosRoot}, the queue root ${root.utxosRoot}`,
            }),
          } satisfies FoldOutcome;
        return { kind: "at_root" } satisfies FoldOutcome;
      }
      const chain = yield* chainToRoot(frontier, root);
      if (!chain.some((row) => row.headerHash === root.headerHash))
        return { kind: "off_chain", frontier } satisfies FoldOutcome;
      const next = chain[0]!;
      if (!next.applied)
        return { kind: "awaiting_rebase" } satisfies FoldOutcome;
      const [row] = yield* rowsOf([next]);
      const folded = yield* checkedFold(ports, view, foldMerge(row!));
      if (Either.isLeft(folded))
        return { kind: "held", hold: folded.left } satisfies FoldOutcome;
    }
  });

/**
 * Rewinds `confirmed_ledger` to the merged root's lineage: when the root is
 * neither the frontier nor ahead of it on the processed chain, the retained
 * folds are unfolded back to the newest header the root's lineage (in the
 * queue history) shares with them, or to the root itself. Returns the hold
 * when the root is on no reachable lineage or an unfold is refused.
 */
export const rewindToRoot = <R>(
  ports: LandedBlockPorts<R>,
  view: View,
  root: HeaderRoot,
  history: Effect.Effect<QueueHistory, unknown, R | Database>,
) =>
  Effect.gen(function* () {
    const frontier = yield* installedFrontier;
    if (frontier.headerHash === root.headerHash) return undefined;
    const chain = yield* chainToRoot(frontier, root);
    if (chain.some((row) => row.headerHash === root.headerHash))
      return undefined;
    const ancestors = retainedAncestors(frontier, yield* retrieveMergeLinks);
    const back = ancestors.map((ancestor) => ancestor.headerHash);
    let target = back.indexOf(root.headerHash);
    if (target < 0) {
      const onChain = new Set([
        frontier.headerHash,
        ...chain.map((row) => row.headerHash),
      ]);
      const lineage = lineageBack(
        yield* history,
        root.headerHash,
        (hash) => onChain.has(hash) || back.includes(hash),
      );
      if (lineage === undefined)
        return behind(
          `the merged queue root ${root.headerHash} is on no lineage the confirmed-ledger frontier ${frontier.headerHash} reaches, forward through the queue history or back through its ${(back.length - 1).toString()} retained folds`,
        );
      if (onChain.has(lineage.anchor)) return undefined;
      target = back.indexOf(lineage.anchor);
    }
    const unfolded = yield* checkedFold(
      ports,
      view,
      Effect.forEach(ancestors.slice(0, target), unfoldFrontier, {
        discard: true,
      }),
    );
    return Either.isLeft(unfolded) ? unfolded.left : undefined;
  });

/** What a run needs besides the queue. */
export type ProcessOptions = Readonly<{
  /** The follower's prune boundary: no rollback reaches a merge at or below it. */
  prunedThroughSlot?: number;
  /** Called with each block's header hash once its row is committed. */
  committed?: (headerHash: string) => void;
  /**
   * Where processing names the admission divergence of a forced row it
   * writes (`screenForcedAdmissions`): the forced-order hook's register.
   */
  divergences?: ForcedAdmissionDivergences;
}>;

/**
 * Assign merge points to the retained chain together. A replacement fork
 * can confirm previously folded ancestors in a different batch without
 * changing their header hashes. Resolve the processed part of the chain
 * even while the rebase holds the frontier behind the queue root.
 */
export const settleMerges = <R>(
  ports: LandedBlockPorts<R>,
  view: View,
  root: HeaderRoot,
  point: MergePoint,
  history: Effect.Effect<QueueHistory, unknown, R | Database>,
  options: ProcessOptions,
) =>
  Effect.gen(function* () {
    const frontier = yield* installedFrontier;
    const links = yield* retrieveMergeLinks;
    if (links.size === 0) return;
    const tip = links.get(root.headerHash)?.merge;
    const through = options.prunedThroughSlot;
    // A transaction can land at a different slot with the same out-ref.
    // Recheck older points before releasing any reversible deltas, too.
    const refresh =
      tip?.outRef !== point.outRef ||
      tip.slot !== point.slot ||
      [...links.values()].some(
        ({ merge }) =>
          merge === null || (through !== undefined && merge.slot <= through),
      );
    if (refresh) {
      const known =
        links.size > 1 || frontier.headerHash !== root.headerHash
          ? (yield* history).mergePoints
          : undefined;
      const points = new Map<string, MergePoint>();
      let bound = point;
      for (const { headerHash } of retainedAncestors(frontier, links)) {
        const link = links.get(headerHash);
        if (link === undefined) break;
        // Keep an already pruned ancestor's recorded point, bounded by
        // the next descendant so the final folds always form a prefix.
        if (headerHash !== root.headerHash) {
          const earlier = known?.get(headerHash) ?? link.merge;
          if (earlier && earlier.slot <= bound.slot) bound = earlier;
        }
        if (
          link.merge?.slot !== bound.slot ||
          link.merge.outRef !== bound.outRef
        )
          points.set(headerHash, bound);
      }
      yield* viewChecked(ports, view, setMergePoints(points));
    }
    if (through !== undefined)
      yield* viewChecked(ports, view, pruneMerges(through));
  });
