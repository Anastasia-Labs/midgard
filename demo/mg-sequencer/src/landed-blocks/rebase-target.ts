/**
 * What the working ledger and the native MPF must hold: the
 * processed landed chain from the confirmed-ledger frontier to its tip `T`,
 * then this node's remaining live children built on `T`. Own
 * journals whose block can no longer land are disposed of by the same rebase
 * (`own-journals.ts`). The rebase cannot run while the live append is built
 * on anything but `T` (a base it cannot place yet): S6 derives that commit
 * dead or landed. Nor can it run while a pending-table row is marked
 * by a block the target neither holds nor disposes of, nor `confirmed_ledger`
 * holds: that row is neither pending nor in the base until processing takes
 * the block in or a rollback clears the mark. A
 * folded block's rows stay marked until its fold is final (`final-folds.ts`);
 * they are in the base, so they never block.
 */
import type { Ledger } from "@al-ft/midgard-fault-proofs/ledger-store";
import { Effect } from "effect";

import { PendingBlockFinalizationsDB } from "../database/index.js";
import * as MempoolInclusionsDB from "../database/mempoolInclusions.js";
import type { DriverHold } from "../l1-events/driver.js";
import { followerWriteHeld } from "../services/follower-write-gate.js";
import type { NativeMpfOwnerService } from "../services/mpf-native-owner/protocol.js";
import { retrieveMergeLinks } from "./confirmed-merges.js";
import { LANDED_BLOCK_REBASE_PENDING } from "./holds.js";
import { liveJournals } from "./journal.js";
import { type LandedChain, landedChain } from "./ledger.js";
import {
  type OwnJournalDisposition,
  ownJournalDisposition,
} from "./own-journals.js";
import { retained } from "./parent-ledger.js";
import type { OwnJournal } from "./ports.js";
import { rebaseNeeded } from "./process.js";
import {
  type HeaderRoot,
  type LandedBlockHead,
  type LandedBlockRow,
  retrieveHeads,
  rowsOf,
} from "./store.js";

/** One step of the target: a processed row, or a live child. */
export type TargetStep = Readonly<{
  headerHash: string;
  utxosRoot: string;
  kind: "foreign" | "own" | "live";
  spent: readonly Buffer[];
  produced: LandedBlockRow["produced"];
  /** The landed row, for processed steps. */
  row?: LandedBlockRow;
}>;

export type RebaseTarget = Readonly<{
  rows: readonly LandedBlockHead[];
  /** The removed rows. */
  removed: readonly LandedBlockRow[];
  /** For a forward extension, the working ledger already reflects this prefix.
   * Its events still need settlement, and pending reads need its membership. */
  prefix?: {
    held: NonNullable<Ledger["held"]>;
    headers: readonly LandedBlockHead[];
  };
  /** The remaining landed chain, starting at the applied prefix if any. */
  landed: LandedChain<LandedBlockRow>;
  /** The processed chain then the live children, in order. */
  steps: readonly TargetStep[];
  /** The processed tip `T`. */
  tip: HeaderRoot;
  live: readonly (OwnJournal & { headerHash: string })[];
  /** The dead own journals, and those the rebase disposes of. */
  journals: OwnJournalDisposition;
}>;

/** The blocked detail while a block the target does not hold marks rows. */
export const AWAITING_MARKING_BLOCK = "awaiting landed-block processing";

/** Placement before loading landed deltas and members for a full rebase. */
export type RebaseHeads = Pick<
  RebaseTarget,
  "rows" | "journals" | "tip" | "live"
> & {
  readonly landed: LandedChain;
};

export type RebasePlan<Target = RebaseTarget> =
  | Readonly<{ kind: "none" }>
  | Readonly<{
      kind: "blocked";
      detail: string;
    }>
  | Readonly<{
      kind: "ready";
      target: Target;
      /** Set when the native MPF's root is the only reason it is due. */
      drift?: NativeRootDrift;
    }>;

/** The native MPF's durable root, away from the target's end root. */
export type NativeRootDrift = Readonly<{
  durableRoot: string;
  targetRoot: string;
}>;

/** The root the target ends at: the last live child's, or the processed tip's. */
export const targetRoot = ({ tip, live }: Pick<RebaseTarget, "tip" | "live">) =>
  live.at(-1)?.expectedUtxosRoot ?? tip.utxosRoot;

/**
 * Where the native MPF's durable root stands against the target's end
 * root: undefined when it is there. The owner's diagnostics read its stored
 * durable marker; only a generation still open (a fork not yet promoted or
 * discarded) has its reachable records walked for the byte count.
 */
export const nativeRootDrift = (
  owner: NativeMpfOwnerService,
  target: Pick<RebaseTarget, "tip" | "live">,
) =>
  Effect.map(
    Effect.tryPromise({
      try: () => owner.diagnostics(),
      catch: (cause) => cause,
    }),
    ({ durableRoot }): NativeRootDrift | undefined => {
      const end = targetRoot(target);
      return durableRoot === end ? undefined : { durableRoot, targetRoot: end };
    },
  );

/**
 * The hold a blocked rebase plan holds: it waits on landed processing,
 * which the driver's backoff runs again.
 */
export const blockedRebaseHold = (
  plan: Extract<RebasePlan, { kind: "blocked" }>,
): DriverHold => ({ reason: LANDED_BLOCK_REBASE_PENDING, detail: plan.detail });

const NO_FRONTIER: Extract<RebasePlan, { kind: "blocked" }> = {
  kind: "blocked",
  detail: "confirmed_ledger has no frontier yet",
};
const NOT_DUE: Extract<RebasePlan, { kind: "none" }> = { kind: "none" };

/**
 * Where the target over `rows` and their landed chain `landed` ends: the
 * processed tip and the live append on it, or why it cannot run.
 */
const placeOn = (
  rows: readonly LandedBlockHead[],
  landed: LandedChain,
  journals: OwnJournalDisposition,
) =>
  Effect.gen(function* () {
    const onChain = new Set(landed.chain.map((row) => row.headerHash));
    const stray = rows.find(
      (row) => row.state === "processed" && !onChain.has(row.headerHash),
    );
    if (stray !== undefined)
      return {
        kind: "blocked",
        detail: `processed block ${stray.headerHash} does not chain from the confirmed-ledger frontier ${landed.frontier.headerHash}`,
      } satisfies RebasePlan;
    const last = landed.chain.at(-1);
    const tip: HeaderRoot = last ?? landed.frontier;
    const disposed = new Set(
      journals.dispose.map((disposal) => disposal.headerHash),
    );
    const live = yield* liveJournals(journals.dead);
    let parent = tip;
    for (const child of live) {
      if (
        child.baseTailHeaderHash !== parent.headerHash ||
        child.baseUtxosRoot !== parent.utxosRoot
      )
        return {
          kind: "blocked",
          detail: `awaiting own journal resolution: live own block ${child.headerHash} is built on ${child.baseTailHeaderHash}, expected parent ${parent.headerHash}`,
        } satisfies RebasePlan;
      parent = {
        headerHash: child.headerHash,
        utxosRoot: child.expectedUtxosRoot,
      };
    }
    const held = new Set([
      ...onChain,
      ...live.map((child) => child.headerHash),
      ...disposed,
      ...(yield* retrieveMergeLinks).keys(),
    ]);
    const unheld = (yield* MempoolInclusionsDB.markingHeaders).find(
      (headerHash) => !held.has(headerHash),
    );
    if (unheld !== undefined)
      return {
        kind: "blocked",
        detail: `${AWAITING_MARKING_BLOCK}: block ${unheld} marks pending-table rows as included and the processed landed chain does not hold it`,
      } satisfies RebasePlan;
    return { kind: "placed", tip, live } as const;
  });

/** The target `placed` over `rows` and `landed`, with its rows read. */
const targetOn = (
  rows: readonly LandedBlockHead[],
  landed: LandedChain,
  journals: OwnJournalDisposition,
  { tip, live }: Pick<RebaseTarget, "tip" | "live">,
  prefix?: RebaseTarget["prefix"],
) =>
  Effect.gen(function* () {
    const chain = yield* rowsOf(landed.chain);
    const steps: TargetStep[] = chain.map((row) => ({
      headerHash: row.headerHash,
      utxosRoot: row.utxosRoot,
      kind: row.kind,
      spent: row.spent,
      produced: row.produced,
      row,
    }));
    for (const child of live)
      steps.push({
        headerHash: child.headerHash,
        utxosRoot: child.expectedUtxosRoot,
        kind: "live",
        spent: child.spent,
        produced: child.produced,
      });
    return {
      rows,
      removed: yield* rowsOf(rows.filter((row) => row.state === "removed")),
      landed: { frontier: landed.frontier, chain },
      prefix,
      steps,
      tip,
      live,
      journals,
    } satisfies RebaseTarget;
  });

/**
 * The rebase target over `rows` and the own-journal disposition `journals`
 * read in the same transaction, due or not: what the working ledger and
 * the native MPF hold once the rebase runs, or why it cannot run.
 */
export const rebaseTargetOf = (
  rows: readonly LandedBlockHead[],
  journals: OwnJournalDisposition,
) =>
  Effect.gen(function* () {
    const landed = yield* landedChain(rows);
    if (landed === undefined) return NO_FRONTIER;
    const placed = yield* placeOn(rows, landed, journals);
    if (placed.kind === "blocked") return placed;
    const ready: RebasePlan = {
      kind: "ready",
      target: yield* targetOn(rows, landed, journals, placed),
    };
    return ready;
  });

/**
 * Whether a rebase is due over `journals` (a landed row the working ledger
 * does not match, a dead own journal to dispose of, or the native MPF
 * `owner` away from the target's end root) and can run, with its target
 * over the landed chain; it reads no `confirmed_ledger` row. Without
 * `owner`, the native root is not read.
 */
const rebaseHeadsOf = (
  journals: OwnJournalDisposition,
  owner?: NativeMpfOwnerService,
) =>
  Effect.gen(function* () {
    const rows = yield* retrieveHeads;
    const landed = yield* landedChain(rows);
    if (landed === undefined) return rebaseNeeded(rows) ? NO_FRONTIER : NOT_DUE;
    const due = rebaseNeeded(rows) || journals.dispose.length > 0;
    if (!due && owner === undefined) return NOT_DUE;
    const placed = yield* placeOn(rows, landed, journals);
    if (placed.kind === "blocked") return due ? placed : NOT_DUE;
    const drift =
      due || owner === undefined
        ? undefined
        : yield* nativeRootDrift(owner, placed);
    if (!due && drift === undefined) return NOT_DUE;
    return {
      kind: "ready",
      target: { rows, landed, journals, tip: placed.tip, live: placed.live },
      drift,
    } satisfies RebasePlan<RebaseHeads>;
  });

/** Check whether the driver must rebase, without reading landed bodies. */
export const rebasePlan = (owner?: NativeMpfOwnerService) =>
  Effect.flatMap(ownJournalDisposition, (journals) =>
    rebaseHeadsOf(journals, owner),
  );

/** Load landed bodies only for a full rebase in its transaction. */
export const rebasePlanOf = (
  journals: OwnJournalDisposition,
  owner?: NativeMpfOwnerService,
) =>
  Effect.gen(function* () {
    const plan = yield* rebaseHeadsOf(journals, owner);
    if (plan.kind !== "ready") return plan;
    const { rows, landed } = plan.target;
    const start = landed.chain.findIndex((row) => !row.applied);
    const anchor = landed.chain[start - 1];
    // On a simple extension both stores already hold the applied prefix.
    // A rollback, orphan repair or drift can need its deltas to restore keys.
    if (
      anchor !== undefined &&
      owner !== undefined &&
      owner.currentDurableRoot() === anchor.utxosRoot &&
      journals.dispose.length === 0 &&
      !rows.some((row) => row.state === "removed")
    ) {
      const ledger = yield* retained(
        {
          retainedLedger: (root) =>
            Effect.tryPromise({
              try: () => owner.ledger(root),
              catch: (cause) => cause,
            }),
        },
        anchor.utxosRoot,
      );
      if (ledger?.held !== undefined) {
        const target = yield* targetOn(
          rows,
          {
            frontier: anchor,
            chain: landed.chain.slice(start),
          },
          journals,
          plan.target,
          {
            held: ledger.held.bind(ledger),
            headers: landed.chain.slice(0, start),
          },
        );
        return { ...plan, target } satisfies RebasePlan;
      }
    }
    return {
      ...plan,
      target: yield* targetOn(rows, landed, journals, plan.target),
    } satisfies RebasePlan;
  });

/**
 * The dead own journals, read again in the repair's transaction: the
 * rebase of `target` holds when they are not the ones it disposes of.
 */
export const deadJournalsFor = (target: RebaseTarget | undefined) =>
  Effect.gen(function* () {
    const dead = PendingBlockFinalizationsDB.deadHeadersOf(
      yield* PendingBlockFinalizationsDB.deadJournals,
    );
    const named = new Set(dead.map((header) => header.toString("hex")));
    const same =
      target === undefined ||
      (named.size === target.journals.dead.length &&
        target.journals.dead.every((header) =>
          named.has(header.toString("hex")),
        ));
    if (!same)
      return yield* Effect.fail(
        followerWriteHeld(
          LANDED_BLOCK_REBASE_PENDING,
          "the dead own journals changed after the rebase target was read",
        ),
      );
    return dead;
  });

/** The root after each step of the target; index 0 is the frontier's. */
export const targetRoots = (target: RebaseTarget) => [
  target.landed.frontier.utxosRoot,
  ...target.steps.map((step) => step.utxosRoot),
];
