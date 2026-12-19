import { Effect } from "effect";

import {
  deleteAcceptedChecks,
  type ImportCheckEntry,
  type ImportCheckKey,
} from "../database/importChecks.js";

/**
 * The passes' shared state: the entries being checked now (no other pass
 * runs them, and the sweep leaves them in the set), and the entries
 * `unverified_deadline_missed` was raised for, by deadline.
 */
export type ImportCheckRuns = Readonly<{
  inFlight: Map<string, ImportCheckEntry & { accepted?: true }>;
  /**
   * In memory only: after a restart, an entry alarmed while it was still
   * being checked past its deadline is alarmed once more when the sweep
   * drops it. Known and accepted: one duplicate alarm per such entry.
   */
  missed: Map<string, number>;
}>;

export const makeImportCheckRuns = (): ImportCheckRuns => ({
  inFlight: new Map(),
  missed: new Map(),
});

export const keyOf = (key: ImportCheckKey) =>
  `${key.headerHash}:${key.transactionId.toString("hex")}`;

/** Each pass takes one entry at a time, even on overlapping pages. Until
 * SQL acknowledges the accepted entries, neither pass may run them again
 * and the sweep must not call an on-time verdict late. An interrupted
 * page releases its claims, leaving any uncommitted verdicts for retry. */
export const checkPage = <E, R>(
  runs: ImportCheckRuns,
  check: (accepted: Set<ImportCheckEntry>) => Effect.Effect<void, E, R>,
) =>
  Effect.suspend(() => {
    const accepted = new Set<ImportCheckEntry>();
    return check(accepted).pipe(
      Effect.flatMap(() => deleteAcceptedChecks([...accepted])),
      Effect.ensuring(
        Effect.sync(() => {
          for (const entry of accepted) runs.inFlight.delete(keyOf(entry));
        }),
      ),
    );
  });
