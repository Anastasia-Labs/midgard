import { classifyFailure } from "@al-ft/midgard-l1-follower";

import {
  isWatcherJournalIntegrityError,
  isWatcherJournalUnavailableError,
} from "./watcher-journal-database.types.js";

// Backoff of the journal_busy requeue: 1 s doubling to 30 s.
const REOPEN_BASE_MS = 1_000;
const REOPEN_MAX_MS = 30_000;

/** The journals' retry backoff after `attempts` earlier retries: 1 s
 * doubling to 30 s. */
export const watcherJournalRetryDelayMs = (attempts: number): number =>
  Math.min(REOPEN_MAX_MS, REOPEN_BASE_MS * 2 ** Math.min(attempts, 5));

/**
 * Whether a journal failure, or one it wraps, is one a later attempt can
 * clear on its own: SQLite busy or locked, or an errno the follower
 * classifies as transient (`classifyFailure`). Anything else (a file SQLite
 * cannot open, a full disk, a permission) waits for an operator, so no
 * timer retries it.
 */
export const isTransientJournalFailure = (error: unknown): boolean =>
  classifyFailure(error) === "transient";

/**
 * Memoizes an open of the journals. A journal failure is not cached, so the
 * next use opens again: an open that could not complete
 * (`WatcherJournalUnavailableError`) may succeed, and an integrity failure
 * stays refused through the journals' own latch, which every later open
 * throws before it reads the file. Any other failure is kept.
 */
export const watcherJournalOpener = <T>(
  open: () => Promise<T>,
): (() => Promise<T>) => {
  let opening: Promise<T> | undefined;
  return () =>
    (opening ??= open().catch((error: unknown) => {
      if (
        isWatcherJournalUnavailableError(error) ||
        isWatcherJournalIntegrityError(error)
      )
        opening = undefined;
      throw error;
    }));
};
