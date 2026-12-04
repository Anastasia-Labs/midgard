import {
  isWatcherJournalIntegrityError,
  isWatcherJournalUnavailableError,
} from "./watcher-journal-database.types.js";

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
