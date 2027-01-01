import { mkdirSync, realpathSync } from "node:fs";
import { isAbsolute, normalize } from "node:path";

import { WatcherJournalConfigurationError } from "./watcher-journal-database.types.js";

/**
 * Creates the journals' directory, refusing one that is not canonical, sits
 * under /tmp, cannot be created, or traverses a symlink: bad configuration,
 * which startup refuses before the operations server binds.
 */
export const prepareWatcherJournalDirectory = (journalRoot: string): string => {
  if (
    journalRoot.trim() !== journalRoot ||
    !isAbsolute(journalRoot) ||
    normalize(journalRoot) !== journalRoot ||
    journalRoot === "/" ||
    journalRoot === "/tmp" ||
    journalRoot.startsWith("/tmp/")
  )
    throw new WatcherJournalConfigurationError(
      "the journals require a canonical durable directory",
    );
  let resolved: string;
  try {
    mkdirSync(journalRoot, { recursive: true, mode: 0o700 });
    resolved = realpathSync(journalRoot);
  } catch (error) {
    throw new WatcherJournalConfigurationError(
      `the journal directory cannot be created: ${
        error instanceof Error ? error.message : String(error)
      }`,
    );
  }
  if (resolved !== journalRoot)
    throw new WatcherJournalConfigurationError(
      "the journal directory traverses a symlink",
    );
  return journalRoot;
};
