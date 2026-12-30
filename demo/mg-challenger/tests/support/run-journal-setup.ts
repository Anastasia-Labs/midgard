import {
  createRunJournalDirectory,
  removeRunJournalDirectory,
} from "mg-sequencer/tests/helpers/run-journal-directory";

// Vitest loads each project's setup in its own module runner. All projects
// share one process environment and must publish into the same run directory.
const journals = Symbol.for("mg-challenger/tests/run-journals");
const registry = globalThis as { [journals]?: Promise<string> };

export const setup = async (): Promise<void> => {
  registry[journals] ??= createRunJournalDirectory();
  await registry[journals];
};

export const teardown = async (): Promise<void> => {
  const directory = registry[journals];
  if (directory === undefined) return;
  delete registry[journals];
  await removeRunJournalDirectory(await directory);
};
