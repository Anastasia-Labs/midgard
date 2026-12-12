import { Effect } from "effect";
import * as FS from "fs";

import { FileSystemError } from "../../src/utils.js";

/** Removes a test's MPF LevelDB store from disk. */
export const deleteMpfStore = (
  path: string,
  name: string,
): Effect.Effect<void, FileSystemError> =>
  Effect.try({
    try: () => FS.rmSync(path, { recursive: true, force: true }),
    catch: (e) =>
      new FileSystemError({
        message: `Failed to delete ${name}'s MPF LevelDB store from disk`,
        cause: e,
      }),
  });
