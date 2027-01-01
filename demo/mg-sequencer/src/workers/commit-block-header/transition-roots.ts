import * as SDK from "@al-ft/midgard-sdk/core";
import { Effect } from "effect";

import { MpfError } from "../../mpf/errors.js";
import {
  type KeyValuePhasEntry,
  type KeyValuePhasRoot,
  keyValuePhasRootWithCount,
} from "../utils/mpf/phas.key-value-phas-non-membership-proof.js";

export type EncodedRootEntry = KeyValuePhasEntry;

export type BuiltAuthenticatedRoot = KeyValuePhasRoot & {
  readonly domain: SDK.RootDomain;
  readonly phasRoot: string;
};

const rootEntryVectors = (entries: readonly EncodedRootEntry[]) => ({
  keys: entries.map((entry) => entry.key),
  values: entries.map((entry) => entry.value),
});

export const buildAuthenticatedRootFromEncodedEntries = (
  domain: SDK.RootDomain,
  entries: readonly EncodedRootEntry[],
): Effect.Effect<BuiltAuthenticatedRoot, MpfError, never> =>
  Effect.gen(function* () {
    const { keys, values } = rootEntryVectors(entries);
    const phas = yield* keyValuePhasRootWithCount(keys, values);
    const root = yield* SDK.commitCountedRootProgram({
      domain,
      phasRoot: phas.root,
      count: phas.count,
    }).pipe(
      Effect.mapError((cause) =>
        MpfError.phasRoot(
          new Error("Failed to commit authenticated root count", { cause }),
        ),
      ),
    );
    return {
      root,
      phasRoot: phas.root,
      count: phas.count,
      entries: phas.entries,
      domain,
    };
  });
