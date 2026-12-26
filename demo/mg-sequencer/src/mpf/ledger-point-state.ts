/**
 * A block's ledger as its own changes so far leave it, read by key: the
 * block's base ledger under the out-refs the block deleted and the outputs
 * it inserted. Validation resolves only the inputs a transaction names, so
 * a commit reads those keys and never the whole ledger.
 */
import type { Ledger } from "@al-ft/midgard-fault-proofs/ledger-store";
import type { UTxOStatePatch } from "@al-ft/midgard-validation/phase-b";
import { Effect } from "effect";

import { DatabaseError } from "../database/utils/common.js";

export type LedgerPointState = {
  /**
   * The outputs the ledger holds at `outRefHexes`, keyed by out-ref hex; an
   * out-ref it does not hold has no key. The map is the caller's own.
   */
  readonly read: (
    outRefHexes: Iterable<string>,
  ) => Effect.Effect<Map<string, Buffer>, DatabaseError>;
  /** Held keys only, for certificates that already bind the immutable outputs. */
  readonly held: (
    outRefHexes: Iterable<string>,
  ) => Effect.Effect<Set<string>, DatabaseError>;
  /** Records the block deleting `outRefHex`. */
  readonly delete: (outRefHex: string) => void;
  /** Records the block inserting `output` at `outRefHex`. */
  readonly insert: (outRefHex: string, output: Buffer) => void;
  /** Records a state patch of a transaction the block applied. */
  readonly apply: (patch: UTxOStatePatch) => void;
};

/**
 * Point reads of `ledger` with the block's changes over it. A read the
 * ledger cannot answer (a node or output this node no longer holds) is this
 * node's fault, a `DatabaseError` on `table`, so the build holds.
 */
export const ledgerPointState = (
  ledger: Pick<Ledger, "read" | "held">,
  table: string,
  prior?: ReadonlyMap<string, Buffer | null>,
): LedgerPointState => {
  const changes = new Map<string, Buffer | null>();
  // null is a spend. A later insert or spend overrides the earlier child.
  const changed = (key: string) => {
    const local = changes.get(key);
    return local === undefined ? prior?.get(key) : local;
  };
  const readBase = <T>(query: () => Promise<T>) =>
    Effect.tryPromise({
      try: query,
      catch: (cause) =>
        new DatabaseError({
          table,
          message: "Failed to read the block's base ledger by key",
          cause,
        }),
    });
  const read = (outRefHexes: Iterable<string>) =>
    Effect.gen(function* () {
      const keys = [...new Set(outRefHexes)];
      const unchanged = keys.filter((key) => changed(key) === undefined);
      const read =
        unchanged.length === 0
          ? new Map()
          : yield* readBase(() =>
              ledger.read(unchanged.map((key) => Buffer.from(key, "hex"))),
            );
      const state = new Map<string, Buffer>();
      for (const key of keys) {
        const change = changed(key);
        const output = change === undefined ? read.get(key)?.output : change;
        if (output !== undefined && output !== null)
          state.set(key, Buffer.from(output));
      }
      return state;
    });
  return {
    read,
    held: (outRefHexes) =>
      Effect.gen(function* () {
        if (ledger.held === undefined)
          return new Set((yield* read(outRefHexes)).keys());
        const held = new Set<string>();
        const unchanged = new Set<string>();
        for (const key of outRefHexes) {
          const change = changed(key);
          if (change === undefined) unchanged.add(key);
          else if (change !== null) held.add(key);
        }
        if (unchanged.size > 0) {
          const keys = yield* readBase(() => ledger.held!([...unchanged]));
          for (const key of keys) held.add(key);
        }
        return held;
      }),
    delete: (outRefHex) => {
      changes.set(outRefHex, null);
    },
    insert: (outRefHex, output) => {
      changes.set(outRefHex, Buffer.from(output));
    },
    apply: (patch) => {
      for (const outRefHex of patch.deletedOutRefs)
        changes.set(outRefHex, null);
      for (const [outRefHex, output] of patch.upsertedOutRefs)
        changes.set(outRefHex, Buffer.from(output));
    },
  };
};
