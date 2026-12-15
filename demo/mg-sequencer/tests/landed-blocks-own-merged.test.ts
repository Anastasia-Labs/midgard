/**
 * This node's own landed block once it is merged, processed against stub
 * ports on the node database: it folds into `confirmed_ledger` once the
 * rebase applied it, once, whether the merge fiber folded it first or not,
 * and waits for that rebase until then.
 */

import * as SDK from "@al-ft/midgard-sdk/core";
import { SqlClient } from "@effect/sql";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import {
  foldMerge,
  retrieveMergeLinks,
} from "../src/landed-blocks/confirmed-merges.js";
import { LANDED_BLOCK_REBASE_PENDING } from "../src/landed-blocks/holds.js";
import { processLandedQueue } from "../src/landed-blocks/process.js";
import {
  Frontier,
  markApplied,
  retrieveRows,
} from "../src/landed-blocks/store.js";
import { withFollowerWrite } from "../src/services/follower-write-gate.js";
import {
  AFTER_A,
  confirmedAt,
  confirmedKeys,
  fixture,
  GENESIS,
  harness,
  inInstalledNode,
  ports,
  queueOf,
  sortedKeys,
} from "./landed-blocks-own.fixture.js";

describe("merged own landed blocks", () => {
  it("folds a merged own block into confirmed_ledger once the rebase applied it, and not before", async () => {
    const { a, genesisState, journalA } = await fixture();
    const state = harness();
    state.journals.set(a.hash, journalA);
    const merged = queueOf(confirmedAt(a, ""), []);
    await inInstalledNode(state)(
      Effect.gen(function* () {
        yield* processLandedQueue(ports(state), queueOf(genesisState, [a]));
        // Merged, but not applied by the rebase yet: the fold waits for it.
        const pending = yield* processLandedQueue(ports(state), merged);
        expect(pending?.reason).toBe(LANDED_BLOCK_REBASE_PENDING);
        expect((yield* Frontier.retrieve)?.headerHash).toBe(
          SDK.GENESIS_HEADER_HASH,
        );
        expect(yield* confirmedKeys).toEqual(sortedKeys(GENESIS));
        expect((yield* retrieveMergeLinks).size).toBe(0);

        // What the rebase marks once it applied `a` (the fixture's never runs).
        yield* markApplied([a.hash]);
        expect(yield* processLandedQueue(ports(state), merged)).toBeUndefined();
        expect(yield* Frontier.retrieve).toEqual({
          headerHash: a.hash,
          utxosRoot: a.header.utxosRoot,
        });
        expect(yield* confirmedKeys).toEqual(sortedKeys(AFTER_A));
        expect(yield* retrieveRows).toHaveLength(0);
        expect(state.replays).toHaveLength(0);
        // The fold is retained, with the merge that made `a` the root.
        expect((yield* retrieveMergeLinks).get(a.hash)?.merge).toEqual({
          slot: 0,
          outRef: merged.root!.outRef,
        });
      }),
    );
  }, 120_000);

  it("passes a merged own block the merge fiber already folded without folding it again", async () => {
    const { a, genesisState, journalA } = await fixture();
    const state = harness();
    state.journals.set(a.hash, journalA);
    const merged = queueOf(confirmedAt(a, ""), []);
    await inInstalledNode(state)(
      Effect.gen(function* () {
        yield* processLandedQueue(ports(state), queueOf(genesisState, [a]));
        yield* markApplied([a.hash]);
        // The merge fiber folded it first, through the same fold, with no
        // merge point (it reads no queue history).
        const [row] = yield* retrieveRows;
        yield* withFollowerWrite(
          Effect.gen(function* () {
            const sql = yield* SqlClient.SqlClient;
            yield* sql.withTransaction(foldMerge(row!, null));
          }),
        );
        expect((yield* retrieveMergeLinks).get(a.hash)?.merge).toBeNull();
        expect(yield* processLandedQueue(ports(state), merged)).toBeUndefined();
        expect((yield* Frontier.retrieve)?.headerHash).toBe(a.hash);
        expect(yield* confirmedKeys).toEqual(sortedKeys(AFTER_A));
        // Landed processing fills in its merge point.
        expect((yield* retrieveMergeLinks).get(a.hash)?.merge).toEqual({
          slot: 0,
          outRef: merged.root!.outRef,
        });
      }),
    );
  }, 120_000);
});
