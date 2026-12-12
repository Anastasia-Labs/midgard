/**
 * The DA client's sealed-block store on Postgres (`BlockManifestsDB`),
 * through the Promise interface the client is given:
 *
 * - a stored manifest reads back, storing it again is a no-op, and a
 *   different manifest for a stored header is refused;
 * - a block's blob rows are its manifest's list, in order;
 * - `named` returns the asked ids some stored manifest names;
 * - `unlanded` returns the own blocks whose derived status is unlanded,
 *   including one a rollback took off the chain, and no fetched block.
 */
import {
  DA_BLOB_ID_LENGTH,
  DA_BLOCK_MAX_BLOBS,
} from "@al-ft/midgard-core/da-blob";
import { encodeDaBlockManifest } from "@al-ft/midgard-core/da-messages";
import {
  DA_DEPLOYMENT_FINGERPRINT_LENGTH,
  DA_HEADER_HASH_LENGTH,
} from "@al-ft/midgard-core/da-transport";
import * as SDK from "@al-ft/midgard-sdk/core";
import { SqlClient } from "@effect/sql";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import { BlockManifestsDB, BlockRetentionDB } from "../src/database/index.js";
import { deleteRows, setState } from "../src/landed-blocks/store.js";
import type { Database } from "../src/services/database.js";
import { countsFromLengths, headerFor } from "./da-payload.record.js";
import { land, ownLandedRow, retainFold } from "./helpers/own-block-facts.js";
import { inNode } from "./landed-blocks-own.fixture.js";
import { deterministicFixtureBytes } from "./utils.js";

const headerHash = (label: string) =>
  deterministicFixtureBytes(
    `block-manifests:header:${label}`,
    DA_HEADER_HASH_LENGTH,
  );
const blobId = (label: string) =>
  deterministicFixtureBytes(`block-manifests:blob:${label}`, DA_BLOB_ID_LENGTH);
const hex = (bytes: Uint8Array) => Buffer.from(bytes).toString("hex");

/** A manifest of a block `label` naming `blobIds`, in order. */
const manifestOf = (label: string, blobIds: readonly Buffer[]) =>
  encodeDaBlockManifest({
    deploymentFingerprint: Buffer.alloc(DA_DEPLOYMENT_FINGERPRINT_LENGTH, 7),
    header: Buffer.from(
      Data.to(
        headerFor(
          {
            utxosRoot: hex(blobId(label)),
            depositsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
            withdrawalsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
            transactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
            forcedTransactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
            transitionTraceRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
            validationTracesRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
            eventToStepRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
          },
          countsFromLengths({}),
        ),
        SDK.Header,
      ),
      "hex",
    ),
    blobs: blobIds.map((id) => ({ blobId: id, byteLength: 1 })),
  });

/** The store the client is given, over the test database. */
const sealedBlocks = Effect.map(Effect.context<Database>(), (services) =>
  BlockManifestsDB.sealedBlockStore(services, (slot) => slot * 1000),
);

const awaited = <A>(promise: () => Promise<A>) =>
  Effect.tryPromise({ try: promise, catch: (cause) => cause });

/** Stores the manifest of own block `label`, naming `blobIds`; returns its
 * header hash and manifest. */
const seal = (label: string, blobIds: readonly Buffer[]) =>
  Effect.gen(function* () {
    const store = yield* sealedBlocks;
    const block = {
      header: headerHash(label),
      manifest: manifestOf(label, blobIds),
    };
    yield* awaited(() => store.put(block.header, block.manifest));
    return block;
  });

/** A distinct landed parent per block: one processed child per parent. */
const parentOf = (label: string) => hex(headerHash(`parent:${label}`));

describe("the sealed-block store on Postgres", () => {
  it("reads a stored manifest back, and nothing for a header it does not hold", () =>
    inNode(
      Effect.gen(function* () {
        const store = yield* sealedBlocks;
        const block = yield* seal("stored", [blobId("a")]);
        const read = yield* awaited(() => store.get(block.header));
        expect(Buffer.from(read!).equals(block.manifest)).toBe(true);
        expect(
          yield* awaited(() => store.get(headerHash("absent"))),
        ).toBeUndefined();
      }),
    ));

  it("takes the same manifest twice and refuses a different one", () =>
    inNode(
      Effect.gen(function* () {
        const store = yield* sealedBlocks;
        const block = yield* seal("twice", [blobId("a")]);
        yield* awaited(() => store.put(block.header, block.manifest));
        const other = manifestOf("other", [blobId("b")]);
        const refused = yield* Effect.flip(
          awaited(() => store.put(block.header, other)),
        );
        expect(String(refused)).toContain(
          "Refusing a different manifest for a stored block",
        );
        const read = yield* awaited(() => store.get(block.header));
        expect(Buffer.from(read!).equals(block.manifest)).toBe(true);
      }),
    ));

  it("stores a block's blob rows as its manifest lists them, for 1 and 256 blobs", () =>
    inNode(
      Effect.gen(function* () {
        const sql = yield* SqlClient.SqlClient;
        for (const count of [1, DA_BLOCK_MAX_BLOBS]) {
          const ids = Array.from({ length: count }, (_, at) =>
            blobId(`${count.toString()}:${at.toString()}`),
          );
          const block = yield* seal(`blobs:${count.toString()}`, ids);
          const rows = yield* sql<{ position: number; blob_id: Buffer }>`
            SELECT position, blob_id FROM node_block_manifest_blobs
            WHERE header_hash = ${block.header} ORDER BY position`;
          expect(rows.map((row) => row.position)).toEqual(
            ids.map((_, at) => at),
          );
          expect(rows.map((row) => hex(row.blob_id))).toEqual(ids.map(hex));
        }
      }),
    ));

  it("names the asked ids a stored manifest lists, in one block or two, and no other", () =>
    inNode(
      Effect.gen(function* () {
        const store = yield* sealedBlocks;
        const [inOne, inTwo, inNone] = ["one", "two", "none"].map(blobId);
        yield* seal("first", [inOne!, inTwo!]);
        yield* seal("second", [inTwo!]);
        expect(yield* awaited(() => store.named([]))).toEqual([]);
        expect(yield* awaited(() => store.named([inNone!]))).toEqual([]);
        const named = yield* awaited(() =>
          store.named([inNone!, inTwo!, inOne!]),
        );
        expect(named.map(hex)).toEqual([hex(inTwo!), hex(inOne!)]);
      }),
    ));

  it("expires a never-landed seal at the final slot, pausing for undecoded queue rows", () =>
    inNode(
      Effect.gen(function* () {
        const sql = yield* SqlClient.SqlClient;
        const block = yield* seal("never-landed", [blobId("never-landed")]);
        const prune = (finalThroughTime: Date) =>
          BlockRetentionDB.pruneBeyondRetention({
            challengeableCutoff: new Date(0),
            retentionCutoff: new Date(0),
            view: {
              confirmedHeadHash: headerHash("another"),
              finalThroughHeight: 1,
              finalThroughTime,
            },
            hubOraclePolicyId: "ab".repeat(28),
          });
        // The header's slot 0 runs through millisecond 999.
        expect(yield* prune(new Date(998))).toBe(0);
        yield* sql`INSERT INTO node_l1_state_queue_outputs (tx_hash,output_index,kind,problems,from_slot,to_slot)
        VALUES (${Buffer.alloc(32, 4)},0,'invalid','[]',1,2)`;
        expect(yield* prune(new Date(999))).toBe(0);
        yield* sql`DELETE FROM node_l1_state_queue_outputs WHERE kind='invalid'`;
        expect(yield* prune(new Date(999))).toBe(1);
        expect(yield* BlockManifestsDB.get(block.header)).toBeUndefined();
      }),
    ));

  it("lists the own blocks whose status is unlanded, and no fetched block", () =>
    inNode(
      Effect.gen(function* () {
        const sql = yield* SqlClient.SqlClient;
        const store = yield* sealedBlocks;
        const [never, , folded, deleted, removed] = yield* Effect.forEach(
          ["never", "landed", "folded", "deleted", "removed"],
          (label) => seal(label, [blobId(label)]),
        );
        const fetched = {
          header: headerHash("fetched"),
          manifest: manifestOf("fetched", [blobId("fetched")]),
        };
        yield* sql`INSERT INTO node_block_manifests (header_hash, manifest, origin, block_time)
          VALUES (${fetched.header}, ${fetched.manifest}, 'fetched',NOW())`;
        yield* land(
          ownLandedRow(hex(headerHash("landed")), parentOf("landed")),
        );
        // The rollbacks below take applied landings off the chain.
        for (const label of ["deleted", "removed"])
          yield* land(
            ownLandedRow(hex(headerHash(label)), parentOf(label), {
              applied: true,
            }),
          );
        yield* retainFold(hex(folded!.header), parentOf("folded"));
        const unlanded = awaited(() => store.unlanded()).pipe(
          Effect.map((manifests) => manifests.map(hex).sort()),
        );
        const manifestsOf = (...blocks: { manifest: Buffer }[]) =>
          blocks.map((block) => hex(block.manifest)).sort();
        expect(yield* unlanded).toEqual(manifestsOf(never!));
        // A rollback takes a landing off the chain: its row is deleted, or
        // moved to `removed` until the rebase reverts it.
        yield* deleteRows([hex(deleted!.header)]);
        yield* setState([hex(removed!.header)], "removed");
        expect(yield* unlanded).toEqual(
          manifestsOf(never!, deleted!, removed!),
        );
      }),
    ));
});
