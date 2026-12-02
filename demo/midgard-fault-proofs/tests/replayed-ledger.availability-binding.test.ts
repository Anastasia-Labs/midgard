/**
 * The replayed ledger over retained payloads checked against the immutable
 * `da_commitment` and optional `availability_challenge` their block's
 * state-queue node carries (`retainedPayloadReplaySource` with `availability`,
 * through `SDK.daPayloadAvailabilityBinding` or a modular `@al-ft/midgard-da`
 * `DaReader`). The header does not commit every body section, so a source can
 * serve the canonical header over other bytes. A copy that does not match the
 * committed `da_commitment` is skipped for the next source within the same
 * fetch, and only a bound copy's replay is the block's.
 */
import { wrapDaPayload } from "@al-ft/midgard-core/da-payload-envelope";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import {
  CelestiaDaBackend,
  HttpCelestiaRpcAdapter,
  userNamespaceV0,
} from "@al-ft/midgard-da";
import { MockCelestiaServer } from "@al-ft/midgard-da/testing";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import type { Ledger } from "../src/ledger-store/index.js";
import {
  createLedgerStore,
  createMemoryLedgerStorage,
} from "../src/ledger-store/index.js";
import {
  createReplayedLedger,
  type ReplayedLedgerRefusal,
} from "../src/replayed-ledger.js";
import {
  type RetainedPayloadDaBinding,
  retainedPayloadReplaySource,
} from "../src/retained-payload-replay-source.js";
import type { RetainedDaPayloadSource } from "../src/transition-trace/fetch.admit-retained-da-provenance.js";
import { RetainedDaPayloadUnavailableError } from "../src/transition-trace/fetch.retained-da-payload-unavailable.js";
import { reconstructDaPayload } from "../src/transition-trace/reconstruct.reconstruct-da-payload.js";
import { plutusExecutionBlockFixture } from "./helpers/plutus-execution-block-fixture.js";
import { entriesRoot } from "./support/fixture-ledger.js";

const AUTHORITY: SDKDa.DaPayloadAvailabilityAuthority = {
  deploymentIdentity: "c7".repeat(28),
  responseGeometry: SDKDa.availabilityResponseGeometry({
    chunkByteLength: 4096,
    trancheByteLength: 64 * 1024,
    maxTrancheCount: 1024,
  }),
};

const envelope = (payload: SDKDa.DaPayload) =>
  wrapDaPayload(SDKDa.encodeDaPayload(payload), { mode: "identity" });

/**
 * A block spending one output of its predecessor's ledger (the store holds
 * that ledger), its envelope, and copies of its header. The block changes
 * the ledger, so its own root is never held before it is replayed.
 */
const blocks = async () => {
  const fixture = await plutusExecutionBlockFixture("passing");
  const { payload } = await reconstructDaPayload({
    payloadEnvelopeCbor: fixture.payloadEnvelopeCbor,
  });
  const honest = payload.block_body;
  /** The block's header over a body with `alter` applied. */
  const tampered = (alter: Partial<SDKDa.DaPayload["block_body"]>) =>
    envelope({ ...payload, block_body: { ...honest, ...alter } });
  // Preimages of no transaction beside the block's own: the header does not
  // commit this section.
  const strayPreimages = (txId: string) =>
    tampered({
      transaction_preimages: [
        ...honest.transaction_preimages,
        [txId, "00"] as [string, string],
      ].sort(([left], [right]) => (left < right ? -1 : left > right ? 1 : 0)),
    });
  // A block that does not open its own root: the bytes are canonical, the
  // transition is not.
  const header = { ...honest.header, utxosRoot: "99".repeat(32) };
  const headerHash = await Effect.runPromise(SDK.hashBlockHeader(header));
  return {
    headerHash: honest.header_hash,
    header: honest.header,
    predecessorEntries: fixture.predecessorEntries,
    honest: fixture.payloadEnvelopeCbor,
    stray: await strayPreimages("ab".repeat(32)),
    strayOther: await strayPreimages("cd".repeat(32)),
    fraud: {
      headerHash,
      header,
      bytes: await envelope({
        ...payload,
        block_body: { ...honest, header, header_hash: headerHash },
      }),
    },
  };
};

type Blocks = Awaited<ReturnType<typeof blocks>>;

const commitment = (headerHash: string, bytes: Uint8Array) =>
  SDKDa.buildDaAvailabilityCommitment({
    ...AUTHORITY,
    headerHash,
    payload: bytes,
  });
const committed = (
  headerHash: string,
  bytes: Uint8Array,
): RetainedPayloadDaBinding => ({
  daCommitment: SDKDa.daAvailabilityCommitmentHash(
    commitment(headerHash, bytes),
  ),
  availabilityChallenge: null,
});
const published = (
  headerHash: string,
  bytes: Uint8Array,
): RetainedPayloadDaBinding => ({
  daCommitment: SDKDa.daAvailabilityCommitmentHash(
    commitment(headerHash, bytes),
  ),
  availabilityChallenge: {
    Published: {
      terminal_commitment: SDKDa.daAvailabilityPublishedTerminalCommitment(
        commitment(headerHash, bytes),
      ),
    },
  },
});

/**
 * One ledger over `served` sources (by id), with the node's binding as set;
 * each `read` is one operation's view, as the watcher makes one per
 * classification or advance.
 */
const setup = async (
  b: Blocks,
  served: readonly (readonly [string, Buffer])[],
  initialBinding: RetainedPayloadDaBinding,
) => {
  const requests: string[] = [];
  const refusals: ReplayedLedgerRefusal[] = [];
  const node: { binding: RetainedPayloadDaBinding } = {
    binding: initialBinding,
  };
  const sources: RetainedDaPayloadSource[] = served.map(([id, bytes]) => ({
    sourceId: id,
    fetchPayloadByHeaderHash: async () => {
      requests.push(id);
      return {
        ok: true,
        sourceId: id,
        sourcePeerId: "peer",
        payloadEnvelopeCbor: Buffer.from(bytes),
        provenance: {
          trustClass: "public_or_permissionless_da",
          sourceId: `${id}/peer`,
          grade: "security",
        },
        attempts: [],
      };
    },
  }));
  const store = createLedgerStore(createMemoryLedgerStorage());
  await store.admit(b.predecessorEntries, b.header.prevUtxosRoot);
  const ledger = createReplayedLedger({
    store,
    onRefusal: (refusal) => refusals.push(refusal),
  });
  const headers = new Map([
    [b.headerHash, b.header],
    [b.fraud.headerHash, b.fraud.header],
  ]);
  const read = (
    headerHash: string,
    via: readonly RetainedDaPayloadSource[] = sources,
  ) => {
    const retained = retainedPayloadReplaySource({
      sources: via,
      availability: {
        binding: async () => node.binding,
        authority: () => AUTHORITY,
      },
    });
    return ledger.ledgerAt({
      headerAt: async (hash) => headers.get(hash),
      payloadAt: retained.payloadAt,
      materialFor: async (payload) => ({
        blockTimeMs: Number(payload.block_body.header.endTime),
        replayUserEvent: () => Effect.die("the block has no user event"),
        verifyForcedSource: () => Effect.die("the block has no forced order"),
      }),
      l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
      binding: retained.binding,
    })(headerHash);
  };
  return { node, read, sources, requests, refusals };
};

/** The root of the ledger a read served. */
const rootOf = async (read: Promise<Ledger | undefined>) => {
  const ledger = await read;
  if (ledger === undefined) throw new Error("the read served no ledger");
  return await entriesRoot(ledger);
};

describe("a retained payload against its node's availability commitment", () => {
  it("takes the next source's copy within one fetch when the first mismatches da_commitment", async () => {
    const b = await blocks();
    const h = await setup(
      b,
      [
        ["s0", b.stray],
        ["s1", b.honest],
      ],
      committed(b.headerHash, b.honest),
    );
    expect(await rootOf(h.read(b.headerHash))).toBe(b.header.utxosRoot);
    expect(h.requests).toEqual(["s0", "s1"]);
    expect(h.refusals).toEqual([]);
  });

  it("binds a Published node's copy by its terminal commitment", async () => {
    const b = await blocks();
    const h = await setup(
      b,
      [
        ["s0", b.stray],
        ["s1", b.honest],
      ],
      published(b.headerHash, b.honest),
    );
    expect(await rootOf(h.read(b.headerHash))).toBe(b.header.utxosRoot);
    expect(h.requests).toEqual(["s0", "s1"]);
    expect(h.refusals).toEqual([]);
  });

  it("refuses the block when the copy its commitment binds does not replay", async () => {
    const b = await blocks();
    const h = await setup(
      b,
      [
        ["s0", b.honest],
        ["s1", b.stray],
      ],
      committed(b.headerHash, b.stray),
    );
    expect(await h.read(b.headerHash)).toBeUndefined();
    expect(h.requests).toEqual(["s0", "s1"]);
    expect(h.refusals).toMatchObject([
      {
        headerHash: b.headerHash,
        kind: "replay-refused",
        detail: expect.stringContaining("preimage coverage mismatch"),
      },
    ]);
  });

  it("re-checks a copy another view captured first, and fetches past it", async () => {
    const b = await blocks();
    const h = await setup(
      b,
      [
        ["s0", b.stray],
        ["s1", b.honest],
      ],
      committed(b.headerHash, b.honest),
    );
    // A classification's own snapshot, which read the block before the
    // ledger did and holds no availability check of its own.
    const snapshot = retainedPayloadReplaySource({ sources: h.sources });
    await snapshot.payloadAt(b.headerHash);
    expect(await rootOf(h.read(b.headerHash, snapshot.sources))).toBe(
      b.header.utxosRoot,
    );
    expect(h.requests).toEqual(["s0", "s0", "s1"]);
    expect(h.refusals).toEqual([]);
  });

  it("reports the payload unavailable, not the block refused, when no source serves the bound copy", async () => {
    const b = await blocks();
    const h = await setup(
      b,
      [
        ["s0", b.stray],
        ["s1", b.strayOther],
      ],
      committed(b.headerHash, b.honest),
    );
    await expect(h.read(b.headerHash)).rejects.toBeInstanceOf(
      RetainedDaPayloadUnavailableError,
    );
    expect(h.requests).toEqual(["s0", "s1"]);
    expect(h.refusals).toEqual([]);
  });

  it("refuses a committed block that does not open its root", async () => {
    const b = await blocks();
    const h = await setup(
      b,
      [["s0", b.fraud.bytes]],
      committed(b.fraud.headerHash, b.fraud.bytes),
    );
    // The unchecked replayed ledger is the honest block's.
    expect(await rootOf(h.read(b.fraud.headerHash))).toBe(b.header.utxosRoot);
    expect(h.requests).toEqual(["s0"]);
    expect(h.refusals).toMatchObject([
      { headerHash: b.fraud.headerHash, kind: "root-mismatch" },
    ]);
  });

  it("replays a block via modular CelestiaDaBackend DaReader against MockCelestiaServer", async () => {
    const b = await blocks();
    const mock = new MockCelestiaServer();
    await mock.start();
    try {
      const namespace = userNamespaceV0(Buffer.from("midgard1"));
      const celestia = new CelestiaDaBackend({
        deploymentIdentity: AUTHORITY.deploymentIdentity,
        verifierScriptHash: "aa".repeat(28),
        namespace,
        maxEnvelopeBytes: 2 * 1024 * 1024,
        rpc: new HttpCelestiaRpcAdapter({ url: mock.url }),
      });
      const proof = await celestia.publish({
        headerHash: b.headerHash,
        payloadEnvelopeCbor: b.honest,
      });
      const store = createLedgerStore(createMemoryLedgerStorage());
      await store.admit(b.predecessorEntries, b.header.prevUtxosRoot);
      const refusals: ReplayedLedgerRefusal[] = [];
      const ledger = createReplayedLedger({
        store,
        onRefusal: (refusal) => refusals.push(refusal),
      });
      const retained = retainedPayloadReplaySource({
        daReader: celestia,
        availability: {
          binding: async () => ({
            daCommitment: proof.daCommitment.toString("hex"),
            availabilityChallenge: null,
          }),
        },
      });
      const replayed = await ledger.ledgerAt({
        headerAt: async (hash) =>
          hash === b.headerHash ? b.header : undefined,
        payloadAt: retained.payloadAt,
        materialFor: async (payload) => ({
          blockTimeMs: Number(payload.block_body.header.endTime),
          replayUserEvent: () => Effect.die("the block has no user event"),
          verifyForcedSource: () => Effect.die("the block has no forced order"),
        }),
        l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
        binding: retained.binding,
      })(b.headerHash);
      expect(await rootOf(Promise.resolve(replayed))).toBe(b.header.utxosRoot);
      expect(refusals).toEqual([]);
    } finally {
      await mock.close();
    }
  });
});
