import { wrapDaPayload } from "@al-ft/midgard-core/da-payload-envelope";
import {
  DaRequestResponseProtocol,
  daRequestResponseProtocolId,
  decodeDaPayloadByHeaderRequestCbor,
  encodeDaMetadataByHeaderResponseCbor,
  encodeDaPayloadByHeaderResponseCbor,
} from "@al-ft/midgard-core/da-transport";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { Clock, Effect } from "effect";
import { afterEach, expect, it, vi } from "vitest";

import {
  fetchForeignRetainedDa,
  FOREIGN_DA_RETRY_BASE_MS,
  foreignDaFetchMemo,
} from "../src/da/foreign-retained-da.js";
import type { DaProducerPublicationManifest } from "../src/da/libp2p-producer.parse-committee-peers.js";
import * as Manifest from "../src/da/libp2p-producer.parse-da-producer-publication-manifest.js";
import * as Publication from "../src/da/libp2p-producer.publication-transport.js";
import { ContractDeploymentIdentity } from "../src/services/midgard-contracts.make-midgard-contract-runtime.js";
import { sha256 } from "../src/sha256.js";
import { withBuiltValidationTracePair } from "./foreign-block-import.fixture.js";
import { normalFixture } from "./foreign-block-import.normal-fixture.js";
import {
  attested,
  AVAILABILITY,
} from "./landed-blocks-replay-foreign.availability.js";

const manifest: DaProducerPublicationManifest = {
  deploymentFingerprint: "de".repeat(28),
  localPrivateKeySource: "seed:" + "ef".repeat(32),
  threshold: 1,
  requestTimeoutMs: 100,
  retentionDays: 15,
  maxPayloadBytes: 16 * 1024 * 1024,
  maxInlineResponseBytes: 1024 * 1024,
  maxChunkBytes: 64 * 1024,
  maxStreamsPerPeer: 1,
  maxGossipMessageBytes: 1024,
  listenMultiaddrs: [],
  announceMultiaddrs: [],
  bootstrapMultiaddrs: [],
  committeePeers: [0, 1].map((index) => ({
    signerIndex: index,
    daVkey: (index === 0 ? "ab" : "ac").repeat(32),
    peerId: `fabricated-committee-${index}`,
    multiaddrs: [],
    roles: ["committee"],
  })),
};
const identity = ContractDeploymentIdentity.make({
  kind: "manifest",
  hubOraclePolicyId: manifest.deploymentFingerprint,
});
/** The binding of `payload`'s queue node: every committed node carries one. */
const bindingOf = async (payload: SDKDa.DaPayload) => ({
  ...(await attested(payload)),
  authority: () => AVAILABILITY,
});
const acquire = async (payload: SDKDa.DaPayload) =>
  Effect.runPromise(
    Effect.either(
      fetchForeignRetainedDa(
        payload.block_body.header_hash,
        payload.block_body.header,
        { binding: await bindingOf(payload) },
      ),
    ).pipe(Effect.provideService(ContractDeploymentIdentity, identity)),
  );
const envelope = (payload: SDKDa.DaPayload) =>
  wrapDaPayload(SDKDa.encodeDaPayload(payload), { mode: "identity" });

const transport = (material: (peerIndex: number) => Buffer | undefined) => {
  vi.spyOn(
    Manifest,
    "loadDaProducerPublicationManifestFromEnv",
  ).mockResolvedValue(manifest);
  const requests: number[] = [];
  const get = vi
    .spyOn(Publication, "getPublicationTransport")
    .mockResolvedValue({
      localPeerId: () => "fabricated-outbound-client",
      sign: () => Buffer.alloc(64),
      publish: async () => ({ recipients: [] }),
      request: async (peer, protocol, bytes) => {
        const request = decodeDaPayloadByHeaderRequestCbor(bytes);
        expect(request.deploymentFingerprint.toString("hex")).toBe(
          manifest.deploymentFingerprint,
        );
        if (
          protocol ===
          daRequestResponseProtocolId(
            manifest.deploymentFingerprint,
            DaRequestResponseProtocol.payloadByHeader,
          )
        ) {
          const signerIndex = manifest.committeePeers.findIndex(
            (committee) => committee.peerId === peer.peerId,
          );
          requests.push(signerIndex);
          const payloadBytes = material(signerIndex);
          return encodeDaPayloadByHeaderResponseCbor({
            status: payloadBytes === undefined ? "not_found" : "found_inline",
            headerHash: request.headerHash,
            payloadHash:
              payloadBytes === undefined ? null : sha256(payloadBytes),
            payloadBytes: payloadBytes ?? null,
            chunkManifest: null,
            reasonCode: null,
          });
        }
        expect(protocol).toBe(
          daRequestResponseProtocolId(
            manifest.deploymentFingerprint,
            DaRequestResponseProtocol.metadataByHeader,
          ),
        );
        return encodeDaMetadataByHeaderResponseCbor({
          ...Manifest.emptyRetainedPayloadMetadataResponse(request.headerHash),
          status: "not_found",
        });
      },
    });
  return { requests, get };
};

afterEach(() => vi.restoreAllMocks());

it("acquires canonical-header-bound bytes from a configured committee without an optional retrieval role", async () => {
  const { payload } = await normalFixture();
  const bytes = await envelope(payload);
  const t = transport(() => bytes);
  const result = await acquire(payload);
  expect(result._tag).toBe("Right");
  if (result._tag === "Right") expect(result.right.payloadBytes).toEqual(bytes);
  expect(t.requests).toEqual([0]);
});

it("accepts an honest block with a transaction whose header pins the validation-trace pair to the empty tree", async () => {
  const { payload } = await normalFixture();
  expect(payload.block_body.header.validationTracesRoot).toBe(
    SDK.EMPTY_MERKLE_TREE_ROOT,
  );
  expect(payload.block_body.header.validationTraceCount).toBe(0n);
  expect(payload.block_body.validation_traces).toHaveLength(1);
  const bytes = await envelope(payload);
  transport(() => bytes);
  const result = await acquire(payload);
  if (result._tag === "Left") throw result.left;
  expect(result.right.payloadBytes).toEqual(bytes);
});

it("refuses a peer block whose header commits its built validation-trace pair", async () => {
  const payload = await withBuiltValidationTracePair(
    (await normalFixture()).payload,
  );
  const bytes = await envelope(payload);
  const t = transport(() => bytes);
  const result = await acquire(payload);
  expect(result._tag).toBe("Left");
  expect(t.requests).toEqual([0, 1]);
});

it("refuses a self-consistent peer envelope whose body differs from canonical commitments", async () => {
  const { payload } = await normalFixture();
  const substituted = await envelope({
    ...payload,
    block_body: { ...payload.block_body, transactions: [] },
  });
  const canonical = await envelope(payload);
  const t = transport((index) => (index === 0 ? substituted : canonical));
  const result = await acquire(payload);
  expect(result._tag).toBe("Right");
  if (result._tag === "Right")
    expect(result.right.payloadBytes).toEqual(canonical);
  expect(t.requests).toEqual([0, 1]);
});

it("returns typed missing when every configured public source is unavailable", async () => {
  const { payload } = await normalFixture();
  const t = transport(() => undefined);
  const result = await acquire(payload);
  expect(result._tag).toBe("Left");
  if (result._tag === "Left")
    expect(result.left).toMatchObject({
      reason: "missing",
      foreignHeaderHash: payload.block_body.header_hash,
    });
  expect(t.requests).toEqual([0, 1]);
});

it("refuses a publication manifest from another deployment before opening transport", async () => {
  const { payload } = await normalFixture();
  const bytes = await envelope(payload);
  const t = transport(() => bytes);
  vi.mocked(
    Manifest.loadDaProducerPublicationManifestFromEnv,
  ).mockResolvedValue({
    ...manifest,
    deploymentFingerprint: "ff".repeat(28),
  });
  const result = await acquire(payload);
  expect(result._tag).toBe("Left");
  if (result._tag === "Left")
    expect(result.left).toMatchObject({ reason: "missing" });
  expect(t.get).not.toHaveBeenCalled();
});

/** A clock that reads `time.ms`, so the memo is driven without sleeping. */
const time = { ms: 0 };
const fixedClock: Clock.Clock = {
  [Clock.ClockTypeId]: Clock.ClockTypeId,
  unsafeCurrentTimeMillis: () => time.ms,
  currentTimeMillis: Effect.sync(() => time.ms),
  unsafeCurrentTimeNanos: () => BigInt(time.ms) * 1_000_000n,
  currentTimeNanos: Effect.sync(() => BigInt(time.ms) * 1_000_000n),
  sleep: () => Effect.void,
};

it("backs off a header whose fetch failed, asking no peer before its next attempt, and forgets it once fetched", async () => {
  const { payload } = await normalFixture();
  const bytes = await envelope(payload);
  let serve = false;
  const t = transport(() => (serve ? bytes : undefined));
  const fetchDa = foreignDaFetchMemo();
  const binding = await bindingOf(payload);
  const fetch = () =>
    Effect.runPromise(
      Effect.either(
        fetchDa(
          payload.block_body.header_hash,
          payload.block_body.header,
          binding,
        ),
      ).pipe(
        Effect.provideService(ContractDeploymentIdentity, identity),
        Effect.withClock(fixedClock),
      ),
    );
  time.ms = 1_000_000;
  expect((await fetch())._tag).toBe("Left");
  expect(t.requests).toEqual([0, 1]);
  // Within the first backoff: missing at once, no peer asked.
  time.ms += FOREIGN_DA_RETRY_BASE_MS - 1;
  const early = await fetch();
  expect(early._tag).toBe("Left");
  if (early._tag === "Left")
    expect(early.left).toMatchObject({
      reason: "missing",
      detail: expect.stringContaining("backs off 1 ms after 1 failed attempts"),
    });
  expect(t.requests).toEqual([0, 1]);
  // Due: asked again; a second failure doubles the wait.
  time.ms += 1;
  expect((await fetch())._tag).toBe("Left");
  expect(t.requests).toEqual([0, 1, 0, 1]);
  time.ms += 2 * FOREIGN_DA_RETRY_BASE_MS - 1;
  expect((await fetch())._tag).toBe("Left");
  expect(t.requests).toHaveLength(4);
  // Due again, and served: fetched, and the header is forgotten.
  time.ms += 1;
  serve = true;
  expect((await fetch())._tag).toBe("Right");
  expect(t.requests).toHaveLength(5);
  expect((await fetch())._tag).toBe("Right");
  expect(t.requests).toHaveLength(6);
});

it("asks the next peer within the fetch when a body differs from the attested commitment", async () => {
  const { payload } = await normalFixture();
  // The same body recompressed: other bytes under the same header.
  const variant = await wrapDaPayload(SDKDa.encodeDaPayload(payload), {
    mode: "zstd",
  });
  const canonical = await envelope(payload);
  const t = transport((index) => (index === 0 ? variant : canonical));
  const result = await Effect.runPromise(
    Effect.either(
      fetchForeignRetainedDa(
        payload.block_body.header_hash,
        payload.block_body.header,
        { binding: await bindingOf(payload) },
      ),
    ).pipe(Effect.provideService(ContractDeploymentIdentity, identity)),
  );
  if (result._tag === "Left") throw result.left;
  expect(result.right).toMatchObject({ bound: true, peer: 1 });
  expect(result.right.payloadBytes).toEqual(canonical);
  expect(t.requests).toEqual([0, 1]);
});

it("starts a header's next fetch at the peer after one whose copy was refused", async () => {
  const { payload } = await normalFixture();
  const bytes = await envelope(payload);
  const t = transport(() => bytes);
  const fetchDa = foreignDaFetchMemo();
  const binding = await bindingOf(payload);
  const fetch = () =>
    Effect.runPromise(
      fetchDa(
        payload.block_body.header_hash,
        payload.block_body.header,
        binding,
      ).pipe(
        Effect.provideService(ContractDeploymentIdentity, identity),
        Effect.withClock(fixedClock),
      ),
    );
  expect(await fetch()).toMatchObject({ peer: 0 });
  fetchDa.refuse(payload.block_body.header_hash, 0);
  expect(await fetch()).toMatchObject({ peer: 1 });
  fetchDa.refuse(payload.block_body.header_hash, 1);
  expect(await fetch()).toMatchObject({ peer: 0 });
  expect(t.requests).toEqual([0, 1, 0]);
});
