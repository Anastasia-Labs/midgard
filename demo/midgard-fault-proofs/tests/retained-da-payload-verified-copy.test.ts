import { daBlobId } from "@al-ft/midgard-core/da-blob";
import { encodeDaBlockManifest } from "@al-ft/midgard-core/da-messages";
import { DaRequestResponseProtocol } from "@al-ft/midgard-core/da-transport";
import { encodeHeaderCbor } from "@al-ft/midgard-sdk/core";
import { beforeAll, describe, expect, it } from "vitest";

import type {
  RetainedDaLibp2pTransport,
  RetainedDaPayloadSource,
  RetainedDaPayloadVerifier,
} from "../src/transition-trace/fetch.admit-retained-da-provenance.js";
import { DaBlobRetainedDaSource } from "../src/transition-trace/fetch.da-blob-retained-da-source.js";
import { fetchRetainedDaPayloadByHeaderHash } from "../src/transition-trace/fetch.retained-block.js";
import { isRetainedDaPayloadUnavailableError } from "../src/transition-trace/fetch.retained-da-payload-unavailable.js";
import { rememberingRetainedDaPayloadVerifier } from "../src/transition-trace/fetch.verify-retained-da-payload.js";
import { buildPayloadFixture } from "./transition-trace-challenger.build-payload-fixture.js";

type Fixture = Awaited<ReturnType<typeof buildPayloadFixture>>;

let requested: Fixture;
let other: Fixture;

beforeAll(async () => {
  requested = await buildPayloadFixture({});
  // A well-formed copy of some other block, whose hash a peer may claim.
  other = await buildPayloadFixture({ deposits: [["01", "02"]] });
  expect(other.payloadEnvelopeCbor).not.toEqual(requested.payloadEnvelopeCbor);
  expect(other.headerHash).not.toBe(requested.headerHash);
});

/** Serves `bytes` on every call, as one public peer would. */
const servingSource = (
  sourceId: string,
  bytes: () => Buffer,
): RetainedDaPayloadSource & { readonly calls: () => number } => {
  let calls = 0;
  return {
    sourceId,
    calls: () => calls,
    fetchPayloadByHeaderHash: async () => {
      calls += 1;
      return {
        ok: true as const,
        provenance: {
          trustClass: "public_or_permissionless_da" as const,
          sourceId: `${sourceId}/peer`,
          grade: "security" as const,
        },
        sourceId,
        sourcePeerId: "peer",
        payloadEnvelopeCbor: Buffer.from(bytes()),
        attempts: [],
      };
    },
  };
};

const fetchFrom = (
  sources: readonly RetainedDaPayloadSource[],
  verifyPayload?: RetainedDaPayloadVerifier,
) =>
  fetchRetainedDaPayloadByHeaderHash({
    headerHash: requested.headerHash,
    sources,
    retries: 1,
    ...(verifyPayload === undefined ? {} : { verifyPayload }),
  });

/** Refuses the other block's copy, as a verifier bound to the requested
 * block's availability commitment would. */
const refusesOther: RetainedDaPayloadVerifier = async (payload) =>
  payload.equals(other.payloadEnvelopeCbor)
    ? { ok: false, reason: "payload does not match the attested commitment" }
    : { ok: true };

type PeerServes =
  | "not_found"
  | {
      readonly bytes: () => Buffer;
      readonly wrongHeader?: boolean;
    };

/** One libp2p source over scripted peers, logging payload requests in order. */
const libp2pSource = (served: Readonly<Record<string, PeerServes>>) => {
  const requests: string[] = [];
  const transport: RetainedDaLibp2pTransport = {
    request: async ({ peer, protocol, payload }) => {
      const serves = served[peer.peerId]!;
      if (protocol === DaRequestResponseProtocol.manifestByHeader)
        requests.push(peer.peerId);
      if (serves === "not_found") return Buffer.alloc(0);
      const bytes = serves.bytes();
      const blobId = daBlobId(bytes);
      if (protocol === DaRequestResponseProtocol.blobById) {
        return blobId.equals(payload) ? bytes : Buffer.alloc(0);
      }
      return encodeDaBlockManifest({
        deploymentFingerprint: Buffer.alloc(28, 0x11),
        header: encodeHeaderCbor(
          serves.wrongHeader === true ? other.header : requested.header,
        ),
        blobs: [{ blobId, byteLength: bytes.length }],
      });
    },
  };
  const source = new DaBlobRetainedDaSource({
    sourceId: "committee-libp2p",
    deploymentFingerprint: "11".repeat(28),
    peers: Object.keys(served).map((peerId) => ({ peerId })),
    transport,
  });
  return { source, payloadRequests: () => [...requests] };
};

describe("retained-DA payload fetch keeps trying until a copy verifies", () => {
  it("skips a peer serving bytes that do not decode and returns the honest copy", async () => {
    const malformed = servingSource("public-malformed", () =>
      Buffer.from("d87980", "hex"),
    );
    const honest = servingSource(
      "public-honest",
      () => requested.payloadEnvelopeCbor,
    );
    const fetched = await fetchFrom([malformed, honest]);
    expect(fetched.sourceId).toBe("public-honest");
    expect(
      fetched.payloadEnvelopeCbor.equals(requested.payloadEnvelopeCbor),
    ).toBe(true);
    // The bad copy is a failed attempt with its reason, never retried.
    expect(malformed.calls()).toBe(1);
    expect(fetched.attempts).toEqual([
      expect.objectContaining({
        sourceId: "public-malformed",
        status: "failed_verification",
        detail: expect.stringContaining("malformed payload"),
      }),
    ]);
  });

  it("fails with a typed unavailable error naming each refusal when every copy is refused", async () => {
    const wrong = servingSource(
      "public-wrong",
      () => other.payloadEnvelopeCbor,
    );
    const malformed = servingSource("public-malformed", () =>
      Buffer.from("d87980", "hex"),
    );
    const failure = await fetchFrom([wrong, malformed], refusesOther).catch(
      (error: unknown) => error,
    );
    expect(isRetainedDaPayloadUnavailableError(failure)).toBe(true);
    expect(failure).toMatchObject({
      code: "fetchFailed",
      reason: "payloadUnavailable",
      headerHash: requested.headerHash,
      // No source said anything about the requested payload itself.
      availability: "unreachable",
    });
    const message = (failure as Error).message;
    expect(message).toContain("public-wrong/peer");
    expect(message).toContain("does not match the attested commitment");
    expect(message).toContain("public-malformed/peer");
    expect(message).toContain("malformed payload");
    expect(wrong.calls()).toBe(1);
    expect(malformed.calls()).toBe(1);
  });

  it("makes no extra request when the first copy verifies", async () => {
    const honest = servingSource(
      "public-honest",
      () => requested.payloadEnvelopeCbor,
    );
    const unused = servingSource("public-unused", () => {
      throw new Error("must not be asked");
    });
    const fetched = await fetchFrom([honest, unused]);
    expect(fetched.sourceId).toBe("public-honest");
    expect(fetched.attempts).toEqual([]);
    expect(honest.calls()).toBe(1);
    expect(unused.calls()).toBe(0);
  });

  it("rechecks changed response bytes without repeating unchanged verification", async () => {
    const bytes = Buffer.from(requested.payloadEnvelopeCbor);
    let checks = 0;
    const verify = rememberingRetainedDaPayloadVerifier(async (payload) => {
      checks++;
      return payload.equals(requested.payloadEnvelopeCbor)
        ? { ok: true }
        : { ok: false, reason: "wrong bytes" };
    });

    expect((await verify(bytes)).ok).toBe(true);
    expect((await verify(bytes)).ok).toBe(true);
    expect(checks).toBe(1);

    bytes.fill(0);
    expect((await verify(bytes)).ok).toBe(false);
    expect(checks).toBe(2);
  });

  it("returns the verified snapshot when a source reuses its response buffer", async () => {
    const source = servingSource("public", () => requested.payloadEnvelopeCbor);
    const fetched = await fetchFrom(
      [
        {
          sourceId: source.sourceId,
          fetchPayloadByHeaderHash: async (hash, options) => {
            const response = await source.fetchPayloadByHeaderHash(
              hash,
              options,
            );
            if (response.ok) {
              await options!.verifyPayload!(response.payloadEnvelopeCbor);
              response.payloadEnvelopeCbor.fill(0);
            }
            return response;
          },
        },
      ],
      refusesOther,
    );
    expect(fetched.payloadEnvelopeCbor).toEqual(requested.payloadEnvelopeCbor);
  });

  it("moves past a peer whose copy the verifier refuses inside one libp2p source", async () => {
    const { source, payloadRequests } = libp2pSource({
      "peer-wrong": { bytes: () => other.payloadEnvelopeCbor },
      "peer-honest": { bytes: () => requested.payloadEnvelopeCbor },
    });
    const fetched = await fetchFrom([source], refusesOther);
    expect(fetched.sourcePeerId).toBe("peer-honest");
    expect(
      fetched.payloadEnvelopeCbor.equals(requested.payloadEnvelopeCbor),
    ).toBe(true);
    expect(fetched.attempts).toEqual([
      expect.objectContaining({
        sourcePeerId: "peer-wrong",
        status: "failed_verification",
        detail: "payload does not match the attested commitment",
      }),
      expect.objectContaining({
        sourcePeerId: "peer-wrong",
        protocol: DaRequestResponseProtocol.blobById,
        status: "not_found",
      }),
    ]);
    expect(payloadRequests()).toEqual(["peer-wrong", "peer-honest"]);
  });

  it("returns the honest copy after a peer whose manifest has the wrong header", async () => {
    const { source, payloadRequests } = libp2pSource({
      "peer-inconsistent": {
        bytes: () => requested.payloadEnvelopeCbor,
        wrongHeader: true,
      },
      "peer-honest": { bytes: () => requested.payloadEnvelopeCbor },
    });
    const fetched = await fetchFrom([source]);
    expect(fetched.sourcePeerId).toBe("peer-honest");
    expect(
      fetched.payloadEnvelopeCbor.equals(requested.payloadEnvelopeCbor),
    ).toBe(true);
    expect(fetched.attempts).toEqual([
      expect.objectContaining({
        sourcePeerId: "peer-inconsistent",
        status: "invalid_content",
      }),
    ]);
    expect(payloadRequests()).toEqual(["peer-inconsistent", "peer-honest"]);
  });

  it("reports unavailable, not a fail-closed error, when a peer is self-inconsistent and the rest lack the payload", async () => {
    const { source, payloadRequests } = libp2pSource({
      "peer-inconsistent": {
        bytes: () => requested.payloadEnvelopeCbor,
        wrongHeader: true,
      },
      "peer-empty": "not_found",
    });
    const failure = await fetchFrom([source]).catch((error: unknown) => error);
    expect(isRetainedDaPayloadUnavailableError(failure)).toBe(true);
    expect(failure).toMatchObject({
      code: "fetchFailed",
      reason: "payloadUnavailable",
      headerHash: requested.headerHash,
      availability: "unreachable",
    });
    expect((failure as Error).message).toContain("manifest: wrong bytes");
    // A bad copy is never asked for again within one fetch.
    expect(payloadRequests()).toEqual(["peer-inconsistent", "peer-empty"]);
  });
});
