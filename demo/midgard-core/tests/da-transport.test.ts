import { describe, expect, it } from "vitest";

import { decodeSingleCbor } from "../src/codec/cbor.js";
import {
  DA_TRANSPORT_LIMITS,
  DA_TRANSPORT_PROTOCOL_VERSION,
  DaRequestResponseProtocol,
  daRequestResponseProtocolId,
  normalizeDaDeploymentFingerprintHex,
  parseDaLibp2pRuntimeManifest,
} from "../src/da-transport.js";
import {
  h,
  runtimeManifestFixture,
} from "./da-transport.runtime-manifest-fixture.js";

describe("DA libp2p transport protocol freeze", () => {
  it("rejects malformed UTF-8 and decoder-stripped BOMs structurally", () => {
    for (const malformed of ["61ff", "62c0af", "63eda080", "62e282"]) {
      expect(() => decodeSingleCbor(Buffer.from(malformed, "hex"))).toThrow(
        /valid UTF-8/u,
      );
    }
    expect(decodeSingleCbor(Buffer.from("63efbfbd", "hex"))).toBe("�");
    expect(() => decodeSingleCbor(Buffer.from("63efbbbf", "hex"))).toThrow(
      /UTF-8 BOM/u,
    );
  });

  it("pins the read protocol names, limits and normalized deployment", () => {
    expect(DA_TRANSPORT_PROTOCOL_VERSION).toBe(1);
    expect(DA_TRANSPORT_LIMITS).toEqual({
      maxPayloadBytes: 67_108_864,
      maxInlineResponseBytes: 1_048_576,
      maxChunkBytes: 1_048_576,
      maxGossipMessageBytes: 65_536,
      maxStreamsPerPeer: 16,
      requestTimeoutMs: 15_000,
      minimumRetentionDays: 15,
    });
    expect(DaRequestResponseProtocol).toEqual({
      manifestByHeader: "manifest-by-header",
      blobById: "blob-by-id",
      ledgerSnapshot: "ledger-snapshot",
    });
    expect(normalizeDaDeploymentFingerprintHex(h("AB", 28))).toBe(h("ab", 28));
    for (const protocol of Object.values(DaRequestResponseProtocol)) {
      expect(daRequestResponseProtocolId(h("AB", 28), protocol)).toBe(
        `/midgard/${h("ab", 28)}/da/${protocol}/1`,
      );
    }
  });

  it.each([
    ["manifest-by-header"],
    ["manifest-by-header", "ledger-snapshot"],
    ["manifest-by-header", "blob-by-id", "blob-have"],
  ])(
    "rejects a public manifest with a different read protocol list (%#)",
    (...protocols) => {
      const manifest = runtimeManifestFixture();
      (manifest.public_retained_da as Record<string, unknown>).protocols =
        protocols;
      expect(() => parseDaLibp2pRuntimeManifest(manifest)).toThrow(
        /protocols must equal the public retained DA protocol allowlist/u,
      );
    },
  );

  it("parses the exact canonical producer and committee runtime manifests", () => {
    const producer = parseDaLibp2pRuntimeManifest(runtimeManifestFixture());
    expect(producer).toMatchObject({
      network: "Preview",
      deployment: {
        fingerprint: h("ab", 28),
      },
      runtime_topology: { target: "producer" },
    });

    const committeeFixture = runtimeManifestFixture();
    committeeFixture.runtime_topology = {
      target: "committee",
      profile: "public",
      producer_peer_id: "peer-producer",
      admitted_producer_peer_ids: ["peer-admitted"],
      local_signer_index: 0,
    };
    (committeeFixture.da_transport as Record<string, unknown>).retention_days =
      DA_TRANSPORT_LIMITS.minimumRetentionDays + 1;
    const committee = parseDaLibp2pRuntimeManifest(committeeFixture);
    expect(committee.runtime_topology).toEqual({
      target: "committee",
      profile: "public",
      producer_peer_id: "peer-producer",
      admitted_producer_peer_ids: ["peer-admitted"],
      local_signer_index: 0,
    });
    expect(committee.da_transport.retention_days).toBe(16);

    // The admitted producers are required for the committee target, even
    // when there are none.
    const { admitted_producer_peer_ids: _admitted, ...withoutAdmitted } =
      committee.runtime_topology as Record<string, unknown>;
    expect(() =>
      parseDaLibp2pRuntimeManifest({
        ...committeeFixture,
        runtime_topology: withoutAdmitted,
      }),
    ).toThrow(/runtime_topology\.admitted_producer_peer_ids is required/u);
  });

  it("rejects every unknown or missing root and nested runtime-manifest key", () => {
    const setDeployment =
      (key: string, value: string) => (manifest: Record<string, unknown>) => {
        (manifest.deployment as Record<string, unknown>)[key] = value;
      };
    const cases: readonly {
      readonly mutate: (manifest: Record<string, unknown>) => void;
      readonly error: RegExp;
    }[] = [
      {
        mutate: (manifest) => {
          manifest.unknown_root = true;
        },
        error: /unknown_root is unexpected/u,
      },
      {
        mutate: (manifest) => {
          delete manifest.network;
        },
        error: /network is required/u,
      },
      {
        mutate: setDeployment("fingerprint", h("ab", 32)),
        error: /deployment_fingerprint must be 28-byte hex/u,
      },
      {
        mutate: setDeployment("contract_deployment_manifest_id", h("ab", 32)),
        error: /deployment\.contract_deployment_manifest_id is unexpected/u,
      },
      {
        mutate: (manifest) => {
          const gossip = (
            manifest.da_transport as Record<string, Record<string, unknown>>
          ).gossip;
          gossip.unknown_nested = true;
        },
        error: /gossip\.unknown_nested is unexpected/u,
      },
      {
        mutate: (manifest) => {
          const limits = (
            manifest.da_transport as Record<string, Record<string, unknown>>
          ).limits;
          delete limits.request_timeout_ms;
        },
        error: /limits\.request_timeout_ms is required/u,
      },
      {
        mutate: (manifest) => {
          const committee = manifest.da_committee as {
            members: Record<string, unknown>[];
          };
          committee.members[0]!.unknown_member = true;
        },
        error: /members\[0\]\.unknown_member is unexpected/u,
      },
      {
        mutate: (manifest) => {
          const committee = manifest.da_committee as {
            members: Record<string, unknown>[];
          };
          delete committee.members[0]!.roles;
        },
        error: /members\[0\]\.roles is required/u,
      },
    ];

    for (const testCase of cases) {
      const manifest = runtimeManifestFixture();
      testCase.mutate(manifest);
      expect(() => parseDaLibp2pRuntimeManifest(manifest)).toThrow(
        testCase.error,
      );
    }
  });
});
