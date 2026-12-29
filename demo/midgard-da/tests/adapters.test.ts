import * as SDKCore from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { afterEach, describe, expect, it } from "vitest";

import { encodeCelestiaDaVerifierRedeemerHex } from "../src/engine/celestia-commitment.js";
import {
  buildCommitteeCommitment,
  committeeAttestationMessage,
  committeeCommitmentHash,
  committeePublishedTerminalCommitment,
  encodeCommitteeCommitmentCbor,
  encodeCommitteeDaVerifierRedeemerHex,
} from "../src/engine/committee-commitment.js";
import {
  CelestiaDaBackend,
  createDaReadSnapshot,
  decodeCelestiaDaCommitment,
  encodeCelestiaDaCommitment,
  HttpCelestiaRpcAdapter,
  InMemoryDaBackend,
} from "../src/index.js";
import { MockCelestiaServer } from "../src/testing/mock-celestia-server.js";
import { makeSampleEnvelope as makeBaseEnvelope } from "./helpers/sample-envelope.js";

const DEPLOYMENT_ID = "11".repeat(28);
const VERIFIER_HASH = "22".repeat(28);
const GEOMETRY = {
  chunkByteLength: 14_020,
  trancheByteLength: 4 * 1024 * 1024,
  maxTrancheCount: 16,
} as const;

const makeSampleEnvelope = (nonce: number) =>
  makeBaseEnvelope(nonce, { withDeposit: true });

describe("cross-check: Lucid-free midgard-da Plutus encoders match midgard-sdk byte-for-byte", () => {
  it("produces identical CommitmentV1 CBOR, hashes, attestation message, and DaVerifierRedeemers", async () => {
    const { headerHash, envelopeCbor } = await makeSampleEnvelope(1);
    const sdkGeometry = SDKDa.availabilityResponseGeometry(GEOMETRY);
    const sdkCommitment = SDKDa.buildDaAvailabilityCommitment({
      deploymentIdentity: DEPLOYMENT_ID,
      headerHash,
      payload: envelopeCbor,
      responseGeometry: sdkGeometry,
    });
    const daCommitmentData = buildCommitteeCommitment({
      deploymentIdentity: DEPLOYMENT_ID,
      headerHash,
      payload: envelopeCbor,
      responseGeometry: GEOMETRY,
    });

    expect(
      encodeCommitteeCommitmentCbor(daCommitmentData).toString("hex"),
    ).toBe(SDKDa.encodeDaAvailabilityCommitment(sdkCommitment));
    expect(committeeCommitmentHash(daCommitmentData).toString("hex")).toBe(
      SDKDa.daAvailabilityCommitmentHash(sdkCommitment),
    );
    expect(
      committeeAttestationMessage(daCommitmentData, 999n).toString("hex"),
    ).toBe(
      Buffer.from(
        SDKDa.daAvailabilityAttestationMessage(sdkCommitment, 999n),
      ).toString("hex"),
    );
    expect(
      committeePublishedTerminalCommitment(daCommitmentData).toString("hex"),
    ).toBe(SDKDa.daAvailabilityPublishedTerminalCommitment(sdkCommitment));

    const sigs = Buffer.concat([
      Buffer.from([0]),
      Buffer.alloc(64, 0xaa),
      Buffer.from([2]),
      Buffer.alloc(64, 0xbb),
    ]);
    const daHash = committeeCommitmentHash(daCommitmentData);
    expect(
      encodeCommitteeDaVerifierRedeemerHex({
        headerHash,
        daCommitment: daHash,
        availabilityCommitment: daCommitmentData,
        daParamsRefInputIndex: 1,
        poolRefInputIndex: 3,
        packedSignatures: sigs,
      }),
    ).toBe(
      SDKDa.encodeCommitteeDaVerifierRedeemer({
        headerHash,
        daCommitmentHex: daHash.toString("hex"),
        availabilityCommitment: sdkCommitment,
        daParamsRefInputIndex: 1,
        poolRefInputIndex: 3,
        signaturesHex: sigs.toString("hex"),
      }),
    );

    const celestiaComm = SDKCore.encodeCelestiaDaCommitment(
      99n,
      Buffer.alloc(32, 0x77),
    );
    expect(
      encodeCelestiaDaVerifierRedeemerHex({
        headerHash,
        daCommitment: celestiaComm,
      }),
    ).toBe(
      SDKCore.encodeCelestiaDaVerifierRedeemer({
        headerHash,
        daCommitmentHex: celestiaComm.toString("hex"),
      }),
    );
  });
});

describe("CelestiaDaBackend + HttpCelestiaRpcAdapter + MockCelestiaServer", () => {
  let server: MockCelestiaServer | undefined;

  afterEach(async () => {
    if (server !== undefined) {
      await server.close();
      server = undefined;
    }
  });

  it("reports whether a failed preflight is worth retrying", async () => {
    const preflightAgainstRpcError = (code: number) =>
      new CelestiaDaBackend({
        deploymentIdentity: DEPLOYMENT_ID,
        verifierScriptHash: VERIFIER_HASH,
        namespace: Buffer.from("midgard"),
        rpc: new HttpCelestiaRpcAdapter({
          url: "http://celestia.invalid",
          fetchImpl: () =>
            Promise.resolve(
              Response.json({
                jsonrpc: "2.0",
                id: 1,
                error: { code, message: "node is syncing" },
              }),
            ),
        }),
        maxEnvelopeBytes: 512_000,
      }).preflight();

    expect(await preflightAgainstRpcError(-32000)).toMatchObject({
      ok: false,
      retryable: true,
    });
    expect(await preflightAgainstRpcError(-32601)).toMatchObject({
      ok: false,
      retryable: false,
    });
  });

  it("publishes, fetches, verifies NMT share commitment, and detects corruption & withholding", async () => {
    server = new MockCelestiaServer({
      authToken: "secret-token",
      initialHeight: 100n,
    });
    const url = await server.start();
    const rpc = new HttpCelestiaRpcAdapter({ url, authToken: "secret-token" });
    const authorityKeyHash = "ab".repeat(28);
    expect(
      () =>
        new CelestiaDaBackend({
          deploymentIdentity: DEPLOYMENT_ID,
          verifierScriptHash: VERIFIER_HASH,
          authorityKeyHash: "deadbeef",
          namespace: Buffer.from("midgard"),
          rpc,
        }),
    ).toThrow(/28-byte \(56-hex\) PKH/u);
    const backend = new CelestiaDaBackend({
      deploymentIdentity: DEPLOYMENT_ID,
      verifierScriptHash: VERIFIER_HASH,
      authorityKeyHash: authorityKeyHash.toUpperCase(),
      namespace: Buffer.from("midgard"),
      rpc,
      maxEnvelopeBytes: 512_000,
    });

    expect(backend.availabilityChallenge).toBeUndefined();

    const preflight = await backend.preflight();
    expect(preflight.ok).toBe(true);
    expect(preflight.metrics?.headHeight).toBe("100");

    const { headerHash, envelopeCbor } = await makeSampleEnvelope(2);
    const proof = await backend.publish({
      blockTimeMs: 999,
      headerHash,
      payloadEnvelopeCbor: envelopeCbor,
    });
    expect(proof.scheme).toBe("celestia-v1");
    expect(proof.daCommitment.length).toBe(40);
    expect(proof.extraRefInputs).toEqual([]);
    expect(proof.extraRequiredSigners).toEqual([authorityKeyHash]);

    const { height, shareCommitment } = decodeCelestiaDaCommitment(
      proof.daCommitment,
    );
    expect(height).toBe(101n);

    const fetched = await backend.fetch({
      headerHash,
      daCommitment: proof.daCommitment,
    });
    expect(fetched.payloadEnvelopeCbor.equals(envelopeCbor)).toBe(true);
    expect(fetched.payloadEnvelopeCbor.equals(envelopeCbor)).toBe(true);

    // Fault injection: corrupt blob on Celestia mock -> local NMT share-commitment check catches it.
    const corrupted = Buffer.from(envelopeCbor);
    corrupted[corrupted.length - 1] ^= 0xff;
    server.corruptBlob(
      height,
      backend.namespaceBytes.toString("base64"),
      shareCommitment.toString("base64"),
      corrupted,
    );
    await expect(
      backend.fetch({ headerHash, daCommitment: proof.daCommitment }),
    ).rejects.toMatchObject({ code: "commitment_mismatch", retryable: false });

    // Fault injection: withhold blob -> typed not_found error.
    server.withholdBlob(
      height,
      backend.namespaceBytes.toString("base64"),
      shareCommitment.toString("base64"),
    );
    await expect(
      backend.fetch({ headerHash, daCommitment: proof.daCommitment }),
    ).rejects.toMatchObject({ code: "not_found", retryable: true });

    // Reject oversized envelope before touching network.
    await expect(
      backend.publish({
        blockTimeMs: 999,
        headerHash,
        payloadEnvelopeCbor: Buffer.alloc(600_000, 1),
      }),
    ).rejects.toMatchObject({ code: "payload_too_large" });
  });
});

describe("InMemoryDaBackend + createDaReadSnapshot", () => {
  it("runs the real verification pipeline for both schemes and deduplicates reads", async () => {
    expect(() => new InMemoryDaBackend({ authorityKeyHash: "bad" })).toThrow(
      /28-byte \(56-hex\) PKH/u,
    );
    const authorityKeyHash = "cd".repeat(28);
    for (const scheme of ["celestia-v1", "committee-v1"] as const) {
      const backend = new InMemoryDaBackend({
        scheme,
        ...(scheme === "celestia-v1"
          ? { authorityKeyHash: authorityKeyHash.toUpperCase() }
          : {}),
      });
      const { headerHash, envelopeCbor } = await makeSampleEnvelope(4);
      const proof = await backend.publish({
        blockTimeMs: 999,
        headerHash,
        payloadEnvelopeCbor: envelopeCbor,
      });
      expect(proof.extraRequiredSigners).toEqual(
        scheme === "celestia-v1" ? [authorityKeyHash] : undefined,
      );

      let fetchCalls = 0;
      const countingReader = {
        ...backend,
        fetch: (ref: Parameters<typeof backend.fetch>[0]) => {
          fetchCalls += 1;
          return backend.fetch(ref);
        },
        preflight: () => backend.preflight(),
      };
      const snapshot = createDaReadSnapshot(countingReader);
      const [a, b] = await Promise.all([
        snapshot.fetch({ headerHash, daCommitment: proof.daCommitment }),
        snapshot.fetch({ headerHash, daCommitment: proof.daCommitment }),
      ]);
      expect(fetchCalls).toBe(1);
      expect(a.payloadEnvelopeCbor.equals(envelopeCbor)).toBe(true);
      expect(b.payloadEnvelopeCbor.equals(envelopeCbor)).toBe(true);
      expect(snapshot.size).toBe(1);
      expect(snapshot.peek(headerHash)).toBeDefined();

      // Fault injection: withhold and corrupt are verified by the real pipeline.
      backend.withhold(headerHash);
      await expect(
        backend.fetch({ headerHash, daCommitment: proof.daCommitment }),
      ).rejects.toMatchObject({ code: "not_found" });

      backend.restore(headerHash);
      const mutated = Buffer.from(envelopeCbor);
      mutated[mutated.length - 1] ^= 1;
      backend.corrupt(headerHash, mutated);
      await expect(
        backend.fetch({ headerHash, daCommitment: proof.daCommitment }),
      ).rejects.toMatchObject({ code: "commitment_mismatch" });

      // Wrong Celestia height is rejected as not_found.
      if (scheme === "celestia-v1") {
        backend.restore(headerHash);
        const decoded = decodeCelestiaDaCommitment(proof.daCommitment);
        const wrongHeight = encodeCelestiaDaCommitment(
          decoded.height + 99n,
          decoded.shareCommitment,
        );
        await expect(
          backend.fetch({ headerHash, daCommitment: wrongHeight }),
        ).rejects.toMatchObject({ code: "not_found", retryable: true });
      }

      // A block must be a sequence of complete, valid blobs.
      await expect(
        backend.publish({
          blockTimeMs: 999,
          headerHash,
          payloadEnvelopeCbor: envelopeCbor.subarray(1),
        }),
      ).rejects.toMatchObject({ code: "envelope_invalid" });
    }
  });
});
