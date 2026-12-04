import { wrapDaPayload } from "@al-ft/midgard-core/da-payload-envelope";
import { blake2b } from "@noble/hashes/blake2.js";
import { expect, it } from "vitest";

import { CommitteeService } from "../../src/committee-service.committee-service.js";
import { daPayloadSha256 } from "../../src/da/payload.verify-da-payload-against-header.js";
import { loadDaSigner, validateDaSignerMembership } from "../../src/signer.js";
import { bytesToHex } from "../../src/utils/hex.js";
import {
  makeObservedNode,
  makePayloadFixture,
  minimalConfig,
  tempDir,
} from ".././helpers.js";
import { fakeL1Source } from ".././helpers/fake-l1-source.js";
import { expectedCommitment, openTestCommitteeStore } from "./fixtures.js";

const createSigningHarness = async () => {
  const dir = await tempDir();
  const fixture = await makePayloadFixture();
  const seed = "00".repeat(31) + "01";
  const signer = await loadDaSigner(`hex:${seed}`);
  const config = minimalConfig({
    manifestPath: `${dir}/manifest.json`,
    deploymentInfoPath: `${dir}/deployment.json`,
    signerSeed: seed,
    signerPublicKey: signer.publicKeyHex,
  });
  const configWithDaHash = {
    ...config,
    daParams: {
      ...config.daParams,
      committeeSignersHash: bytesToHex(
        blake2b(Buffer.from(signer.publicKeyHex, "hex"), { dkLen: 32 }),
      ),
    },
  };
  const signerValidation = validateDaSignerMembership({
    daParams: configWithDaHash.daParams,
    signer,
    signerIndex: 0,
  });
  const store = await openTestCommitteeStore();
  const service = new CommitteeService({
    config: configWithDaHash,
    store,
    l1: fakeL1Source({
      fetchStateQueueNodes: async () => [
        makeObservedNode({
          header: fixture.header,
          headerHash: fixture.headerHash,
          depth: 10,
        }),
      ],
    }),
    signer,
    signerValidation,
  });
  await service.initialize();
  return { ...fixture, configWithDaHash, store, service };
};

export const registerPayloadsTests = () => {
  it("verifies, persists, and signs a valid pre-commit payload and handles idempotent retries", async () => {
    const { headerHash, payloadCbor, configWithDaHash, store, service } =
      await createSigningHarness();
    const payloadSha256 = daPayloadSha256(payloadCbor);

    const first = await service.signPreCommitPayload({
      headerHash,
      payloadBytes: payloadCbor,
      payloadSha256,
    });
    expect(first.ok).toBe(true);
    if (!first.ok) throw new Error("expected pre-commit sign to succeed");
    expect(first.signatureWitness).toHaveLength(65);
    expect(first.availabilityCommitmentCbor.toString("hex")).toBe(
      expectedCommitment(configWithDaHash, headerHash, payloadCbor)
        .commitmentCbor,
    );

    await expect(store.getDaPayload(headerHash)).resolves.toMatchObject({
      headerHash,
      validationStatus: "verified",
      payloadSha256,
    });
    await expect(
      store.getDaSignature({
        headerHash,
        availabilityCommitmentDigest: expectedCommitment(
          configWithDaHash,
          headerHash,
          payloadCbor,
        ).commitmentDigest,
        signerIndex: 0,
      }),
    ).resolves.toMatchObject({ headerHash, broadcastStatus: "local" });

    // An idempotent retry with identical payload bytes returns the exact same witness.
    const retry = await service.signPreCommitPayload({
      headerHash,
      payloadBytes: payloadCbor,
      payloadSha256,
    });
    expect(retry).toEqual(first);
  });

  it("fails closed for malformed pre-commit payload bytes without signing", async () => {
    const { headerHash, configWithDaHash, store, service } =
      await createSigningHarness();
    const invalidPayload = await wrapDaPayload(Buffer.from("deadbeef", "hex"), {
      mode: "identity",
    });

    await expect(
      service.signPreCommitPayload({
        headerHash,
        payloadBytes: invalidPayload,
        payloadSha256: daPayloadSha256(invalidPayload),
      }),
    ).resolves.toMatchObject({ ok: false, reasonCode: "malformed_da" });
    await expect(
      store.getDaSignature({
        headerHash,
        availabilityCommitmentDigest: expectedCommitment(
          configWithDaHash,
          headerHash,
          invalidPayload,
        ).commitmentDigest,
        signerIndex: 0,
      }),
    ).resolves.toBeUndefined();
  });

  it("refuses conflicting payload bytes for an already-stored header", async () => {
    const { headerHash, payloadCbor, configWithDaHash, store, service } =
      await createSigningHarness();
    const payloadSha256 = daPayloadSha256(payloadCbor);
    await store.saveDaPayload({
      deploymentFingerprint: configWithDaHash.deploymentFingerprint,
      headerHash,
      payloadSchemaVersion: 1,
      payloadCborHex: Buffer.from("00".repeat(32), "hex").toString("hex"),
      payloadSha256: daPayloadSha256(Buffer.from("00".repeat(32), "hex")),
      sourcePeerId: "other-peer",
      fetchedAt: new Date().toISOString(),
      validationStatus: "fetched",
    });

    await expect(
      service.signPreCommitPayload({
        headerHash,
        payloadBytes: payloadCbor,
        payloadSha256,
      }),
    ).resolves.toMatchObject({
      ok: false,
      reasonCode: "conflicting_payload_bytes",
    });
    await expect(store.listDaSignatures(headerHash)).resolves.toEqual([]);
  });
};
