import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
import {
  encodeDaStreamFrame,
  readSingleDaStreamFrame,
} from "@al-ft/midgard-core/da-stream-codec";
import {
  computeDaSha256Hash,
  DA_TRANSPORT_LIMITS,
  DaRequestResponseProtocol,
  daRequestResponseProtocolId,
  decodeDaPayloadSubmitResponseCbor,
  encodeDaPayloadSubmitRequestCbor,
} from "@al-ft/midgard-core/da-transport";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { blake2b } from "@noble/hashes/blake2.js";
import { beforeAll, describe, expect, it } from "vitest";

import { CommitteeService } from "../src/committee-service.committee-service.js";
import { createDaLibp2pPayloadRequestHandlers } from "../src/da/libp2p/payload-source.create-da-libp2p-payload-request-handlers.js";
import {
  loadDaSigner,
  validateDaSignerMembership,
  verifyDaSignatureWitness,
} from "../src/signer.js";
import { bytesToHex } from "../src/utils/hex.js";
import { openTestCommitteeStore } from "./committee-service.test/fixtures.js";
import { makePayloadFixture, minimalConfig, tempDir } from "./helpers.js";
import { fakeL1Source } from "./helpers/fake-l1-source.js";
import {
  invokePayloadSubmitHandler,
  makeMockStream,
} from "./libp2p-payload-protocols.make-mock-stream.js";

beforeAll(() => ledgerEd25519SignatureReady());

describe("a payload submitted to a signing committee member", () => {
  it("verifies payload against embedded header, persists payload + signature, and returns 65-byte witness + CommitmentV1 CBOR", async () => {
    const dir = await tempDir();
    const signerSeed = `${"00".repeat(31)}42`;
    const signer = await loadDaSigner(`hex:${signerSeed}`);
    const base = minimalConfig({
      manifestPath: `${dir}/manifest.json`,
      deploymentInfoPath: `${dir}/deployment.json`,
      signerSeed,
      signerPublicKey: signer.publicKeyHex,
    });
    const config = {
      ...base,
      signerIndex: 0,
      daParams: {
        ...base.daParams,
        committeeSignersHash: bytesToHex(
          blake2b(Buffer.from(base.daParams.committeeHex, "hex"), {
            dkLen: 32,
          }),
        ),
      },
    };
    const signerValidation = validateDaSignerMembership({
      daParams: config.daParams,
      signer,
      signerIndex: 0,
    });
    const store = await openTestCommitteeStore();
    await store.initDeployment(config.hubOraclePolicyId);

    const service = new CommitteeService({
      config,
      store,
      l1: fakeL1Source({ fetchStateQueueNodes: async () => [] }),
      signer,
      signerValidation,
    });

    // The submit protocol as the node serves it to a producer.
    const served = createDaLibp2pPayloadRequestHandlers({
      deploymentFingerprint: config.deploymentFingerprint,
      store,
      limits: DA_TRANSPORT_LIMITS,
      preCommitSigner: (input) => service.signPreCommitPayload(input),
    }).get(
      daRequestResponseProtocolId(
        config.deploymentFingerprint,
        DaRequestResponseProtocol.payloadSubmit,
      ),
    )!;
    const submit = async (request: Buffer) => {
      const mock = makeMockStream(
        (async function* () {
          yield encodeDaStreamFrame(request, {
            maxFrameBytes: DA_TRANSPORT_LIMITS.maxPayloadBytes,
          });
        })(),
      );
      await invokePayloadSubmitHandler(served, mock.stream);
      return decodeDaPayloadSubmitResponseCbor(
        await readSingleDaStreamFrame(mock.state.sent, {
          maxFrameBytes: DA_TRANSPORT_LIMITS.maxPayloadBytes,
        }),
      );
    };

    const fixture = await makePayloadFixture();
    const headerHashBuf = Buffer.from(fixture.headerHash, "hex");
    const payloadHashBuf = computeDaSha256Hash(fixture.payloadCbor);
    const requestCbor = encodeDaPayloadSubmitRequestCbor({
      deploymentFingerprint: Buffer.from(config.deploymentFingerprint, "hex"),
      headerHash: headerHashBuf,
      payloadSchemaVersion: 1,
      mode: "inline",
      payloadHash: payloadHashBuf,
      payloadBytes: fixture.payloadCbor,
      chunkManifest: null,
    });

    const response1 = await submit(requestCbor);
    expect(response1.status).toBe("accepted");
    expect(response1.signatureWitness).not.toBeNull();
    expect(response1.signatureWitness?.length).toBe(65);
    expect(response1.signatureWitness?.[0]).toBe(0);
    expect(response1.availabilityCommitmentCbor).not.toBeNull();

    const expectedCommitment = SDKDa.buildDaAvailabilityCommitment({
      deploymentIdentity: config.hubOraclePolicyId,
      headerHash: fixture.headerHash,
      payload: fixture.payloadCbor,
      responseGeometry: SDKDa.availabilityResponseGeometry(
        config.availabilityChallenge.responseGeometry,
      ),
    });
    expect(response1.availabilityCommitmentCbor?.toString("hex")).toBe(
      SDKDa.encodeDaAvailabilityCommitment(expectedCommitment),
    );

    const valid = verifyDaSignatureWitness({
      publicKeyHex: signer.publicKeyHex,
      availabilityCommitment: expectedCommitment,
      witnessHex: response1.signatureWitness!.toString("hex"),
    });
    expect(valid).toBe(true);

    // Payload and local signature are durably persisted immediately.
    const storedPayload = await store.getDaPayload(fixture.headerHash);
    expect(storedPayload?.validationStatus).toBe("verified");
    const storedSigs = await store.listDaSignatures(fixture.headerHash);
    expect(storedSigs).toHaveLength(1);

    // Re-submitting identical bytes returns status="duplicate" WITH the exact same witness idempotently.
    const response2 = await submit(requestCbor);
    expect(response2.status).toBe("duplicate");
    expect(response2.signatureWitness?.toString("hex")).toBe(
      response1.signatureWitness?.toString("hex"),
    );
    expect(response2.availabilityCommitmentCbor?.toString("hex")).toBe(
      response1.availabilityCommitmentCbor?.toString("hex"),
    );

    // Submitting tampered headerHash is rejected before persistence.
    const wrongHeaderHash = Buffer.alloc(28, 0xee);
    const badReq = encodeDaPayloadSubmitRequestCbor({
      deploymentFingerprint: Buffer.from(config.deploymentFingerprint, "hex"),
      headerHash: wrongHeaderHash,
      payloadSchemaVersion: 1,
      mode: "inline",
      payloadHash: payloadHashBuf,
      payloadBytes: fixture.payloadCbor,
      chunkManifest: null,
    });
    const badResp = await submit(badReq);
    expect(badResp.status).toBe("rejected");
    expect(badResp.signatureWitness).toBeNull();
  });
});
