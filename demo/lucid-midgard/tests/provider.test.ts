import "./provider.protocol-info.js";

import { decodeMidgardProofSubmission } from "@al-ft/midgard-core/cek-proof";
import { MIDGARD_SUPPORTED_SCRIPT_LANGUAGES } from "@al-ft/midgard-core/codec";
import { MIDGARD_CONSENSUS_PROFILE } from "@al-ft/midgard-core/consensus-profile";
import { describe, expect, it } from "vitest";

import {
  encodeMidgardTxOutput,
  MidgardNodeProvider,
  outRefToCbor,
  ProviderCapabilityError,
  ProviderPayloadError,
  ProviderTransportError,
} from "../src/index.js";
import {
  address,
  encodedUtxo,
  hubOraclePolicyId,
  jsonResponse,
  makeOtherAddress,
  makeProvider,
  outRef,
  protocolInfo,
  protocolInfoJson,
  submitAdmission,
  submitTx,
} from "./provider.protocol-info.js";

describe("MidgardNodeProvider", () => {
  it("accepts only the exact V1 profile and full language surface", async () => {
    const v1ProtocolInfoJson = {
      ...protocolInfoJson,
      apiVersion: 1,
    };
    const provider = await MidgardNodeProvider.create({
      endpoint: "http://127.0.0.1:3000/",
      fetch: async () => jsonResponse(v1ProtocolInfoJson),
    });

    await expect(provider.getProtocolInfo()).resolves.toMatchObject({
      apiVersion: 1,
      consensusProfile: MIDGARD_CONSENSUS_PROFILE,
      hubOraclePolicyId,
      supportedScriptLanguages: MIDGARD_SUPPORTED_SCRIPT_LANGUAGES,
    });
    await expect(
      MidgardNodeProvider.create({
        endpoint: "http://127.0.0.1:3000/",
        fetch: async () =>
          jsonResponse({
            ...v1ProtocolInfoJson,
            consensusProfile: {
              ...MIDGARD_CONSENSUS_PROFILE,
              protocolVersion: 2,
            },
          }),
      }),
    ).rejects.toThrow(/does not exactly match/);
  });

  it("rejects direct runtime construction so protocol-info cannot be bypassed", () => {
    const UnsafeConstructor = MidgardNodeProvider as unknown as new (
      options: object,
    ) => MidgardNodeProvider;

    expect(
      () =>
        new UnsafeConstructor({
          endpoint: "http://127.0.0.1:3000",
          fetch: async () => jsonResponse(protocolInfoJson),
        }),
    ).toThrow(ProviderCapabilityError);
  });

  it("fetches and decodes UTxOs by address", async () => {
    const provider = await makeProvider(async (input) => {
      const url = new URL(String(input));
      expect(url.pathname).toBe("/utxos");
      expect(url.searchParams.get("address")).toBe(address);
      return jsonResponse({ utxos: [encodedUtxo()] });
    });

    await expect(provider.getUtxos(address)).resolves.toMatchObject([
      {
        txHash: outRef.txHash,
        outputIndex: outRef.outputIndex,
        output: {
          address,
          assets: { lovelace: 2_000_000n },
        },
      },
    ]);
  });

  it("rejects malformed UTxO payloads", async () => {
    const provider = await makeProvider(async () =>
      jsonResponse({ utxos: [{ outref: "zz", outputCbor: "00" }] }),
    );

    await expect(provider.getUtxos(address)).rejects.toBeInstanceOf(
      ProviderPayloadError,
    );
  });

  it("wraps malformed UTxO output bytes as provider payload errors", async () => {
    const provider = await makeProvider(async () =>
      jsonResponse({
        utxos: [
          {
            outref: outRefToCbor(outRef).toString("hex"),
            outputCbor: "00",
          },
        ],
      }),
    );

    await expect(provider.getUtxos(address)).rejects.toBeInstanceOf(
      ProviderPayloadError,
    );
  });

  it("rejects UTxO address-query responses for other addresses", async () => {
    const otherAddress = makeOtherAddress();
    const otherOutput = encodeMidgardTxOutput(otherAddress, {
      lovelace: 2_000_000n,
    }).toString("hex");
    const provider = await makeProvider(async () =>
      jsonResponse({
        utxos: [
          {
            ...encodedUtxo(),
            outputCbor: otherOutput,
          },
        ],
      }),
    );

    await expect(provider.getUtxos(address)).rejects.toBeInstanceOf(
      ProviderPayloadError,
    );
  });

  it("fetches UTxOs by outref and returns undefined for misses", async () => {
    const hits = await makeProvider(async (input) => {
      const url = new URL(String(input));
      expect(url.pathname).toBe("/utxo");
      expect(url.searchParams.get("txOutRef")).toBe(
        outRefToCbor(outRef).toString("hex"),
      );
      return jsonResponse({ utxo: encodedUtxo() });
    });
    const miss = await makeProvider(async () =>
      jsonResponse({ error: "missing" }, 404),
    );

    await expect(hits.getUtxoByOutRef(outRef)).resolves.toMatchObject({
      txHash: outRef.txHash,
    });
    await expect(miss.getUtxoByOutRef(outRef)).resolves.toBeUndefined();
  });

  it("rejects substituted UTxOs for outref lookups", async () => {
    const otherOutRef = {
      txHash: "22".repeat(32),
      outputIndex: 0,
    };
    const single = await makeProvider(async () =>
      jsonResponse({ utxo: encodedUtxo(otherOutRef) }),
    );
    await expect(single.getUtxoByOutRef(outRef)).rejects.toBeInstanceOf(
      ProviderPayloadError,
    );

    const batch = await makeProvider(async () =>
      jsonResponse({ utxos: [encodedUtxo(otherOutRef)] }),
    );
    await expect(batch.getUtxosByOutRefs([outRef])).rejects.toBeInstanceOf(
      ProviderPayloadError,
    );
  });

  it("fetches UTxOs by outref batch", async () => {
    const provider = await makeProvider(async (_input, init) => {
      expect(init?.method).toBe("POST");
      expect(JSON.parse(String(init?.body))).toEqual([`${outRef.txHash}#0`]);
      return jsonResponse({ utxos: [encodedUtxo()] });
    });

    await expect(provider.getUtxosByOutRefs([outRef])).resolves.toHaveLength(1);
  });

  it("accepts the exact current protocol-info shape from the node", async () => {
    const provider = await MidgardNodeProvider.create({
      endpoint: "http://127.0.0.1:3000",
      fetch: async () => jsonResponse(protocolInfoJson),
    });

    await expect(provider.getProtocolInfo()).resolves.toEqual(protocolInfo);
    await expect(provider.getCurrentSlot()).resolves.toBe(123456n);
    await expect(provider.getProtocolParameters()).resolves.toMatchObject({
      minFeeA: 44n,
      minFeeB: 155381n,
      networkId: 0n,
      hubOraclePolicyId,
      maxSubmitTxCborBytes:
        MIDGARD_CONSENSUS_PROFILE.limits.maxTxCanonicalCborBytes,
    });
    expect(provider.diagnostics().protocolInfoSource).toBe("node");
  });

  it("rejects unknown root protocol-info fields", async () => {
    await expect(
      MidgardNodeProvider.create({
        endpoint: "http://127.0.0.1:3000",
        fetch: async () =>
          jsonResponse({
            ...protocolInfoJson,
            unknownRootField: true,
          }),
      }),
    ).rejects.toBeInstanceOf(ProviderPayloadError);
  });

  it("rejects unknown nested protocol-info fields", async () => {
    const unknownKeyProtocolInfos = [
      {
        ...protocolInfoJson,
        protocolFeeParameters: {
          ...protocolInfoJson.protocolFeeParameters,
          unknownFeeField: true,
        },
      },
      {
        ...protocolInfoJson,
        submissionLimits: {
          ...protocolInfoJson.submissionLimits,
          unknownLimitField: true,
        },
      },
      {
        ...protocolInfoJson,
        validation: {
          ...protocolInfoJson.validation,
          unknownValidationField: true,
        },
      },
      {
        ...protocolInfoJson,
        consensusProfile: {
          ...protocolInfoJson.consensusProfile,
          unknownProfileField: true,
        },
      },
      {
        ...protocolInfoJson,
        supportedScriptLanguages: [
          {
            ...MIDGARD_SUPPORTED_SCRIPT_LANGUAGES[0],
            unknownLanguageField: true,
          },
          ...MIDGARD_SUPPORTED_SCRIPT_LANGUAGES.slice(1),
        ],
      },
      {
        ...protocolInfoJson,
        codecSupportedScriptLanguages: [
          {
            ...MIDGARD_SUPPORTED_SCRIPT_LANGUAGES[0],
            unknownCodecLanguageField: true,
          },
          ...MIDGARD_SUPPORTED_SCRIPT_LANGUAGES.slice(1),
        ],
      },
    ];

    for (const payload of unknownKeyProtocolInfos) {
      await expect(
        MidgardNodeProvider.create({
          endpoint: "http://127.0.0.1:3000",
          fetch: async () => jsonResponse(payload),
        }),
      ).rejects.toBeInstanceOf(ProviderPayloadError);
    }
  });

  it("rejects a missing or malformed hubOraclePolicyId", async () => {
    const { hubOraclePolicyId: _missing, ...missingPolicyId } =
      protocolInfoJson;
    await expect(
      MidgardNodeProvider.create({
        endpoint: "http://127.0.0.1:3000",
        fetch: async () => jsonResponse(missingPolicyId),
      }),
    ).rejects.toThrow(/hubOraclePolicyId/u);
    for (const malformed of ["ab".repeat(32), "AB".repeat(28)]) {
      await expect(
        MidgardNodeProvider.create({
          endpoint: "http://127.0.0.1:3000",
          fetch: async () =>
            jsonResponse({ ...protocolInfoJson, hubOraclePolicyId: malformed }),
        }),
      ).rejects.toThrow(/hubOraclePolicyId/u);
    }
  });

  it("redacts endpoint credentials and query strings in diagnostics", async () => {
    const provider = await MidgardNodeProvider.create({
      endpoint: "https://user:secret@example.test:8443/base?api_key=hidden",
      fetch: async () => jsonResponse(protocolInfoJson),
    });

    expect(provider.diagnostics().endpoint).toBe(
      "https://example.test:8443/base",
    );
  });

  it("accepts a lower bounded submit cap from protocol-info", async () => {
    const maxSubmitTxCborBytes =
      MIDGARD_CONSENSUS_PROFILE.limits.maxTxCanonicalCborBytes - 1;
    const provider = await MidgardNodeProvider.create({
      endpoint: "http://127.0.0.1:3000",
      fetch: async () =>
        jsonResponse({
          ...protocolInfoJson,
          submissionLimits: { maxSubmitTxCborBytes },
        }),
    });

    await expect(provider.getProtocolInfo()).resolves.toMatchObject({
      submissionLimits: { maxSubmitTxCborBytes },
    });
  });

  it("fails closed on incompatible V1 profiles and feature matrices", async () => {
    const malformedProtocolInfos = [
      { ...protocolInfoJson, apiVersion: 99 },
      { ...protocolInfoJson, consensusProfile: undefined },
      {
        ...protocolInfoJson,
        consensusProfile: {
          ...MIDGARD_CONSENSUS_PROFILE,
          protocolVersion: 99,
        },
      },
      {
        ...protocolInfoJson,
        submissionLimits: {
          maxSubmitTxCborBytes:
            MIDGARD_CONSENSUS_PROFILE.limits.maxTxCanonicalCborBytes + 1,
        },
      },
      {
        ...protocolInfoJson,
        submissionLimits: { maxSubmitTxCborBytes: 0 },
      },
      { ...protocolInfoJson, supportedScriptLanguages: undefined },
      {
        ...protocolInfoJson,
        supportedScriptLanguages: [{ name: "PlutusV3", tag: 2 }],
      },
      {
        ...protocolInfoJson,
        supportedScriptLanguages: [
          ...MIDGARD_SUPPORTED_SCRIPT_LANGUAGES,
          { name: "PlutusV2", tag: 1 },
        ],
      },
      {
        ...protocolInfoJson,
        supportedScriptLanguages: [
          { name: "PlutusV3", tag: 2 },
          { name: "MidgardV1", tag: 999 },
        ],
      },
      {
        ...protocolInfoJson,
        supportedScriptLanguages: [
          { name: "PlutusV1", tag: 0 },
          { name: "MidgardV1", tag: 128 },
        ],
      },
    ];

    for (const payload of malformedProtocolInfos) {
      await expect(
        MidgardNodeProvider.create({
          endpoint: "http://127.0.0.1:3000",
          fetch: async () => jsonResponse(payload),
        }),
      ).rejects.toBeInstanceOf(ProviderPayloadError);
    }
  });

  it("derives network ids from supported protocol-info networks", async () => {
    const mainnetProvider = await MidgardNodeProvider.create({
      endpoint: "http://127.0.0.1:3000",
      fetch: async () =>
        jsonResponse({
          ...protocolInfoJson,
          network: "Mainnet",
        }),
    });
    await expect(
      mainnetProvider.getProtocolParameters(),
    ).resolves.toMatchObject({
      networkId: 1n,
    });

    const unsupportedProvider = await MidgardNodeProvider.create({
      endpoint: "http://127.0.0.1:3000",
      fetch: async () =>
        jsonResponse({
          ...protocolInfoJson,
          network: "Experimental",
        }),
    });
    await expect(
      unsupportedProvider.getProtocolParameters(),
    ).rejects.toBeInstanceOf(ProviderPayloadError);
  });

  it("fails closed when the required protocol-info endpoint is unavailable", async () => {
    await expect(
      MidgardNodeProvider.create({
        endpoint: "http://127.0.0.1:3000",
        fetch: async () => new Response("not found", { status: 404 }),
      }),
    ).rejects.toBeInstanceOf(ProviderCapabilityError);
  });

  it("preserves rejected transaction status code and detail", async () => {
    const provider = await makeProvider(async () =>
      jsonResponse({
        txId: outRef.txHash,
        status: "rejected",
        reasonCode: "E_BAD_TX",
        reasonDetail: "bad",
        timestamps: { createdAt: "2026-05-01T00:00:00.000Z" },
      }),
    );

    await expect(provider.getTxStatus(outRef.txHash)).resolves.toEqual({
      kind: "rejected",
      txId: outRef.txHash,
      code: "E_BAD_TX",
      detail: "bad",
      createdAt: "2026-05-01T00:00:00.000Z",
    });
  });

  it("rejects tx-status responses for a different tx id", async () => {
    const provider = await makeProvider(async () =>
      jsonResponse({
        txId: "22".repeat(32),
        status: "accepted",
      }),
    );

    await expect(provider.getTxStatus(outRef.txHash)).rejects.toBeInstanceOf(
      ProviderPayloadError,
    );
  });

  it("classifies unsupported tx-status as a capability error", async () => {
    const provider = await makeProvider(
      async () => new Response("not implemented", { status: 501 }),
    );

    await expect(provider.getTxStatus(outRef.txHash)).rejects.toBeInstanceOf(
      ProviderCapabilityError,
    );
  });

  it("batches getTxStatuses over POST /tx-status in chunks of 100", async () => {
    const requestedChunks: number[] = [];
    const provider = await makeProvider(async (_url, init) => {
      expect(init?.method).toBe("POST");
      const { txHashes } = JSON.parse(String(init?.body)) as {
        txHashes: string[];
      };
      requestedChunks.push(txHashes.length);
      return jsonResponse({
        results: txHashes.map((txId) => ({ txId, status: "accepted" })),
      });
    });
    const txIds = Array.from({ length: 105 }, (_, i) =>
      i.toString(16).padStart(64, "0"),
    );
    const statuses = await provider.getTxStatuses(txIds);
    expect(requestedChunks).toEqual([100, 5]);
    expect(statuses[0]).toEqual({ kind: "accepted", txId: txIds[0] });
    expect(statuses[104]).toEqual({ kind: "accepted", txId: txIds[104] });
    await expect(provider.getTxStatuses([])).resolves.toEqual([]);
  });

  it("submits new and duplicate transactions with durable admission metadata", async () => {
    const responses = [
      submitAdmission({
        firstSeenAt: "2026-05-01T00:00:00.000Z",
        lastSeenAt: "2026-05-01T00:00:00.000Z",
      }),
      submitAdmission(
        {
          firstSeenAt: "2026-05-01T00:00:00.000Z",
          lastSeenAt: "2026-05-01T00:00:01.000Z",
          duplicate: true,
        },
        200,
      ),
    ];
    const submittedBodies: string[] = [];
    const provider = await makeProvider(async (input, init) => {
      const url = new URL(String(input));
      expect(url.pathname).toBe("/submit");
      expect(init?.method).toBe("POST");
      expect(init?.headers).toMatchObject({
        "content-type": "application/vnd.midgard.v1+cbor",
      });
      const body =
        init?.body instanceof Uint8Array
          ? Buffer.from(init.body)
          : Buffer.from(await new Response(init?.body).arrayBuffer());
      const submission = decodeMidgardProofSubmission(body);
      expect(submission.transactionCbor.toString("hex")).toBe(submitTx.txHex);
      expect(Object.keys(submission)).toEqual(["transactionCbor"]);
      submittedBodies.push(submission.transactionCbor.toString("hex"));
      return responses.shift()!;
    });

    await expect(provider.submitTx(submitTx.txHex)).resolves.toMatchObject({
      txId: submitTx.txId,
      httpStatus: 202,
      duplicate: false,
    });
    await expect(provider.submitTx(submitTx.txHex)).resolves.toMatchObject({
      txId: submitTx.txId,
      httpStatus: 200,
      duplicate: true,
    });
    expect(submittedBodies).toStrictEqual([submitTx.txHex, submitTx.txHex]);
  });

  it("rejects submit responses for a different tx id", async () => {
    const provider = await makeProvider(async () =>
      submitAdmission({ txId: "22".repeat(32) }),
    );

    await expect(provider.submitTx(submitTx.txHex)).rejects.toBeInstanceOf(
      ProviderPayloadError,
    );
  });

  it("rejects malformed or oversized direct submit payloads before posting", async () => {
    let submitCalls = 0;
    const provider = await makeProvider(async (input) => {
      const url = new URL(String(input));
      if (url.pathname === "/submit") {
        submitCalls += 1;
      }
      return jsonResponse(
        {
          txId: outRef.txHash,
          status: "queued",
          duplicate: false,
        },
        202,
      );
    });

    await expect(provider.submitTx("zz")).rejects.toBeInstanceOf(
      ProviderPayloadError,
    );
    await expect(provider.submitTx("00")).rejects.toBeInstanceOf(
      ProviderPayloadError,
    );
    await expect(
      provider.submitTx(
        "00".repeat(protocolInfo.submissionLimits.maxSubmitTxCborBytes + 1),
      ),
    ).rejects.toBeInstanceOf(ProviderPayloadError);
    expect(submitCalls).toBe(0);
  });

  it("rejects malformed durable submit admission metadata", async () => {
    const malformedResponses = [
      submitAdmission({ txId: "not-a-tx-id" }),
      submitAdmission({ status: "mystery" }),
      submitAdmission({ duplicate: undefined }),
      submitAdmission({ duplicate: true }),
      submitAdmission({}, 200),
      submitAdmission({ status: "accepted" }),
      submitAdmission({ firstSeenAt: 123 }),
      submitAdmission({ lastSeenAt: 123 }),
    ];

    for (const response of malformedResponses) {
      const provider = await makeProvider(async () => response);
      await expect(provider.submitTx(submitTx.txHex)).rejects.toBeInstanceOf(
        ProviderPayloadError,
      );
    }
  });

  it("classifies conflict, backlog, and transport submit failures", async () => {
    const conflict = await makeProvider(async () =>
      jsonResponse({ error: "E_TX_ID_BYTES_CONFLICT" }, 409),
    );
    await expect(conflict.submitTx(submitTx.txHex)).rejects.toMatchObject({
      statusCode: 409,
      retryable: false,
    });

    const backlog = await makeProvider(
      async () => new Response("busy", { status: 503 }),
    );
    await expect(backlog.submitTx(submitTx.txHex)).rejects.toMatchObject({
      statusCode: 503,
      retryable: true,
    });

    const transport = await makeProvider(async () => {
      throw new Error("connection reset");
    });
    await expect(transport.submitTx(submitTx.txHex)).rejects.toBeInstanceOf(
      ProviderTransportError,
    );
  });

  it("rejects invalid protocol current slot strings", async () => {
    await expect(
      MidgardNodeProvider.create({
        endpoint: "http://127.0.0.1:3000",
        fetch: async () =>
          jsonResponse({ ...protocolInfoJson, currentSlot: "-1" }),
      }),
    ).rejects.toBeInstanceOf(ProviderPayloadError);

    await expect(
      MidgardNodeProvider.create({
        endpoint: "http://127.0.0.1:3000",
        fetch: async () =>
          jsonResponse({ ...protocolInfoJson, currentSlot: 123456 }),
      }),
    ).rejects.toBeInstanceOf(ProviderPayloadError);
  });
});
