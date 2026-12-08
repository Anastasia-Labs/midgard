import "./provider.protocol-info.js";

import { describe, expect, it } from "vitest";

import {
  ProviderCapabilityError,
  ProviderHttpError,
  ProviderPayloadError,
} from "../src/index.js";
import { jsonResponse, makeProvider } from "./provider.protocol-info.js";

const EVENT_ID = `d8799f5820${"ab".repeat(32)}00ff`;
const TX_HASH = "11".repeat(32);
const HEADER_HASH = "22".repeat(28);
const ROOT_HEX = "33".repeat(32);
const PHAS_ROOT = "44".repeat(32);
const PROOF_CBOR = "80";

describe("MidgardNodeProvider event-status endpoints", () => {
  it("fetches and parses GET /withdrawal-status with membership proof", async () => {
    const provider = await makeProvider(async (input) => {
      const url = new URL(String(input));
      expect(url.pathname).toBe("/withdrawal-status");
      expect(url.searchParams.get("event_id")).toBe(EVENT_ID);
      return jsonResponse({
        eventId: EVENT_ID,
        status: "projected",
        cardanoTxHash: TX_HASH,
        inclusionTime: "2026-12-07T00:00:00.000Z",
        retiredReason: null,
        headerHash: HEADER_HASH,
        withdrawalsRoot: ROOT_HEX,
        headLevel: "safe",
        withdrawalInfoCbor: "d87980",
        validity: "WithdrawalIsValid",
        validityCbor: "d87980",
        membership: {
          phasRoot: PHAS_ROOT,
          count: "3",
          proofCbor: PROOF_CBOR,
        },
        mmrProof: {
          withdrawalsRoot: ROOT_HEX,
          forcedTransactionsRoot: "55".repeat(32),
          pathBits: "1",
          siblings: ["66".repeat(32)],
          prefixPeaks: ["77".repeat(32)],
          tailBag: "00".repeat(32),
        },
      });
    });

    await expect(
      provider.getWithdrawalStatus(EVENT_ID.toUpperCase()),
    ).resolves.toEqual({
      eventId: EVENT_ID,
      status: "projected",
      cardanoTxHash: TX_HASH,
      inclusionTime: "2026-12-07T00:00:00.000Z",
      retiredReason: null,
      headerHash: HEADER_HASH,
      withdrawalsRoot: ROOT_HEX,
      headLevel: "safe",
      withdrawalInfoCbor: "d87980",
      validity: "WithdrawalIsValid",
      validityCbor: "d87980",
      membership: {
        phasRoot: PHAS_ROOT,
        count: 3n,
        proofCbor: PROOF_CBOR,
      },
      mmrProof: {
        withdrawalsRoot: ROOT_HEX,
        forcedTransactionsRoot: "55".repeat(32),
        pathBits: 1n,
        siblings: ["66".repeat(32)],
        prefixPeaks: ["77".repeat(32)],
        tailBag: "00".repeat(32),
      },
    });
  });

  it("fetches and parses GET /deposit-status with nullable follower fields", async () => {
    const provider = await makeProvider(async (input) => {
      const url = new URL(String(input));
      expect(url.pathname).toBe("/deposit-status");
      expect(url.searchParams.get("eventId")).toBe(EVENT_ID);
      return jsonResponse({
        eventId: EVENT_ID,
        eventInfo: null,
        status: "projected",
        cardanoTxHash: null,
        inclusionTime: null,
        projectedHeaderHash: HEADER_HASH,
        depositsRoot: ROOT_HEX,
        headLevel: "final",
      });
    });

    await expect(provider.getDepositStatus(EVENT_ID)).resolves.toEqual({
      eventId: EVENT_ID,
      eventInfo: null,
      status: "projected",
      cardanoTxHash: null,
      inclusionTime: null,
      projectedHeaderHash: HEADER_HASH,
      depositsRoot: ROOT_HEX,
      headLevel: "final",
    });
  });

  it("maps 404 to undefined, 405/501 to ProviderCapabilityError, and 503 to retryable ProviderHttpError", async () => {
    const provider404 = await makeProvider(
      async () =>
        new Response(JSON.stringify({ error: "not found" }), { status: 404 }),
    );
    await expect(
      provider404.getWithdrawalStatus(EVENT_ID),
    ).resolves.toBeUndefined();
    await expect(
      provider404.getDepositStatus(EVENT_ID),
    ).resolves.toBeUndefined();

    const provider501 = await makeProvider(
      async () =>
        new Response(JSON.stringify({ error: "disabled" }), { status: 501 }),
    );
    await expect(
      provider501.getWithdrawalStatus(EVENT_ID),
    ).rejects.toBeInstanceOf(ProviderCapabilityError);
    await expect(provider501.getDepositStatus(EVENT_ID)).rejects.toBeInstanceOf(
      ProviderCapabilityError,
    );

    const provider503 = await makeProvider(
      async () =>
        new Response(JSON.stringify({ error: "busy" }), { status: 503 }),
    );
    await expect(
      provider503.getWithdrawalStatus(EVENT_ID),
    ).rejects.toMatchObject({
      name: ProviderHttpError.name,
      statusCode: 503,
      retryable: true,
    });
    await expect(provider503.getDepositStatus(EVENT_ID)).rejects.toMatchObject({
      name: ProviderHttpError.name,
      statusCode: 503,
      retryable: true,
    });
  });

  it("rejects malformed inputs, eventId mismatch, and bad membership proofs", async () => {
    const providerMismatch = await makeProvider(async () =>
      jsonResponse({
        eventId: "deadbeef",
        status: "projected",
        cardanoTxHash: null,
        inclusionTime: null,
        retiredReason: null,
        headerHash: null,
        withdrawalsRoot: null,
        withdrawalInfoCbor: null,
        validity: null,
        validityCbor: null,
        membership: null,
      }),
    );
    await expect(
      providerMismatch.getWithdrawalStatus("not-hex"),
    ).rejects.toBeInstanceOf(ProviderPayloadError);
    await expect(
      providerMismatch.getWithdrawalStatus(EVENT_ID),
    ).rejects.toBeInstanceOf(ProviderPayloadError);

    const providerBadProof = await makeProvider(async () =>
      jsonResponse({
        eventId: EVENT_ID,
        status: "projected",
        cardanoTxHash: null,
        inclusionTime: null,
        retiredReason: null,
        headerHash: HEADER_HASH,
        withdrawalsRoot: ROOT_HEX,
        withdrawalInfoCbor: "d87980",
        validity: "WithdrawalIsValid",
        validityCbor: "d87980",
        membership: {
          phasRoot: PHAS_ROOT,
          count: "0",
          proofCbor: PROOF_CBOR,
        },
      }),
    );
    await expect(
      providerBadProof.getWithdrawalStatus(EVENT_ID),
    ).rejects.toBeInstanceOf(ProviderPayloadError);
  });
});
