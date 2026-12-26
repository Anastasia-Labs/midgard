import { decodeMidgardProofSubmission } from "@al-ft/midgard-core/cek-proof";
import { describe, expect, it } from "vitest";

import {
  type MidgardUtxo,
  ProviderHttpError,
  ProviderPayloadError,
} from "../src/index.js";
import {
  address,
  jsonResponse,
  makeProvider,
  outRef,
  submitTx,
} from "./provider.protocol-info.js";

const requestBody = async (init?: RequestInit): Promise<Buffer> =>
  init?.body instanceof Uint8Array
    ? Buffer.from(init.body)
    : Buffer.from(await new Response(init?.body).arrayBuffer());

describe("MidgardNodeProvider.evaluateTx", () => {
  it("posts the draft envelope and parses the budgets", async () => {
    const provider = await makeProvider(async (input, init) => {
      expect(new URL(String(input)).pathname).toBe("/tx/evaluate");
      expect(init?.method).toBe("POST");
      expect(init?.headers).toMatchObject({
        "content-type": "application/vnd.midgard.v1+cbor",
      });
      const submission = decodeMidgardProofSubmission(await requestBody(init));
      expect(submission.transactionCbor.toString("hex")).toBe(submitTx.txHex);
      expect(Object.keys(submission)).toEqual(["transactionCbor"]);
      return jsonResponse({
        redeemers: [
          { tag: 0, index: "1", memory: "1200", steps: "345678" },
          { tag: 1, index: "0", memory: "0", steps: "18446744073709551616" },
        ],
      });
    });

    await expect(provider.evaluateTx(submitTx.txHex)).resolves.toEqual([
      { tag: 0, index: 1n, memory: 1200n, steps: 345678n },
      { tag: 1, index: 0n, memory: 0n, steps: 18446744073709551616n },
    ]);
  });

  it("uses the ledger for oversized automatic overlays and keeps explicit overrides", async () => {
    const sent: number[] = [];
    const provider = await makeProvider(async (_, init) => {
      const body = init?.body;
      sent.push(
        typeof body === "string" ? JSON.parse(body).additionalUtxos.length : 0,
      );
      return jsonResponse({ redeemers: [] });
    });
    const overlay = (count: number, script = ""): MidgardUtxo[] =>
      Array.from({ length: count }, (_, outputIndex) => ({
        ...outRef,
        outputIndex,
        derivedLocally: true,
        output: {
          address,
          assets: { lovelace: 2_000_000n },
          scriptRef: script ? { type: "PlutusV3", script } : null,
        },
      }));
    const evaluate = (additionalUtxos: readonly MidgardUtxo[]) =>
      provider.evaluateTx(submitTx.txHex, {
        additionalUtxos,
        allowLedgerFallback: true,
      });

    await evaluate(overlay(256));
    await evaluate(overlay(257));
    await evaluate(overlay(256, "4d".repeat(2048)));
    await provider.evaluateTx(submitTx.txHex, {
      additionalUtxos: overlay(257),
    });
    expect(sent).toEqual([256, 0, 0, 257]);
  });

  it("rejects malformed budget payloads", async () => {
    for (const payload of [
      {},
      { redeemers: [{ tag: 0, index: 0, memory: "1", steps: "1" }] },
      { redeemers: [{ tag: -1, index: "0", memory: "1", steps: "1" }] },
      { redeemers: [{ tag: 0, index: "0", memory: "01", steps: "1" }] },
      { redeemers: [{ tag: 0, index: "0", memory: "1" }] },
    ]) {
      const provider = await makeProvider(async () => jsonResponse(payload));
      await expect(provider.evaluateTx(submitTx.txHex)).rejects.toBeInstanceOf(
        ProviderPayloadError,
      );
    }
  });

  it("surfaces evaluation failures and marks capacity refusals retryable", async () => {
    const failing = await makeProvider(async () =>
      jsonResponse(
        { error: "E_TX_EVALUATION_FAILED", detail: "script failed" },
        422,
      ),
    );
    const failure = await failing
      .evaluateTx(submitTx.txHex)
      .catch((error: unknown) => error);
    expect(failure).toBeInstanceOf(ProviderHttpError);
    expect(failure).toMatchObject({
      statusCode: 422,
      retryable: false,
      message: "E_TX_EVALUATION_FAILED: script failed",
    });

    const busy = await makeProvider(async () =>
      jsonResponse({ error: "Transaction evaluation capacity is full" }, 503),
    );
    await expect(busy.evaluateTx(submitTx.txHex)).rejects.toMatchObject({
      statusCode: 503,
      retryable: true,
    });
  });
});
