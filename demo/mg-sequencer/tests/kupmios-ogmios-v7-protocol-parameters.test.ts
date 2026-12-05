import { Kupmios } from "@lucid-evolution/lucid";
import { afterEach, describe, expect, it, vi } from "vitest";

import { OGMIOS_V7_PROTOCOL_PARAMETERS } from "./helpers/cardano-protocol-parameters.js";

const responseWith = (
  referenceScriptSize: Readonly<Record<string, unknown>>,
) => ({
  jsonrpc: "2.0",
  method: "queryLedgerState/protocolParameters",
  id: null,
  result: { ...OGMIOS_V7_PROTOCOL_PARAMETERS, ...referenceScriptSize },
});

const protocolParametersFrom = async (payload: unknown) => {
  vi.stubGlobal(
    "fetch",
    vi.fn(async () =>
      Response.json(payload, {
        status: 200,
        headers: { "content-type": "application/json" },
      }),
    ),
  );
  return new Kupmios(
    "http://127.0.0.1:1442",
    "http://127.0.0.1:1337",
  ).getProtocolParameters();
};

describe("Kupmios canonical Ogmios v7 protocol parameters", () => {
  afterEach(() => {
    vi.unstubAllGlobals();
  });

  it("accepts the canonical maxReferenceScriptsSizePerTransaction field", async () => {
    await expect(
      protocolParametersFrom(
        responseWith({
          maxReferenceScriptsSizePerTransaction: { bytes: 204_800 },
        }),
      ),
    ).resolves.toMatchObject({
      minFeeA: 44,
      minFeeB: 155_381,
      maxTxSize: 16_384,
      minFeeRefScriptCostPerByte: 15,
    });
  });

  it("normalizes the legacy Ogmios v6 field", async () => {
    await expect(
      protocolParametersFrom(
        responseWith({ maxReferenceScriptsSize: { bytes: 204_800 } }),
      ),
    ).resolves.toMatchObject({
      minFeeA: 44,
      minFeeB: 155_381,
      maxTxSize: 16_384,
      minFeeRefScriptCostPerByte: 15,
    });
  });

  it("fails closed when legacy and canonical fields conflict", async () => {
    await expect(
      protocolParametersFrom(
        responseWith({
          maxReferenceScriptsSize: { bytes: 102_400 },
          maxReferenceScriptsSizePerTransaction: { bytes: 204_800 },
        }),
      ),
    ).rejects.toThrow(/Conflicting Ogmios protocol parameters/);
  });

  it("fails closed when the canonical field is missing", async () => {
    await expect(protocolParametersFrom(responseWith({}))).rejects.toThrow(
      /maxReferenceScriptsSize/,
    );
  });

  it("retains numeric validation for the canonical field", async () => {
    await expect(
      protocolParametersFrom(
        responseWith({
          maxReferenceScriptsSizePerTransaction: { bytes: "204800" },
        }),
      ),
    ).rejects.toThrow(/Expected number/);
  });
});
