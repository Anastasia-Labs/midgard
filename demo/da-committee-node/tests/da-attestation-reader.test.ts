import type {
  FactStore,
  StoredOutput,
  UtxoRead,
} from "@al-ft/midgard-l1-follower";
import * as SDK from "@al-ft/midgard-sdk/da";
import {
  credentialToAddress,
  Data,
  getAddressDetails,
} from "@lucid-evolution/lucid";
import { blake2b } from "@noble/hashes/blake2.js";
import { describe, expect, it } from "vitest";

import { followerDaAttestationReader } from "../src/l1/da-attestation-reader.js";
import { bytesToHex } from "../src/utils/hex.js";

const scriptAddress = (hash: string): string =>
  credentialToAddress("Preprod", { type: "Script", hash });

const config = {
  deploymentFingerprint: "dd".repeat(28),
  daParamsGovernorPolicyId: "55".repeat(28),
  daParamsGovernorAddress: scriptAddress("56".repeat(28)),
};
const elsewhere = scriptAddress("77".repeat(28));

const committeeHex = "01".repeat(32) + "02".repeat(32);
const paramsDatum: SDK.DaParamsDatum = {
  committee: committeeHex,
  committee_signers_hash: bytesToHex(
    blake2b(Buffer.from(committeeHex, "hex"), { dkLen: 32 }),
  ),
  da_threshold: 2n,
  owners: ["22".repeat(28), "33".repeat(28)],
  update_threshold: 2n,
};

const output = (
  txByte: string,
  address: string,
  policyId: string,
  assetName: string,
  datum: Buffer | null,
  slot: number | null = 120,
): StoredOutput => ({
  outRef: { txHash: Buffer.from(txByte.repeat(32), "hex"), index: 0 },
  output: {
    address: Buffer.from(getAddressDetails(address).address.hex, "hex"),
    paymentCredential: null,
    stakeCredential: null,
    lovelace: 5_000_000n,
    assets: new Map([[policyId, new Map([[assetName, 1n]])]]),
    datumHash: null,
    datum,
    scriptRef: null,
  },
  created: slot === null ? null : { slot, txIndex: 0 },
  seedSlot: slot === null ? 7 : null,
  spent: null,
});

const paramsOutput = (
  txByte: string,
  address = config.daParamsGovernorAddress,
) =>
  output(
    txByte,
    address,
    config.daParamsGovernorPolicyId,
    SDK.DA_PARAMS_ASSET_NAME,
    Buffer.from(
      Data.to(paramsDatum as never, SDK.DaParamsDatum as never),
      "hex",
    ),
  );

/** A fact store holding `rows` live. */
const facts = (
  rows: readonly StoredOutput[] | UtxoRead,
): Pick<FactStore, "liveUtxos"> & {
  asked: unknown[];
} => {
  const asked: unknown[] = [];
  return {
    asked,
    liveUtxos: async (query) => {
      asked.push(query);
      if (!Array.isArray(rows)) return rows as UtxoRead;
      const unit = query as { policyId: Buffer; assetName: Buffer };
      return {
        kind: "ok",
        utxos: (rows as readonly StoredOutput[]).filter(
          (row) =>
            row.output.assets
              .get(unit.policyId.toString("hex"))
              ?.has(unit.assetName.toString("hex")) === true,
        ),
      };
    },
  };
};

describe("the DA parameters, read from the follower's facts", () => {
  it("decodes the one DA params output at the configured address", async () => {
    const store = facts([paramsOutput("aa"), paramsOutput("bb", elsewhere)]);
    await expect(
      followerDaAttestationReader(store, config).fetchDaParams(),
    ).resolves.toMatchObject({
      outRef: { txHash: Buffer.alloc(32, 0xaa), index: 0 },
      committeeHex,
      committeeSignersHash: paramsDatum.committee_signers_hash,
      threshold: 2,
      ownerCount: 2,
      updateThreshold: 2,
    });
    expect(store.asked).toEqual([
      {
        by: "unit",
        policyId: Buffer.from(config.daParamsGovernorPolicyId, "hex"),
        assetName: Buffer.from(SDK.DA_PARAMS_ASSET_NAME, "hex"),
      },
    ]);
  });

  it.each([
    ["none", []],
    ["two", [paramsOutput("aa"), paramsOutput("bb")]],
  ] as const)(
    "refuses %s DA params outputs at the configured address",
    async (_label, rows) => {
      await expect(
        followerDaAttestationReader(facts(rows), config).fetchDaParams(),
      ).rejects.toThrow(/expected exactly one DA params UTxO/u);
    },
  );

  it("rejects a governor output without its inline datum", async () => {
    const row = paramsOutput("aa");
    await expect(
      followerDaAttestationReader(
        facts([{ ...row, output: { ...row.output, datum: null } }]),
        config,
      ).fetchDaParams(),
    ).rejects.toThrow(
      `DA params UTxO ${"aa".repeat(32)}#0 has no inline datum`,
    );
  });

  it("passes on a refused read rather than reading nothing", async () => {
    await expect(
      followerDaAttestationReader(
        facts({ kind: "not_initialized", detail: "no cursor" } as UtxoRead),
        config,
      ).fetchDaParams(),
    ).rejects.toThrow("DA params read refused: not_initialized: no cursor");
  });
});
