import { readFileSync } from "node:fs";

import { describe, expect, it } from "vitest";

import { buildCekContextTail, parseFaultProofBlueprint } from "../src/index.js";

const AWARD = "aa".repeat(28);
const CT_POLICY = "bb".repeat(28);
const FIELD_PREIMAGE_POLICY = "cc".repeat(28);

const blueprint = () =>
  parseFaultProofBlueprint(
    JSON.parse(
      readFileSync(
        new URL("../../../onchain/plutarch/plutus.json", import.meta.url),
        "utf8",
      ),
    ) as unknown,
  );

describe("buildCekContextTail protocol parameters", () => {
  it("applies the protocol parameters policy to the txInfo stage alone", () => {
    const loaded = blueprint();
    const preprod = buildCekContextTail(
      loaded,
      "Preprod",
      AWARD,
      CT_POLICY,
      FIELD_PREIMAGE_POLICY,
      "dd".repeat(28),
    );
    const devnet = buildCekContextTail(
      loaded,
      "Preprod",
      AWARD,
      CT_POLICY,
      FIELD_PREIMAGE_POLICY,
      "ee".repeat(28),
    );
    expect(devnet.txInfo.spendingScriptHash).not.toBe(
      preprod.txInfo.spendingScriptHash,
    );
    for (const stage of Object.keys(preprod) as (keyof typeof preprod)[]) {
      if (stage === "txInfo") continue;
      expect(devnet[stage].spendingScriptHash, stage).toBe(
        preprod[stage].spendingScriptHash,
      );
    }
  });
});
