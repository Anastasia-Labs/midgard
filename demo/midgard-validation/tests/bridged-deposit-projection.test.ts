import { deriveBridgedL1PolicyId } from "@al-ft/midgard-core/bridged-assets";
import { decodeMidgardTxOutput } from "@al-ft/midgard-core/codec";
import { describe, expect, it } from "vitest";

import { deriveCanonicalOriginalDepositTransitionEffect } from "../src/transition-effect.js";

describe("deriveCanonicalOriginalDepositTransitionEffect bridged policy projection", () => {
  it("projects L1 policies into derived L2 namespace, re-sorts policy order, and preserves CIP-68 asset names", () => {
    // L1 order: policy0a < policyAb; derived L2 order reverses: 0x2e.. < 0x5b..
    const policy0a = "0a".repeat(28);
    const policyAb = "ab".repeat(28);
    const bridged0a = deriveBridgedL1PolicyId(policy0a);
    const bridgedAb = deriveBridgedL1PolicyId(policyAb);
    const cip68Ref = "000643b04d696467617264";
    const cip68User = "000de1404d696467617264";

    const effect = deriveCanonicalOriginalDepositTransitionEffect({
      configuredNetwork: "Preprod",
      eventId: { transactionId: "11".repeat(32), outputIndex: 0n },
      l2NetworkId: 0n,
      l2Address: {
        paymentCredential: { PublicKeyCredential: ["aa".repeat(28)] },
        stakeCredential: null,
      },
      l2DatumCbor: null,
      originalAssets: {
        lovelace: 5_000_000n,
        [`${policy0a}${cip68User}`]: 1n,
        [`${policy0a}${cip68Ref}`]: 1n,
        [`${policyAb}ff`]: 42n,
      },
    });

    expect(effect.operations).toHaveLength(1);
    const insert = effect.operations[0]!;
    expect(insert.type).toBe("insert");
    if (insert.type !== "insert") return;

    const decoded = decodeMidgardTxOutput(insert.outputCbor);
    expect(decoded.value.lovelace).toBe(5_000_000n);
    expect([...decoded.value.assets.keys()]).toEqual([bridgedAb, bridged0a]);
    expect([...decoded.value.assets.get(bridgedAb)!.entries()]).toEqual([
      ["ff", 42n],
    ]);
    expect([...decoded.value.assets.get(bridged0a)!.entries()]).toEqual([
      [cip68Ref, 1n],
      [cip68User, 1n],
    ]);
  });
});
