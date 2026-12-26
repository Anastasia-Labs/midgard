import {
  cekCoreFailureSlot,
  cekCoreGroup,
  cekCoreSemanticGroup,
} from "@al-ft/midgard-sdk/fraud-proof";
import { describe, expect, it } from "vitest";

import { midgardCekSemanticGroup } from "../src/cek-semantic-group.js";
import { routingRows } from "./fixtures/cek-core-routing-v1.vectors.mjs";

/**
 * Verifies the unified 17-group / 19-semantic-slot / 8-failure-slot CEK core
 * routing tables in `midgard-sdk` (`cekCoreGroup`, `cekCoreSemanticGroup`,
 * `cekCoreFailureSlot`) and `midgard-validation` (`midgardCekSemanticGroup`)
 * cover every Plutarch dispatch slot and agree identically across all tags.
 */

const rows = routingRows({
  coreGroup: cekCoreGroup,
  semanticGroup: midgardCekSemanticGroup,
  failureSlot: cekCoreFailureSlot,
});

describe("CEK core routing vectors", () => {
  it("routes each of the 17 core groups, 19 semantics slots and 8 failure slots", () => {
    expect(
      [...new Set(rows.coreGroup.routed.map(({ group }) => group))].sort(
        (left, right) => left - right,
      ),
    ).toEqual(Array.from({ length: 17 }, (_, group) => group));
    expect(
      [...new Set(rows.semanticGroup.routed.map(({ group }) => group))].sort(
        (left, right) => left - right,
      ),
    ).toEqual(Array.from({ length: 19 }, (_, group) => group));
    expect(
      [...new Set(rows.failureSlot.routed.map(({ slot }) => slot))].sort(
        (left, right) => left - right,
      ),
    ).toEqual(Array.from({ length: 8 }, (_, slot) => slot));
  });

  it("refuses every boundary vector outside the routing tables", () => {
    expect(rows.coreGroup.refused.length).toBeGreaterThan(0);
    for (const { mode, arm, tag, materialTag } of rows.coreGroup.refused) {
      expect(
        cekCoreGroup(BigInt(mode), arm, BigInt(tag), materialTag),
      ).toBeUndefined();
    }
    expect(rows.semanticGroup.refused.length).toBeGreaterThan(0);
    for (const { tag } of rows.semanticGroup.refused) {
      expect(midgardCekSemanticGroup(BigInt(tag), 0)).toBeNull();
      expect(cekCoreSemanticGroup(BigInt(tag), 0)).toBeUndefined();
    }
    expect(rows.failureSlot.refused.length).toBeGreaterThan(0);
    for (const { tag } of rows.failureSlot.refused) {
      expect(cekCoreFailureSlot(BigInt(tag), null, 0)).toBeUndefined();
    }
  });

  it("keeps midgardCekSemanticGroup identical to SDK cekCoreSemanticGroup across all tags and material tags", () => {
    for (let tag = -1; tag <= 105; tag += 1) {
      for (const materialTag of [undefined, 0, 1]) {
        const sdkSlot = cekCoreSemanticGroup(BigInt(tag), materialTag);
        expect(midgardCekSemanticGroup(BigInt(tag), materialTag)).toBe(
          sdkSlot === undefined ? null : sdkSlot,
        );
      }
    }
  });
});
