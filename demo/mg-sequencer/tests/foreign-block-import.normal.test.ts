import { unwrapDaPayload } from "@al-ft/midgard-core/da-payload-envelope";
import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { describe, expect, it } from "vitest";

import { normalFixture } from "./foreign-block-import.normal-fixture.js";
import { withBuiltValidationTracePair } from "./helpers/foreign-block.js";

/**
 * The payload body under `bytes`, decoded whole: its counts and its own
 * member names are in the bytes, not in the view a reader is handed.
 */
const bodyOf = async (bytes: Buffer) =>
  SDKDa.decodeDaPayload(
    Buffer.from(
      (
        await unwrapDaPayload(bytes, {
          maxPayloadBytes: DA_TRANSPORT_LIMITS.maxPayloadBytes,
        })
      ).innerBytes,
    ),
  ).block_body;

describe("normal foreign event identity", () => {
  it("imports an honest signed normal transfer", async () => {
    const f = await normalFixture();
    expect(f.sourceKey).toBe(f.transactionId);
    const result = await f.imported();
    if (result._tag === "Left") throw result.left;
    expect(result._tag).toBe("Right");
  });
  it("imports an honest block with a transaction whose header pins the validation-trace pair to the empty tree", async () => {
    const f = await normalFixture();
    const { header } = f;
    const { counts } = await bodyOf(f.bytes);
    const validation_traces = f.block.validationTraces;
    expect(header.validationTracesRoot).toBe(SDK.EMPTY_MERKLE_TREE_ROOT);
    expect(header.validationTraceCount).toBe(0n);
    expect(header.l2TransactionCount).toBe(1n);
    expect(counts.validationTraceCount).toBe(1n);
    expect(validation_traces).toHaveLength(1);
    const result = await f.imported();
    if (result._tag === "Left") throw result.left;
    expect(result._tag).toBe("Right");
  });
  it("refuses a block whose header commits its built validation-trace pair", async () => {
    const f = await normalFixture();
    const result = await f.imported(await withBuiltValidationTracePair(f));
    expect(result._tag).toBe("Left");
    if (result._tag === "Left")
      expect(result.left).toMatchObject({
        reason: "invalid",
        detail: expect.stringMatching(
          /^foreign DA commitment mismatch: validation_traces_root,validationTraceCount$/,
        ),
      });
  });
  it("imports a PlutusV3 spend under its placeholder descriptor with no retained witnesses", async () => {
    const f = await normalFixture(false, "plutus");
    const body = await bodyOf(f.bytes);
    expect(Object.keys(body)).not.toContain("cek_program_material");
    expect(body.validation_trace_witnesses).toEqual([]);
    expect((await f.imported())._tag).toBe("Right");
  });
  it("refuses a wrong normal source key even when every DA and semantic commitment is regenerated", async () => {
    const f = await normalFixture(true);
    expect(f.sourceKey).not.toBe(f.transactionId);
    const result = await f.imported();
    expect(result._tag).toBe("Left");
    if (result._tag === "Left")
      expect(result.left).toMatchObject({
        reason: "invalid",
        detail: expect.stringContaining(
          "foreign normal transaction source key differs from canonical transaction id",
        ),
      });
  });
});
