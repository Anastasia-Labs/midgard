import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { describe, expect, it } from "vitest";

import { normalFixture } from "./foreign-block-import.normal-fixture.js";
import {
  rehash,
  withBuiltValidationTracePair,
} from "./helpers/foreign-block.js";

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
    const view = await SDKDa.decodeDaBlockView(f.bytes);
    expect(header.validationTracesRoot).toBe(SDK.EMPTY_MERKLE_TREE_ROOT);
    expect(header.validationTraceCount).toBe(0n);
    expect(header.l2TransactionCount).toBe(1n);
    expect(view.transactions).toHaveLength(1);
    const result = await f.imported();
    if (result._tag === "Left") throw result.left;
    expect(result._tag).toBe("Right");
  });
  it("holds a transaction to the fee schedule its own block's header commits", async () => {
    const f = await normalFixture();
    expect(f.header.totalFees).toBe(0n);
    const result = await f.imported(
      await rehash({ ...f.block, header: { ...f.header, minFeeB: 1n } }),
    );
    expect(result).toMatchObject({
      _tag: "Left",
      left: {
        reason: "invalid",
        detail: expect.stringContaining("rejected by replay"),
      },
    });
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
    const body = await SDKDa.decodeDaBlockView(f.bytes);
    expect(Object.keys(body)).not.toContain("cek_program_material");
    expect(Object.keys(body)).not.toContain("validation_trace_witnesses");
    expect((await f.imported())._tag).toBe("Right");
  });
  it("refuses a transition keyed by an alias for the transaction id derived from the blob", async () => {
    const f = await normalFixture(true);
    expect(f.sourceKey).not.toBe(f.transactionId);
    const result = await f.imported();
    expect(result._tag).toBe("Left");
    if (result._tag === "Left")
      expect(result.left).toMatchObject({
        reason: "invalid",
        detail: expect.stringContaining(
          "foreign transition source coverage/phase mismatch",
        ),
      });
  });
});
