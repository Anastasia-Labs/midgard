import * as SDKDa from "@al-ft/midgard-sdk/da";
import { describe, expect, it } from "vitest";

import { normalFixture } from "./foreign-block-import.normal-fixture.js";

describe("normal foreign event identity", () => {
  it("imports an honest signed normal transfer", async () => {
    const f = await normalFixture();
    expect(f.sourceKey).toBe(f.transactionId);
    const result = await f.imported();
    if (result._tag === "Left") throw result.left;
    expect(result._tag).toBe("Right");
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
