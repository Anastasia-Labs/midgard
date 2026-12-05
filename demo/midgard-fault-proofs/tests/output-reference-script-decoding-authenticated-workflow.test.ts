import { describe, expect, it } from "vitest";

import { outputReferenceScriptDecodingStageFromL1 } from "../src/output-reference-script-decoding/authenticated-workflow.derive-output-reference-script-decoding-authenticated-source.js";

describe("outputReferenceScriptDecoding production workflow", () => {
  it("maps all six authenticated raw-L1 physical steps", () => {
    expect(
      [1, 2, 3, 4, 5, 6].map((step) =>
        outputReferenceScriptDecodingStageFromL1({
          kind: "step",
          step,
        } as never),
      ),
    ).toEqual([
      "step01",
      "step02",
      "outputScan",
      "referenceBind",
      "scan",
      "step06",
    ]);
    expect(() =>
      outputReferenceScriptDecodingStageFromL1({
        kind: "step",
        step: 7,
      } as never),
    ).toThrow(/exceeds six-step topology/u);
  });
});
