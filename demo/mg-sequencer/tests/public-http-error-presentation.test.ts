import { describe, expect, it } from "vitest";

import { publicSubmissionDiagnostic } from "../src/commands/listen-public-error-presentation.js";

const unsafe = "arbitrary private provider words cHJpdmF0ZS1rZXktbWF0ZXJpYWw=";
describe("public error presentation", () => {
  it("publishes the declared submission code instead of any free-form diagnostic, keeping explicit private behavior", () => {
    expect(
      publicSubmissionDiagnostic(unsafe, "E_INVALID_CANONICAL_TX", "mainnet"),
    ).toBe("E_INVALID_CANONICAL_TX");
    expect(
      publicSubmissionDiagnostic(
        unsafe,
        "E_TX_ID_BYTES_CONFLICT",
        "preprod-public",
      ),
    ).toBe("E_TX_ID_BYTES_CONFLICT");
    expect(
      publicSubmissionDiagnostic(
        unsafe,
        "E_INVALID_CANONICAL_TX",
        "preprod-testing",
      ),
    ).toBe(unsafe);
  });
});
