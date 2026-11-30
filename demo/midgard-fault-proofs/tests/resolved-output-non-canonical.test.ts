import {
  acceptedVerdictSubject,
  forcedVerdictSubject,
} from "@al-ft/midgard-sdk/fraud-proof";
import { describe, expect, it } from "vitest";

import { classifyResolvedOutputNonCanonicalFinding } from "../src/resolved-output-non-canonical/resolved-output-non-canonical.js";

const txId = "11".repeat(32);
const accepted = acceptedVerdictSubject(txId);
const rejected = (sourceKind = 1, inputIndex = 4) =>
  forcedVerdictSubject({
    transactionId: txId,
    sourceKey: { transactionId: "22".repeat(32), outputIndex: 0n },
    rejectionReason: {
      InputSpentOutputNonCanonical: {
        source_kind: BigInt(sourceKind),
        input_index: BigInt(inputIndex),
      },
    },
  });

describe("resolvedOutputNonCanonical V1 family boundary", () => {
  it("admits either exact prior-input collection for accepted subjects", () => {
    expect(() =>
      classifyResolvedOutputNonCanonicalFinding({
        subject: accepted,
        coordinate: { sourceKind: 0, inputIndex: 0 },
      }),
    ).not.toThrow();
    expect(() =>
      classifyResolvedOutputNonCanonicalFinding({
        subject: accepted,
        coordinate: { sourceKind: 1, inputIndex: 9 },
      }),
    ).not.toThrow();
  });

  it("binds the forced reason constructor and coordinate exactly", () => {
    expect(() =>
      classifyResolvedOutputNonCanonicalFinding({
        subject: rejected(),
        coordinate: { sourceKind: 1, inputIndex: 4 },
      }),
    ).not.toThrow();
    expect(() =>
      classifyResolvedOutputNonCanonicalFinding({
        subject: rejected(),
        coordinate: { sourceKind: 0, inputIndex: 4 },
      }),
    ).toThrow(/coordinate was substituted/u);
    expect(() =>
      classifyResolvedOutputNonCanonicalFinding({
        subject: rejected(),
        coordinate: { sourceKind: 1, inputIndex: 3 },
      }),
    ).toThrow(/coordinate was substituted/u);
  });

  it("refuses an adjacent input-not-found reason independently", () => {
    const other = forcedVerdictSubject({
      transactionId: txId,
      sourceKey: { transactionId: "22".repeat(32), outputIndex: 0n },
      rejectionReason: {
        InputNotFound: { source_kind: 1n, input_index: 4n },
      },
    });
    expect(() =>
      classifyResolvedOutputNonCanonicalFinding({
        subject: other,
        coordinate: { sourceKind: 1, inputIndex: 4 },
      }),
    ).toThrow(/wrong typed rejection reason/u);
  });
});
