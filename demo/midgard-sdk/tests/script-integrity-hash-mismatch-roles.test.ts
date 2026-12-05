import { describe, expect, it } from "vitest";

import {
  acceptedVerdictSubject,
  forcedVerdictSubject,
  type VerdictSubject,
} from "../src/fraud-proof/proof-thread-substrate.js";
import { scriptIntegrityHashMismatchConvicts } from "../src/fraud-proof/script-integrity-hash-mismatch.js";
import type { RejectionReason } from "../src/rejection-reason.js";

const TX = "ab".repeat(32);

const accepted = acceptedVerdictSubject(TX);

const forced = (reason: RejectionReason | null): VerdictSubject =>
  forcedVerdictSubject({
    transactionId: TX,
    sourceKey: { transactionId: "cd".repeat(32), outputIndex: 0n },
    rejectionReason: reason,
  });

const context = { body_network_mismatch: false };

describe("script-integrity-hash-mismatch conviction twin", () => {
  // The same cases are pinned on-chain in
  // script-integrity-hash-mismatch/terminal.test.ak; change both together.
  it("convicts each direction exactly when its verdict contradicts the hash", () => {
    const rows: readonly [VerdictSubject, boolean, boolean][] = [
      [accepted, true, true],
      [accepted, false, false],
      [forced(null), true, true],
      [forced(null), false, false],
      [forced("ScriptIntegrityHashMismatch"), false, true],
      [forced("ScriptIntegrityHashMismatch"), true, false],
      [forced({ UnusedRedeemer: { redeemer_index: 0n } }), true, false],
      [forced({ UnusedRedeemer: { redeemer_index: 0n } }), false, false],
      [forced("ValueNotPreserved"), true, true],
      [forced("ValueNotPreserved"), false, false],
    ];
    for (const [subject, mismatch, convicts] of rows)
      expect(
        scriptIntegrityHashMismatchConvicts(subject, context, mismatch),
      ).toBe(convicts);
  });
});
