import { describe, expect, it } from "vitest";

import { executionSourceScriptDecodingSubjectConvicts } from "../src/fraud-proof/execution-source-script-decoding.js";
import {
  acceptedVerdictSubject,
  forcedVerdictSubject,
  type VerdictSubject,
} from "../src/fraud-proof/proof-thread-substrate.js";
import type { RejectionReason } from "../src/rejection-reason.js";

const forced = (reason: RejectionReason | null): VerdictSubject =>
  forcedVerdictSubject({
    transactionId: "ab".repeat(32),
    sourceKey: { transactionId: "cd".repeat(32), outputIndex: 0n },
    rejectionReason: reason,
  });

// The same rows are pinned on-chain in
// execution-source-script-decoding/terminal.test.ak; change both together.
describe("execution-source-script-decoding verdict twin", () => {
  it("convicts every recorded decoding arm and nothing else", () => {
    const at = (purpose_kind: bigint, purpose_index: bigint) => ({
      purpose_kind,
      purpose_index,
    });
    const rows: readonly [VerdictSubject, boolean][] = [
      [forced({ ExecutionNativeScriptMalformed: at(0n, 0n) }), true],
      [forced({ ExecutionNativeScriptNodeLimit: at(1n, 7n) }), true],
      [forced({ ExecutionNativeScriptDepthLimit: at(3n, 255n) }), true],
      [forced({ ExecutionNativeScriptMalformed: at(2n, 0n) }), true],
      [forced({ ExecutionNativeScriptNodeLimit: at(0n, 1024n) }), true],
      [forced({ ExecutionNativeScriptDepthLimit: at(1n, 0n) }), true],
      [forced({ ExecutionNativeScriptFalse: at(0n, 0n) }), false],
      [forced({ UnusedRedeemer: { redeemer_index: 0n } }), false],
      [forced("ScriptIntegrityHashMismatch"), false],
      [acceptedVerdictSubject("ab".repeat(32)), false],
      [forced(null), false],
    ];
    for (const [subject, expected] of rows)
      expect(executionSourceScriptDecodingSubjectConvicts(subject)).toBe(
        expected,
      );
  });

  it("refuses an acceptance carrying a recorded arm", () => {
    const subject = {
      ...forced({
        ExecutionNativeScriptMalformed: { purpose_kind: 0n, purpose_index: 0n },
      }),
      direction: acceptedVerdictSubject("ab".repeat(32)).direction,
    };
    expect(() =>
      executionSourceScriptDecodingSubjectConvicts(subject),
    ).toThrow();
  });
});
