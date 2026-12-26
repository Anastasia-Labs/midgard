import {
  computeMidgardNativeTxId,
  encodeMidgardNativeTxCanonical,
  encodeMidgardTxOutput,
} from "@al-ft/midgard-core";
import { encodeMidgardForcedTxCanonical } from "@al-ft/midgard-core/codec/forced";
import {
  acceptedVerdictSubject,
  forcedVerdictSubject,
} from "@al-ft/midgard-sdk/fraud-proof";
import { describe, expect, it } from "vitest";

import {
  classifyOutputReferenceScriptDecodingFinding,
  OUTPUT_REFERENCE_PLUTUS_SCRIPT_UNDECODABLE_VIOLATION_ID,
  OUTPUT_REFERENCE_SCRIPT_DEPTH_LIMIT_VIOLATION_ID,
  OUTPUT_REFERENCE_SCRIPT_MALFORMED_VIOLATION_ID,
  OUTPUT_REFERENCE_SCRIPT_NODE_LIMIT_VIOLATION_ID,
  outputReferenceScriptDecodingViolationId,
  outputReferenceScriptEvidenceCloses,
  OutputReferenceScriptResultClasses,
  prepareOutputReferenceScriptDecodingEvidence,
} from "../src/output-reference-script-decoding/output-reference-script-decoding.js";
import { makeNativeTx } from "./support/emulator/native-tx.js";
import {
  OUTPUT_REFERENCE_MAX_OUTPUT_BYTES,
  outputWithRawNativePayload,
  rawNativeOutputOfLength,
  subjectTransaction,
} from "./support/output-reference-script-decoding-emulator.commit-accepted-block.js";

const subjectTransactionWith = (output: Buffer) =>
  subjectTransaction([output], 7n);

const outputWithScript = (kind: "valid" | "malformed") => {
  const encoded = encodeMidgardTxOutput({
    address: Buffer.concat([Buffer.from([0x60]), Buffer.alloc(28, 1)]),
    value: { lovelace: 2_000_000n, assets: new Map() },
    script_ref:
      kind === "valid"
        ? {
            language: "NativeCardano",
            scriptBytes: Buffer.alloc(0),
            nativeScript: { type: "sig", keyHash: Buffer.alloc(28, 2) },
          }
        : { language: "PlutusV3", scriptBytes: Buffer.from("820700", "hex") },
  });
  if (kind === "valid") return encoded;
  const marker = Buffer.from("820343820700", "hex");
  const offset = encoded.indexOf(marker);
  if (offset < 0) throw new Error("reference-script fixture marker absent");
  const malformed = Buffer.from(encoded);
  malformed[offset + 1] = 0;
  return malformed;
};

const transaction = (kind: "valid" | "malformed") =>
  makeNativeTx({
    spendInputCbors: [],
    fee: 7n,
    outputCbor: outputWithScript(kind),
  });

describe("outputReferenceScriptDecoding V1", () => {
  it("freezes ID and binds all exact forced reasons", () => {
    for (const constructor of [
      "OutputReferenceScriptMalformed",
      "OutputReferenceScriptNodeLimit",
      "OutputReferenceScriptDepthLimit",
    ] as const) {
      const subject = forcedVerdictSubject({
        transactionId: "11".repeat(32),
        sourceKey: { transactionId: "22".repeat(32), outputIndex: 0n },
        rejectionReason: { [constructor]: { output_index: 3n } } as never,
      });
      expect(() =>
        classifyOutputReferenceScriptDecodingFinding({
          subject,
          outputIndex: 3n,
        }),
      ).not.toThrow();
      expect(() =>
        classifyOutputReferenceScriptDecodingFinding({
          subject,
          outputIndex: 2n,
        }),
      ).toThrow(/coordinate differs/u);
    }
  });

  it("routes each terminal arm to its exact detector-owned identity", () => {
    expect(
      outputReferenceScriptDecodingViolationId(
        OutputReferenceScriptResultClasses.Malformed,
      ),
    ).toBe(OUTPUT_REFERENCE_SCRIPT_MALFORMED_VIOLATION_ID);
    expect(
      outputReferenceScriptDecodingViolationId(
        OutputReferenceScriptResultClasses.NodeLimit,
      ),
    ).toBe(OUTPUT_REFERENCE_SCRIPT_NODE_LIMIT_VIOLATION_ID);
    expect(
      outputReferenceScriptDecodingViolationId(
        OutputReferenceScriptResultClasses.DepthLimit,
      ),
    ).toBe(OUTPUT_REFERENCE_SCRIPT_DEPTH_LIMIT_VIOLATION_ID);
    expect(() =>
      outputReferenceScriptDecodingViolationId(
        OutputReferenceScriptResultClasses.NoFault,
      ),
    ).toThrow(/no output-reference violation id/u);
  });

  it("detects malformed accepted reference script and refuses subject substitution", () => {
    const tx = transaction("malformed");
    const bytes = encodeMidgardNativeTxCanonical(tx);
    const id = computeMidgardNativeTxId(tx).toString("hex");
    const evidence = prepareOutputReferenceScriptDecodingEvidence({
      subject: acceptedVerdictSubject(id),
      outputIndex: 0n,
      canonicalTransactionCbor: bytes,
    });
    expect(evidence.resultClass).toBe(
      OutputReferenceScriptResultClasses.Malformed,
    );
    expect(evidence.referenceScriptItemCommitmentHex).toMatch(
      /^[0-9a-f]{64}$/u,
    );
    expect(() =>
      prepareOutputReferenceScriptDecodingEvidence({
        subject: acceptedVerdictSubject("ff".repeat(32)),
        outputIndex: 0n,
        canonicalTransactionCbor: bytes,
      }),
    ).toThrow(/identity was substituted/u);
  });

  it("proves decodable wrongful rejection and refuses its honest polarity", () => {
    const tx = transaction("valid");
    const bytes = encodeMidgardNativeTxCanonical(tx);
    const id = computeMidgardNativeTxId(tx).toString("hex");
    const forced = (
      reason:
        | "OutputReferenceScriptMalformed"
        | "OutputReferenceScriptNodeLimit",
    ) =>
      forcedVerdictSubject({
        transactionId: id,
        sourceKey: { transactionId: "33".repeat(32), outputIndex: 0n },
        rejectionReason: { [reason]: { output_index: 0n } } as never,
      });
    const evidence = prepareOutputReferenceScriptDecodingEvidence({
      subject: forced("OutputReferenceScriptMalformed"),
      outputIndex: 0n,
      canonicalTransactionCbor: encodeMidgardForcedTxCanonical(tx),
    });
    expect(evidence.resultClass).toBe(
      OutputReferenceScriptResultClasses.NoFault,
    );
    expect(() =>
      prepareOutputReferenceScriptDecodingEvidence({
        subject: acceptedVerdictSubject(id),
        outputIndex: 0n,
        canonicalTransactionCbor: bytes,
      }),
    ).toThrow(/agrees with operator verdict/u);
  });

  it("closes a Plutus reference script by its decode record", () => {
    // `450101004981` is the flat program 1.1.0 `(con unit ())`; `4401020304`
    // wraps four bytes that are not a program, refused with class 3.
    const plutusTx = (scriptHex: string) =>
      makeNativeTx({
        spendInputCbors: [],
        fee: 7n,
        outputCbor: encodeMidgardTxOutput({
          address: Buffer.concat([Buffer.from([0x60]), Buffer.alloc(28, 1)]),
          value: { lovelace: 2_000_000n, assets: new Map() },
          script_ref: {
            language: "PlutusV3",
            scriptBytes: Buffer.from(scriptHex, "hex"),
          },
        }),
      });
    const accepted = (scriptHex: string) => {
      const tx = plutusTx(scriptHex);
      return prepareOutputReferenceScriptDecodingEvidence({
        subject: acceptedVerdictSubject(
          computeMidgardNativeTxId(tx).toString("hex"),
        ),
        outputIndex: 0n,
        canonicalTransactionCbor: encodeMidgardNativeTxCanonical(tx),
      });
    };
    expect(() => accepted("450101004981")).toThrow(
      /agrees with operator verdict/u,
    );
    const refused = accepted("4401020304");
    expect(refused.resultClass).toBe(103);
    expect(outputReferenceScriptEvidenceCloses(refused)).toBe(true);
    expect(outputReferenceScriptDecodingViolationId(103)).toBe(
      OUTPUT_REFERENCE_PLUTUS_SCRIPT_UNDECODABLE_VIOLATION_ID,
    );
    const forced = (
      scriptHex: string,
      itemKind: bigint,
      cls: bigint,
      outputIndex = 0n,
    ) => {
      const tx = plutusTx(scriptHex);
      return prepareOutputReferenceScriptDecodingEvidence({
        subject: forcedVerdictSubject({
          transactionId: computeMidgardNativeTxId(tx).toString("hex"),
          sourceKey: { transactionId: "33".repeat(32), outputIndex: 0n },
          rejectionReason: {
            PlutusScriptUndecodable: {
              item_kind: itemKind,
              item_index: 0n,
              class: cls,
            },
          } as never,
        }),
        outputIndex,
        canonicalTransactionCbor: encodeMidgardForcedTxCanonical(tx),
      });
    };
    expect(() => forced("4401020304", 1n, 3n)).toThrow(
      /agrees with operator verdict/u,
    );
    for (const [scriptHex, cls] of [
      ["4401020304", 1n],
      ["450101004981", 3n],
    ] as const) {
      expect(
        outputReferenceScriptEvidenceCloses(forced(scriptHex, 1n, cls)),
      ).toBe(true);
    }
    // No decode class accuses the class no item closes with.
    for (const cls of [0n, -5n]) {
      const unreachable = forced("4401020304", 1n, cls);
      expect(unreachable.accusedClass).toBe(100n);
      expect(outputReferenceScriptEvidenceCloses(unreachable)).toBe(true);
    }
    expect(forced("4401020304", 1n, (1n << 64n) - 1n).accusedClass).toBe(
      (1n << 64n) + 99n,
    );
    expect(() => forced("4401020304", 0n, 1n)).toThrow();
    expect(() => forced("4401020304", 2n, 1n)).toThrow();
    expect(() => forced("4401020304", 1n, 1n, 1n)).toThrow();
  });

  it("refuses output coordinate and non-family reason substitutions", () => {
    const tx = transaction("malformed");
    const bytes = encodeMidgardNativeTxCanonical(tx);
    const id = computeMidgardNativeTxId(tx).toString("hex");
    expect(() =>
      prepareOutputReferenceScriptDecodingEvidence({
        subject: acceptedVerdictSubject(id),
        outputIndex: 1n,
        canonicalTransactionCbor: bytes,
      }),
    ).toThrow(/out of range/u);
    expect(() =>
      classifyOutputReferenceScriptDecodingFinding({
        subject: forcedVerdictSubject({
          transactionId: id,
          sourceKey: { transactionId: "44".repeat(32), outputIndex: 0n },
          rejectionReason: {
            ProtectedOutputSignerMissing: { output_index: 0n },
          },
        }),
        outputIndex: 0n,
      }),
    ).toThrow(/wrong typed reason/u);
  });

  it("classes a tag-0 empty payload malformed at the bind, as canonical validation does", () => {
    // `[0, h'']` is `LedgerOutputProofInvalidReferenceScript` in the
    // canonical output proof; the family closes it at the bind with no scan
    // control, in both directions.
    const tx = subjectTransactionWith(
      outputWithRawNativePayload(Buffer.alloc(0)),
    );
    const bytes = encodeMidgardNativeTxCanonical(tx);
    const id = computeMidgardNativeTxId(tx).toString("hex");
    const accepted = prepareOutputReferenceScriptDecodingEvidence({
      subject: acceptedVerdictSubject(id),
      outputIndex: 0n,
      canonicalTransactionCbor: bytes,
    });
    expect(accepted.referenceScriptItemHex).toBe("820040");
    expect(accepted.resultClass).toBe(
      OutputReferenceScriptResultClasses.Malformed,
    );
    expect(accepted.initialControlCbor).toBe("");
    const wrongArm = prepareOutputReferenceScriptDecodingEvidence({
      subject: forcedVerdictSubject({
        transactionId: id,
        sourceKey: { transactionId: "55".repeat(32), outputIndex: 0n },
        rejectionReason: {
          OutputReferenceScriptNodeLimit: { output_index: 0n },
        },
      }),
      outputIndex: 0n,
      canonicalTransactionCbor: encodeMidgardForcedTxCanonical(tx),
    });
    expect(wrongArm.resultClass).toBe(
      OutputReferenceScriptResultClasses.Malformed,
    );
    expect(wrongArm.accusedClass).toBe(
      BigInt(OutputReferenceScriptResultClasses.NodeLimit),
    );
  });

  it("admits the exact 16,384-byte output bound and refuses the adjacent byte", () => {
    const exact = subjectTransactionWith(
      rawNativeOutputOfLength(OUTPUT_REFERENCE_MAX_OUTPUT_BYTES),
    );
    const evidence = prepareOutputReferenceScriptDecodingEvidence({
      subject: acceptedVerdictSubject(
        computeMidgardNativeTxId(exact).toString("hex"),
      ),
      outputIndex: 0n,
      canonicalTransactionCbor: encodeMidgardNativeTxCanonical(exact),
    });
    expect(evidence.outputLength).toBe(OUTPUT_REFERENCE_MAX_OUTPUT_BYTES);
    expect(evidence.carriage).toBe("Certified");
    const over = subjectTransactionWith(
      rawNativeOutputOfLength(OUTPUT_REFERENCE_MAX_OUTPUT_BYTES + 1),
    );
    expect(() =>
      prepareOutputReferenceScriptDecodingEvidence({
        subject: acceptedVerdictSubject(
          computeMidgardNativeTxId(over).toString("hex"),
        ),
        outputIndex: 0n,
        canonicalTransactionCbor: encodeMidgardNativeTxCanonical(over),
      }),
    ).toThrow(/exceeds canonical size bound/u);
  });

  it("keeps an honest verdict's evidence only under the diagnostic flag, and the builders still refuse to close on it", () => {
    const tx = transaction("valid");
    const bytes = encodeMidgardNativeTxCanonical(tx);
    const id = computeMidgardNativeTxId(tx).toString("hex");
    const honest = prepareOutputReferenceScriptDecodingEvidence({
      subject: acceptedVerdictSubject(id),
      outputIndex: 0n,
      canonicalTransactionCbor: bytes,
      admitHonestVerdict: true,
    });
    expect(honest.resultClass).toBe(OutputReferenceScriptResultClasses.NoFault);
    expect(outputReferenceScriptEvidenceCloses(honest)).toBe(false);
  });

  it("closes Dir B with NoFault (-2) on empty, oversized, and non-canonical outputs while Dir A still refuses them", () => {
    const forcedAt0 = (id: string) =>
      forcedVerdictSubject({
        transactionId: id,
        sourceKey: { transactionId: "66".repeat(32), outputIndex: 0n },
        rejectionReason: {
          OutputReferenceScriptMalformed: { output_index: 0n },
        },
      });

    // Empty output (0 bytes): Dir B direct NoFault at step_02; Dir A refuses.
    const emptyTx = subjectTransactionWith(Buffer.alloc(0));
    const emptyId = computeMidgardNativeTxId(emptyTx).toString("hex");
    const emptyDirB = prepareOutputReferenceScriptDecodingEvidence({
      subject: forcedAt0(emptyId),
      outputIndex: 0n,
      canonicalTransactionCbor: encodeMidgardForcedTxCanonical(emptyTx),
    });
    expect(emptyDirB.absent).toBe(false);
    expect(emptyDirB.outputDirectNoFault).toBe(true);
    expect(emptyDirB.outputLength).toBe(0);
    expect(emptyDirB.resultClass).toBe(
      OutputReferenceScriptResultClasses.NoFault,
    );
    expect(outputReferenceScriptEvidenceCloses(emptyDirB)).toBe(true);
    expect(() =>
      prepareOutputReferenceScriptDecodingEvidence({
        subject: acceptedVerdictSubject(emptyId),
        outputIndex: 0n,
        canonicalTransactionCbor: encodeMidgardNativeTxCanonical(emptyTx),
      }),
    ).toThrow(/not canonical/u);

    // Oversized output (16,385 bytes): Dir B direct NoFault at step_02; Dir A refuses.
    const overTx = subjectTransactionWith(
      rawNativeOutputOfLength(OUTPUT_REFERENCE_MAX_OUTPUT_BYTES + 1),
    );
    const overId = computeMidgardNativeTxId(overTx).toString("hex");
    const overDirB = prepareOutputReferenceScriptDecodingEvidence({
      subject: forcedAt0(overId),
      outputIndex: 0n,
      canonicalTransactionCbor: encodeMidgardForcedTxCanonical(overTx),
    });
    expect(overDirB.absent).toBe(false);
    expect(overDirB.outputDirectNoFault).toBe(true);
    expect(overDirB.outputLength).toBe(OUTPUT_REFERENCE_MAX_OUTPUT_BYTES + 1);
    expect(overDirB.resultClass).toBe(
      OutputReferenceScriptResultClasses.NoFault,
    );
    expect(outputReferenceScriptEvidenceCloses(overDirB)).toBe(true);

    // Non-canonical output (0 < len <= 16,384): Dir B step_03 outcome=2 -> step_04 NoFault; Dir A refuses.
    const badTx = subjectTransactionWith(Buffer.from("00", "hex"));
    const badId = computeMidgardNativeTxId(badTx).toString("hex");
    const badDirB = prepareOutputReferenceScriptDecodingEvidence({
      subject: forcedAt0(badId),
      outputIndex: 0n,
      canonicalTransactionCbor: encodeMidgardForcedTxCanonical(badTx),
    });
    expect(badDirB.absent).toBe(false);
    expect(badDirB.outputNonCanonical).toBe(true);
    expect(badDirB.outputScanControls.length).toBeGreaterThanOrEqual(1);
    expect(badDirB.resultClass).toBe(
      OutputReferenceScriptResultClasses.NoFault,
    );
    expect(outputReferenceScriptEvidenceCloses(badDirB)).toBe(true);
    expect(() =>
      prepareOutputReferenceScriptDecodingEvidence({
        subject: acceptedVerdictSubject(badId),
        outputIndex: 0n,
        canonicalTransactionCbor: encodeMidgardNativeTxCanonical(badTx),
      }),
    ).toThrow(/not canonical/u);
  });
});
