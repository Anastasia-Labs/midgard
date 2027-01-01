import {
  computeHash28,
  ledgerEd25519SignatureReady,
} from "@al-ft/midgard-core";
import {
  deriveMidgardForcedTxProofSource,
  encodeMidgardForcedTxCanonical,
  materializeMidgardForcedTxFromCanonical,
} from "@al-ft/midgard-core/codec/forced";
import * as SDK from "@al-ft/midgard-sdk/core";
import {
  acceptedVerdictSubject,
  forcedVerdictSubject,
  invalidSignatureTerminalContradiction,
} from "@al-ft/midgard-sdk/fraud-proof";
import { Data } from "@lucid-evolution/lucid";
import { beforeAll, describe, expect, it, vi } from "vitest";

import type { CanonicalBlockEvidence } from "../src/evidence/canonical-block-evidence.js";
import { admitInvalidSignatureForcedArtifact } from "../src/invalid-signature/artifact.js";
import { invalidSignatureEvidenceFromForcedSource } from "../src/invalid-signature/forced.js";
import { buildCountedRoot } from "../src/transition-trace/phas.js";
import { buildSourceEvents } from "../src/transition-trace/reconstruct.authenticate-forced-transaction-preimages.js";
import { INVALID_SIGNATURE_COMPLETE_CANONICAL_REPLAY } from "../src/workflow/complete-replay.resolved-output-non-canonical-complete-canonical-replay.js";
import { createTransactionPort } from "../src/workflow/invalid-signature.create-transaction-port.js";
import { makeHeader } from "./support/emulator/header-fixtures.js";
import {
  buildInvalidSignatureSubject,
  honestAddressWitness,
  invalidAddressWitness,
} from "./support/invalid-signature-emulator.build-invalid-signature-subject.js";

// The ledger's Ed25519 check is libsodium's, which initialises
// asynchronously; production entry points await it, and so does this file.
beforeAll(() => ledgerEd25519SignatureReady());
const txId = "11".repeat(32);
const subject = (index: bigint) =>
  forcedVerdictSubject({
    transactionId: txId,
    sourceKey: { transactionId: "22".repeat(32), outputIndex: 0n },
    rejectionReason: {
      AddressWitnessSignatureInvalid: { witness_index: index },
    },
  });
const honest = honestAddressWitness({ index: 0, txId });
const bad = invalidAddressWitness(0);
const signatureRejection = async (
  accused: "honest" | "invalid",
  decoyWitnessCount: number,
) => {
  const signed = await buildInvalidSignatureSubject({
    accused,
    decoyWitnessCount,
  });
  const transaction = materializeMidgardForcedTxFromCanonical(signed.nativeTx);
  const source = deriveMidgardForcedTxProofSource(transaction);
  return {
    key: { transactionId: "22".repeat(32), outputIndex: 0n },
    value: {
      tx_id: signed.nativeTxId,
      submitted_source: {
        compact_cbor: source.compactCbor.toString("hex"),
        witness_set_compact_cbor: source.witnessSetCompactCbor.toString("hex"),
        field_preimage_lengths_cbor:
          source.fieldPreimageLengthsCbor.toString("hex"),
      },
      verdict: {
        ForcedTxInvalid: {
          reason: { AddressWitnessSignatureInvalid: { witness_index: 0n } },
        },
      },
    },
    fullTransactionCbor: encodeMidgardForcedTxCanonical(transaction),
    fee: transaction.body.fee,
  } as const;
};

describe("invalidSignature forced verdicts", () => {
  it("convicts a genuinely valid signature", () =>
    expect(
      invalidSignatureTerminalContradiction({
        subject: subject(0n),
        witnessIndex: 0n,
        addressWitnesses: [honest],
      }),
    ).toBe(true));
  it("refuses honest rejection", () =>
    expect(
      invalidSignatureTerminalContradiction({
        subject: subject(0n),
        witnessIndex: 0n,
        addressWitnesses: [bad],
      }),
    ).toBe(false));
  it.each([-1n, 1n, 65535n])(
    "convicts impossible authenticated index %s",
    (witnessIndex) =>
      expect(
        invalidSignatureTerminalContradiction({
          subject: subject(witnessIndex),
          witnessIndex,
          addressWitnesses: [honest],
        }),
      ).toBe(true),
  );
  it("refuses substituted coordinate even with a valid signature", () =>
    expect(() =>
      invalidSignatureTerminalContradiction({
        subject: subject(1n),
        witnessIndex: 0n,
        addressWitnesses: [honest, bad],
      }),
    ).toThrow(/reason\/index/));
  it("refuses unrelated reason", () =>
    expect(() =>
      invalidSignatureTerminalContradiction({
        subject: { ...subject(0n), rejection_reason: "EmptyInputs" },
        witnessIndex: 0n,
        addressWitnesses: [honest],
      }),
    ).toThrow(/reason\/index/));
  it("refuses substituted transaction", () =>
    expect(
      invalidSignatureTerminalContradiction({
        subject: { ...subject(0n), transaction_id: "33".repeat(32) },
        witnessIndex: 0n,
        addressWitnesses: [honest],
      }),
    ).toBe(false));
  it("preserves accepted polarity", () => {
    for (const [addressWitnesses, result] of [
      [[bad], true],
      [[honest], false],
      [[], false],
    ] as const)
      expect(
        invalidSignatureTerminalContradiction({
          subject: acceptedVerdictSubject(txId),
          witnessIndex: 0n,
          addressWitnesses,
        }),
      ).toBe(result);
  });
  it("derives evidence from the retained forced source and rejects source mutations", async () => {
    const forced = await signatureRejection("honest", 0);
    await expect(
      INVALID_SIGNATURE_COMPLETE_CANONICAL_REPLAY.replay({
        headerHash: "33".repeat(28),
        transactions: [],
        reconstruction: { forcedTransactions: [forced] },
      } as never),
    ).resolves.toMatchObject({
      detections: [
        { violationId: "invalid-signature-wrongful-rejection", position: 0n },
      ],
    });
    const evidence = invalidSignatureEvidenceFromForcedSource(forced);
    expect(evidence).not.toBeNull();
    expect(
      invalidSignatureEvidenceFromForcedSource({
        ...forced,
        value: { ...forced.value, verdict: "ForcedTxValid" },
      }),
    ).toBeNull();
    for (const field of [
      "compact_cbor",
      "witness_set_compact_cbor",
      "field_preimage_lengths_cbor",
    ] as const)
      expect(() =>
        invalidSignatureEvidenceFromForcedSource({
          ...forced,
          value: {
            ...forced.value,
            submitted_source: {
              ...forced.value.submitted_source,
              [field]: "00",
            },
          },
        }),
      ).toThrow(/authenticated leaf/);
  });

  it("reopens the selected accepted order and its first invalid witness even when the same transaction was also rejected", async () => {
    const rejected = await signatureRejection("invalid", 1);
    const entries = [
      rejected,
      {
        ...rejected,
        key: { ...rejected.key, outputIndex: 1n },
        value: { ...rejected.value, verdict: "ForcedTxValid" as const },
      },
    ].map((entry) => ({
      ...entry,
      keyBytes: Buffer.from(Data.to(entry.key, SDK.OutputReference), "hex"),
      valueBytes: Buffer.from(
        Data.to(entry.value, SDK.ForcedInclusionTxV1),
        "hex",
      ),
    }));
    const root = await buildCountedRoot(
      SDK.ROOT_DOMAINS.forcedTransactionsV1,
      entries.map(({ keyBytes, valueBytes }) => ({
        key: keyBytes,
        value: valueBytes,
      })),
    );
    const header = {
      ...makeHeader("33".repeat(28), 1_000),
      forcedTransactionsRoot: root.root,
      forcedTransactionCount: root.count,
    };
    const events = buildSourceEvents({
      withdrawals: [],
      forcedTransactions: entries,
      transactions: [],
      deposits: [],
    });
    const block = {
      headerHash: computeHash28(SDK.encodeHeaderCbor(header)).toString("hex"),
      header,
      transactions: [],
      reconstruction: {
        forcedTransactions: entries,
        rootData: { forcedTransactions: root },
        sourceEventsByFingerprint: new Map(
          events.map((event) => [event.fingerprint, event]),
        ),
      },
    } as unknown as CanonicalBlockEvidence;
    const { detections } =
      await INVALID_SIGNATURE_COMPLETE_CANONICAL_REPLAY.replay(block);
    expect(detections).toMatchObject([
      { violationId: "invalid-signature-wrongful-rejection", position: 0n },
      {
        violationId: "invalid-signature",
        frontier: "forced",
        position: 1n,
        subjectEventKeyCbors: [events[1]!.fingerprint],
      },
    ]);
    const port = createTransactionPort(
      {} as Parameters<typeof createTransactionPort>[0],
    );
    const readRejected = vi.fn(() => rejected.fullTransactionCbor);
    Object.defineProperty(entries[0]!, "fullTransactionCbor", {
      get: readRejected,
    });
    const prepare = (selected: (typeof detections)[number]) =>
      port.prepare({
        evidence: block,
        classification: {
          schemaVersion: "midgard-fraud-proof-classification-v1",
          decision: "fault_detected",
          headerHash: block.headerHash,
          category: "invalidSignature",
          selected,
          detections,
          unprovableGaps: [],
        },
      });
    const selected = detections[1]!;
    await expect(
      prepare({
        ...selected,
        subjectEventKeyCbors: detections[0]!.subjectEventKeyCbors,
      }),
    ).rejects.toThrow(/classification changed order/u);
    await expect(
      prepare({ ...selected, detectionId: detections[0]!.detectionId }),
    ).rejects.toThrow(/classification changed authenticated evidence/u);
    const artifact = await prepare(selected);
    expect(readRejected).not.toHaveBeenCalled();
    const reopened = await admitInvalidSignatureForcedArtifact(
      JSON.parse(JSON.stringify(artifact)),
    );
    expect(reopened.evidence.subject).toStrictEqual(
      forcedVerdictSubject({
        transactionId: rejected.value.tx_id,
        sourceKey: entries[1]!.key,
        rejectionReason: null,
      }),
    );
    expect(reopened.evidence.witnessIndex).toBe(1n);
  });
});
