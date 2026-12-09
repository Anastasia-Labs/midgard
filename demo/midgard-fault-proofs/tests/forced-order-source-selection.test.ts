import { readFileSync } from "node:fs";

import {
  encodeMidgardFieldPreimage,
  encodeMidgardRedeemerWitnessItem,
} from "@al-ft/midgard-core";
import {
  decodeMidgardForcedTxFullFromCanonicalCbor,
  deriveMidgardForcedTxProofSource,
  encodeMidgardForcedTxCanonical,
} from "@al-ft/midgard-core/codec/forced";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import { Data } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import type { CanonicalBlockEvidence } from "../src/evidence/canonical-block-evidence.js";
import { deriveFieldItemWidthIllegalAuthenticatedSource } from "../src/field-item-width-illegal/workflow.derive-field-item-width-illegal-authenticated-source.js";
import { deriveOutputReferenceScriptDecodingAuthenticatedSource } from "../src/output-reference-script-decoding/authenticated-workflow.derive-output-reference-script-decoding-authenticated-source.js";
import { deriveProtectedOutputSignerMissingAuthenticatedSource } from "../src/protected-output-signer-missing/authenticated-workflow.derive-protected-output-signer-missing-authenticated-source.js";
import { admitRedeemerWorkflowArtifact } from "../src/redeemer-canonicity/runtime.admit-redeemer-workflow-artifact.js";
import { prepareRedeemerCanonicityWorkflowArtifact } from "../src/redeemer-canonicity/runtime.capture-redeemer-action.js";
import { deriveResolvedOutputNonCanonicalAuthenticatedSource } from "../src/resolved-output-non-canonical/authenticated-workflow.derive-resolved-output-non-canonical-authenticated-source.js";
import { deriveSpendInputSignerMissingAuthenticatedSource } from "../src/spend-input-signer-missing/authenticated-workflow.derive-spend-input-signer-missing-authenticated-source.js";
import { deriveTransactionOutputNonCanonicalAuthenticatedSource } from "../src/transaction-output-non-canonical/workflow.derive-transaction-output-non-canonical-authenticated-source.js";
import { buildCountedRoot } from "../src/transition-trace/phas.js";
import {
  type DecodedForcedTransactionEntry,
  eventKeyFingerprint,
  type SourceEventRecord,
} from "../src/transition-trace/reconstruct.transition-trace-reconstruction.js";
import { deriveWitnessScriptDecodingAuthenticatedSource } from "../src/witness-script-decoding/workflow.derive-witness-script-decoding-authenticated-source.js";
import { makeHeader } from "./support/emulator/header-fixtures.js";

const vector = JSON.parse(
  readFileSync(
    new URL(
      "../../midgard-core/tests/fixtures/forced-submission-vector.json",
      import.meta.url,
    ),
    "utf8",
  ),
) as { canonical: string; transactionId: string };

const families = [
  {
    name: "spend input signer",
    derive: deriveSpendInputSignerMissingAuthenticatedSource,
    reason: { SpendInputSignerMissing: { input_index: 0n } },
  },
  {
    name: "protected output signer",
    derive: deriveProtectedOutputSignerMissingAuthenticatedSource,
    reason: { ProtectedOutputSignerMissing: { output_index: 0n } },
  },
  {
    name: "output reference script",
    derive: deriveOutputReferenceScriptDecodingAuthenticatedSource,
    reason: { OutputReferenceScriptMalformed: { output_index: 0n } },
  },
  {
    name: "resolved output",
    derive: deriveResolvedOutputNonCanonicalAuthenticatedSource,
    reason: {
      InputSpentOutputNonCanonical: { source_kind: 0n, input_index: 0n },
    },
  },
  {
    name: "field item width",
    derive: deriveFieldItemWidthIllegalAuthenticatedSource,
    reason: { FieldItemWidthIllegal: { field_index: 0n, item_index: 0n } },
  },
  {
    name: "transaction output",
    derive: deriveTransactionOutputNonCanonicalAuthenticatedSource,
    reason: { OutputNonCanonical: { output_index: 0n } },
  },
  {
    name: "witness script",
    derive: deriveWitnessScriptDecodingAuthenticatedSource,
    reason: { WitnessScriptHeaderMalformed: { script_index: 0n } },
  },
] as const;

// These source factories consume an already authenticated reconstruction. Build
// its actual two-leaf counted root, so selection also has to produce a real
// membership proof for the requested order. The evidence's family-specific
// predicate data is deliberately outside this source-authentication boundary.
const fixture = async (
  reason: SDK.RejectionReason,
  redeemerFields?: readonly Buffer[],
) => {
  const original = decodeMidgardForcedTxFullFromCanonicalCbor(
    Buffer.from(vector.canonical, "hex"),
  );
  const entries: DecodedForcedTransactionEntry[] = [0n, 1n].map(
    (outputIndex) => {
      const fullTransactionCbor = encodeMidgardForcedTxCanonical({
        version: original.version,
        body: original.body,
        witnessSet: {
          ...original.witnessSet,
          redeemerTxWitsPreimageCbor:
            redeemerFields?.[Number(outputIndex)] ??
            Buffer.from(outputIndex === 0n ? "80" : "814100", "hex"),
        },
      });
      const source = deriveMidgardForcedTxProofSource(
        decodeMidgardForcedTxFullFromCanonicalCbor(fullTransactionCbor),
      );
      const key = { transactionId: "aa".repeat(32), outputIndex };
      const value: SDK.ForcedInclusionTxV1 = {
        tx_id: vector.transactionId,
        submitted_source: {
          compact_cbor: source.compactCbor.toString("hex"),
          witness_set_compact_cbor:
            source.witnessSetCompactCbor.toString("hex"),
          field_preimage_lengths_cbor:
            source.fieldPreimageLengthsCbor.toString("hex"),
        },
        verdict: { ForcedTxInvalid: { reason } },
      };
      return {
        key,
        value,
        fullTransactionCbor,
        fee: original.body.fee,
        keyBytes: SDKFraudProof.encodeProofThreadForcedSourceKey(key),
        valueBytes: Buffer.from(
          Data.to<SDK.ForcedInclusionTxV1>(
            value,
            SDK.ForcedInclusionTxV1Schema as never,
          ),
          "hex",
        ),
      };
    },
  );
  const root = await buildCountedRoot(
    SDK.ROOT_DOMAINS.forcedTransactionsV1,
    entries.map(({ keyBytes, valueBytes }) => ({
      key: keyBytes,
      value: valueBytes,
    })),
  );
  const events: SourceEventRecord[] = entries.map((entry) => {
    const eventKey = { ForcedTransactionEventKey: { tx_order_id: entry.key } };
    return {
      phase: "ForcedTransaction",
      eventKey,
      fingerprint: eventKeyFingerprint(eventKey),
      entry,
    };
  });
  // Each order is applied by its own transition step, so the source of the
  // subject's event and its pre-state open under the same header.
  const stepRows = events.map(({ eventKey }, index) => {
    const stepIndex = BigInt(index);
    const mapping: SDK.EventToStepValue = {
      step_index: stepIndex,
      phase: "ForcedTransaction",
    };
    const step: SDK.TransitionStep = {
      schema_version: 1n,
      step_index: stepIndex,
      event_key: eventKey,
      phase: "ForcedTransaction",
      pre_utxos_root: "33".repeat(32),
      post_utxos_root: "33".repeat(32),
      pre_fees_collected: 0n,
      post_fees_collected: 0n,
    };
    return {
      fingerprint: eventKeyFingerprint(eventKey),
      mapping: {
        key: eventKey,
        value: mapping,
        keyBytes: Buffer.from(Data.to(eventKey, SDK.EventKey), "hex"),
        valueBytes: Buffer.from(Data.to(mapping, SDK.EventToStepValue), "hex"),
      },
      step: {
        key: stepIndex,
        value: step,
        keyBytes: Buffer.from(Data.to(stepIndex), "hex"),
        valueBytes: Buffer.from(Data.to(step, SDK.TransitionStep), "hex"),
      },
    };
  });
  const countedRoot = (
    domain: SDK.RootDomain,
    rows: readonly { keyBytes: Buffer; valueBytes: Buffer }[],
  ) =>
    buildCountedRoot(
      domain,
      rows.map(({ keyBytes, valueBytes }) => ({
        key: keyBytes,
        value: valueBytes,
      })),
    );
  const block = {
    header: {
      ...makeHeader("11".repeat(28), 0),
      forcedTransactionsRoot: root.root,
    },
    headerHash: "22".repeat(28),
    transactions: [],
    reconstruction: {
      forcedTransactions: entries,
      rootData: {
        forcedTransactions: root,
        eventToStep: await countedRoot(
          SDK.ROOT_DOMAINS.eventToStep,
          stepRows.map(({ mapping }) => mapping),
        ),
        transitionTrace: await countedRoot(
          SDK.ROOT_DOMAINS.transitionTrace,
          stepRows.map(({ step }) => step),
        ),
      },
      sourceEventsByFingerprint: new Map(
        events.map((event) => [event.fingerprint, event]),
      ),
      eventToStepByFingerprint: new Map(
        stepRows.map(({ fingerprint, mapping }) => [fingerprint, mapping]),
      ),
      traceByStepIndex: new Map(stepRows.map(({ step }) => [step.key, step])),
    },
  } as unknown as CanonicalBlockEvidence;
  return { block, entries, root };
};

describe.each(families)(
  "$name exact forced order source",
  ({ derive, reason }) => {
    it("selects each same-body order's own witness bytes and membership", async () => {
      const { block, entries, root } = await fixture(reason);
      expect(entries[0]!.value.tx_id).toBe(entries[1]!.value.tx_id);
      expect(entries[0]!.value.submitted_source).not.toEqual(
        entries[1]!.value.submitted_source,
      );
      for (const entry of entries) {
        const subject = SDKFraudProof.forcedVerdictSubject({
          transactionId: entry.value.tx_id,
          sourceKey: entry.key,
          rejectionReason: reason,
        });
        const source = await derive({
          block,
          evidence: { subject, finding: { subject } } as never,
        });
        expect(source.forcedMembership).toMatchObject({
          root: root.root,
          count: 2n,
          key: entry.key,
          value: entry.value,
        });
        expect(source.forcedMembership!.proof).toBeDefined();
        expect(source.nativeTxCompactCbor).toBe(
          entry.value.submitted_source.compact_cbor,
        );
        expect(source.witnessSetCompactCbor).toBe(
          entry.value.submitted_source.witness_set_compact_cbor,
        );
      }
    });

    it("refuses a foreign order key despite a matching transaction ID and reason", async () => {
      const { block, entries } = await fixture(reason);
      const subject = SDKFraudProof.forcedVerdictSubject({
        transactionId: entries[0]!.value.tx_id,
        sourceKey: { ...entries[0]!.key, outputIndex: 2n },
        rejectionReason: reason,
      });
      await expect(
        derive({ block, evidence: { subject, finding: { subject } } as never }),
      ).rejects.toThrow(/forced subject disappeared/);
    });
  },
);

it("retains the selected same-body forced order through redeemer workflow restart", async () => {
  const reason = { RedeemerMalformed: { redeemer_index: 0n } };
  // The first order is honestly rejected; the second has the same body but
  // canonical witness data, so only its rejection can be challenged.
  const fields = ["1800", "00"].map((data) =>
    encodeMidgardFieldPreimage([
      encodeMidgardRedeemerWitnessItem({
        purpose: "Spend",
        index: 0n,
        redeemerCbor: Buffer.from(data, "hex"),
        executionUnits: { memory: 1n, steps: 2n },
      }),
    ]),
  );
  const { block, entries } = await fixture(reason, fields);
  expect(entries[0]!.value.tx_id).toBe(entries[1]!.value.tx_id);
  const artifact = await prepareRedeemerCanonicityWorkflowArtifact(block);
  const admitted = admitRedeemerWorkflowArtifact(
    JSON.parse(JSON.stringify(artifact)),
  );
  expect(admitted.accepted).toBeNull();
  expect(admitted.evidence.canonical).toBe(true);
  expect(admitted.evidence.subject.source_kind).toBe(1n);
  expect(admitted.evidence.subject.source_key).toBe(
    entries[1]!.keyBytes.toString("hex"),
  );
  expect(admitted.nativeTxCompactCbor).toBe(
    entries[1]!.value.submitted_source.compact_cbor,
  );
  expect(admitted.witnessSetCompactCbor).toBe(
    entries[1]!.value.submitted_source.witness_set_compact_cbor,
  );
  expect(admitted.forced?.membership).toMatchObject({
    key: entries[1]!.key,
    value: entries[1]!.value,
  });
});
