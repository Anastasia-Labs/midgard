import { expect, it } from "vitest";

import { canonicalBlockEvidenceFromVerifiedPayload } from "../src/evidence/canonical-block-evidence.js";
import { classifyCanonicalBlockViolations } from "../src/workflow/classification.classify-canonical-block-violations.js";
import { prepareCommittedFieldShapeArtifact } from "../src/workflow/committed-field-shape.create-bound-transaction-port.js";
import { admitCommittedFieldShapeArtifact } from "../src/workflow/committed-field-shape.parse-artifact.js";
import { COMMITTED_FIELD_SHAPE_COMPLETE_CANONICAL_REPLAY } from "../src/workflow/complete-replay.js";
import {
  authenticatedHeaderObservation,
  buildCanonicalBlockFixture,
  buildFixtureTransaction,
  outRefCbor,
} from "./helpers/canonical-block-evidence-fixture.js";

it.each([0, 1])(
  "proves the committed leaf despite a short field-%i input",
  async (field) => {
    const input = outRefCbor(7, 0n);
    const short = input.subarray(0, input.length - 1);
    const tx = buildFixtureTransaction({
      spendInputs: [field === 0 ? short : input],
      referenceInputs: field === 1 ? [short] : [],
      fee: 0n,
    });
    // Exercise both a singleton proof and an opening with a sibling.
    const transactions = [tx];
    if (field === 1) {
      transactions.push(
        buildFixtureTransaction({ spendInputs: [outRefCbor(8, 0n)], fee: 0n }),
      );
    }
    const block = await buildCanonicalBlockFixture({ transactions });
    const evidence = await canonicalBlockEvidenceFromVerifiedPayload({
      observation: authenticatedHeaderObservation(block),
      payloadEnvelopeCbor: block.payloadEnvelopeCbor,
      daProvenance: {
        trustClass: "public_or_permissionless_da",
        sourceId: "libp2p/committed-field-shape-test",
        grade: "security",
      },
    });
    const { detections } =
      await COMMITTED_FIELD_SHAPE_COMPLETE_CANONICAL_REPLAY.replay(evidence);
    const classification = await classifyCanonicalBlockViolations({
      evidence,
      detections,
    });
    if (
      classification.decision !== "fault_detected" ||
      classification.category !== "committedFieldShape"
    ) {
      throw new Error("Expected a committed field shape fault");
    }
    const artifact = await prepareCommittedFieldShapeArtifact({
      evidence,
      classification: { ...classification, category: classification.category },
    });
    const admitted = await admitCommittedFieldShapeArtifact(artifact);
    expect(admitted.prepared.evidence).toMatchObject({
      badTxId: tx.txId,
      fieldIndex: field,
      verdictName: "wrong_stride",
      isViolation: true,
    });

    await expect(
      admitCommittedFieldShapeArtifact({
        ...artifact,
        transactions: artifact.transactions.map((item) =>
          item.nodeTxId === tx.txId && transactions.length > 1
            ? item
            : { ...item, l2TransactionSourceCbor: "80" },
        ),
      }),
    ).rejects.toThrow("source differs from canonical bytes");
    await expect(
      admitCommittedFieldShapeArtifact({
        ...artifact,
        txMembershipProofCbor: "00",
      }),
    ).rejects.toThrow("proof differs from leaf re-derivation");
  },
);
