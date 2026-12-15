import "./canonical-evidence-source.canonical-block-evidence.js";

import { describe, expect, it } from "vitest";

import {
  blockTransactionsFromCanonicalEvidence,
  type CanonicalBlockEvidence,
} from "../src/evidence/canonical-block-evidence.js";
import {
  prepareDoubleSpendFromCanonicalEvidence,
  prepareInvalidRangeFromCanonicalEvidence,
  prepareMinFeeFromCanonicalEvidence,
  prepareNonExistentInputFromCanonicalEvidence,
  prepareZeroInputFromCanonicalEvidence,
} from "../src/evidence/prepare-from-evidence.js";
import { decodeTransactionMaterial } from "../src/prepare-double-spend.resolve-double-spend-pair.js";
import {
  detectCanonicalDecodability,
  detectCommittedFieldShape,
} from "../src/workflow/complete-replay.detect-accepted-transaction-faults.js";
import {
  doubleSpendBlock,
  evidenceFor,
  rejectionCode,
  validBlock,
} from "./canonical-evidence-source.provenance-admission.js";
import {
  buildCanonicalBlockFixture,
  buildFixtureTransaction,
  h32,
  outRefCbor,
} from "./helpers/canonical-block-evidence-fixture.js";

describe("canonical-evidence builders", () => {
  it("keeps all wrong-stride findings in field order and binds them to the authenticated ID", async () => {
    const wrong = [Buffer.from([1])];
    const tx = buildFixtureTransaction({
      spendInputs: [outRefCbor(0x55, 0n)],
      referenceInputs: wrong,
      requiredSigners: wrong,
      fee: 1n,
    });
    const evidence = await evidenceFor(
      await buildCanonicalBlockFixture({ transactions: [tx] }),
    );
    expect(detectCanonicalDecodability(evidence)).toEqual([]);
    expect(
      detectCommittedFieldShape(evidence).map((d) => d.detectionId),
    ).toEqual([
      `committed-field-shape:0:${tx.txId}:1`,
      `committed-field-shape:0:${tx.txId}:4`,
    ]);
    expect(() =>
      detectCommittedFieldShape({
        ...evidence,
        transactions: [{ ...evidence.transactions[0]!, nodeTxId: h32(9) }],
      }),
    ).toThrow("transaction id differs from canonical evidence");
  });

  it("binds decoded proof material to its own retained source leaf", async () => {
    const fixture = await doubleSpendBlock();
    const evidence = await evidenceFor(fixture);
    const transactions = blockTransactionsFromCanonicalEvidence(evidence);
    const first = transactions[0]!;
    const material = await decodeTransactionMaterial(first);
    expect(material.l2TransactionSourceCbor).toBe(
      first.l2TransactionSourceCbor,
    );
    await expect(
      decodeTransactionMaterial({
        ...first,
        l2TransactionSourceCbor: transactions[1]!.l2TransactionSourceCbor,
      }),
    ).rejects.toThrow("Transaction source mismatch");
  });

  it("refuses to detect from evidence whose DA record was downgraded to diagnostic", async () => {
    const fixture = await doubleSpendBlock();
    const evidence = await evidenceFor(fixture);
    const downgraded: CanonicalBlockEvidence = {
      ...evidence,
      provenance: {
        ...evidence.provenance,
        da: {
          trustClass: "operator_only_diagnostic_endpoint",
          sourceId: "operator-diagnostics",
          grade: "diagnostic",
          diagnosticLabel: "operator diagnostics endpoint",
        },
      },
    };
    expect(() => blockTransactionsFromCanonicalEvidence(downgraded)).toThrow(
      /prohibited_trust_class/u,
    );
  });

  it("refuses every builder when transaction-source inclusion is not authenticated", async () => {
    const fixture = await doubleSpendBlock();
    const admitted = await evidenceFor(fixture);
    const evidence: CanonicalBlockEvidence = {
      ...admitted,
      inclusionRootAuthentication: {
        ...admitted.inclusionRootAuthentication,
        sourceValueCountedRoot: h32(0xff),
        sourceInclusionAuthenticated: false,
      },
    };
    for (const build of [
      async () => prepareDoubleSpendFromCanonicalEvidence({ evidence }),
      async () => prepareZeroInputFromCanonicalEvidence({ evidence }),
      async () => prepareInvalidRangeFromCanonicalEvidence({ evidence }),
      async () => prepareMinFeeFromCanonicalEvidence({ evidence }),
    ]) {
      expect(await rejectionCode(build)).toBe(
        "transaction_source_inclusion_root_unauthenticated",
      );
    }
  });

  it("emits each family artifact from source-root-authenticated canonical evidence", async () => {
    const doubleSpend = await evidenceFor(await doubleSpendBlock());
    expect(
      (
        await prepareDoubleSpendFromCanonicalEvidence({
          evidence: doubleSpend,
        })
      ).txCount,
    ).toBe(3);

    const zeroInputFixture = await buildCanonicalBlockFixture({
      transactions: [buildFixtureTransaction({ spendInputs: [], fee: 1n })],
    });
    expect(
      (
        await prepareZeroInputFromCanonicalEvidence({
          evidence: await evidenceFor(zeroInputFixture),
        })
      ).txCount,
    ).toBe(1);

    const minFeeFixture = await buildCanonicalBlockFixture({
      minFeeB: 2n,
      transactions: [
        buildFixtureTransaction({
          spendInputs: [outRefCbor(0x79, 0n)],
          fee: 1n,
        }),
      ],
    });
    const minFee = await prepareMinFeeFromCanonicalEvidence({
      evidence: await evidenceFor(minFeeFixture),
      categoryId: "00000013",
    });
    expect(minFee.tx.minimumFee).toBe(2n);
    expect(minFee.threadTokenAssetName).toBe(
      `00000013${minFeeFixture.headerHash}`,
    );

    const invalidRangeFixture = await buildCanonicalBlockFixture({
      startTime: 10n,
      endTime: 20n,
      transactions: [
        buildFixtureTransaction({
          spendInputs: [outRefCbor(0x77, 0n)],
          fee: 1n,
          validityIntervalStart: 30n,
          validityIntervalEnd: 40n,
        }),
      ],
    });
    expect(
      (
        await prepareInvalidRangeFromCanonicalEvidence({
          evidence: await evidenceFor(invalidRangeFixture),
        })
      ).txCount,
    ).toBe(1);

    const nonExistentInputFixture = await buildCanonicalBlockFixture({
      transactions: [
        buildFixtureTransaction({
          spendInputs: [outRefCbor(0x88, 0n)],
          fee: 1n,
        }),
      ],
    });
    expect(
      (
        await prepareNonExistentInputFromCanonicalEvidence({
          evidence: await evidenceFor(nonExistentInputFixture),
        })
      ).txCount,
    ).toBe(1);
  });

  it("rejects diagnostic grade before every gated builder can emit proof material", async () => {
    const fixture = await doubleSpendBlock();
    const evidence = await evidenceFor(fixture);
    const downgraded: CanonicalBlockEvidence = {
      ...evidence,
      provenance: {
        ...evidence.provenance,
        da: {
          trustClass: "operator_admin_api",
          sourceId: "midgard-node-url",
          grade: "diagnostic",
          diagnosticLabel: "operator REST diagnostic",
        },
      },
    };
    const builders = [
      async () =>
        await prepareDoubleSpendFromCanonicalEvidence({
          evidence: downgraded,
        }),
      async () =>
        await prepareZeroInputFromCanonicalEvidence({ evidence: downgraded }),
      async () =>
        await prepareInvalidRangeFromCanonicalEvidence({
          evidence: downgraded,
        }),
      async () =>
        await prepareMinFeeFromCanonicalEvidence({ evidence: downgraded }),
      async () =>
        await prepareNonExistentInputFromCanonicalEvidence({
          evidence: downgraded,
        }),
    ];
    for (const build of builders) {
      expect(await rejectionCode(build)).toBe("prohibited_trust_class");
    }
  });

  it("refuses evidence whose L1 record was downgraded to diagnostic", async () => {
    const fixture = await doubleSpendBlock();
    const evidence = await evidenceFor(fixture);
    const downgraded: CanonicalBlockEvidence = {
      ...evidence,
      provenance: {
        ...evidence.provenance,
        l1: {
          trustClass: "operator_private_file",
          sourceId: "snapshot.json",
          grade: "diagnostic",
          diagnosticLabel: "operator snapshot",
        },
      },
    };
    expect(
      await rejectionCode(async () =>
        prepareDoubleSpendFromCanonicalEvidence({ evidence: downgraded }),
      ),
    ).toBe("prohibited_trust_class");
  });

  it("valid-block control: a block with no double spend yields no proof", async () => {
    const fixture = await validBlock();
    const evidence = await evidenceFor(fixture);
    expect(
      evidence.inclusionRootAuthentication.sourceInclusionAuthenticated,
    ).toBe(true);
    expect(fixture.header.transactionsRoot).toBe(
      fixture.payloadSourceTransactionsRoot,
    );
    const decoded = await Promise.all(
      evidence.transactions.map(decodeTransactionMaterial),
    );
    const inputs = decoded.flatMap((transaction) =>
      transaction.inputs.map(
        (input) => `${input.transactionId}#${input.outputIndex.toString()}`,
      ),
    );
    expect(new Set(inputs).size).toBe(inputs.length);
    await expect(
      prepareDoubleSpendFromCanonicalEvidence({ evidence }),
    ).rejects.toThrow("No double spend found in the selected block.");
  });
});
