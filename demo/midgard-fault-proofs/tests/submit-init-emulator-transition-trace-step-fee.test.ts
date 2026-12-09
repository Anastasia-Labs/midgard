import {
  decodeMidgardNativeTxFullFromCanonicalCbor,
  deriveMidgardForcedTxFaultEvidenceMaterial,
  encodeMidgardForcedTxCanonical,
  submittedForcedTransactionFromNative,
} from "@al-ft/midgard-core/codec";
import * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import { Data, toUnit } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { resolveTransitionTraceDeploymentContracts } from "../src/runtime.resolve-category-deployment-contracts.js";
import { detectTransitionTraceFaults } from "../src/transition-trace/detect.detect-single-ledger-transitions.js";
import { buildCountedRoot } from "../src/transition-trace/phas.js";
import { transitionTraceFinalIndex } from "../src/transition-trace/submit.make-transition-trace-final-spend-redeemer.js";
import { buildTransitionFaultProof } from "../src/transition-trace/witnesses.build-out-of-window-source-event-fault.js";
import {
  buildIndexedTraceProof,
  buildTypedL2TransactionSourceMembershipProof,
} from "../src/transition-trace/witnesses.build-source-membership-proof.js";
import {
  buildFixtureTransaction,
  outRefCbor,
} from "./helpers/canonical-block-evidence-fixture.js";
import {
  alignedHeaderStart,
  removeAndAssertPermanentProof,
} from "./submit-init-emulator-transition-trace-subvariants.remove-and-assert-permanent-proof.js";
import {
  makeHarness,
  reconstruct,
  setupChallenge,
  submitChallengeProof,
  withdrawalInfo,
} from "./submit-init-emulator-transition-trace-subvariants.setup-challenge.js";
import { network } from "./support/emulator/blueprints.js";
import { funderPaymentKeyHash } from "./support/emulator/emulator-context.js";
import {
  makeHeader,
  transitionTraceDaEntry,
  transitionTraceOutRef,
} from "./support/emulator/header-fixtures.js";

const counted = async (
  domain: SDK.RootDomain,
  entries: readonly SDKDa.DaPayloadEntry[],
) =>
  await buildCountedRoot(
    domain,
    entries.map(([key, value]) => ({
      key: Buffer.from(key, "hex"),
      value: Buffer.from(value, "hex"),
    })),
  );

const buildWithdrawalFeeBlock = async ({
  operator,
  startTime,
  postFees,
}: {
  readonly operator: string;
  readonly startTime: number;
  readonly postFees: bigint;
}) => {
  const withdrawalId = transitionTraceOutRef("71");
  const withdrawalKey: SDK.EventKey = {
    WithdrawalEventKey: { withdrawal_id: withdrawalId },
  };
  const tx = buildFixtureTransaction({
    spendInputs: [outRefCbor(0x42, 0n)],
    fee: 0n,
  });
  const l2Key: SDK.EventKey = {
    L2TransactionEventKey: { tx_id: tx.txId },
  };
  const withdrawals: SDKDa.DaPayloadEntry[] = [
    [
      Data.to(withdrawalId, SDK.OutputReference),
      SDKFraudProof.committedWithdrawalValueBytes(
        withdrawalInfo("IncorrectWithdrawalSignature"),
      ),
    ],
  ];
  const transactions: SDKDa.DaPayloadEntry[] = [
    [tx.txId, tx.sourceValueBytes.toString("hex")],
  ];
  const transitionTrace: SDKDa.DaPayloadEntry[] = [
    transitionTraceDaEntry({
      key: 0n,
      keySchema: Data.Integer() as never,
      value: {
        schema_version: 1n,
        step_index: 0n,
        event_key: withdrawalKey,
        phase: "Withdrawal",
        pre_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
        post_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
        pre_fees_collected: 0n,
        post_fees_collected: postFees,
      } satisfies SDK.TransitionStep,
      valueSchema: SDK.TransitionStepSchema,
    }),
    transitionTraceDaEntry({
      key: 1n,
      keySchema: Data.Integer() as never,
      value: {
        schema_version: 1n,
        step_index: 1n,
        event_key: l2Key,
        phase: "L2Transaction",
        pre_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
        post_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
        pre_fees_collected: postFees,
        post_fees_collected: postFees,
      } satisfies SDK.TransitionStep,
      valueSchema: SDK.TransitionStepSchema,
    }),
  ];
  const eventToStep: SDKDa.DaPayloadEntry[] = [
    transitionTraceDaEntry({
      key: withdrawalKey,
      keySchema: SDK.EventKeySchema,
      value: {
        step_index: 0n,
        phase: "Withdrawal",
      } satisfies SDK.EventToStepValue,
      valueSchema: SDK.EventToStepValueSchema,
    }),
    transitionTraceDaEntry({
      key: l2Key,
      keySchema: SDK.EventKeySchema,
      value: {
        step_index: 1n,
        phase: "L2Transaction",
      } satisfies SDK.EventToStepValue,
      valueSchema: SDK.EventToStepValueSchema,
    }),
  ];
  const [withdrawalsRoot, transactionsRoot, traceRoot, mappingRoot] =
    await Promise.all([
      counted(SDK.ROOT_DOMAINS.withdrawals, withdrawals),
      counted(SDK.ROOT_DOMAINS.transactionsV1, transactions),
      counted(SDK.ROOT_DOMAINS.transitionTrace, transitionTrace),
      counted(SDK.ROOT_DOMAINS.eventToStep, eventToStep),
    ]);
  const header: SDK.Header = {
    ...makeHeader(operator, startTime),
    withdrawalsRoot: withdrawalsRoot.root,
    transactionsRoot: transactionsRoot.root,
    transitionTraceRoot: traceRoot.root,
    eventToStepRoot: mappingRoot.root,
    withdrawalCount: 1n,
    l2TransactionCount: 1n,
    totalEventCount: 2n,
    transitionStepCount: 2n,
    totalFees: postFees,
  };
  const reconstruction = await reconstruct({
    header,
    withdrawals,
    transactions,
    transactionPreimages: [[tx.txId, tx.canonicalCbor.toString("hex")]],
    transitionTrace,
    eventToStep,
  });
  return { header, reconstruction };
};

const singleStepTraceAndMapping = (
  eventKey: SDK.EventKey,
  phase: SDK.TransitionPhase,
  claimedPostFees: bigint,
): {
  readonly transitionTrace: SDKDa.DaPayloadEntry[];
  readonly eventToStep: SDKDa.DaPayloadEntry[];
} => ({
  transitionTrace: [
    transitionTraceDaEntry({
      key: 0n,
      keySchema: Data.Integer() as never,
      value: {
        schema_version: 1n,
        step_index: 0n,
        event_key: eventKey,
        phase,
        pre_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
        post_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
        pre_fees_collected: 0n,
        post_fees_collected: claimedPostFees,
      } satisfies SDK.TransitionStep,
      valueSchema: SDK.TransitionStepSchema,
    }),
  ],
  eventToStep: [
    transitionTraceDaEntry({
      key: eventKey,
      keySchema: SDK.EventKeySchema,
      value: { step_index: 0n, phase } satisfies SDK.EventToStepValue,
      valueSchema: SDK.EventToStepValueSchema,
    }),
  ],
});

const buildL2TxFeeBlock = async ({
  operator,
  startTime,
  actualTxFee,
  claimedPostFees,
}: {
  readonly operator: string;
  readonly startTime: number;
  readonly actualTxFee: bigint;
  readonly claimedPostFees: bigint;
}) => {
  const tx = buildFixtureTransaction({
    spendInputs: [outRefCbor(0x41, 0n)],
    fee: actualTxFee,
  });
  const eventKey: SDK.EventKey = {
    L2TransactionEventKey: { tx_id: tx.txId },
  };
  const transactions: SDKDa.DaPayloadEntry[] = [
    [tx.txId, tx.sourceValueBytes.toString("hex")],
  ];
  const { transitionTrace, eventToStep } = singleStepTraceAndMapping(
    eventKey,
    "L2Transaction",
    claimedPostFees,
  );
  const [transactionsRoot, traceRoot, mappingRoot] = await Promise.all([
    counted(SDK.ROOT_DOMAINS.transactionsV1, transactions),
    counted(SDK.ROOT_DOMAINS.transitionTrace, transitionTrace),
    counted(SDK.ROOT_DOMAINS.eventToStep, eventToStep),
  ]);
  const header: SDK.Header = {
    ...makeHeader(operator, startTime),
    transactionsRoot: transactionsRoot.root,
    transitionTraceRoot: traceRoot.root,
    eventToStepRoot: mappingRoot.root,
    l2TransactionCount: 1n,
    totalEventCount: 1n,
    transitionStepCount: 1n,
    totalFees: claimedPostFees,
  };
  const reconstruction = await reconstruct({
    header,
    transactions,
    transactionPreimages: [[tx.txId, tx.canonicalCbor.toString("hex")]],
    transitionTrace,
    eventToStep,
  });
  return { header, reconstruction, tx };
};

const buildForcedTxFeeBlock = async ({
  operator,
  startTime,
  actualTxFee,
  claimedPostFees,
}: {
  readonly operator: string;
  readonly startTime: number;
  readonly actualTxFee: bigint;
  readonly claimedPostFees: bigint;
}) => {
  const tx = buildFixtureTransaction({
    spendInputs: [outRefCbor(0x43, 0n)],
    fee: actualTxFee,
  });
  const forcedCanonical = encodeMidgardForcedTxCanonical(
    submittedForcedTransactionFromNative(
      decodeMidgardNativeTxFullFromCanonicalCbor(tx.canonicalCbor),
    ),
  );
  const material = deriveMidgardForcedTxFaultEvidenceMaterial(forcedCanonical);
  const txOrderId = transitionTraceOutRef("79");
  const txOrderKeyHex = Data.to(txOrderId, SDK.OutputReference);
  const forcedValue: SDK.ForcedInclusionTxV1 = {
    tx_id: material.transactionId.toString("hex"),
    submitted_source: {
      compact_cbor: material.proofSource.compactCbor.toString("hex"),
      witness_set_compact_cbor:
        material.proofSource.witnessSetCompactCbor.toString("hex"),
      field_preimage_lengths_cbor:
        material.proofSource.fieldPreimageLengthsCbor.toString("hex"),
    },
    verdict: "ForcedTxValid",
  };
  const eventKey: SDK.EventKey = {
    ForcedTransactionEventKey: { tx_order_id: txOrderId },
  };
  const forcedTransactions: SDKDa.DaPayloadEntry[] = [
    [txOrderKeyHex, Data.to(forcedValue, SDK.ForcedInclusionTxV1)],
  ];
  const { transitionTrace, eventToStep } = singleStepTraceAndMapping(
    eventKey,
    "ForcedTransaction",
    claimedPostFees,
  );
  const [forcedRoot, traceRoot, mappingRoot] = await Promise.all([
    counted(SDK.ROOT_DOMAINS.forcedTransactionsV1, forcedTransactions),
    counted(SDK.ROOT_DOMAINS.transitionTrace, transitionTrace),
    counted(SDK.ROOT_DOMAINS.eventToStep, eventToStep),
  ]);
  const header: SDK.Header = {
    ...makeHeader(operator, startTime),
    forcedTransactionsRoot: forcedRoot.root,
    transitionTraceRoot: traceRoot.root,
    eventToStepRoot: mappingRoot.root,
    forcedTransactionCount: 1n,
    totalEventCount: 1n,
    transitionStepCount: 1n,
    totalFees: claimedPostFees,
  };
  const reconstruction = await reconstruct({
    header,
    forcedTransactions,
    forcedTransactionPreimages: [
      [txOrderKeyHex, forcedCanonical.toString("hex")],
    ],
    transitionTrace,
    eventToStep,
  });
  return { header, reconstruction };
};

const assertStepFeeFaultRemoved = async ({
  context,
  header,
  reconstruction,
  expectedInvariant,
}: {
  readonly context: Awaited<ReturnType<typeof makeHarness>>;
  readonly header: SDK.Header;
  readonly reconstruction: Awaited<ReturnType<typeof reconstruct>>;
  readonly expectedInvariant: string;
}) => {
  const lifecycle = await setupChallenge({
    harness: context.harness,
    publications: context.publications,
    transitionTraceReferenceScripts: context.transitionTraceReferenceScripts,
    header,
  });
  const feeFaults = (await detectTransitionTraceFaults(reconstruction)).filter(
    ({ kind }) => kind === "stepFeeFault",
  );
  expect(feeFaults.map((d) => d.invariant)).toEqual([expectedInvariant]);
  const [detection] = feeFaults;
  if (detection === undefined || !detection.buildable) {
    throw new Error(`Expected buildable ${expectedInvariant} detection`);
  }
  expect(transitionTraceFinalIndex(detection.proof)).toBe(3);

  const proofResult = await submitChallengeProof(
    { ...context, lifecycle },
    detection.proof,
  );
  await removeAndAssertPermanentProof({
    harness: context.harness,
    setup: lifecycle.setup,
    deploymentInfo: lifecycle.deploymentInfo,
    proofResult,
  });
};

describe("transition-trace StepFeeFault Plutus V3 lifecycle", () => {
  it("detects, proves via final index 3 (forced-v1), and removes a block with NonFeeStepFeeDelta", async () => {
    const context = await makeHarness();
    const operator = await funderPaymentKeyHash(context.harness.funderLucid);
    const startTime = await alignedHeaderStart(context.harness);
    const block = await buildWithdrawalFeeBlock({
      operator,
      startTime,
      postFees: 5_000_000n,
    });
    await assertStepFeeFaultRemoved({
      context,
      header: block.header,
      reconstruction: block.reconstruction,
      expectedInvariant: "non_fee_step_fee_unchanged",
    });
  }, 300_000);

  it("detects, proves via final index 3 (forced-v1), and removes a block with AcceptedL2TxFeeFault", async () => {
    const context = await makeHarness();
    const operator = await funderPaymentKeyHash(context.harness.funderLucid);
    const startTime = await alignedHeaderStart(context.harness);
    const block = await buildL2TxFeeBlock({
      operator,
      startTime,
      actualTxFee: 250_000n,
      claimedPostFees: 1_000_000n,
    });
    await assertStepFeeFaultRemoved({
      context,
      header: block.header,
      reconstruction: block.reconstruction,
      expectedInvariant: "accepted_l2_tx_step_fee_matches_body",
    });
  }, 300_000);

  it("refuses a fabricated AcceptedL2TxFeeFault against an honest fee-bearing block at final index 3", async () => {
    const context = await makeHarness();
    const operator = await funderPaymentKeyHash(context.harness.funderLucid);
    const startTime = await alignedHeaderStart(context.harness);
    const block = await buildL2TxFeeBlock({
      operator,
      startTime,
      actualTxFee: 250_000n,
      claimedPostFees: 250_000n,
    });
    const lifecycle = await setupChallenge({
      harness: context.harness,
      publications: context.publications,
      transitionTraceReferenceScripts: context.transitionTraceReferenceScripts,
      header: block.header,
    });

    expect(
      (await detectTransitionTraceFaults(block.reconstruction)).filter(
        ({ kind }) => kind === "stepFeeFault",
      ),
    ).toEqual([]);

    const [trace_proof, source_membership] = await Promise.all([
      buildIndexedTraceProof({
        reconstruction: block.reconstruction,
        stepIndex: 0n,
      }),
      buildTypedL2TransactionSourceMembershipProof({
        reconstruction: block.reconstruction,
        txId: block.tx.txId,
      }),
    ]);
    const forgedProof = buildTransitionFaultProof({
      reconstruction: block.reconstruction,
      fault: SDKFraudProof.stepFeeFault({
        AcceptedL2TxFeeFault: {
          trace_proof,
          source_membership,
        },
      }),
    });
    expect(transitionTraceFinalIndex(forgedProof)).toBe(3);

    const refusal = await submitChallengeProof(
      { ...context, lifecycle },
      forgedProof,
    ).then(
      () => undefined,
      (error: unknown) => String(error),
    );
    expect(refusal).toMatch(/failed script execution Spend\[\d+\]/u);

    const resolved = await resolveTransitionTraceDeploymentContracts({
      blueprint: context.harness.realBlueprint,
      deploymentInfo: lifecycle.deploymentInfo,
      network,
      requireFraudProofSpend: true,
    });
    await expect(
      context.harness.proverLucid.utxosAtWithUnit(
        resolved.contracts.fraudProof.spendingScriptAddress,
        toUnit(
          resolved.contracts.fraudProof.policyId,
          lifecycle.init.computationThreadAssetName,
        ),
      ),
    ).resolves.toHaveLength(0);
  }, 300_000);

  it("detects, proves via final index 3 (forced-v1), and removes a block with AcceptedForcedTxFeeFault", async () => {
    const context = await makeHarness();
    const operator = await funderPaymentKeyHash(context.harness.funderLucid);
    const startTime = await alignedHeaderStart(context.harness);
    const block = await buildForcedTxFeeBlock({
      operator,
      startTime,
      actualTxFee: 300_000n,
      claimedPostFees: 900_000n,
    });
    await assertStepFeeFaultRemoved({
      context,
      header: block.header,
      reconstruction: block.reconstruction,
      expectedInvariant: "accepted_forced_tx_step_fee_matches_body",
    });
  }, 300_000);
});
