import {
  computeMidgardNativeTxId,
  type MidgardNativeTxFull,
} from "@al-ft/midgard-core";
import {
  deriveMidgardForcedTxProofSource,
  materializeMidgardForcedTxFromCanonical,
} from "@al-ft/midgard-core/codec/forced";
import {
  EMPTY_MERKLE_TREE_ROOT,
  type EventKey,
  hashBlockHeader,
  type Header,
  type RejectionReason,
} from "@al-ft/midgard-sdk/core";
import { forcedVerdictSubject } from "@al-ft/midgard-sdk/fraud-proof";
import { type UTxO } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { expect } from "vitest";

import type { SpendInputSignerPreStateSource } from "../src/spend-input-signer-missing/submit-step-01-pre-state.js";
import type { TransitionTraceReconstruction } from "../src/transition-trace/reconstruct.transition-trace-reconstruction.js";
import {
  buildEventToStepMembershipProof,
  buildForcedTransactionLeafMembershipProof,
  buildIndexedTraceProof,
} from "../src/transition-trace/witnesses.build-source-membership-proof.js";
import {
  type ChainEvent,
  seedLedgerRoot,
  spendSignerEventChain,
} from "./helpers/spend-input-signer-event-chain.js";
import {
  type Family,
  type Harness,
  PHYSICAL_STEPS,
  recordMeasurements,
  witnessSetCompactHex,
} from "./spend-input-signer-missing-lifecycle.registered-contracts.js";
import {
  commitSlotForBlockTime,
  transitionTraceOutRef,
} from "./support/emulator/header-fixtures.js";
import { captureEmulatorSubmission } from "./support/emulator/measurement.js";
import { publishPlainReferenceScriptUtxo } from "./support/emulator/reference-scripts.js";
import { buildDecodingBlockFixture } from "./support/native-script-decoding-emulator.build-decoding-block-fixture.js";
import { setupFraudulentBlock } from "./support/submit-init/removal.js";
import {
  EMULATOR_HEADER_CLOCK_HEADROOM_MS,
  emulatorSuccessorHeaderStart,
  submitSuccessorBlockTx,
} from "./support/submit-init/successor.js";

/** The openings of the event `eventKey` under `header`: its event-to-step
 * entry and the transition step that applies it. */
export const eventPreState = async (
  reconstruction: TransitionTraceReconstruction,
  header: Header,
  eventKey: EventKey,
): Promise<SpendInputSignerPreStateSource> => {
  const eventMembership = await buildEventToStepMembershipProof({
    reconstruction,
    eventKey,
  });
  return {
    header,
    eventMembership,
    stepMembership: await buildIndexedTraceProof({
      reconstruction,
      stepIndex: eventMembership.value.step_index,
    }),
  };
};

/** Publishes the five applied steps and the certificate mint as plain
 * reference scripts; checked only for the maximum run. */
export const publishReferences = async (
  harness: Harness,
  family: Family,
  label: string,
  measure: boolean,
) => {
  const references: UTxO[] = [];
  for (const [index, step] of family.steps.entries()) {
    const captured = await captureEmulatorSubmission(harness.emulator, () =>
      publishPlainReferenceScriptUtxo({
        lucid: harness.funderLucid,
        script: step.spendingScript,
        label: `${label}-${index.toString()}`,
      }),
    );
    if (measure)
      recordMeasurements(
        `${PHYSICAL_STEPS[index]!}-reference-publication`,
        captured,
      );
    references.push(captured.result.utxo);
  }
  const certificateCaptured = await captureEmulatorSubmission(
    harness.emulator,
    () =>
      publishPlainReferenceScriptUtxo({
        lucid: harness.funderLucid,
        script: harness.contracts.fieldPreimageCertificate.mintingScript,
        label: `${label}-certificate`,
      }),
  );
  if (measure)
    recordMeasurements(
      "certificate-reference-publication",
      certificateCaptured,
    );
  return {
    references,
    certificateReference: certificateCaptured.result.utxo,
  };
};

/** Commits `nativeTx` as the single transaction of an accepted successor block
 * whose header names `priorRoot` as its previous UTxO root and whose one
 * transition step starts from it. */
export const commitAcceptedBlock = async (
  harness: Harness,
  family: Family,
  nativeTx: MidgardNativeTxFull,
  priorRoot: string,
) => {
  const nativeTxId = computeMidgardNativeTxId(nativeTx).toString("hex");
  const predecessor = await setupFraudulentBlock({
    funderLucid: harness.funderLucid,
    emulator: harness.emulator,
    contracts: harness.contracts,
    catalogue: family.catalogue,
    fixture: {
      transactionsRoot: EMPTY_MERKLE_TREE_ROOT,
      l2TransactionCount: 0n,
      utxosRoot: priorRoot,
      headerDurationMs: EMULATOR_HEADER_CLOCK_HEADROOM_MS,
    },
  });
  const acceptedBlock = await buildDecodingBlockFixture({
    operatorVkey: predecessor.header.operatorVkey,
    startTime: BigInt(
      emulatorSuccessorHeaderStart({
        predecessorEndTime: predecessor.header.endTime,
        emulator: harness.emulator,
      }),
    ),
    priorLedgerRoot: priorRoot,
    subject: { kind: "normal", nativeTx },
  });
  const header = {
    ...acceptedBlock.header,
    prevUtxosRoot: priorRoot,
    utxosRoot: priorRoot,
    prevHeaderHash: predecessor.headerHash,
  };
  const target = await submitSuccessorBlockTx({
    lucid: harness.funderLucid,
    emulator: harness.emulator,
    contracts: harness.contracts,
    anchorBlockUnit: predecessor.stateQueueBlockUnit,
    header,
    hubOracle: predecessor.hubOracle,
    scheduler: predecessor.scheduler,
    activeOperatorNode: predecessor.activeOperatorNode,
    activeOperatorNodeUnit: predecessor.activeOperatorNodeUnit,
  });
  const txInclusion = acceptedBlock.txInclusion;
  if (txInclusion === null)
    throw new Error("accepted block fixture has no subject inclusion");
  return {
    nativeTxId,
    compactCbor: acceptedBlock.nativeTxCompactCbor,
    witnessSetCompactCbor: witnessSetCompactHex(nativeTx),
    txInclusion,
    preState: await eventPreState(acceptedBlock.reconstruction, target.header, {
      L2TransactionEventKey: { tx_id: nativeTxId },
    }),
    blockOutRef: target.successorOutRef,
    headerHash: target.successorHeaderHash,
  };
};

/** Commits `nativeTx` as a forced transaction the operator rejected with
 * `reason`, in a successor block whose header names `priorRoot`. */
export const commitForcedBlock = async (
  harness: Harness,
  family: Family,
  nativeTx: MidgardNativeTxFull,
  priorRoot: string,
  reason: RejectionReason,
  sourceKeyByte: string,
) => {
  const nativeTxId = computeMidgardNativeTxId(nativeTx).toString("hex");
  const proofSource = deriveMidgardForcedTxProofSource(
    materializeMidgardForcedTxFromCanonical(nativeTx),
  );
  const sourceKey = transitionTraceOutRef(sourceKeyByte);
  const predecessor = await setupFraudulentBlock({
    funderLucid: harness.funderLucid,
    emulator: harness.emulator,
    contracts: harness.contracts,
    catalogue: family.catalogue,
    fixture: {
      transactionsRoot: EMPTY_MERKLE_TREE_ROOT,
      l2TransactionCount: 0n,
      utxosRoot: priorRoot,
      headerDurationMs: EMULATOR_HEADER_CLOCK_HEADROOM_MS,
    },
  });
  const forcedBlock = await buildDecodingBlockFixture({
    operatorVkey: predecessor.header.operatorVkey,
    startTime: BigInt(
      emulatorSuccessorHeaderStart({
        predecessorEndTime: predecessor.header.endTime,
        emulator: harness.emulator,
      }),
    ),
    priorLedgerRoot: priorRoot,
    subject: {
      kind: "forced",
      nativeTx,
      orderKey: sourceKey,
      verdict: { ForcedTxInvalid: { reason } },
    },
  });
  const membership = await buildForcedTransactionLeafMembershipProof({
    reconstruction: forcedBlock.reconstruction,
    eventKey: { ForcedTransactionEventKey: { tx_order_id: sourceKey } },
  });
  const header = {
    ...forcedBlock.header,
    prevUtxosRoot: priorRoot,
    utxosRoot: priorRoot,
    prevHeaderHash: predecessor.headerHash,
  };
  const setup = await submitSuccessorBlockTx({
    lucid: harness.funderLucid,
    emulator: harness.emulator,
    contracts: harness.contracts,
    anchorBlockUnit: predecessor.stateQueueBlockUnit,
    header,
    hubOracle: predecessor.hubOracle,
    scheduler: predecessor.scheduler,
    activeOperatorNode: predecessor.activeOperatorNode,
    activeOperatorNodeUnit: predecessor.activeOperatorNodeUnit,
  });
  expect(setup.successorHeaderHash).toBe(
    await Effect.runPromise(hashBlockHeader(setup.header)),
  );
  return {
    nativeTxId,
    sourceKey,
    subject: forcedVerdictSubject({
      transactionId: nativeTxId,
      sourceKey,
      rejectionReason: reason,
    }),
    compactCbor: proofSource.compactCbor.toString("hex"),
    witnessSetCompactCbor: proofSource.witnessSetCompactCbor.toString("hex"),
    forcedSource: {
      header: setup.header,
      membership,
    },
    membership,
    preState: await eventPreState(forcedBlock.reconstruction, setup.header, {
      ForcedTransactionEventKey: { tx_order_id: sourceKey },
    }),
    blockOutRef: setup.successorOutRef,
    headerHash: setup.successorHeaderHash,
  };
};

/** Commits the events of `chain`, in order, as one successor block whose
 * transition trace steps the chronology seed ledger through each of them,
 * and returns the block's authenticated evidence. */
export const commitEventChainBlock = async (
  harness: Harness,
  family: Family,
  chain: readonly ChainEvent[],
) => {
  const predecessor = await setupFraudulentBlock({
    funderLucid: harness.funderLucid,
    emulator: harness.emulator,
    contracts: harness.contracts,
    catalogue: family.catalogue,
    fixture: {
      transactionsRoot: EMPTY_MERKLE_TREE_ROOT,
      l2TransactionCount: 0n,
      utxosRoot: await seedLedgerRoot(),
      headerDurationMs: EMULATOR_HEADER_CLOCK_HEADROOM_MS,
    },
  });
  const startTime = BigInt(
    emulatorSuccessorHeaderStart({
      predecessorEndTime: predecessor.header.endTime,
      emulator: harness.emulator,
    }),
  );
  const block = await spendSignerEventChain(chain, {
    operatorVkey: predecessor.header.operatorVkey,
    startTime,
    blockSlot: commitSlotForBlockTime(
      harness.contracts.l1SlotConfig,
      startTime + 1_000n,
    ),
    prevHeaderHash: predecessor.headerHash,
  });
  const setup = await submitSuccessorBlockTx({
    lucid: harness.funderLucid,
    emulator: harness.emulator,
    contracts: harness.contracts,
    anchorBlockUnit: predecessor.stateQueueBlockUnit,
    header: block.evidence.header,
    hubOracle: predecessor.hubOracle,
    scheduler: predecessor.scheduler,
    activeOperatorNode: predecessor.activeOperatorNode,
    activeOperatorNodeUnit: predecessor.activeOperatorNodeUnit,
  });
  // The queued header is the one the evidence authenticates.
  expect(setup.successorHeaderHash).toBe(block.evidence.headerHash);
  return {
    ...block,
    /** Event `index`'s openings under the queued header. */
    preStateOf: (index: number) =>
      eventPreState(
        block.evidence.reconstruction,
        setup.header,
        block.keys[index]!,
      ),
    blockOutRef: setup.successorOutRef,
    headerHash: setup.successorHeaderHash,
  };
};
