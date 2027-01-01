import { outRefLabel } from "@al-ft/midgard-core";
import * as SDK from "@al-ft/midgard-sdk/core";
import {
  credentialToAddress,
  Data,
  type TxSigned,
  type UTxO,
} from "@lucid-evolution/lucid";
import { expect } from "vitest";

import { workflowTransactionInputOutRefs } from "../../src/workflow/transaction-boundary.js";
import { network } from "./emulator/blueprints.js";
import type { captureEmulatorSubmission } from "./emulator/measurement.js";
import type {
  EnrolledOperator,
  liveSchedulerOf,
  retireOperator,
} from "./rotated-successor-operator.js";
import type { ProvedDoubleSpendFixture } from "./submit-init/double-spend.js";
import { expectStateQueueHeaderOrder } from "./submit-init/queue-assertions.js";
import type { submitRemovalForFixture } from "./submit-init/removal.js";

/** What a removal of the proved block and both rotated descendants must leave:
 * the two slashes pay the authenticated prover, the honest operator is
 * untouched and the scheduler names it. */
export const expectRotatedSlashingOutcome = async ({
  fixture,
  capture,
  signed,
  honest,
  honestNode,
  rotated,
  retirement,
  liveScheduler,
}: {
  readonly fixture: ProvedDoubleSpendFixture;
  readonly capture: Awaited<
    ReturnType<
      typeof captureEmulatorSubmission<
        Awaited<ReturnType<typeof submitRemovalForFixture>>
      >
    >
  >;
  readonly signed: readonly TxSigned[];
  readonly honest: EnrolledOperator;
  readonly honestNode: UTxO | undefined;
  readonly rotated: EnrolledOperator;
  readonly retirement: Awaited<ReturnType<typeof retireOperator>>;
  readonly liveScheduler: ReturnType<typeof liveSchedulerOf>;
}) => {
  const { contracts, funderLucid } = fixture;
  const operatorRefs = capture.result.transactions.map(
    ({ operatorNodeOutRef }) => operatorNodeOutRef,
  );
  expect(operatorRefs.map((ref) => ref !== null)).toEqual([true, false, true]);
  expect(operatorRefs[0]).not.toBe(operatorRefs[2]);
  const economics = SDK.getProtocolParameters(network);
  for (const index of [0, 2]) {
    expect(workflowTransactionInputOutRefs(signed[index]!)).toContain(
      operatorRefs[index],
    );
    expect(signed[index]!.toTransaction().body().fee()).toBe(
      economics.slashing_penalty,
    );
    const outputs = signed[index]!.toTransaction().body().outputs();
    const rewardOutputs = Array.from(
      { length: outputs.len() },
      (_, outputIndex) => outputs.get(outputIndex),
    ).filter(
      (output) => output.amount().coin() === economics.fraud_prover_reward,
    );
    expect(rewardOutputs).toHaveLength(1);
    expect(rewardOutputs[0]!.datum()).toBeUndefined();
    expect(rewardOutputs[0]!.script_ref()).toBeUndefined();
    expect(rewardOutputs[0]!.address().to_bech32()).toBe(
      credentialToAddress(network, {
        type: "Key",
        hash: fixture.proverPaymentKeyHash,
      }),
    );
    expect(rewardOutputs[0]!.amount().multi_asset()?.keys().len() ?? 0).toBe(0);
  }
  expect(workflowTransactionInputOutRefs(signed[1]!)).not.toContain(
    operatorRefs[0],
  );
  const cleanupOutputs = signed[1]!.toTransaction().body().outputs();
  expect(
    Array.from({ length: cleanupOutputs.len() }, (_, index) =>
      cleanupOutputs.get(index),
    ).filter(
      (output) => output.amount().coin() === economics.fraud_prover_reward,
    ),
  ).toHaveLength(0);
  for (const transaction of signed) {
    expect(workflowTransactionInputOutRefs(transaction)).not.toContain(
      outRefLabel(honestNode!),
    );
  }
  for (const measurement of capture.measurements) {
    expect(measurement.completeSignedBytes).toBeLessThanOrEqual(16_384);
    expect(measurement.executionMemory).toBeLessThanOrEqual(13_200_000n);
    expect(measurement.executionSteps).toBeLessThanOrEqual(10_000_000_000n);
  }
  await expectStateQueueHeaderOrder({
    lucid: funderLucid,
    contracts,
    expectedHeaderHashes: [],
  });
  const [finalHonest] = await funderLucid.utxosAtWithUnit(
    contracts.activeOperators.spendingScriptAddress,
    honest.activeNodeUnit,
  );
  expect(finalHonest!.assets).toEqual(honestNode!.assets);
  expect(
    await funderLucid.utxosAtWithUnit(
      contracts.activeOperators.spendingScriptAddress,
      rotated.activeNodeUnit,
    ),
  ).toHaveLength(0);
  expect(
    await funderLucid.utxosAtWithUnit(
      contracts.retiredOperators.spendingScriptAddress,
      retirement.retiredNodeUnit,
    ),
  ).toHaveLength(0);
  const [proof] = await funderLucid.utxosAtWithUnit(
    fixture.step04Result.fraudProofAddress,
    fixture.step04Result.fraudProofUnit,
  );
  expect(outRefLabel(proof!)).toBe(outRefLabel(fixture.fraudProofUtxo));
  const finalScheduler = await liveScheduler();
  expect(Data.from(finalScheduler.datum!, SDK.SchedulerDatum)).toEqual({
    ActiveOperator: expect.objectContaining({ operator: honest.keyHash }),
  });
};
