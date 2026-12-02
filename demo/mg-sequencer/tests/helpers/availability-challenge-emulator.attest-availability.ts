import { writeFileSync } from "node:fs";
import { join } from "node:path";

import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { type BuildTxWithRedeemer, Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { expect } from "vitest";

import { confirmedRefusalCount } from "./availability-challenge-emulator.create-fixture.js";
import { mintAt } from "./availability-challenge-emulator.measure-availability-transaction.js";
import { type AvailabilityFixture } from "./availability-challenge-emulator.open-availability.js";

export const reportAvailabilityScenario = (
  name: string,
  fixture: AvailabilityFixture,
) => {
  const worst = (
    key: "signedBytes" | "memory" | "steps" | "referencedScriptBytes",
  ) =>
    fixture.measurements.reduce((left, right) =>
      left[key] >= right[key] ? left : right,
    );
  const summary = {
    scenario: name,
    transactionCount: fixture.measurements.length,
    largestTransaction: worst("signedBytes"),
    highestMemory: worst("memory"),
    highestCpu: worst("steps"),
    mostReferencedScriptBytes: worst("referencedScriptBytes"),
  };
  const bigintJson = (_key: string, value: unknown) =>
    typeof value === "bigint" ? value.toString() : value;
  console.info("availability mainnet fit", JSON.stringify(summary, bigintJson));
  const reportDirectory = process.env.MIDGARD_AVAILABILITY_FIT_REPORT_DIR;
  if (reportDirectory)
    writeFileSync(
      join(reportDirectory, `${name}.json`),
      JSON.stringify(
        {
          summary,
          // On-chain refusals confirmed while this fixture was live.
          onchainRefusalCount:
            confirmedRefusalCount - fixture.refusalsAtCreation,
          measurements: fixture.measurements,
        },
        bigintJson,
        2,
      ) + "\n",
    );
};

/** The SDK challenge builders' deployment view of the fixture. */
export const availabilityDeployment = (
  f: AvailabilityFixture,
): SDKDa.DaAvailabilityDeployment => {
  const names = [
    "availability-challenge spending",
    "availability-challenge minting",
    ...(["open", "settle", "close", "timeout"] as const).map(
      (arm) => `availability-challenge ${arm} withdrawal`,
    ),
    "state-queue spending",
    "state-queue minting",
    "state-queue unavailable-timeout withdrawal",
    "correction-lock spending",
    "da-bond-pool spending",
  ];
  return {
    contracts: f.contracts,
    hubOraclePolicyId: f.contracts.hubOracle.policyId,
    referenceScriptAuthPolicyId: f.authPolicy.policyId,
    parameters: f.parameters,
    referenceScripts: Object.fromEntries(
      names.map((name) => [name, f.reference(name)]),
    ),
    hubOracleRefInput: f.hubOracleRefInput,
  };
};

/**
 * Returns the live pre-committed state-queue node and its verified committee
 * availability commitment (in pre-commit DA, `da_commitment` is already written
 * atomically on the node at `CommitBlockHeader`).
 */
export const attestAvailability = async (
  f: AvailabilityFixture,
  _options: { refuseCommitmentPreimageMismatch?: boolean } = {},
) => {
  const { lucid, contracts } = f;
  const [queue] = await lucid.utxosAtWithUnit(
    contracts.stateQueue.spendingScriptAddress,
    f.queueUnit,
  );
  if (!queue?.datum) throw new Error("Missing state-queue node");
  const commitmentHash = SDKDa.daAvailabilityCommitmentHash(f.commitment);
  const node = Data.castFrom(
    (await Effect.runPromise(SDK.getLinkedListNodeViewFromUTxO(queue))).data,
    SDK.StateQueueNode,
  );
  expect(node.da_commitment).toBe(commitmentHash);
  expect(node.availability_challenge).toBeNull();
  return { queue, commitment: f.commitment, commitmentHash };
};

export const coordinate =
  (policy: string): BuildTxWithRedeemer =>
  (ctx) =>
    Data.to(
      { Coordinate: { mint_redeemer_index: mintAt(ctx, policy) } },
      SDKDa.DaAvailabilitySpendRedeemer,
    );
