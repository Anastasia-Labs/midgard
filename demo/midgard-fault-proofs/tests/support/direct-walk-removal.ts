/** State-queue removal of a block a direct-walk thread convicted. */
import { expect } from "vitest";

import { submitRemoveFraudulentBlock } from "../../src/remove-fraudulent-block.submit-remove-fraudulent-block.js";
import type {
  DirectWalkCategory,
  DirectWalkHarness,
} from "./direct-walk-emulator.js";
import { network } from "./emulator/blueprints.js";
import { publishRemovalReferenceScripts } from "./emulator/reference-scripts.publish-fault-proof-witness-reference-scripts.js";
import { buildRemovalDeploymentInfo } from "./emulator/removal-deployment.build-removal-deployment-info.js";

/** Removes the convicted block in one remove-target transaction and checks
 * it left the state queue. */
export const removeDirectWalkBlock = async (
  harness: DirectWalkHarness,
  setup: { readonly headerHash: string; readonly stateQueueBlockUnit: string },
  fraudCategory: DirectWalkCategory,
) => {
  const removalReferenceScripts = await publishRemovalReferenceScripts({
    lucid: harness.proverLucid,
    contracts: harness.contracts,
  });
  const now = BigInt(harness.emulator.now());
  const removal = await submitRemoveFraudulentBlock({
    lucid: harness.proverLucid,
    blueprint: harness.realBlueprint,
    deploymentInfo: buildRemovalDeploymentInfo(
      harness.contracts,
      harness.catalogue,
      { removalReferenceScripts: removalReferenceScripts.published },
    ),
    network,
    signer: harness.proverSigner,
    fraudCategory,
    fraudulentHeaderHash: setup.headerHash,
    awaitConfirmation: true,
    requireReferenceScripts: true,
    validFrom: now > 120_000n ? now - 120_000n : 0n,
    validTo: now + 300_000n,
  });
  expect(removal.fraudCategory).toBe(fraudCategory);
  expect(removal.transactions.map((tx) => tx.kind)).toStrictEqual([
    "remove-target",
  ]);
  await expect(
    harness.proverLucid.utxosAtWithUnit(
      harness.contracts.stateQueue.spendingScriptAddress,
      setup.stateQueueBlockUnit,
    ),
  ).resolves.toHaveLength(0);
};
