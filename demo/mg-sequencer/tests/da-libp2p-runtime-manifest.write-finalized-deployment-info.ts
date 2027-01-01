import { mkdtemp, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

import {
  DEPLOYMENT_MANIFEST_REFERENCE_SCRIPT_CONTRACT_BY_ROLE,
  type DeploymentManifest,
  deploymentManifestHubOraclePolicyId,
} from "@al-ft/midgard-core/deployment-manifest-identity";
import { h32ForOrdinal } from "@al-ft/midgard-test-support/hex";
import { Effect } from "effect";
import { afterEach } from "vitest";

import { buildContractDeploymentInfoFromContracts } from "../src/commands/contract-deployment-info.build-contract-deployment-info-from-contracts.js";
import { buildDeploymentManifest } from "../src/commands/contract-deployment-info.build-deployment-manifest.js";
import {
  buildFraudProofCatalogueDeploymentInfo,
  fraudProofsToIndexedValidators,
} from "../src/transactions/initialization.atomic-protocol-init-reference-scripts-from-publications.js";
import {
  TEST_MANIFEST_IDENTITY_CONTEXT,
  testReferenceScriptAuthPolicy,
} from "./contract-deployment-info.validator-hashes-by-path.js";
import { AlwaysSucceedsContract } from "./helpers/always-succeeds.always-succeeds-contract.js";
import { withRealEventHistoryForTest } from "./helpers/event-history.js";

export const PRODUCER_KEY = `seed:${"00".repeat(31)}01`;

export const COMMITTEE_KEY = `seed:${"00".repeat(31)}02`;

export const PUBLIC_RETAINED_DA_KEY = `seed:${"00".repeat(31)}03`;

export const DA_VKEY = "11".repeat(32);

export const PRODUCER_DA_VKEY = "22".repeat(32);

export const tempDirs: string[] = [];

afterEach(async () => {
  await Promise.all(tempDirs.map((dir) => rm(dir, { recursive: true })));
  tempDirs.length = 0;
});

export const writeFinalizedDeploymentInfo = async (
  mutate?: (manifest: Record<string, unknown>) => void,
): Promise<{
  readonly path: string;
  readonly hubOraclePolicyId: string;
}> => {
  const dir = await mkdtemp(join(tmpdir(), "midgard-da-runtime-manifest-"));
  tempDirs.push(dir);
  const contracts = withRealEventHistoryForTest(
    await Effect.runPromise(
      AlwaysSucceedsContract.pipe(
        Effect.provide(AlwaysSucceedsContract.Default),
      ),
    ),
    { txHash: "ab".repeat(32), outputIndex: 0 },
  );
  const referenceScriptOutRefs = new Map(
    Object.values(DEPLOYMENT_MANIFEST_REFERENCE_SCRIPT_CONTRACT_BY_ROLE).map(
      (contractName, index) => [
        contractName,
        {
          txHash: h32ForOrdinal(index + 1),
          outputIndex: 0,
        },
      ],
    ),
  );
  const fraudProofCatalogue = await Effect.runPromise(
    buildFraudProofCatalogueDeploymentInfo(
      fraudProofsToIndexedValidators(contracts.fraudProofs),
    ),
  );
  const manifest = buildDeploymentManifest(
    buildContractDeploymentInfoFromContracts(
      contracts,
      testReferenceScriptAuthPolicy(),
      referenceScriptOutRefs,
      fraudProofCatalogue,
    ),
    {
      network: "Preprod",
      ...TEST_MANIFEST_IDENTITY_CONTEXT,
      referenceScriptDeployAddress: "addr_test1reference",
      hubOracleOneShotTxHash: "ab".repeat(32),
      hubOracleOneShotOutputIndex: 0,
      hubOracleOneShotStatus: "consumed_by_init",
      steps: {
        initProtocol: { status: "complete" },
        availabilityRegistration: { status: "complete" },
      },
    },
  ) as unknown as Record<string, unknown>;
  mutate?.(manifest);
  const raw = `${JSON.stringify(manifest, null, 2)}\n`;
  const path = join(dir, "contract-deployment-info.json");
  await writeFile(path, raw, "utf8");
  return {
    path,
    hubOraclePolicyId: deploymentManifestHubOraclePolicyId(
      manifest as unknown as DeploymentManifest,
    ),
  };
};
