import { isAbsolute, join } from "node:path";

import {
  deploymentManifestHubOraclePolicyId,
  verifyFinalizedDeploymentManifest,
} from "@al-ft/midgard-core/deployment-manifest-identity";

import type { StackRunExpectation } from "./e2e-finalize-summary.stack-run.js";

export type StackRunInputs = {
  readonly expectation: StackRunExpectation;
  /** Absolute path to the finalized deployment manifest for this stack. */
  readonly manifestPath: string;
  /** The deployment's payout minting policy, which names each payout token. */
  readonly payoutPolicyId: string;
  /** The node endpoint the stack configuration binds. */
  readonly endpoint: string;
  /** The stack watcher's loopback operations endpoint, when configured. */
  readonly watcherOperationsEndpoint?: string;
  /** Public HTTPS TLS trust material when the stack serves over TLS. */
  readonly nodeTls?: { readonly caFile: string; readonly servername: string };
  /** The environment the stack gives its host node commands. */
  readonly nodeEnvironment: Readonly<Record<string, string>>;
};

/**
 * Loads a stack configuration the way `e2e-stack --check` does, which reads
 * and runs nothing that changes state. The configuration refuses anything but
 * a supported profile with local Kupmios and no provider failover.
 */
export async function loadStackRunInputs(
  configPath: string,
): Promise<StackRunInputs> {
  // A package script runs from the package directory, so a relative path would not be the caller's.
  if (!isAbsolute(configPath))
    throw new Error("--stack-config must be an absolute path");
  const [
    { loadStackConfig },
    { StackProcesses },
    { readJsonIfPresent },
    { stackNodeTls },
    deployment,
    runtime,
    { journeySteps },
  ] = await Promise.all([
    import("../full-stack/config.js"),
    import("../full-stack/process.js"),
    import("../full-stack/journal.js"),
    import("../full-stack/node-tls.js"),
    import("../full-stack/deployment.js"),
    import("../full-stack/runtime.js"),
    import("../full-stack/journey.js"),
  ]);
  const { config, env, intentDigest } = await loadStackConfig(configPath);
  const processes = new StackProcesses(config, env);
  const manifestPath = deployment.stackPaths(processes).manifest;
  const manifest = await readJsonIfPresent(manifestPath);
  if (manifest === undefined)
    throw new Error(`No finalized deployment manifest at ${manifestPath}`);
  const hubOraclePolicyId = deploymentManifestHubOraclePolicyId(
    verifyFinalizedDeploymentManifest(manifest),
  );
  const { contracts } = manifest as {
    contracts: { payoutMint: { scriptHash: string } };
  };
  // The controller's own step list, so the expected journal cannot drift from it.
  const stepIds = [
    ...deployment.deploymentSteps(processes),
    ...runtime.runtimeSteps(processes),
    deployment.operatorStep(processes),
    ...journeySteps(processes),
  ].map((step) => step.id);
  const nodeTls = stackNodeTls(config, env);
  const watcherProcessConfig = (await readJsonIfPresent(
    join(config.watcher.configDirectory, "watcher-process.json"),
  )) as { readonly operationsEndpoint?: unknown } | undefined;
  const watcherOperationsEndpoint =
    typeof watcherProcessConfig?.operationsEndpoint === "string" &&
    watcherProcessConfig.operationsEndpoint.length > 0
      ? watcherProcessConfig.operationsEndpoint
      : undefined;
  await deployment.restoreDeploymentEnvironment(processes);
  runtime.restoreRuntimeEnvironment(processes);
  return {
    expectation: {
      runDirectory: config.runDirectory,
      intentDigest,
      hubOraclePolicyId,
      stepIds,
      cycles: config.journey.cycles,
      depositLovelace: config.journey.depositLovelace,
      transferLovelace: config.journey.transferLovelace,
    },
    manifestPath,
    payoutPolicyId: contracts.payoutMint.scriptHash,
    endpoint: config.endpoint,
    ...(watcherOperationsEndpoint === undefined
      ? {}
      : { watcherOperationsEndpoint }),
    ...(nodeTls === undefined ? {} : { nodeTls }),
    // As StackProcesses.node: the stack's own database on its host port.
    nodeEnvironment: {
      ...processes.env,
      POSTGRES_HOST: "127.0.0.1",
      POSTGRES_PORT: env.MIDGARD_POSTGRES_HOST_PORT!,
      MIDGARD_RUN_STATE_PATH: join(
        config.runDirectory,
        "deployment-run-state.json",
      ),
    },
  };
}
