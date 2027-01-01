import { driveProvenCorrectionRemoval } from "@al-ft/midgard-fault-proofs/proven-correction-removal";

import type { WatcherConfig } from "../runtime/config.watcher-config.js";
import type { VerifiedWatcherDeploymentIdentity } from "../runtime/deployment-identity.parse-trust-roots.js";
import { bindVerifiedProverAuthority } from "./fault-proof-application.bind-watcher-deployment-authority.js";
import type {
  WatcherFaultProofApplication,
  WatcherFaultProofApplicationDependencies,
  WatcherFaultProofInfrastructureAuthority,
  WatcherFaultProofL1,
} from "./fault-proof-application.production-dependencies.js";

/**
 * The application's removal of a proven correction's header, started from
 * an Idle lock or finished from a Locked one. Its only authority is the
 * verified deployment and what L1 holds: the lock, the queue and the
 * record. It is paid from the prover wallet's coins as the node's ledger
 * and mempool show them; a shortfall fails the attempt and the next pass
 * tries again. An application that only observes starts nothing and says so.
 */
export const driveProvenCorrectionFrom =
  ({
    isExecutable,
    watcherConfig,
    infrastructure,
    deploymentIdentity,
    l1,
    dependencies,
    environment,
  }: {
    readonly isExecutable: () => boolean;
    readonly watcherConfig: WatcherConfig;
    readonly infrastructure: WatcherFaultProofInfrastructureAuthority;
    readonly deploymentIdentity: VerifiedWatcherDeploymentIdentity;
    readonly l1: WatcherFaultProofL1;
    readonly dependencies: WatcherFaultProofApplicationDependencies;
    readonly environment: NodeJS.ProcessEnv;
  }): WatcherFaultProofApplication["driveProvenCorrection"] =>
  async ({ correction }) => {
    if (!isExecutable()) return Object.freeze({ kind: "observing" });
    const { binding, signer } = await bindVerifiedProverAuthority({
      watcherConfig,
      infrastructure,
      blueprintHash: deploymentIdentity.blueprintHash,
      l1,
      dependencies,
      environment,
    });
    return await driveProvenCorrectionRemoval({
      lucid: binding.lucid,
      blueprint: JSON.parse(binding.blueprintJson) as unknown,
      // Builders take the verified release, as every family workflow does.
      deploymentInfo: binding.manifest,
      network: watcherConfig.targetNetwork,
      signer,
      stateQueueMutationLeaseCoordinator: dependencies.createLeaseCoordinator(),
      correction,
    });
  };
