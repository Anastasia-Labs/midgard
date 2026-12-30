import {
  createCatalogueCompleteCanonicalReplay,
  type ValidationTraceReplayHold,
} from "@al-ft/midgard-fault-proofs";
import { resolveFaultProofDeploymentContracts } from "@al-ft/midgard-fault-proofs/runtime";
import type { FraudProofWorkflowDeploymentBinding } from "@al-ft/midgard-fault-proofs/workflow/deployment-manifest-binding";
import type { LucidEvolution, Network } from "@lucid-evolution/lucid";

import type { VerifiedWatcherDeploymentIdentity } from "../runtime/deployment-identity.parse-trust-roots.js";
import { watcherDeploymentProtocolScriptAuthority } from "../runtime/deployment-identity.verify-watcher-user-event-script-binding.js";
import {
  type WatcherFaultDetectorAlert,
  watcherFaultDetectorIsolation,
} from "./fault-detector-isolation.js";
import { WATCHER_INSTALLED_WORKFLOW_CATEGORIES } from "./fault-proof-application.production-dependencies.js";

/**
 * The classifier's replay of every installed category, bound to the loaded
 * deployment: the fabricated-event histories and the slot mapping come from
 * its manifest, which the caller has already matched to the signed manifest.
 * `onReplayStuck` is told each time a script re-execution keeps
 * failing the same way. A category whose replay fails in a way a retry would
 * only repeat has its result withheld (`watcherFaultDetectorIsolation`), and
 * `faultDetectorAlert` is raised for it.
 */
export const createWatcherCatalogueReplayer = async (input: {
  readonly binding: FraudProofWorkflowDeploymentBinding<"transitionTrace">;
  readonly owner: string;
  readonly lucid: LucidEvolution;
  readonly network: Network;
  readonly deploymentIdentity: VerifiedWatcherDeploymentIdentity;
  readonly onReplayStuck?: (hold: ValidationTraceReplayHold) => void;
  readonly faultDetectorAlert?: WatcherFaultDetectorAlert;
}) => {
  // The transition binding already authenticated the header, froze the
  // finalized manifest and checked the supplied deployment info and exact
  // blueprint bytes. Replay uses the wallet credential, unlike event capture.
  if (!/^[0-9a-f]{56}$/u.test(input.owner))
    throw new Error(
      "workflow header and prover credential must be canonical 28-byte hex",
    );

  const { binding } = input;
  const resolveHistory = async (
    categoryName: "fabricatedDeposit" | "fabricatedWithdrawal",
  ) => {
    // Resolve each missing chain independently, including its catalogue
    // proof, every step hash and the reapplied history retention address.
    const resolved = await resolveFaultProofDeploymentContracts({
      blueprint: binding.blueprint,
      deploymentInfo: binding.deploymentInfo,
      network: binding.network,
      categoryName,
      requireStateQueueMint: true,
      requireFraudProofSpend: true,
    });
    const chain = resolved.contracts[categoryName];
    if (chain?.steps.length !== 4)
      throw new Error(
        `${categoryName} deployment binding expected 4 computation steps`,
      );
    return chain.history;
  };
  const { contracts } = binding.resolvedContracts;
  const [deposit, withdrawal] = await Promise.all([
    contracts.fabricatedDeposit?.history ?? resolveHistory("fabricatedDeposit"),
    contracts.fabricatedWithdrawal?.history ??
      resolveHistory("fabricatedWithdrawal"),
  ]);
  const replayer = createCatalogueCompleteCanonicalReplay({
    lucid: input.lucid,
    ...(input.onReplayStuck === undefined
      ? {}
      : { onReplayStuck: input.onReplayStuck }),
    isolation: watcherFaultDetectorIsolation(input.faultDetectorAlert),
    network: input.network,
    hubOraclePolicyId: watcherDeploymentProtocolScriptAuthority(
      input.deploymentIdentity,
    ).protocolScriptHashes.hubOracleMint,
    minimumConfirmationDepth: 1,
    owner: input.owner,
    history: { deposit, withdrawal },
  });
  if (
    replayer.launchScope.length !==
      WATCHER_INSTALLED_WORKFLOW_CATEGORIES.length ||
    replayer.launchScope.some(
      (category, index) =>
        category !== WATCHER_INSTALLED_WORKFLOW_CATEGORIES[index],
    )
  )
    throw new Error(
      "Watcher classifier differs from its exact installed workflow catalogue",
    );
  return replayer;
};
