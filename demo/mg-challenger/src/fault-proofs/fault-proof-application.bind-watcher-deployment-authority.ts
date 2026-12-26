import { createHash } from "node:crypto";

import {
  type L1SlotConfig,
  l1SlotConfigMismatch,
  parseL1SlotConfig,
} from "@al-ft/midgard-core/l1-slot-config";
import { parseContractDeploymentInfo } from "@al-ft/midgard-fault-proofs/inspect-contracts";
import { type LucidEvolution, type UTxO } from "@lucid-evolution/lucid";

import type {
  WatcherConfig,
  WatcherWalletKeySource,
} from "../runtime/config.watcher-config.js";
import { type WatcherWorkflowInfrastructure } from "../storage/retained-da-runtime.create-watcher-retained-da-runtime-owner.js";
import {
  canonicalAbsolutePath,
  exactKeys,
  plainRecord,
  WATCHER_FAULT_PROOF_STARTUP_READINESS,
  WATCHER_INSTALLED_WORKFLOW_CATEGORIES,
  type WatcherFaultProofApplicationDependencies,
  type WatcherFaultProofInfrastructureAuthority,
  type WatcherFaultProofL1,
  type WatcherFaultProofStartupInvocation,
  type WatcherFaultProofStartupReadiness,
  type WatcherInstalledWorkflowCategory,
} from "./fault-proof-application.production-dependencies.js";

export const admitInfrastructure = (
  value: unknown,
): WatcherFaultProofInfrastructureAuthority => {
  const input = plainRecord(value, "fault-proof infrastructure authority");
  exactKeys(
    input,
    ["manifestPath", "blueprintPath", "deploymentInfoPath"],
    "fault-proof infrastructure authority",
  );
  return Object.freeze({
    manifestPath: canonicalAbsolutePath(input.manifestPath, "manifestPath"),
    blueprintPath: canonicalAbsolutePath(input.blueprintPath, "blueprintPath"),
    deploymentInfoPath: canonicalAbsolutePath(
      input.deploymentInfoPath,
      "deploymentInfoPath",
    ),
  });
};

export const requireCanonicalFile = async (
  path: string,
  dependencies: WatcherFaultProofApplicationDependencies,
): Promise<string> => {
  const canonical = await dependencies.canonicalPath(path);
  if (canonical !== path) {
    throw new Error(
      `production fault-proof authority path must not traverse a symlink or non-canonical segment: ${path}`,
    );
  }
  return path;
};

export const readSecret = async ({
  source,
  dependencies,
  environment,
  label,
}: {
  readonly source: WatcherWalletKeySource;
  readonly dependencies: WatcherFaultProofApplicationDependencies;
  readonly environment: NodeJS.ProcessEnv;
  readonly label: string;
}): Promise<string> => {
  const raw =
    source.kind === "environment"
      ? environment[source.variable]
      : await dependencies.readText(
          await requireCanonicalFile(source.path, dependencies),
        );
  const secret = raw?.trim() ?? "";
  if (secret.length === 0) {
    throw new Error(`${label} secret source is empty`);
  }
  return secret;
};

/**
 * The deployment manifest's L1 slot mapping, refused unless the watcher's own
 * Lucid instance runs with exactly that mapping: the script contexts the
 * watcher replays carry validity ranges in POSIX milliseconds through it, and
 * a different mapping would replay a different verdict than the deployed
 * validator reaches.
 */
export const watcherManifestL1SlotConfig = (
  manifest: unknown,
  lucid: LucidEvolution,
): L1SlotConfig => {
  const deployed = parseL1SlotConfig(
    plainRecord(manifest, "deployment manifest").l1SlotConfig,
    "deployment manifest l1SlotConfig",
  );
  const mismatch = l1SlotConfigMismatch(
    deployed,
    parseL1SlotConfig(lucid.config().slotConfig, "watcher L1 slot mapping"),
  );
  if (mismatch !== null) throw new Error(mismatch);
  return deployed;
};

/**
 * What binds the invocation to the verified deployment and reaches its
 * published scripts: the admitted local-node authority, the manifest,
 * blueprint and deployment info, a Lucid instance over the chain follower and the
 * resolver a family's roster is resolved through. It reads no secret, so the
 * startup-readiness path can prove the deployment's published scripts were
 * found without holding the prover wallet. The
 * invocation's deployment fingerprint is checked by the runtime-config reader
 * both callers admit their configuration through.
 */
type WatcherDeploymentBinding = Readonly<{
  manifest: unknown;
  blueprintJson: string;
  deploymentInfo: unknown;
  localL1Source: WatcherConfig["l1"]["source"];
  lucid: LucidEvolution;
  l1SlotConfig: L1SlotConfig;
  resolveReferenceScript: WatcherWorkflowInfrastructure["resolveReferenceScript"];
}>;

export const bindWatcherDeploymentAuthority = async ({
  watcherConfig,
  infrastructure,
  l1,
  dependencies,
  loadBlueprint = true,
}: {
  readonly watcherConfig: WatcherConfig;
  readonly l1: WatcherFaultProofL1;
  readonly infrastructure: WatcherFaultProofInfrastructureAuthority;
  readonly dependencies: WatcherFaultProofApplicationDependencies;
  readonly loadBlueprint?: boolean;
}): Promise<WatcherDeploymentBinding> => {
  const localL1Source = watcherConfig.l1.source;
  const [manifestPath, deploymentInfoPath, blueprintPath] = await Promise.all([
    requireCanonicalFile(infrastructure.manifestPath, dependencies),
    requireCanonicalFile(infrastructure.deploymentInfoPath, dependencies),
    loadBlueprint
      ? requireCanonicalFile(infrastructure.blueprintPath, dependencies)
      : Promise.resolve(undefined),
  ]);
  const [manifestJson, deploymentInfoJson, blueprintJson] = await Promise.all([
    dependencies.readText(manifestPath),
    dependencies.readText(deploymentInfoPath),
    blueprintPath === undefined
      ? Promise.resolve("")
      : dependencies.readText(blueprintPath),
  ]);
  let manifest: unknown;
  let deploymentInfoValue: unknown;
  try {
    manifest = JSON.parse(manifestJson) as unknown;
    deploymentInfoValue = JSON.parse(deploymentInfoJson) as unknown;
  } catch {
    throw new Error("watcher manifest/deployment-info input is not JSON");
  }
  const manifestRecord = plainRecord(manifest, "deployment manifest");
  const manifestFinality = plainRecord(
    manifestRecord.l1Finality,
    "deployment manifest l1Finality",
  );
  if (manifestFinality.confirmationDepth !== watcherConfig.l1.finality.depth) {
    throw new Error(
      "watcher configured finality differs from the deployment manifest",
    );
  }
  const deploymentInfo = parseContractDeploymentInfo(deploymentInfoValue);
  const lucid = await dependencies.makeLucid({
    network: watcherConfig.targetNetwork,
    slotConfig: watcherConfig.customNetwork?.slotConfig,
    provider: l1.provider,
  });
  const l1SlotConfig = watcherManifestL1SlotConfig(manifest, lucid);
  return Object.freeze({
    manifest,
    blueprintJson,
    deploymentInfo: deploymentInfoValue,
    localL1Source,
    lucid,
    l1SlotConfig,
    resolveReferenceScript: async ({ contractName }) =>
      await dependencies.resolveReferenceScript({
        lucid,
        deploymentInfo,
        contractName,
      }),
  });
};

/**
 * Resolves startup reference-script readiness for one or more workflow
 * categories, binding deployment authority once (without reading the 24 MB
 * blueprint) and optionally memoizing reference-script lookups across a batch.
 */
export const resolveWatcherStartupReadiness = async ({
  invocations,
  memoizeReferenceScripts,
  hubOraclePolicyId,
  watcherConfig,
  infrastructure,
  l1,
  dependencies,
  resolveCategoryReferences,
}: {
  readonly invocations: readonly WatcherFaultProofStartupInvocation[];
  readonly memoizeReferenceScripts: boolean;
  readonly hubOraclePolicyId: string;
  readonly watcherConfig: WatcherConfig;
  readonly infrastructure: WatcherFaultProofInfrastructureAuthority;
  readonly l1: WatcherFaultProofL1;
  readonly dependencies: WatcherFaultProofApplicationDependencies;
  readonly resolveCategoryReferences: (
    category: WatcherInstalledWorkflowCategory,
    resolveReferenceScript: WatcherDeploymentBinding["resolveReferenceScript"],
  ) => Promise<{
    readonly referenceScriptOutRefs: Readonly<Record<string, string>>;
  }>;
}): Promise<readonly WatcherFaultProofStartupReadiness[]> => {
  for (const invocation of invocations) {
    if (
      !WATCHER_INSTALLED_WORKFLOW_CATEGORIES.includes(
        invocation.category as WatcherInstalledWorkflowCategory,
      )
    ) {
      throw new Error(
        `watcher has no installed production workflow for ${invocation.category}`,
      );
    }
  }
  const { resolveReferenceScript } = await bindWatcherDeploymentAuthority({
    watcherConfig,
    infrastructure,
    l1,
    dependencies,
    loadBlueprint: false,
  });
  let resolver = resolveReferenceScript;
  if (memoizeReferenceScripts) {
    const cached = new Map<string, Promise<UTxO>>();
    resolver = (req) => {
      const hit = cached.get(req.contractName);
      if (hit !== undefined) return hit;
      const pending = resolveReferenceScript(req).catch((err) => {
        cached.delete(req.contractName);
        throw err;
      });
      cached.set(req.contractName, pending);
      return pending;
    };
  }
  // One category at a time: the node transport refuses requests beyond its
  // queue, and every category's roster at once overflows it.
  const readiness: WatcherFaultProofStartupReadiness[] = [];
  for (const invocation of invocations) {
    const category = invocation.category as WatcherInstalledWorkflowCategory;
    const { referenceScriptOutRefs } = await resolveCategoryReferences(
      category,
      resolver,
    );
    readiness.push(
      Object.freeze({
        schemaVersion: WATCHER_FAULT_PROOF_STARTUP_READINESS,
        ready: true,
        category,
        hubOraclePolicyId,
        headerHash: invocation.headerHash,
        referenceScriptOutRefs,
      }),
    );
  }
  return readiness;
};

export type BoundProverAuthorityInput = Readonly<{
  watcherConfig: WatcherConfig;
  infrastructure: WatcherFaultProofInfrastructureAuthority;
  blueprintHash: string;
  l1: WatcherFaultProofL1;
  dependencies: WatcherFaultProofApplicationDependencies;
  environment: NodeJS.ProcessEnv;
}>;

/**
 * Binds deployment authority and prover wallet secret while checking the
 * blueprint digest against the verified deployment identity. Shared by
 * execution paths that sign directly with the prover wallet.
 */
export const bindVerifiedProverAuthority = async ({
  watcherConfig,
  infrastructure,
  blueprintHash,
  l1,
  dependencies,
  environment,
}: BoundProverAuthorityInput) => {
  const [binding, secret] = await Promise.all([
    bindWatcherDeploymentAuthority({
      watcherConfig,
      infrastructure,
      l1,
      dependencies,
    }),
    readSecret({
      source: watcherConfig.proverWallet.keySource,
      dependencies,
      environment,
      label: "watcher prover wallet",
    }),
  ]);
  if (
    createHash("sha256").update(binding.blueprintJson).digest("hex") !==
    blueprintHash
  ) {
    throw new Error("watcher blueprint differs from the verified deployment");
  }
  return {
    binding,
    signer: dependencies.resolveSigner({
      network: watcherConfig.targetNetwork,
      secret,
    }),
  };
};
