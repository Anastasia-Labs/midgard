import {
  type L1SlotConfig,
  l1SlotConfigMismatch,
  parseL1SlotConfig,
} from "@al-ft/midgard-core/l1-slot-config";
import { parseContractDeploymentInfo } from "@al-ft/midgard-fault-proofs/inspect-contracts";
import { type LucidEvolution } from "@lucid-evolution/lucid";

import type {
  WatcherConfig,
  WatcherWalletKeySource,
} from "../runtime/config.js";
import { type WatcherWorkflowInfrastructure } from "../storage/retained-da-runtime.js";
import {
  canonicalAbsolutePath,
  exactKeys,
  plainRecord,
  type WatcherFaultProofApplicationDependencies,
  type WatcherFaultProofInfrastructureAuthority,
  type WatcherFaultProofL1,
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

export type LoadedWatcherDeploymentFiles = Readonly<{
  manifestJson: string;
  manifest: unknown;
  blueprintJson: string;
  deploymentInfoJson: string;
  deploymentInfo: unknown;
}>;

const loadedDeploymentFilesCache = new WeakMap<
  WatcherFaultProofInfrastructureAuthority,
  Promise<LoadedWatcherDeploymentFiles>
>();

export const loadWatcherDeploymentFiles = (
  infrastructure: WatcherFaultProofInfrastructureAuthority,
  dependencies: WatcherFaultProofApplicationDependencies,
): Promise<LoadedWatcherDeploymentFiles> => {
  const cached = loadedDeploymentFilesCache.get(infrastructure);
  if (cached !== undefined) return cached;
  const loading = (async (): Promise<LoadedWatcherDeploymentFiles> => {
    const [manifestPath, blueprintPath, deploymentInfoPath] = await Promise.all(
      [
        requireCanonicalFile(infrastructure.manifestPath, dependencies),
        requireCanonicalFile(infrastructure.blueprintPath, dependencies),
        requireCanonicalFile(infrastructure.deploymentInfoPath, dependencies),
      ],
    );
    const [manifestJson, blueprintJson, deploymentInfoJson] = await Promise.all(
      [
        dependencies.readText(manifestPath),
        dependencies.readText(blueprintPath),
        dependencies.readText(deploymentInfoPath),
      ],
    );
    let manifest: unknown;
    let deploymentInfo: unknown;
    try {
      manifest = JSON.parse(manifestJson) as unknown;
      deploymentInfo = JSON.parse(deploymentInfoJson) as unknown;
    } catch {
      throw new Error("watcher manifest/deployment-info input is not JSON");
    }
    return Object.freeze({
      manifestJson,
      manifest,
      blueprintJson,
      deploymentInfoJson,
      deploymentInfo,
    });
  })();
  loadedDeploymentFilesCache.set(infrastructure, loading);
  loading.catch(() => {
    if (loadedDeploymentFilesCache.get(infrastructure) === loading) {
      loadedDeploymentFilesCache.delete(infrastructure);
    }
  });
  return loading;
};

export const bindWatcherDeploymentAuthority = async ({
  watcherConfig,
  infrastructure,
  l1,
  dependencies,
}: {
  readonly watcherConfig: WatcherConfig;
  readonly l1: WatcherFaultProofL1;
  readonly infrastructure: WatcherFaultProofInfrastructureAuthority;
  readonly dependencies: WatcherFaultProofApplicationDependencies;
}): Promise<WatcherDeploymentBinding> => {
  const localL1Source = watcherConfig.l1.source;
  const {
    manifest,
    blueprintJson,
    deploymentInfo: deploymentInfoValue,
  } = await loadWatcherDeploymentFiles(infrastructure, dependencies);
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
