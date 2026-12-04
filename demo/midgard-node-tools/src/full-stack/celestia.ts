import { isAbsolute } from "node:path";

import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";
import {
  type DeploymentManifest,
  deploymentManifestHubOraclePolicyId,
  verifyFinalizedDeploymentManifest,
} from "@al-ft/midgard-core/deployment-manifest-identity";
import {
  type CelestiaDaBackend,
  type CelestiaEnvRole,
  createCelestiaDaBackendFromEnv,
  parseUserNamespaceV0Hex,
  resolveCelestiaEnvConfig,
} from "@al-ft/midgard-da";

import type {
  CelestiaStackConfig,
  CommitteeStackConfig,
  StackConfig,
} from "./config.js";
import { stackPaths } from "./deployment.js";
import { readJsonIfPresent } from "./journal.js";
import type { StackProcesses } from "./process.js";

/** Container mount targets for host `0600` Celestia auth token files. */
const CONTAINER_CELESTIA_AUTH_TOKEN = "/run/secrets/celestia_auth_token";
const CONTAINER_CELESTIA_READ_AUTH_TOKEN =
  "/run/secrets/celestia_read_auth_token";

export const isCelestiaStack = (
  config: StackConfig,
): config is CelestiaStackConfig => config.da.scheme === "celestia-v1";

/** Narrows a committee-v1 stack config at committee-only entrypoints. */
export const requireCommitteeDa = (
  config: StackConfig,
): CommitteeStackConfig["da"] => {
  if (isCelestiaStack(config))
    throw new Error("Committee DA configuration is absent under celestia-v1");
  return config.da;
};

/**
 * Offline validation of a `celestia-v1` / Mocha stack environment (`--check` and `e2e-stack`).
 * Validates deployment authoring settings and Celestia RPC/token settings without network calls.
 */
export function checkCelestiaStackEnvironment(
  config: StackConfig,
  env: Record<string, string>,
): void {
  if (env.MIDGARD_DA_SCHEME?.trim() !== "celestia-v1")
    throw new Error(
      `Set MIDGARD_DA_SCHEME=celestia-v1 in ${config.envFile} to match da.scheme`,
    );
  const rawNamespace = env.MIDGARD_CELESTIA_NAMESPACE?.trim() ?? "";
  if (!rawNamespace)
    throw new Error(
      `Set MIDGARD_CELESTIA_NAMESPACE in ${config.envFile} for celestia-v1`,
    );
  try {
    parseUserNamespaceV0Hex(rawNamespace);
  } catch (cause) {
    const detail = cause instanceof Error ? cause.message : String(cause);
    throw new Error(
      `Invalid MIDGARD_CELESTIA_NAMESPACE in ${config.envFile}: ${detail}`,
      { cause },
    );
  }
  if (!/^[1-9][0-9]*$/u.test(env.MIDGARD_DISPUTE_BOND_LOVELACE?.trim() ?? ""))
    throw new Error(
      `Set positive integer MIDGARD_DISPUTE_BOND_LOVELACE in ${config.envFile} for celestia-v1`,
    );
  const rawMaxBlob = env.MIDGARD_CELESTIA_MAX_BLOB_BYTES?.trim();
  if (rawMaxBlob !== undefined && rawMaxBlob.length > 0) {
    const parsed = Number(rawMaxBlob);
    if (
      !Number.isSafeInteger(parsed) ||
      parsed <= 0 ||
      parsed > DA_TRANSPORT_LIMITS.maxPayloadBytes
    )
      throw new Error(
        `MIDGARD_CELESTIA_MAX_BLOB_BYTES must be a positive integer <= ${DA_TRANSPORT_LIMITS.maxPayloadBytes}`,
      );
  }
  for (const key of [
    "CELESTIA_AUTH_TOKEN_FILE",
    "CELESTIA_READ_AUTH_TOKEN_FILE",
  ] as const) {
    const value = env[key]?.trim();
    if (value && !isAbsolute(value))
      throw new Error(`${key} must be an absolute path`);
  }
  if (config.public !== undefined) {
    for (const key of [
      "CELESTIA_AUTH_TOKEN",
      "CELESTIA_READ_AUTH_TOKEN",
    ] as const)
      if (env[key]?.trim())
        throw new Error(
          `Keep Celestia auth tokens in 0600 files (${key}_FILE), not inline ${key} in ${config.envFile} for a public stack`,
        );
  }
  // Validates URL schemes, token-file 0600 mode, mutual exclusivity, timeout & gas price.
  resolveCelestiaEnvConfig(env, { role: "publish" });
  resolveCelestiaEnvConfig(env, { role: "read" });
}

/** Deployment-identifying Celestia settings bound into `stackIntentDigest`. */
export function celestiaIntentFields(
  env: Record<string, string>,
): readonly (readonly [string, string])[] {
  return [
    ["MIDGARD_DA_SCHEME", env.MIDGARD_DA_SCHEME?.trim() ?? ""],
    [
      "MIDGARD_CELESTIA_NAMESPACE",
      parseUserNamespaceV0Hex(env.MIDGARD_CELESTIA_NAMESPACE ?? ""),
    ],
    [
      "MIDGARD_CELESTIA_MAX_BLOB_BYTES",
      env.MIDGARD_CELESTIA_MAX_BLOB_BYTES?.trim() ?? "",
    ],
    [
      "MIDGARD_DISPUTE_BOND_LOVELACE",
      env.MIDGARD_DISPUTE_BOND_LOVELACE?.trim() ?? "",
    ],
  ];
}

/** Host token files hashed into `runtimeInputDigest` so token rotation recreates containers. */
export function celestiaRuntimeInputFiles(
  env: Record<string, string>,
): string[] {
  return [
    env.CELESTIA_AUTH_TOKEN_FILE?.trim(),
    env.CELESTIA_READ_AUTH_TOKEN_FILE?.trim(),
  ].filter((value): value is string => Boolean(value));
}

export type CelestiaContainerOverlay = {
  readonly env: Record<string, string>;
  readonly volumes: {
    readonly type: "bind";
    readonly source: string;
    readonly target: string;
    readonly read_only: true;
  }[];
  readonly labelFiles: readonly string[];
};

/**
 * Container env overrides + bind mounts for `midgard-node` (`publish`) or `watcher` (`read`).
 * Rewrites host `*_FILE` paths to container `/run/secrets/*` bind mounts and enforces
 * write-token isolation on `watcher` when `CELESTIA_READ_URLS` is configured.
 */
export function celestiaContainerOverlay(
  env: Record<string, string>,
  role: CelestiaEnvRole,
): CelestiaContainerOverlay {
  const outEnv: Record<string, string> = {};
  const volumes: CelestiaContainerOverlay["volumes"] = [];
  const labelFiles: string[] = [];

  const mountToken = (
    envKey: "CELESTIA_AUTH_TOKEN_FILE" | "CELESTIA_READ_AUTH_TOKEN_FILE",
    target: string,
  ) => {
    const hostPath = env[envKey]?.trim();
    if (!hostPath) return;
    outEnv[envKey] = target;
    volumes.push({ type: "bind", source: hostPath, target, read_only: true });
    labelFiles.push(hostPath);
  };

  if (role === "publish") {
    mountToken("CELESTIA_AUTH_TOKEN_FILE", CONTAINER_CELESTIA_AUTH_TOKEN);
    mountToken(
      "CELESTIA_READ_AUTH_TOKEN_FILE",
      CONTAINER_CELESTIA_READ_AUTH_TOKEN,
    );
    return { env: outEnv, volumes, labelFiles };
  }

  // Watcher (`read` role): forward only the env vars its Celestia reader needs.
  const hasReadUrls = Boolean(env.CELESTIA_READ_URLS?.trim());
  if (hasReadUrls) {
    outEnv.CELESTIA_READ_URLS = env.CELESTIA_READ_URLS!.trim();
    if (env.CELESTIA_READ_AUTH_TOKEN?.trim())
      outEnv.CELESTIA_READ_AUTH_TOKEN = env.CELESTIA_READ_AUTH_TOKEN.trim();
    mountToken(
      "CELESTIA_READ_AUTH_TOKEN_FILE",
      CONTAINER_CELESTIA_READ_AUTH_TOKEN,
    );
  } else {
    if (env.CELESTIA_RPC_URL?.trim())
      outEnv.CELESTIA_RPC_URL = env.CELESTIA_RPC_URL.trim();
    if (env.CELESTIA_READ_AUTH_TOKEN?.trim()) {
      outEnv.CELESTIA_READ_AUTH_TOKEN = env.CELESTIA_READ_AUTH_TOKEN.trim();
    } else if (env.CELESTIA_READ_AUTH_TOKEN_FILE?.trim()) {
      mountToken(
        "CELESTIA_READ_AUTH_TOKEN_FILE",
        CONTAINER_CELESTIA_READ_AUTH_TOKEN,
      );
    } else if (env.CELESTIA_AUTH_TOKEN?.trim()) {
      outEnv.CELESTIA_AUTH_TOKEN = env.CELESTIA_AUTH_TOKEN.trim();
    } else {
      mountToken("CELESTIA_AUTH_TOKEN_FILE", CONTAINER_CELESTIA_AUTH_TOKEN);
    }
  }
  if (env.CELESTIA_RPC_TIMEOUT_MS?.trim())
    outEnv.CELESTIA_RPC_TIMEOUT_MS = env.CELESTIA_RPC_TIMEOUT_MS.trim();
  return { env: outEnv, volumes, labelFiles };
}

/** Builds a Celestia backend (`publish` or `read`) bound to the stack's finalized manifest + env. */
export async function createCelestiaStackBackend(
  processes: StackProcesses,
  role: CelestiaEnvRole,
  manifest?: DeploymentManifest,
): Promise<CelestiaDaBackend> {
  const finalized =
    manifest ??
    verifyFinalizedDeploymentManifest(
      await readJsonIfPresent(stackPaths(processes).manifest),
    );
  if (finalized.da.scheme !== "celestia-v1")
    throw new Error(
      `Finalized manifest uses DA scheme "${finalized.da.scheme}", not "celestia-v1"`,
    );
  const verifierScriptHash = finalized.contracts.daVerifierWithdraw?.scriptHash;
  if (!verifierScriptHash)
    throw new Error(
      "Finalized celestia-v1 manifest is missing contracts.daVerifierWithdraw.scriptHash",
    );
  return createCelestiaDaBackendFromEnv({
    deploymentIdentity: deploymentManifestHubOraclePolicyId(finalized),
    verifierScriptHash,
    namespace: Buffer.from(finalized.da.namespaceHex, "hex"),
    maxEnvelopeBytes: finalized.da.maxBlobBytes,
    env: processes.env,
    role,
  });
}

/** Runs `preflight()` over the stack's Celestia publish + read RPC endpoints. */
export async function probeCelestiaStack(
  processes: StackProcesses,
  manifest?: DeploymentManifest,
): Promise<{ readonly ok: boolean; readonly detail: string }> {
  const backend = await createCelestiaStackBackend(
    processes,
    "publish",
    manifest,
  );
  const report = await backend.preflight();
  return { ok: report.ok, detail: report.detail };
}

/** Pre-startup online check for `celestia-v1` / Mocha RPC write + read endpoints. */
export async function preflightCelestiaStack(
  processes: StackProcesses,
): Promise<void> {
  const report = await probeCelestiaStack(processes);
  if (!report.ok)
    throw new Error(
      `Celestia RPC preflight failed before starting services: ${report.detail}`,
    );
}
