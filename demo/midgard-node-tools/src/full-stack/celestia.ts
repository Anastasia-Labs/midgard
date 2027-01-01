import { createHash } from "node:crypto";
import { isAbsolute, join, relative, resolve } from "node:path";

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
import { paymentCredentialOf, walletFromSeed } from "@lucid-evolution/lucid";
import { validateMnemonic } from "bip39";
import { Agent, fetch as undiciFetch } from "undici";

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
const LOOPBACK_HOSTS = new Set(["127.0.0.1", "localhost", "[::1]", "::1"]);

// Isolated dispatcher using system CAs + per-URL SNI so `trustNodeTls` (which
// overrides Node's global undici dispatcher for the public node's private CA)
// never breaks HTTPS Celestia RPC calls.
const celestiaHttpAgent = new Agent();
const celestiaFetch: typeof globalThis.fetch = (input, init) =>
  undiciFetch(input as never, {
    ...(init as Record<string, unknown>),
    dispatcher: celestiaHttpAgent,
  }) as unknown as Promise<Response>;

export const inside = (path: string, directory: string) => {
  const offset = relative(directory, path);
  return offset === "" || (!offset.startsWith("..") && offset !== path);
};

/** Rewrites loopback URLs to `host.docker.internal` for bridged containers (`midgard-node`). */
const rewriteLoopbackForContainer = (rawUrl: string): string => {
  const parsed = new URL(rawUrl);
  if (!LOOPBACK_HOSTS.has(parsed.hostname)) return rawUrl;
  parsed.hostname = "host.docker.internal";
  return parsed.toString().replace(/\/$/u, "");
};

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

const CELESTIA_AUTHORITY_HEX_REGEX = /^[0-9a-f]{56}$/u;
const AUTHORITY_SEED_HASH_CACHE_LIMIT = 16;
const authoritySeedKeyHashes = new Map<string, string>();

const deriveAuthorityKeyHashFromSeed = (seed: string): string => {
  const key = createHash("sha256").update(seed).digest("hex");
  const cached = authoritySeedKeyHashes.get(key);
  if (cached !== undefined) return cached;
  if (!validateMnemonic(seed)) {
    throw new Error(
      `Invalid wallet mnemonic in MIDGARD_CELESTIA_AUTHORITY_SEED_PHRASE`,
    );
  }
  const derived = paymentCredentialOf(
    walletFromSeed(seed, { network: "Preprod" }).address,
  ).hash.toLowerCase();
  if (authoritySeedKeyHashes.size >= AUTHORITY_SEED_HASH_CACHE_LIMIT) {
    authoritySeedKeyHashes.clear();
  }
  authoritySeedKeyHashes.set(key, derived);
  return derived;
};

/** Resolves and validates the 28-byte Cardano PKH for `da_verifier.celestia.withdraw`. */
export function resolveCelestiaAuthorityKeyHash(
  env: Record<string, string>,
  envFileLabel: string,
): string {
  const rawHash = env.MIDGARD_CELESTIA_AUTHORITY_KEY_HASH?.trim() ?? "";
  const rawSeed = env.MIDGARD_CELESTIA_AUTHORITY_SEED_PHRASE?.trim() ?? "";
  let hash = "";
  if (rawHash.length > 0) {
    hash = rawHash.toLowerCase();
    if (!CELESTIA_AUTHORITY_HEX_REGEX.test(hash)) {
      throw new Error(
        `Invalid MIDGARD_CELESTIA_AUTHORITY_KEY_HASH in ${envFileLabel}: expected 28-byte (56-hex) Cardano payment key hash`,
      );
    }
  }
  if (rawSeed.length > 0) {
    const derived = deriveAuthorityKeyHashFromSeed(rawSeed);
    if (hash.length > 0 && hash !== derived) {
      throw new Error(
        `MIDGARD_CELESTIA_AUTHORITY_KEY_HASH (${hash}) does not match MIDGARD_CELESTIA_AUTHORITY_SEED_PHRASE (${derived})`,
      );
    }
    hash = derived;
  }
  if (hash.length === 0) {
    throw new Error(
      `Set MIDGARD_CELESTIA_AUTHORITY_KEY_HASH or MIDGARD_CELESTIA_AUTHORITY_SEED_PHRASE in ${envFileLabel} for celestia-v1`,
    );
  }
  return hash;
}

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
  resolveCelestiaAuthorityKeyHash(env, config.envFile);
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
  const buildContext = resolve(config.nodeRoot, "..");
  const ignoredLogs = join(config.nodeRoot, "logs");
  for (const key of [
    "CELESTIA_AUTH_TOKEN_FILE",
    "CELESTIA_READ_AUTH_TOKEN_FILE",
  ] as const) {
    const value = env[key]?.trim();
    if (!value) continue;
    if (!isAbsolute(value)) throw new Error(`${key} must be an absolute path`);
    if (inside(value, buildContext) && !inside(value, ignoredLogs))
      throw new Error(
        `${key} is inside the Docker build context ${buildContext}; use a path under ${ignoredLogs} or outside the checkout`,
      );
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
  // `"publish"` covers both write and read pool validation in a single pass.
  resolveCelestiaEnvConfig(env, { role: "publish" });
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
      "MIDGARD_CELESTIA_AUTHORITY_KEY_HASH",
      resolveCelestiaAuthorityKeyHash(env, "stack env"),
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
 * Rewrites host `*_FILE` paths to `/run/secrets/*` bind mounts, rewrites loopback RPC URLs
 * to `host.docker.internal` for bridged `midgard-node`, and isolates write tokens from `watcher`
 * whenever `CELESTIA_READ_URLS` is configured (matching `resolveCelestiaEnvConfig` 1:1).
 */
export function celestiaContainerOverlay(
  env: Record<string, string>,
  role: CelestiaEnvRole,
  /** Whether the container is on a bridge network, where the host's loopback is not its own. */
  bridged = role === "publish",
): CelestiaContainerOverlay {
  const reachable = (urls: string) =>
    bridged
      ? urls
          .split(",")
          .map((url) => url.trim())
          .filter(Boolean)
          .map(rewriteLoopbackForContainer)
          .join(",")
      : urls.trim();
  const outEnv: Record<string, string> = {};
  const volumes: CelestiaContainerOverlay["volumes"] = [];
  const labelFiles: string[] = [];
  const hasReadUrls = Boolean(env.CELESTIA_READ_URLS?.trim());

  const mountToken = (
    envKey: "CELESTIA_AUTH_TOKEN_FILE" | "CELESTIA_READ_AUTH_TOKEN_FILE",
    target: string,
  ) => {
    const hostPath = env[envKey]?.trim();
    if (!hostPath) return;
    outEnv[envKey] = target;
    volumes.push({ type: "bind", source: hostPath, target, read_only: true });
    if (!labelFiles.includes(hostPath)) labelFiles.push(hostPath);
  };

  if (role === "publish") {
    const writeUrl = env.CELESTIA_RPC_URL?.trim();
    if (writeUrl) {
      const containerWriteUrl = rewriteLoopbackForContainer(writeUrl);
      if (containerWriteUrl !== writeUrl)
        outEnv.CELESTIA_RPC_URL = containerWriteUrl;
    }
    if (hasReadUrls) {
      const rawReadUrls = env.CELESTIA_READ_URLS!.trim();
      const rewritten = reachable(rawReadUrls);
      if (rewritten !== rawReadUrls) outEnv.CELESTIA_READ_URLS = rewritten;
    }
    mountToken("CELESTIA_AUTH_TOKEN_FILE", CONTAINER_CELESTIA_AUTH_TOKEN);
    if (hasReadUrls)
      mountToken(
        "CELESTIA_READ_AUTH_TOKEN_FILE",
        CONTAINER_CELESTIA_READ_AUTH_TOKEN,
      );
    return { env: outEnv, volumes, labelFiles };
  }

  // The watcher (`network_mode: host`) and the public read node (bridged): matches `resolveCelestiaEnvConfig(..., { role: "read" })`.
  if (hasReadUrls) {
    outEnv.CELESTIA_READ_URLS = reachable(env.CELESTIA_READ_URLS!);
    if (env.CELESTIA_READ_AUTH_TOKEN?.trim())
      outEnv.CELESTIA_READ_AUTH_TOKEN = env.CELESTIA_READ_AUTH_TOKEN.trim();
    mountToken(
      "CELESTIA_READ_AUTH_TOKEN_FILE",
      CONTAINER_CELESTIA_READ_AUTH_TOKEN,
    );
  } else {
    if (env.CELESTIA_RPC_URL?.trim())
      outEnv.CELESTIA_RPC_URL = reachable(env.CELESTIA_RPC_URL);
    if (env.CELESTIA_AUTH_TOKEN?.trim())
      outEnv.CELESTIA_AUTH_TOKEN = env.CELESTIA_AUTH_TOKEN.trim();
    mountToken("CELESTIA_AUTH_TOKEN_FILE", CONTAINER_CELESTIA_AUTH_TOKEN);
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
    authorityKeyHash: finalized.da.authorityKeyHash,
    namespace: Buffer.from(finalized.da.namespaceHex, "hex"),
    maxEnvelopeBytes: finalized.da.maxBlobBytes,
    env: processes.env,
    role,
    fetchImpl: celestiaFetch,
  });
}

/** Pre-startup online check for `celestia-v1` / Mocha RPC write + read endpoints. */
export async function preflightCelestiaStack(
  processes: StackProcesses,
): Promise<void> {
  const backend = await createCelestiaStackBackend(processes, "publish");
  const report = await backend.preflight();
  if (!report.ok)
    throw new Error(
      `Celestia RPC preflight failed before starting services: ${report.detail}`,
    );
}
