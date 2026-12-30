import { readFileSync } from "node:fs";
import { isAbsolute, join, resolve } from "node:path";

import {
  parseUserNamespaceV0Hex,
  validateUserNamespace,
} from "@al-ft/midgard-da";

import {
  ensureLocalCelestia,
  localCelestiaStatus,
  stopLocalCelestia,
} from "./celestia.js";
import { resolveCelestiaBinary, TOKEN_FILE } from "./celestia-local-node.js";
import { ensureCommitteeDatabases, ensureDaManifests } from "./da.js";
import type { DeployContext } from "./deploy.js";
import { readJsonIfPresent, writeDurableJson } from "./durable.js";
import {
  type CommitteeSize,
  committeeSize,
  committeeThreshold,
  type Identities,
  requireCompleteIdentities,
  WALLET_ROLES,
  type WalletRole,
  walletRoles,
} from "./identities.js";
import type { Journal } from "./journal.js";
import { type Layout, servicePorts } from "./layout.js";
import type { HubOracleOneShot } from "./node-env.js";
import { backBondPoolOnce, bondStatus, devnetBondPool } from "./stack.js";
import { ensureWatcherRelease } from "./watcher.js";
import type { WatcherModule } from "./watcher-release.js";

export type DevnetDaBackend =
  | { readonly scheme: "committee-v1" }
  | {
      readonly scheme: "celestia-v1";
      readonly celestiaMode: "mock" | "local-node";
      /** Canonical 58-hex Celestia v0 namespace. */
      readonly namespace: string;
      readonly binDir?: string;
    };

/** Parsed `--da-backend` / `--celestia-*` CLI intent before run defaults are applied. */
export type UpDaBackendRequest =
  | { readonly scheme: "committee-v1" }
  | {
      readonly scheme: "celestia-v1";
      readonly celestiaMode?: "mock" | "local-node";
      readonly namespace?: string;
      readonly binDir?: string;
    };

const COMMITTEE_DA_BACKEND: DevnetDaBackend = { scheme: "committee-v1" };
const DEFAULT_CELESTIA_NAMESPACE_HEX = parseUserNamespaceV0Hex("midgard");

const COMMITTEE_ONLY_WALLET_ROLES: ReadonlySet<WalletRole> = new Set([
  "daCosigner",
  "daAvailability0",
  "daAvailability1",
  "watcherAvailability",
]);

/** Pure in-memory accessor: defaults to `committee-v1` when omitted; performs no disk I/O. */
export const daBackendOf = (context: {
  readonly daBackend?: DevnetDaBackend;
}): DevnetDaBackend => context.daBackend ?? COMMITTEE_DA_BACKEND;

/** Wallet roles actually used by a run for funding and endurance balance checks. */
export const activeWalletRoles = (
  scheme: DevnetDaBackend["scheme"],
  size: CommitteeSize = 2,
): readonly WalletRole[] =>
  scheme === "celestia-v1"
    ? WALLET_ROLES.filter((role) => !COMMITTEE_ONLY_WALLET_ROLES.has(role))
    : walletRoles(size);

/** Normalizes a 58-hex Celestia v0 namespace or 1..10-byte UTF-8 id to canonical 58-hex. */
export const normalizeCelestiaNamespace = (raw: string): string => {
  try {
    return parseUserNamespaceV0Hex(raw);
  } catch (cause) {
    const detail = cause instanceof Error ? cause.message : String(cause);
    throw new Error(
      `Invalid --celestia-namespace (${JSON.stringify(raw)}): ${detail}`,
      { cause },
    );
  }
};

/** Parses optional DA backend flags from `devnet-stack up`; returns undefined when none were passed. */
export const parseUpDaBackendOptions = (raw: {
  readonly daBackend?: string;
  readonly celestiaMode?: string;
  readonly celestiaNamespace?: string;
  readonly celestiaBinDir?: string;
}): UpDaBackendRequest | undefined => {
  const hasCelestiaFlag =
    raw.celestiaMode !== undefined ||
    raw.celestiaNamespace !== undefined ||
    raw.celestiaBinDir !== undefined;
  if (raw.daBackend === undefined && !hasCelestiaFlag) return undefined;

  const backend = raw.daBackend?.trim();
  if (backend === "committee" || backend === "committee-v1") {
    if (hasCelestiaFlag) {
      throw new Error(
        "--celestia-* options are only valid with --da-backend celestia",
      );
    }
    return COMMITTEE_DA_BACKEND;
  }
  if (backend !== "celestia" && backend !== "celestia-v1") {
    if (backend === undefined) {
      throw new Error("--celestia-* options require --da-backend celestia");
    }
    throw new Error(
      `--da-backend must be "committee" or "celestia", got ${JSON.stringify(raw.daBackend)}`,
    );
  }

  let celestiaMode: "mock" | "local-node" | undefined;
  if (raw.celestiaMode !== undefined) {
    const mode = raw.celestiaMode.trim();
    if (mode !== "mock" && mode !== "local-node") {
      throw new Error(
        `--celestia-mode must be "mock" or "local-node", got ${JSON.stringify(raw.celestiaMode)}`,
      );
    }
    celestiaMode = mode;
  }
  if (celestiaMode === "mock" && raw.celestiaBinDir !== undefined) {
    throw new Error(
      "--celestia-bin-dir is only valid with --celestia-mode local-node",
    );
  }
  let binDir: string | undefined;
  if (raw.celestiaBinDir !== undefined) {
    const trimmed = raw.celestiaBinDir.trim();
    if (!trimmed) {
      throw new Error("--celestia-bin-dir must be a non-empty directory path");
    }
    binDir = resolve(trimmed);
  }
  const namespace =
    raw.celestiaNamespace === undefined
      ? undefined
      : normalizeCelestiaNamespace(raw.celestiaNamespace);
  return {
    scheme: "celestia-v1",
    ...(celestiaMode === undefined ? {} : { celestiaMode }),
    ...(namespace === undefined ? {} : { namespace }),
    ...(binDir === undefined ? {} : { binDir }),
  };
};

const parsePersistedDaBackend = (path: string): DevnetDaBackend | undefined => {
  let raw: string;
  try {
    raw = readFileSync(path, "utf8");
  } catch (error) {
    if ((error as NodeJS.ErrnoException).code === "ENOENT") return undefined;
    throw error;
  }
  let parsed: unknown;
  try {
    parsed = JSON.parse(raw);
  } catch (cause) {
    throw new Error(`Corrupted DA backend config in ${path}`, { cause });
  }
  if (parsed === null || typeof parsed !== "object" || Array.isArray(parsed)) {
    throw new Error(`Invalid DA backend config in ${path}`);
  }
  const rec = parsed as Record<string, unknown>;
  if (rec.scheme === "committee-v1") return COMMITTEE_DA_BACKEND;
  if (
    rec.scheme === "celestia-v1" &&
    (rec.celestiaMode === "mock" || rec.celestiaMode === "local-node") &&
    typeof rec.namespace === "string" &&
    /^[0-9a-f]{58}$/u.test(rec.namespace) &&
    (rec.binDir === undefined ||
      (rec.celestiaMode === "local-node" &&
        typeof rec.binDir === "string" &&
        isAbsolute(rec.binDir)))
  ) {
    try {
      validateUserNamespace(Buffer.from(rec.namespace, "hex"));
    } catch (cause) {
      throw new Error(`Invalid DA backend config in ${path}`, { cause });
    }
    return {
      scheme: "celestia-v1",
      celestiaMode: rec.celestiaMode,
      namespace: rec.namespace,
      ...(rec.binDir === undefined ? {} : { binDir: rec.binDir }),
    };
  }
  throw new Error(`Invalid DA backend config in ${path}`);
};

/** Reads the run's persisted DA backend choice; pre-existing runs without one default to `committee-v1`. */
export const readDevnetDaBackend = (
  layout: Pick<Layout, "daBackendConfig">,
): DevnetDaBackend =>
  parsePersistedDaBackend(layout.daBackendConfig) ?? COMMITTEE_DA_BACKEND;

const resolveUpDaBackend = (
  layout: Pick<Layout, "daBackendConfig" | "contractManifest">,
  requested?: UpDaBackendRequest,
): { readonly backend: DevnetDaBackend; readonly persist: boolean } => {
  const existing = parsePersistedDaBackend(layout.daBackendConfig);
  if (existing !== undefined) {
    if (requested === undefined) return { backend: existing, persist: false };
    if (requested.scheme !== existing.scheme) {
      throw new Error(
        `this run's DA backend is fixed to ${JSON.stringify(existing)}, not ${JSON.stringify(requested)}; use a new --run-dir to switch DA backends`,
      );
    }
    if (
      existing.scheme === "celestia-v1" &&
      requested.scheme === "celestia-v1"
    ) {
      if (
        (requested.celestiaMode !== undefined &&
          requested.celestiaMode !== existing.celestiaMode) ||
        (requested.namespace !== undefined &&
          requested.namespace !== existing.namespace)
      ) {
        throw new Error(
          `this run's DA backend is fixed to ${JSON.stringify(existing)}, not ${JSON.stringify(requested)}; use a new --run-dir to switch DA backends`,
        );
      }
      if (existing.celestiaMode === "mock" && requested.binDir !== undefined) {
        throw new Error(
          "--celestia-bin-dir is only valid with --celestia-mode local-node",
        );
      }
      return {
        backend:
          requested.binDir === undefined
            ? existing
            : { ...existing, binDir: requested.binDir },
        persist: false,
      };
    }
    return { backend: existing, persist: false };
  }
  const manifest = readJsonIfPresent<{ da?: { scheme?: string } }>(
    layout.contractManifest,
  );
  if (manifest !== undefined) {
    if (manifest.da?.scheme === "celestia-v1") {
      throw new Error(
        `${layout.contractManifest} is a celestia-v1 deployment but ${layout.daBackendConfig} is missing; restore da-backend.json or use a new --run-dir`,
      );
    }
    if (requested !== undefined && requested.scheme !== "committee-v1") {
      throw new Error(
        `this run already has a committee-v1 deployment manifest; use a new --run-dir to switch to ${requested.scheme}`,
      );
    }
    return { backend: COMMITTEE_DA_BACKEND, persist: false };
  }
  if (requested === undefined || requested.scheme === "committee-v1") {
    return { backend: COMMITTEE_DA_BACKEND, persist: true };
  }
  const celestiaMode = requested.celestiaMode ?? "mock";
  if (celestiaMode === "mock" && requested.binDir !== undefined) {
    throw new Error(
      "--celestia-bin-dir is only valid with --celestia-mode local-node",
    );
  }
  return {
    backend: {
      scheme: "celestia-v1",
      celestiaMode,
      namespace: requested.namespace ?? DEFAULT_CELESTIA_NAMESPACE_HEX,
      ...(requested.binDir === undefined ? {} : { binDir: requested.binDir }),
    },
    persist: true,
  };
};

/** Read-only pre-build/pre-chain validation: checks drift and `local-node` binaries. */
export const preflightUpDaBackend = (
  layout: Pick<Layout, "daBackendConfig" | "contractManifest" | "identities">,
  requested?: UpDaBackendRequest,
  size?: CommitteeSize,
): DevnetDaBackend => {
  const { backend } = resolveUpDaBackend(layout, requested);
  const identities = readJsonIfPresent<Identities>(layout.identities);
  if (identities !== undefined) requireCompleteIdentities(identities, size);
  preflightCelestiaBackend(backend);
  return backend;
};

/**
 * Loads (or persists once on a fresh run) the run's DA backend choice, refusing
 * any conflicting scheme, mode, or namespace on resume.
 */
export const loadDevnetDaBackend = (
  layout: Pick<Layout, "daBackendConfig" | "contractManifest">,
  requested?: UpDaBackendRequest,
): DevnetDaBackend => {
  const { backend, persist } = resolveUpDaBackend(layout, requested);
  if (persist) writeDurableJson(layout.daBackendConfig, backend, 0o600);
  return backend;
};

/** Deterministic Celestia RPC env vars shared by sequencer and watcher services. */
export const celestiaServiceEnv = (
  layout: Pick<Layout, "celestiaHome">,
  bridgePort: number,
): Record<string, string> => ({
  CELESTIA_RPC_URL: `http://127.0.0.1:${bridgePort}`,
  CELESTIA_AUTH_TOKEN_FILE: join(layout.celestiaHome, TOKEN_FILE),
});

/** Fails fast before L1 or chain generation if `local-node` binaries are missing. */
export const preflightCelestiaBackend = (backend: DevnetDaBackend): void => {
  if (backend.scheme !== "celestia-v1" || backend.celestiaMode !== "local-node")
    return;
  resolveCelestiaBinary("celestia-appd", backend.binDir);
  resolveCelestiaBinary("celestia", backend.binDir);
};

/** Prepares DA state, watcher release, and backend-specific prerequisites during `up`. */
export const prepareDaAndWatcherForUp = async (
  context: DeployContext,
  oneShot: HubOracleOneShot,
  journal: Journal,
  codeStamp: string | undefined,
  watcher: WatcherModule,
): Promise<void> => {
  const { layout, run } = context;
  const daBackend = daBackendOf(context);
  if (daBackend.scheme === "committee-v1") {
    await ensureCommitteeDatabases(context);
    await ensureDaManifests(context, oneShot);
  }
  await ensureWatcherRelease(context, oneShot, watcher);
  console.log(`watcher: release ready under ${layout.watcher}`);
  if (daBackend.scheme === "celestia-v1") {
    const {
      celestiaBridge: bridge,
      celestiaRpc: rpc,
      celestiaGrpc: grpc,
    } = servicePorts(run);
    const state = await ensureLocalCelestia(
      daBackend.celestiaMode === "mock"
        ? {
            home: layout.celestiaHome,
            mode: "mock",
            ports: { bridge },
            ...(codeStamp === undefined ? {} : { codeStamp }),
          }
        : {
            home: layout.celestiaHome,
            mode: "local-node",
            ports: { bridge, rpc, grpc },
            binDir: daBackend.binDir,
          },
    );
    console.log(`celestia: ready (${state.mode} at ${state.url})`);
    return;
  }
  const bond = await backBondPoolOnce(
    devnetBondPool(context, oneShot),
    journal,
  );
  console.log(
    bond.belowBond
      ? `da-bond: the pool backs only ${bond.backing} of ${bond.requiredBacking} lovelace; Apply waits until a DA operator tops it up (da-bond top-up)`
      : `da-bond: backed ${bond.backing} of ${bond.requiredBacking} lovelace`,
  );
};

/** DA status fields for `devnet-stack status` (`celestia` or `committee` and `daBond`). */
export const daStatusFields = async (
  context: DeployContext,
  oneShot: HubOracleOneShot,
) =>
  daBackendOf(context).scheme === "celestia-v1"
    ? {
        celestia: await localCelestiaStatus(context.layout.celestiaHome).catch(
          (error: unknown) => String(error),
        ),
      }
    : {
        committee: {
          size: committeeSize(context.identities),
          threshold: committeeThreshold(context.identities),
        },
        daBond: await bondStatus(context, oneShot).catch((error: unknown) =>
          String(error),
        ),
      };

/** Stops owned local Celestia processes for a `celestia-v1` run (no-op for `committee-v1`). */
export const stopStackCelestia = async (
  layout: Pick<Layout, "daBackendConfig" | "celestiaHome">,
): Promise<void> => {
  if (readDevnetDaBackend(layout).scheme !== "celestia-v1") return;
  const stopped = await stopLocalCelestia(layout.celestiaHome);
  console.log(stopped ? "celestia: stopped" : "celestia: not running");
};

/** Stops mock Celestia before a workspace rebuild so it restarts on freshly built dist. */
export const stopMockCelestiaBeforeRebuild = async (
  layout: Pick<Layout, "daBackendConfig" | "celestiaHome">,
): Promise<void> => {
  const backend = readDevnetDaBackend(layout);
  if (backend.scheme === "celestia-v1" && backend.celestiaMode === "mock") {
    await stopLocalCelestia(layout.celestiaHome);
  }
};
