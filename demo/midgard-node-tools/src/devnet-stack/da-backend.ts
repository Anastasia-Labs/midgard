import { readFileSync } from "node:fs";
import { join, resolve } from "node:path";

import { userNamespaceV0, validateUserNamespace } from "@al-ft/midgard-da";

import {
  ensureLocalCelestia,
  localCelestiaStatus,
  stopLocalCelestia,
} from "./celestia.js";
import { resolveCelestiaBinary } from "./celestia-local-node.js";
import { ensureCommitteeDatabases, ensureDaManifests } from "./da.js";
import type { DeployContext } from "./deploy.js";
import { readJsonIfPresent, writeDurableJson } from "./durable.js";
import type { Journal } from "./journal.js";
import { type Layout, type RunEnv, servicePorts } from "./layout.js";
import type { HubOracleOneShot } from "./node-env.js";
import { backBondPoolOnce, bondStatus, devnetBondPool } from "./stack.js";
import { ensureWatcherRelease } from "./watcher.js";

export type DevnetDaBackend =
  | { readonly scheme: "committee-v1" }
  | {
      readonly scheme: "celestia-v1";
      readonly celestiaMode: "mock" | "local-node";
      /** Canonical 58-hex Celestia v0 namespace. */
      readonly namespace: string;
      readonly binDir?: string;
    };

const DEFAULT_CELESTIA_NAMESPACE = "midgard";
export const DEFAULT_DEVNET_DISPUTE_BOND_LOVELACE = "10000000000";

/** Normalizes a 58-hex Celestia v0 namespace or 1..10-byte UTF-8 id to canonical 58-hex. */
export const normalizeCelestiaNamespace = (raw: string): string => {
  const trimmed = raw.trim();
  if (/^[0-9a-fA-F]{58}$/u.test(trimmed)) {
    const bytes = Buffer.from(trimmed, "hex");
    validateUserNamespace(bytes);
    return bytes.toString("hex");
  }
  const utf8Bytes = Buffer.from(trimmed, "utf8");
  if (utf8Bytes.length >= 1 && utf8Bytes.length <= 10) {
    return userNamespaceV0(utf8Bytes).toString("hex");
  }
  throw new Error(
    `--celestia-namespace must be a 58-hex Celestia v0 namespace or 1..10-byte UTF-8 id, got ${JSON.stringify(raw)}`,
  );
};

const normalizeBinDir = (raw: string | undefined): string | undefined => {
  if (raw === undefined) return undefined;
  const trimmed = raw.trim();
  if (!trimmed) {
    throw new Error("--celestia-bin-dir must be a non-empty directory path");
  }
  return resolve(trimmed);
};

/** Parses optional DA backend flags from `devnet-stack up`; returns undefined when none were passed. */
export const parseUpDaBackendOptions = (raw: {
  readonly daBackend?: string;
  readonly celestiaMode?: string;
  readonly celestiaNamespace?: string;
  readonly celestiaBinDir?: string;
}): DevnetDaBackend | undefined => {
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
    return { scheme: "committee-v1" };
  }
  if (backend !== "celestia" && backend !== "celestia-v1") {
    if (backend === undefined) {
      throw new Error("--celestia-* options require --da-backend celestia");
    }
    throw new Error(
      `--da-backend must be "committee" or "celestia", got ${JSON.stringify(raw.daBackend)}`,
    );
  }

  const mode = raw.celestiaMode?.trim() ?? "mock";
  if (mode !== "mock" && mode !== "local-node") {
    throw new Error(
      `--celestia-mode must be "mock" or "local-node", got ${JSON.stringify(raw.celestiaMode)}`,
    );
  }
  if (mode === "mock" && raw.celestiaBinDir !== undefined) {
    throw new Error(
      "--celestia-bin-dir is only valid with --celestia-mode local-node",
    );
  }
  const binDir = normalizeBinDir(raw.celestiaBinDir);
  return {
    scheme: "celestia-v1",
    celestiaMode: mode,
    namespace: normalizeCelestiaNamespace(
      raw.celestiaNamespace ?? DEFAULT_CELESTIA_NAMESPACE,
    ),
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
  if (rec.scheme === "committee-v1") return { scheme: "committee-v1" };
  if (
    rec.scheme === "celestia-v1" &&
    (rec.celestiaMode === "mock" || rec.celestiaMode === "local-node") &&
    typeof rec.namespace === "string" &&
    (rec.binDir === undefined || typeof rec.binDir === "string")
  ) {
    const namespace = normalizeCelestiaNamespace(rec.namespace);
    const binDir =
      rec.binDir === undefined ? undefined : normalizeBinDir(rec.binDir);
    if (rec.celestiaMode === "mock" && binDir !== undefined) {
      throw new Error(`Invalid DA backend config in ${path}`);
    }
    return {
      scheme: "celestia-v1",
      celestiaMode: rec.celestiaMode,
      namespace,
      ...(binDir === undefined ? {} : { binDir }),
    };
  }
  throw new Error(`Invalid DA backend config in ${path}`);
};

const normalizeRequestedBackend = (
  requested: DevnetDaBackend,
): DevnetDaBackend =>
  requested.scheme === "committee-v1"
    ? requested
    : {
        scheme: "celestia-v1",
        celestiaMode: requested.celestiaMode,
        namespace: normalizeCelestiaNamespace(requested.namespace),
        ...(requested.binDir === undefined
          ? {}
          : { binDir: normalizeBinDir(requested.binDir)! }),
      };

/** Compares run-identity fields only (`binDir` is a host lookup path, not run identity). */
const sameDaIdentity = (a: DevnetDaBackend, b: DevnetDaBackend): boolean =>
  a.scheme === b.scheme &&
  (a.scheme === "committee-v1" ||
    (b.scheme === "celestia-v1" &&
      a.celestiaMode === b.celestiaMode &&
      a.namespace === b.namespace));

/** Reads the run's persisted DA backend choice; pre-existing runs without one default to `committee-v1`. */
export const readDevnetDaBackend = (
  layout: Pick<Layout, "daBackendConfig">,
): DevnetDaBackend =>
  parsePersistedDaBackend(layout.daBackendConfig) ?? { scheme: "committee-v1" };

export const resolveDevnetDaBackend = (context: {
  readonly layout: Pick<Layout, "daBackendConfig">;
  readonly daBackend?: DevnetDaBackend;
}): DevnetDaBackend => context.daBackend ?? readDevnetDaBackend(context.layout);

export const isCelestiaBackend = (context: {
  readonly layout: Pick<Layout, "daBackendConfig">;
  readonly daBackend?: DevnetDaBackend;
}): boolean => resolveDevnetDaBackend(context).scheme === "celestia-v1";

/**
 * Loads (or persists once on a fresh run) the run's DA backend choice, refusing
 * any conflicting scheme, mode, or namespace on resume.
 */
export const loadDevnetDaBackend = (
  layout: Pick<Layout, "daBackendConfig" | "contractManifest">,
  requested?: DevnetDaBackend,
): DevnetDaBackend => {
  const normalized =
    requested === undefined ? undefined : normalizeRequestedBackend(requested);
  const existing = parsePersistedDaBackend(layout.daBackendConfig);
  if (existing !== undefined) {
    if (normalized !== undefined && !sameDaIdentity(existing, normalized)) {
      throw new Error(
        `this run's DA backend is fixed to ${JSON.stringify(existing)}, not ${JSON.stringify(normalized)}; use a new --run-dir to switch DA backends`,
      );
    }
    if (
      existing.scheme === "celestia-v1" &&
      normalized?.scheme === "celestia-v1" &&
      normalized.binDir !== undefined
    ) {
      return { ...existing, binDir: normalized.binDir };
    }
    return existing;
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
    if (normalized !== undefined && normalized.scheme !== "committee-v1") {
      throw new Error(
        `this run already has a committee-v1 deployment manifest; use a new --run-dir to switch to ${normalized.scheme}`,
      );
    }
    return { scheme: "committee-v1" };
  }
  const chosen: DevnetDaBackend = normalized ?? { scheme: "committee-v1" };
  writeDurableJson(layout.daBackendConfig, chosen, 0o600);
  return chosen;
};

/** Deterministic Celestia RPC env vars shared by sequencer and watcher services. */
export const celestiaServiceEnv = (
  layout: Pick<Layout, "celestiaHome">,
  run: RunEnv,
): Record<string, string> => ({
  CELESTIA_RPC_URL: `http://127.0.0.1:${servicePorts(run).celestiaBridge}`,
  CELESTIA_AUTH_TOKEN_FILE: join(layout.celestiaHome, "bridge-token"),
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
): Promise<void> => {
  const { layout, run } = context;
  const daBackend = resolveDevnetDaBackend(context);
  if (daBackend.scheme === "committee-v1") {
    await ensureCommitteeDatabases(layout, run);
    await ensureDaManifests(context, oneShot);
  }
  await ensureWatcherRelease(context, oneShot);
  console.log(`watcher: release ready under ${layout.watcher}`);
  if (daBackend.scheme === "celestia-v1") {
    const {
      celestiaBridge: bridge,
      celestiaRpc: rpc,
      celestiaGrpc: grpc,
    } = servicePorts(run);
    const state = await ensureLocalCelestia(
      daBackend.celestiaMode === "mock"
        ? { home: layout.celestiaHome, mode: "mock", ports: { bridge } }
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

/** DA status fields for `devnet-stack status` (`celestia` or `daBond`). */
export const daStatusFields = async (
  context: DeployContext,
  oneShot: HubOracleOneShot,
) =>
  isCelestiaBackend(context)
    ? {
        celestia: await localCelestiaStatus(context.layout.celestiaHome).catch(
          (error: unknown) => String(error),
        ),
      }
    : {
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
  let backend: DevnetDaBackend;
  try {
    backend = readDevnetDaBackend(layout);
  } catch {
    return;
  }
  if (backend.scheme === "celestia-v1" && backend.celestiaMode === "mock") {
    await stopLocalCelestia(layout.celestiaHome);
  }
};
