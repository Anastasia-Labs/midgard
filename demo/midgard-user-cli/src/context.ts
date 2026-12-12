/**
 * Persistent non-secret user CLI context (`~/.midgard/user-context.json` or
 * `--context <path>` / `MIDGARD_USER_CONTEXT`). Stores everyday flags like
 * manifest path, L1 provider, mg-node endpoint, and wallet seed source
 * pointer (never raw seed phrases) so users configure them once.
 */
import { existsSync, mkdirSync, readFileSync, writeFileSync } from "node:fs";
import { dirname, join } from "node:path";

import { type UserCliDeps } from "./deps.js";
import { refuse } from "./options.js";

export type UserContextConfig = Readonly<{
  version: 1;
  manifest?: string;
  network?: string;
  nodeEndpoint?: string;
  submitEndpoint?: string;
  l1?: "kupmios" | "blockfrost";
  kupoUrl?: string;
  ogmiosUrl?: string;
  blockfrostUrl?: string;
  blockfrostProjectId?: string;
  walletSeedPhraseEnv?: string;
  walletSeedPhraseFile?: string;
  recordDir?: string;
}>;

export const defaultContextPath = (deps: UserCliDeps): string =>
  deps.env.MIDGARD_USER_CONTEXT ??
  join(deps.homeDir, ".midgard", "user-context.json");

export const loadUserContext = (
  deps: UserCliDeps,
  explicitPath?: string,
): {
  readonly path: string;
  readonly context: UserContextConfig | undefined;
} => {
  const path = explicitPath ?? defaultContextPath(deps);
  if (!existsSync(path)) return { path, context: undefined };
  let parsed: unknown;
  try {
    parsed = JSON.parse(readFileSync(path, "utf8"));
  } catch (cause) {
    return refuse(`Invalid user context JSON at ${path}: ${String(cause)}`);
  }
  if (
    typeof parsed !== "object" ||
    parsed === null ||
    (parsed as { version?: unknown }).version !== 1
  ) {
    return refuse(`Unsupported user context file ${path}: expected version 1`);
  }
  return { path, context: parsed as UserContextConfig };
};

export const saveUserContext = (
  deps: UserCliDeps,
  updates: Omit<UserContextConfig, "version">,
  explicitPath?: string,
): { readonly path: string; readonly context: UserContextConfig } => {
  const { path, context: existing } = loadUserContext(deps, explicitPath);
  const merged: UserContextConfig = {
    version: 1,
    ...(existing ?? {}),
    ...Object.fromEntries(
      Object.entries(updates).filter(([, value]) => value !== undefined),
    ),
  };
  mkdirSync(dirname(path), { recursive: true, mode: 0o700 });
  writeFileSync(path, `${JSON.stringify(merged, null, 2)}\n`, { mode: 0o600 });
  return { path, context: merged };
};

/**
 * Applies environment fallbacks and saved context defaults to a command's
 * parsed CLI options with precedence: explicit CLI flag > env var > saved context.
 */
export const applyContextDefaults = <T extends Record<string, unknown>>(
  options: T,
  deps: UserCliDeps,
  explicitContextPath?: string,
): T => {
  const { context } = loadUserContext(deps, explicitContextPath);
  const result: Record<string, unknown> = { ...options };
  const setFromEnvOrContext = (
    key: keyof Omit<UserContextConfig, "version">,
    envVar: string,
  ) => {
    if (result[key] !== undefined) return;
    const fromEnv = deps.env[envVar];
    if (fromEnv !== undefined && fromEnv.length > 0) {
      result[key] = fromEnv;
      return;
    }
    if (context?.[key] !== undefined) {
      result[key] = context[key];
    }
  };
  const setFromContextOnlyIfNoEnv = (
    key: keyof Omit<UserContextConfig, "version">,
    envVar: string,
  ) => {
    if (
      result[key] === undefined &&
      deps.env[envVar] === undefined &&
      context?.[key] !== undefined
    ) {
      result[key] = context[key];
    }
  };
  setFromEnvOrContext("manifest", "MIDGARD_DEPLOYMENT_MANIFEST");
  setFromEnvOrContext("nodeEndpoint", "MIDGARD_READ_URL");
  setFromEnvOrContext("submitEndpoint", "MIDGARD_SEQUENCER_URL");
  // When a manifest is active, its network is authoritative unless --network was
  // explicitly passed on the CLI; only apply NETWORK/context.network otherwise so
  // an ambient shell NETWORK=Preprod never conflicts with a Custom manifest.
  if (result.network === undefined && result.manifest === undefined) {
    setFromEnvOrContext("network", "NETWORK");
  }
  setFromContextOnlyIfNoEnv("l1", "L1_ACCESS");
  setFromContextOnlyIfNoEnv("kupoUrl", "L1_KUPO_URL");
  setFromContextOnlyIfNoEnv("ogmiosUrl", "L1_OGMIOS_URL");
  setFromContextOnlyIfNoEnv("blockfrostUrl", "L1_BLOCKFROST_URL");
  setFromContextOnlyIfNoEnv("blockfrostProjectId", "L1_BLOCKFROST_PROJECT_ID");
  setFromContextOnlyIfNoEnv("recordDir", "MIDGARD_USER_RECORD_DIR");
  if (
    context !== undefined &&
    result.walletSeedPhraseEnv === undefined &&
    result.walletSeedPhraseFile === undefined
  ) {
    if (context.walletSeedPhraseEnv !== undefined) {
      result.walletSeedPhraseEnv = context.walletSeedPhraseEnv;
    } else if (context.walletSeedPhraseFile !== undefined) {
      result.walletSeedPhraseFile = context.walletSeedPhraseFile;
    }
  }
  return result as T;
};
