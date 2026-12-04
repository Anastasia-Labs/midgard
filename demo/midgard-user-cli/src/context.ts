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
 * Applies saved context defaults to a command's parsed CLI options without
 * overriding explicit flags or environment variables already read downstream.
 */
export const applyContextDefaults = <T extends Record<string, unknown>>(
  options: T,
  deps: UserCliDeps,
  explicitContextPath?: string,
): T => {
  const { context } = loadUserContext(deps, explicitContextPath);
  if (context === undefined) return options;
  const result: Record<string, unknown> = { ...options };
  const setIfMissing = (
    key: keyof Omit<UserContextConfig, "version">,
    envVar?: string,
  ) => {
    if (
      result[key] === undefined &&
      (envVar === undefined || deps.env[envVar] === undefined) &&
      context[key] !== undefined
    ) {
      result[key] = context[key];
    }
  };
  setIfMissing("manifest", "MIDGARD_DEPLOYMENT_MANIFEST");
  setIfMissing("network", "NETWORK");
  setIfMissing("nodeEndpoint", "MIDGARD_READ_URL");
  setIfMissing("submitEndpoint", "MIDGARD_SEQUENCER_URL");
  setIfMissing("l1", "L1_ACCESS");
  setIfMissing("kupoUrl", "L1_KUPO_URL");
  setIfMissing("ogmiosUrl", "L1_OGMIOS_URL");
  setIfMissing("blockfrostUrl", "L1_BLOCKFROST_URL");
  setIfMissing("blockfrostProjectId", "L1_BLOCKFROST_PROJECT_ID");
  setIfMissing("recordDir", "MIDGARD_USER_RECORD_DIR");
  if (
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
