/** Every setting the process reads, from the environment. */
import { isAbsolute } from "node:path";

import { parseHttpTrustedProxyPeers } from "@al-ft/midgard-core/http-address";

export type Env = Readonly<Record<string, string | undefined>>;

export type FaucetSettings = {
  readonly seedFile: string;
  readonly ledgerFile: string;
  readonly dripLovelace: bigint;
  readonly dailyLovelace: bigint;
};

export type Settings = {
  readonly host: string;
  readonly port: number;
  readonly origin: string;
  readonly nodeUrl: string;
  readonly manifestPath: string;
  readonly trustedProxyPeers: readonly string[];
  readonly faucet: FaucetSettings | null;
};

export const SETTINGS_HELP = `midgard-app: the public website for a Midgard network

Settings (environment):
  MIDGARD_APP_ORIGIN             Public origin of this site, such as https://app.example.org (required).
                                 The message that opens a user's account names it.
  MIDGARD_APP_NODE_URL           Public URL of the Midgard read node browsers use (required).
                                 It must run with --archive: the explorer reads its history.
  MIDGARD_DEPLOYMENT_MANIFEST    Path to the deployment manifest (required).
  L1_ACCESS                      kupmios or blockfrost (required).
  L1_KUPO_URL, L1_OGMIOS_URL     Private Kupo and Ogmios, for kupmios.
  L1_BLOCKFROST_PROJECT_ID       Blockfrost project, for blockfrost.
  L1_BLOCKFROST_URL              Blockfrost URL (default: the network's public one).
  MIDGARD_APP_HOST               Listen address (default 127.0.0.1).
  MIDGARD_APP_PORT               Listen port (default 3080).
  MIDGARD_APP_TRUSTED_PROXY_PEERS
                                 Addresses or ranges of the ingress, comma separated. Only a connection
                                 from one of them may name the client, in X-Midgard-Client-IP.
  MIDGARD_APP_FAUCET_SEED_FILE   Absolute path to the faucet wallet's seed phrase, mode 0600.
                                 Without it the faucet is off.
  MIDGARD_APP_FAUCET_LEDGER_FILE Absolute path of the file that remembers payments (required with a seed).
  MIDGARD_APP_FAUCET_DRIP_ADA    Ada per payment, a whole number (default 100).
  MIDGARD_APP_FAUCET_DAILY_ADA   Most ada paid in any 24 hours, a whole number (default 5000).
`;

const present = (env: Env, name: string): string | undefined => {
  const value = env[name]?.trim() ?? "";
  return value.length === 0 ? undefined : value;
};

const required = (env: Env, name: string): string => {
  const value = present(env, name);
  if (value === undefined) throw new Error(`${name} is required.`);
  return value;
};

const url = (env: Env, name: string): URL => {
  const value = required(env, name);
  const parsed = URL.canParse(value) ? new URL(value) : undefined;
  if (parsed?.protocol !== "https:" && parsed?.protocol !== "http:")
    throw new Error(`${name} must be an http or https URL.`);
  return parsed;
};

const integer = (
  env: Env,
  name: string,
  fallback: number,
  max: number,
): number => {
  const value = present(env, name);
  if (value === undefined) return fallback;
  const parsed = /^[1-9]\d*$/u.test(value) ? Number(value) : Number.NaN;
  if (!(parsed <= max))
    throw new Error(`${name} must be a whole number from 1 to ${String(max)}.`);
  return parsed;
};

const absolutePath = (env: Env, name: string): string => {
  const value = required(env, name);
  if (!isAbsolute(value)) throw new Error(`${name} must be an absolute path.`);
  return value;
};

const LOVELACE_PER_ADA = 1_000_000n;
const MAX_FAUCET_ADA = 1_000_000;

const faucetSettings = (env: Env): FaucetSettings | null => {
  if (present(env, "MIDGARD_APP_FAUCET_SEED_FILE") === undefined) return null;
  const drip = integer(env, "MIDGARD_APP_FAUCET_DRIP_ADA", 100, MAX_FAUCET_ADA);
  const daily = integer(
    env,
    "MIDGARD_APP_FAUCET_DAILY_ADA",
    5_000,
    MAX_FAUCET_ADA,
  );
  if (daily < drip)
    throw new Error(
      "MIDGARD_APP_FAUCET_DAILY_ADA must be at least MIDGARD_APP_FAUCET_DRIP_ADA.",
    );
  return {
    seedFile: absolutePath(env, "MIDGARD_APP_FAUCET_SEED_FILE"),
    ledgerFile: absolutePath(env, "MIDGARD_APP_FAUCET_LEDGER_FILE"),
    dripLovelace: BigInt(drip) * LOVELACE_PER_ADA,
    dailyLovelace: BigInt(daily) * LOVELACE_PER_ADA,
  };
};

export const readSettings = (env: Env): Settings => ({
  host: present(env, "MIDGARD_APP_HOST") ?? "127.0.0.1",
  port: integer(env, "MIDGARD_APP_PORT", 3080, 65_535),
  origin: url(env, "MIDGARD_APP_ORIGIN").origin,
  nodeUrl: url(env, "MIDGARD_APP_NODE_URL").href.replace(/\/+$/u, ""),
  manifestPath: required(env, "MIDGARD_DEPLOYMENT_MANIFEST"),
  trustedProxyPeers: parseHttpTrustedProxyPeers(
    env.MIDGARD_APP_TRUSTED_PROXY_PEERS ?? "",
    "MIDGARD_APP_TRUSTED_PROXY_PEERS",
  ),
  faucet: faucetSettings(env),
});
