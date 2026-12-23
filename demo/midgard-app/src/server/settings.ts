/** Every setting the process reads, from the environment. */
import { isAbsolute } from "node:path";

export type Env = Readonly<Record<string, string | undefined>>;

export type Settings = {
  /** Where to listen: a Unix socket for the ingress alone, or a TCP port. */
  readonly listen:
    | { readonly socket: string }
    | { readonly host: string; readonly port: number };
  readonly nodeUrl: string;
  readonly walletUrl: string;
  readonly explorerUrl: string;
  readonly manifestPath: string;
};

export const SETTINGS_HELP = `midgard-app: the public website for a Midgard network

Settings (environment):
  MIDGARD_APP_NODE_URL           Public URL of the Midgard read node browsers use (required).
  MIDGARD_APP_WALLET_URL         Public URL of the wallet this site opens (required).
  MIDGARD_APP_EXPLORER_URL       Public URL of the explorer this site opens (required).
  MIDGARD_DEPLOYMENT_MANIFEST    Path to the deployment manifest (required).
  L1_ACCESS                      kupmios or blockfrost (required).
  L1_KUPO_URL, L1_OGMIOS_URL     Private Kupo and Ogmios, for kupmios.
  L1_BLOCKFROST_PROJECT_ID       Blockfrost project, for blockfrost.
  L1_BLOCKFROST_URL              Blockfrost URL (default: the network's public one).
  MIDGARD_APP_SOCKET             Absolute path of a Unix socket to listen on, for an ingress on this host.
  MIDGARD_APP_HOST               Without a socket: listen address (default 127.0.0.1).
  MIDGARD_APP_PORT               Without a socket: listen port (default 3080).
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

/** An http or https URL, without the slash paths are added to. */
const url = (env: Env, name: string): string => {
  const value = required(env, name);
  const parsed = URL.canParse(value) ? new URL(value) : undefined;
  if (parsed?.protocol !== "https:" && parsed?.protocol !== "http:")
    throw new Error(`${name} must be an http or https URL.`);
  return parsed.href.replace(/\/+$/u, "");
};

const port = (env: Env, name: string, fallback: number): number => {
  const value = present(env, name);
  if (value === undefined) return fallback;
  const parsed = /^[1-9]\d*$/u.test(value) ? Number(value) : Number.NaN;
  if (!(parsed <= 65_535))
    throw new Error(`${name} must be a whole number from 1 to 65535.`);
  return parsed;
};

const absolutePath = (env: Env, name: string): string => {
  const value = required(env, name);
  if (!isAbsolute(value)) throw new Error(`${name} must be an absolute path.`);
  return value;
};

export const readSettings = (env: Env): Settings => ({
  listen:
    present(env, "MIDGARD_APP_SOCKET") === undefined
      ? {
          host: present(env, "MIDGARD_APP_HOST") ?? "127.0.0.1",
          port: port(env, "MIDGARD_APP_PORT", 3080),
        }
      : { socket: absolutePath(env, "MIDGARD_APP_SOCKET") },
  nodeUrl: url(env, "MIDGARD_APP_NODE_URL"),
  walletUrl: url(env, "MIDGARD_APP_WALLET_URL"),
  explorerUrl: url(env, "MIDGARD_APP_EXPLORER_URL"),
  manifestPath: required(env, "MIDGARD_DEPLOYMENT_MANIFEST"),
});
