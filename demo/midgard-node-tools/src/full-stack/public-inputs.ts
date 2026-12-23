import { lookup } from "node:dns/promises";
import { isIP } from "node:net";
import { isAbsolute, join, resolve } from "node:path";

import { isPublicDaPeerHostname } from "mg-challenger";

import { SIGNED_RELEASE_FILES } from "../sign-deployment-release.js";
import type { StackConfig } from "./config.js";
import { monitoringInputs } from "./public-monitoring.js";

/** The website the ingress serves on its own hostname. */
export type PublicSite = {
  /** Its public origin, https://<host>. */
  origin: string;
  /** The wallet and the explorer it sends visitors to, on sites of their own. */
  walletUrl: string;
  explorerUrl: string;
  /** The digest-pinned `midgard-app` image. */
  image: string;
  /** The faucet's own wallet seed, a private file; null runs no faucet. */
  faucetSeedFile: string | null;
};

/** A production profile's public node inputs, the stack configuration's `public` section. */
export type PublicStackInputs = {
  /** Private file (0600, YAML or JSON) holding exactly the node's five secrets. */
  nodeConfigFile: string;
  /** Certificate, private key (0600) and issuing CA for the public origin. */
  tlsCertFile: string;
  tlsKeyFile: string;
  tlsCaFile: string;
  /** External Ed25519 trust roots that verify the signed release. */
  trustRootsFile: string;
  /** The unused-validator classification the reference-script deployment reads. */
  blueprintClassificationFile: string;
  /** Where the stack signs the public release; it must not exist before signing. */
  releaseDirectory: string;
  /** An extra host port, on every interface, for the TLS ingress; null publishes only the node API host port. */
  ingressHostPort: number | null;
  /**
   * Private files (0600) holding one URL each: the receiver of every alert
   * (Alertmanager's webhook JSON), and the external heartbeat monitor the
   * always-firing Watchdog alert keeps calling. With null, alerts show only on
   * this host.
   */
  alertWebhookUrlFile: string | null;
  alertHeartbeatUrlFile: string | null;
  /** The user check's own wallet seed, a private file; null runs no check. */
  transferCheckSeedFile: string | null;
  /** null serves no website. */
  site: PublicSite | null;
  /**
   * The public DNS name the stack's retained DA is announced at (/dns4), on
   * the DA retained-transport port; it must resolve to this host. Absent under `celestia-v1`.
   */
  retainedDaHost?: string;
};

const PATH_KEYS = [
  "nodeConfigFile",
  "tlsCertFile",
  "tlsKeyFile",
  "tlsCaFile",
  "trustRootsFile",
  "blueprintClassificationFile",
  "releaseDirectory",
] as const;

/** Files the stack does without when they are null. */
const OPTIONAL_PATH_KEYS = [
  "alertWebhookUrlFile",
  "alertHeartbeatUrlFile",
  "transferCheckSeedFile",
] as const;

/** Every field of the `public` section (omitting `retainedDaHost` under `celestia-v1`). */
export const PUBLIC_INPUT_KEYS = [
  ...PATH_KEYS,
  ...OPTIONAL_PATH_KEYS,
  "ingressHostPort",
  "site",
  "retainedDaHost",
] as const;

export const publicInputKeys = (celestia: boolean): readonly string[] =>
  PUBLIC_INPUT_KEYS.filter((key) => !celestia || key !== "retainedDaHost");

function parsePublicSite(value: unknown): PublicSite | null {
  if (value === null) return null;
  const { origin, walletUrl, explorerUrl, image, faucetSeedFile, ...rest } =
    Object(value) as Record<string, unknown>;
  if (faucetSeedFile === undefined || Object.keys(rest).length > 0)
    throw new Error(
      "public.site must be null or hold exactly origin, walletUrl, explorerUrl, image and faucetSeedFile",
    );
  if (typeof origin !== "string")
    throw new Error("public.site.origin must be a string");
  const link = (name: string, url: unknown): string => {
    if (typeof url !== "string" || !/^https:\/\/[^/]/u.test(url))
      throw new Error(`public.site.${name} must be an https:// URL`);
    return url;
  };
  if (
    typeof image !== "string" ||
    !/^[-a-zA-Z0-9._/:]+@sha256:[0-9a-f]{64}$/u.test(image)
  )
    throw new Error("public.site.image must be digest-pinned");
  if (
    faucetSeedFile !== null &&
    (typeof faucetSeedFile !== "string" || !isAbsolute(faucetSeedFile))
  )
    throw new Error(
      "public.site.faucetSeedFile must be an absolute path or null",
    );
  return {
    origin,
    walletUrl: link("walletUrl", walletUrl),
    explorerUrl: link("explorerUrl", explorerUrl),
    image,
    faucetSeedFile: faucetSeedFile === null ? null : resolve(faucetSeedFile),
  };
}

export function parsePublicStackInputs(
  value: unknown,
  options: { readonly celestia?: boolean } = {},
): PublicStackInputs {
  if (!value || typeof value !== "object" || Array.isArray(value))
    throw new Error("public must be an object");
  const input = value as Record<string, unknown>;
  const hasRetained = Object.prototype.hasOwnProperty.call(
    input,
    "retainedDaHost",
  );
  if (options.celestia === true) {
    if (hasRetained)
      throw new Error(
        "public.retainedDaHost belongs only to committee-v1 stacks; remove it for celestia-v1",
      );
  } else if (!hasRetained) {
    throw new Error(
      "public.retainedDaHost is required: the public DNS name the stack's retained DA is announced at",
    );
  }
  const expectedKeys = publicInputKeys(options.celestia === true);
  if (Object.keys(input).sort().join() !== [...expectedKeys].sort().join())
    throw new Error(
      `public needs exactly these fields: ${expectedKeys.join(", ")}`,
    );
  const absolute = (key: string) => {
    const path = input[key];
    if (typeof path !== "string" || !isAbsolute(path))
      throw new Error(`public.${key} must be an absolute path`);
    return resolve(path);
  };
  const paths = {
    ...(Object.fromEntries(
      PATH_KEYS.map((key) => [key, absolute(key)]),
    ) as Record<(typeof PATH_KEYS)[number], string>),
    ...(Object.fromEntries(
      OPTIONAL_PATH_KEYS.map((key) => [
        key,
        input[key] === null ? null : absolute(key),
      ]),
    ) as Record<(typeof OPTIONAL_PATH_KEYS)[number], string | null>),
  };
  const port = input.ingressHostPort;
  if (
    port !== null &&
    (typeof port !== "number" ||
      !Number.isSafeInteger(port) ||
      port < 1 ||
      port > 65535)
  )
    throw new Error("public.ingressHostPort must be a TCP port or null");
  const inputs = {
    ...paths,
    ingressHostPort: port,
    site: parsePublicSite(input.site),
  };
  if (options.celestia === true) return inputs;
  const host = input.retainedDaHost;
  // The watcher dials it as /dns4: a public name, never an address.
  if (
    typeof host !== "string" ||
    isIP(host) !== 0 ||
    !isPublicDaPeerHostname(host)
  )
    throw new Error(
      `public.retainedDaHost must be the public DNS name the stack's retained DA is announced at, not ${JSON.stringify(host)}`,
    );
  return { ...inputs, retainedDaHost: host };
}

/**
 * The watcher dials the retained DA at /dns4/<retainedDaHost>, so a name with
 * no IPv4 record leaves it unreachable however the stack is configured.
 */
export async function assertRetainedDaHostResolves(host: string) {
  try {
    await lookup(host, { family: 4 });
  } catch (error) {
    throw new Error(
      `public.retainedDaHost ${host} does not resolve to an IPv4 address (${(error as NodeJS.ErrnoException).code ?? String(error)}); publish its DNS record pointing at this host first`,
    );
  }
}

/** The public files whose contents the generated runtime configuration depends on. */
export const publicRuntimeInputs = async (config: StackConfig) =>
  config.public === undefined
    ? []
    : [
        config.public.nodeConfigFile,
        config.public.tlsCertFile,
        config.public.tlsKeyFile,
        config.public.tlsCaFile,
        config.public.trustRootsFile,
        config.public.blueprintClassificationFile,
        ...(await monitoringInputs(config)),
        ...(config.public.site?.faucetSeedFile
          ? [config.public.site.faucetSeedFile]
          : []),
        ...Object.values(SIGNED_RELEASE_FILES).map((name) =>
          join(config.public!.releaseDirectory, name),
        ),
      ];
