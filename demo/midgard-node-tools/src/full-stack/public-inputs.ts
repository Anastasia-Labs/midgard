import { lookup } from "node:dns/promises";
import { isIP } from "node:net";
import { isAbsolute, resolve } from "node:path";

import { isPublicDaPeerHostname } from "mg-challenger";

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

/** Every field of the `public` section (omitting `retainedDaHost` under `celestia-v1`). */
export const PUBLIC_INPUT_KEYS = [
  ...PATH_KEYS,
  "ingressHostPort",
  "retainedDaHost",
] as const;

export const publicInputKeys = (celestia: boolean): readonly string[] =>
  celestia ? [...PATH_KEYS, "ingressHostPort"] : PUBLIC_INPUT_KEYS;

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
  const paths = Object.fromEntries(
    PATH_KEYS.map((key) => {
      const path = input[key];
      if (typeof path !== "string" || !isAbsolute(path))
        throw new Error(`public.${key} must be an absolute path`);
      return [key, resolve(path)];
    }),
  ) as Record<(typeof PATH_KEYS)[number], string>;
  const port = input.ingressHostPort;
  if (
    port !== null &&
    (typeof port !== "number" ||
      !Number.isSafeInteger(port) ||
      port < 1 ||
      port > 65535)
  )
    throw new Error("public.ingressHostPort must be a TCP port or null");
  if (options.celestia === true) return { ...paths, ingressHostPort: port };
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
  return { ...paths, ingressHostPort: port, retainedDaHost: host };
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
