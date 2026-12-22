import { chmod, mkdir } from "node:fs/promises";

/** Where the public containers read their private and release files. */
export const CONTAINER = {
  config: "/run/secrets/node-config.json",
  tlsCert: "/run/public/tls-cert.pem",
  tlsKey: "/run/secrets/tls-key.pem",
  httpSocketDirectory: "/run/midgard-http",
  httpSocket: "/run/midgard-http/node.sock",
  readSocketDirectory: "/run/midgard-read",
  readSocket: "/run/midgard-read/read.sock",
  readData: "/var/lib/mg-node",
  siteSocketDirectory: "/run/midgard-site",
  siteSocket: "/run/midgard-site/site.sock",
  trustRoots: "/run/public/release-trust-roots.json",
  release: "/run/public/release",
  transport: "/usr/local/bin/midgard-l1-node-transport",
  postgresPassword: "/run/secrets/postgres-password",
};

/** The public node's container user: the host user, which owns its private files. */
export const hostUser = () => `${process.getuid!()}:${process.getgid!()}`;

/** A private directory of the host user, which the public containers run as. */
export async function privateDirectory(path: string) {
  await mkdir(path, { recursive: true, mode: 0o700 });
  await chmod(path, 0o700);
  return path;
}
