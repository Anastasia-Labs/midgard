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

/** Every public container but the node, which needs a writable root. */
export const HARDENED = {
  pull_policy: "missing",
  user: hostUser(),
  read_only: true,
  cap_drop: ["ALL"],
  security_opt: ["no-new-privileges:true"],
  restart: "unless-stopped",
};

/** Healthy while the Node service on this Unix socket answers `/healthz`. */
export const socketHealthcheck = (socketPath: string) => ({
  test: [
    "CMD",
    "node",
    "-e",
    `require('node:http').get({socketPath:'${socketPath}',path:'/healthz'},(r)=>process.exit(r.statusCode===200?0:1)).on('error',()=>process.exit(1))`,
  ],
  interval: "10s",
  timeout: "3s",
  retries: 12,
  start_period: "30s",
});

/** A private directory of the host user, which the public containers run as. */
export async function privateDirectory(path: string) {
  await mkdir(path, { recursive: true, mode: 0o700 });
  await chmod(path, 0o700);
  return path;
}
