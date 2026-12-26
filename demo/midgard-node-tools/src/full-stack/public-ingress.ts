import { writeFile } from "node:fs/promises";
import { join } from "node:path";
import { pathToFileURL } from "node:url";

import { SUBMIT_HTTP_BODY_MAX_BYTES } from "mg-sequencer/commands/http/submission-capacity";
import { CLIENT_ACTIVE_MAX } from "mg-sequencer/commands/listen-http-rate-limit";

import { publicOriginHost } from "./node-tls.js";
import type { StackProcesses } from "./process.js";
import { CONTAINER, HARDENED } from "./public-containers.js";

/** What the ingress forwards to: L2 reads and the website only when set. */
export type Upstreams = {
  socketPath: string;
  readSocketPath?: string;
  site?: { hostname: string; socketPath: string };
};

type PublicIngressModule = {
  renderPublicIngress: (
    env: Record<string, string | undefined>,
    options: Upstreams & {
      hostname: string;
      submitBodyBytes: number;
      clientActiveMax: number;
    },
  ) => string;
};

/**
 * The public TLS ingress's Compose service. Its nginx configuration comes from
 * the node's own renderer (`scripts/public-ingress.mjs` under the node
 * directory) with the node's own limits: its largest submit body and its
 * per-client cap on requests in flight, so the ingress never admits what the
 * node would refuse.
 */
export async function publicIngress(
  { config, env }: StackProcesses,
  input: {
    servicesDirectory: string;
    upstreams: Upstreams;
    socketMounts: readonly string[];
  },
) {
  const inputs = config.public!;
  const { renderPublicIngress } = (await import(
    pathToFileURL(join(config.nodeRoot, "scripts/public-ingress.mjs")).href
  )) as PublicIngressModule;
  const configPath = join(input.servicesDirectory, "public-ingress.conf");
  await writeFile(
    configPath,
    renderPublicIngress(env, {
      ...input.upstreams,
      hostname: publicOriginHost(env),
      submitBodyBytes: SUBMIT_HTTP_BODY_MAX_BYTES,
      clientActiveMax: CLIENT_ACTIVE_MAX,
    }),
    { mode: 0o644 },
  );
  // A second instance (attached-config.ts) has no public port of its own.
  const api =
    inputs.ingressHostPort === null && config.attachedTo === undefined
      ? ""
      : "127.0.0.1:";
  return {
    image: env.MIDGARD_PUBLIC_INGRESS_IMAGE!,
    ...HARDENED,
    entrypoint: [],
    command: ["nginx", "-g", "daemon off;"],
    ports: [
      `${api}\${MIDGARD_NODE_API_HOST_PORT:-\${PORT:-3000}}:8443`,
      ...(inputs.ingressHostPort === null
        ? []
        : [`${inputs.ingressHostPort}:8443`]),
    ],
    volumes: [
      `${configPath}:/etc/nginx/nginx.conf:ro`,
      `${inputs.tlsCertFile}:${CONTAINER.tlsCert}:ro`,
      `${inputs.tlsKeyFile}:${CONTAINER.tlsKey}:ro`,
      ...input.socketMounts,
    ],
    tmpfs: ["/tmp:rw,noexec,nosuid,size=32m"],
    // A network of its own: the ingress reaches its upstreams only through
    // their sockets. The user check calls it there by the public origin's name.
    networks: { public_ingress: { aliases: [publicOriginHost(env)] } },
    // Up before the node is ready, answering 503 with Retry-After until the
    // node's socket serves, so readiness polls through it see the node start.
    depends_on: { "midgard-node": { condition: "service_started" } },
  };
}
