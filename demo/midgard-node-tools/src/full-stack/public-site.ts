import { join } from "node:path";

import { SIGNED_RELEASE_FILES } from "../sign-deployment-release.js";
import { mountedFilesLabels } from "./compose-yaml.js";
import type { StackProcesses } from "./process.js";
import { CONTAINER, hostUser, privateDirectory } from "./public-containers.js";
import type { PublicSite } from "./public-inputs.js";

/** The website's Compose service. */
export const SITE = "public-site";

const FAUCET_SEED = "/run/secrets/faucet-seed";
const DATA = "/var/lib/midgard-app";

/**
 * The website (`midgard-app`) behind the ingress, on its own hostname and
 * socket. It reads L1 through the stack's Kupo and Ogmios and holds no key but
 * the faucet's; the faucet's record of payments is in the run directory, so its
 * limits hold when the container is replaced.
 */
export async function publicSite(
  { config, env }: StackProcesses,
  site: PublicSite,
  socketMount: string,
) {
  const data = await privateDirectory(join(config.runDirectory, "site-data"));
  return {
    image: site.image,
    pull_policy: "missing",
    user: hostUser(),
    read_only: true,
    cap_drop: ["ALL"],
    security_opt: ["no-new-privileges:true"],
    environment: {
      MIDGARD_APP_ORIGIN: site.origin,
      MIDGARD_APP_NODE_URL: env.MIDGARD_PUBLIC_API_ORIGIN!,
      MIDGARD_APP_SOCKET: CONTAINER.siteSocket,
      MIDGARD_DEPLOYMENT_MANIFEST: `${CONTAINER.release}/${SIGNED_RELEASE_FILES.manifest}`,
      L1_ACCESS: "kupmios",
      L1_KUPO_URL: "http://kupo:1442",
      L1_OGMIOS_URL: "http://cardano-node-ogmios:1337",
      ...(site.faucetSeedFile === null
        ? {}
        : {
            MIDGARD_APP_FAUCET_SEED_FILE: FAUCET_SEED,
            MIDGARD_APP_FAUCET_LEDGER_FILE: `${DATA}/faucet-ledger.json`,
          }),
    },
    labels: await mountedFilesLabels(
      site.faucetSeedFile === null ? [] : [site.faucetSeedFile],
    ),
    volumes: [
      `${config.public!.releaseDirectory}:${CONTAINER.release}:ro`,
      ...(site.faucetSeedFile === null
        ? []
        : [`${site.faucetSeedFile}:${FAUCET_SEED}:ro`]),
      `${data}:${DATA}`,
      socketMount,
    ],
    tmpfs: ["/tmp:rw,noexec,nosuid,size=64m"],
    healthcheck: {
      test: [
        "CMD",
        "node",
        "-e",
        `require('node:http').get({socketPath:'${CONTAINER.siteSocket}',path:'/healthz'},(r)=>process.exit(r.statusCode===200?0:1)).on('error',()=>process.exit(1))`,
      ],
      interval: "10s",
      timeout: "3s",
      retries: 12,
      start_period: "30s",
    },
    networks: { midgard_net: {} },
    restart: "unless-stopped",
  };
}
