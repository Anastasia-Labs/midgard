import { join } from "node:path";

import { SIGNED_RELEASE_FILES } from "../sign-deployment-release.js";
import { mountedFilesLabels } from "./compose-yaml.js";
import type { StackProcesses } from "./process.js";
import {
  CONTAINER,
  HARDENED,
  privateDirectory,
  socketHealthcheck,
} from "./public-containers.js";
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
    ...HARDENED,
    environment: {
      MIDGARD_APP_NODE_URL: env.MIDGARD_PUBLIC_API_ORIGIN!,
      MIDGARD_APP_WALLET_URL: site.walletUrl,
      MIDGARD_APP_EXPLORER_URL: site.explorerUrl,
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
    healthcheck: socketHealthcheck(CONTAINER.siteSocket),
    networks: { midgard_net: {} },
  };
}
