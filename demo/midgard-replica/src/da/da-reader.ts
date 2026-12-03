import type { DeploymentManifestDa } from "@al-ft/midgard-core/deployment-manifest-identity";
import {
  createCelestiaDaBackendFromEnv,
  type DaReader,
} from "@al-ft/midgard-da";

/**
 * Constructs a keyless `@al-ft/midgard-da` `DaReader` for `celestia-v1`
 * deployments from manifest DA parameters and `CELESTIA_RPC_URL` /
 * `CELESTIA_READ_URLS` / `CELESTIA_AUTH_TOKEN(_FILE)` /
 * `CELESTIA_RPC_TIMEOUT_MS` environment settings.
 *
 * Returns `undefined` for `committee-v1` deployments so callers can keep using
 * their existing multi-peer libp2p + L1-published source list (or pass a
 * `CommitteeDaBackend` explicitly).
 */
export const createWatcherDaReaderFromManifest = (input: {
  readonly da: DeploymentManifestDa;
  readonly deploymentIdentity: string;
  readonly verifierScriptHash: string;
  readonly env?: NodeJS.ProcessEnv;
  readonly celestiaRpcUrl?: string;
  readonly celestiaAuthToken?: string;
}): DaReader | undefined => {
  if (input.da.scheme !== "celestia-v1") return undefined;
  const { env, celestiaRpcUrl, celestiaAuthToken } = input;
  return createCelestiaDaBackendFromEnv({
    deploymentIdentity: input.deploymentIdentity,
    verifierScriptHash: input.verifierScriptHash,
    namespace: Buffer.from(input.da.namespaceHex, "hex"),
    maxEnvelopeBytes: input.da.maxBlobBytes,
    role: "read",
    ...(env === undefined ? {} : { env }),
    ...(celestiaRpcUrl === undefined ? {} : { celestiaRpcUrl }),
    ...(celestiaAuthToken === undefined ? {} : { celestiaAuthToken }),
  });
};
