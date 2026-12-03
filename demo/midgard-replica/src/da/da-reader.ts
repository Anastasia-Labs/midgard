import type { DeploymentManifestDa } from "@al-ft/midgard-core/deployment-manifest-identity";
import {
  CelestiaDaBackend,
  type DaReader,
  HttpCelestiaRpcAdapter,
} from "@al-ft/midgard-da";

/**
 * Constructs a keyless `@al-ft/midgard-da` `DaReader` for `celestia-v1`
 * deployments from manifest DA parameters and `CELESTIA_RPC_URL` /
 * `CELESTIA_AUTH_TOKEN` / `CELESTIA_RPC_TIMEOUT_MS` environment settings.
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
  const env = input.env ?? process.env;
  const url = (input.celestiaRpcUrl ?? env.CELESTIA_RPC_URL)?.trim();
  if (url === undefined || url.length === 0) {
    throw new Error(
      "celestia-v1 deployment requires CELESTIA_RPC_URL to be configured for DA retrieval",
    );
  }
  const authToken =
    (input.celestiaAuthToken ?? env.CELESTIA_AUTH_TOKEN)?.trim() || undefined;
  const timeoutRaw = env.CELESTIA_RPC_TIMEOUT_MS?.trim();
  let timeoutMs: number | undefined;
  if (timeoutRaw !== undefined && timeoutRaw.length > 0) {
    if (!/^[1-9][0-9]*$/u.test(timeoutRaw)) {
      throw new Error(
        `CELESTIA_RPC_TIMEOUT_MS must be a positive safe integer, got "${timeoutRaw}"`,
      );
    }
    const parsed = Number(timeoutRaw);
    if (!Number.isSafeInteger(parsed) || parsed <= 0) {
      throw new Error(
        `CELESTIA_RPC_TIMEOUT_MS must be a positive safe integer, got "${timeoutRaw}"`,
      );
    }
    timeoutMs = parsed;
  }
  return new CelestiaDaBackend({
    deploymentIdentity: input.deploymentIdentity,
    verifierScriptHash: input.verifierScriptHash,
    namespace: Buffer.from(input.da.namespaceHex, "hex"),
    maxEnvelopeBytes: input.da.maxBlobBytes,
    rpc: new HttpCelestiaRpcAdapter({
      url,
      ...(authToken === undefined ? {} : { authToken }),
      ...(timeoutMs === undefined ? {} : { timeoutMs }),
    }),
  });
};
