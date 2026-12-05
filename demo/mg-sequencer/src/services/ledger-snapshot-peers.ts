/**
 * The configured snapshot peers (`LEDGER_SNAPSHOT_PEERS`), dialed over libp2p
 * using the `committee-v1` DA producer transport when configured, or the
 * DA-agnostic dial transport (scoped by `deploymentFingerprint`) on
 * non-committee DA backends such as `celestia-v1`.
 */
import {
  DA_TRANSPORT_LIMITS,
  DaRequestResponseProtocol,
  daRequestResponseProtocolId,
  normalizeDaDeploymentFingerprintHex,
} from "@al-ft/midgard-core/da-transport";
import { Effect } from "effect";

import { MANIFEST_PATH_ENV } from "../da/libp2p-producer.parse-committee-peers.js";
import { loadDaProducerPublicationManifestFromEnv } from "../da/libp2p-producer.parse-da-producer-publication-manifest.js";
import {
  getNodeDialTransport,
  getPublicationTransport,
} from "../da/libp2p-producer.publication-transport.js";
import type { NodeConfigDep } from "./config.js";
import type { LedgerSnapshotPeerSource } from "./ledger-snapshot-start.js";

/** The peers that served a wrong ledger, for the process's lifetime. */
const excluded = new Set<string>();

export const configuredLedgerSnapshotPeers = (
  nodeConfig: Pick<NodeConfigDep, "LEDGER_SNAPSHOT_PEERS">,
  options: Readonly<{
    deploymentFingerprint?: string;
    env?: NodeJS.ProcessEnv;
  }> = {},
): Effect.Effect<LedgerSnapshotPeerSource, unknown> =>
  Effect.tryPromise({
    try: async () => {
      const configured = nodeConfig.LEDGER_SNAPSHOT_PEERS;
      if (configured.length === 0)
        return { deploymentFingerprint: "", peers: [], excluded };
      const env = options.env ?? process.env;
      const { deploymentFingerprint, requestTimeoutMs, transport } = env[
        MANIFEST_PATH_ENV
      ]?.trim()
        ? await (async () => {
            const manifest =
              await loadDaProducerPublicationManifestFromEnv(env);
            return {
              deploymentFingerprint: manifest.deploymentFingerprint,
              requestTimeoutMs: manifest.requestTimeoutMs,
              transport: await getPublicationTransport(manifest),
            };
          })()
        : await (async () => {
            if (options.deploymentFingerprint === undefined) {
              throw new Error(
                "LEDGER_SNAPSHOT_PEERS requires either MIDGARD_DEPLOYMENT_MANIFEST_PATH or a deployment fingerprint",
              );
            }
            return {
              deploymentFingerprint: normalizeDaDeploymentFingerprintHex(
                options.deploymentFingerprint,
              ),
              requestTimeoutMs: DA_TRANSPORT_LIMITS.requestTimeoutMs,
              transport: await getNodeDialTransport(env),
            };
          })();
      const protocolId = daRequestResponseProtocolId(
        deploymentFingerprint,
        DaRequestResponseProtocol.ledgerSnapshot,
      );
      return {
        deploymentFingerprint,
        peers: configured.map((peer) => ({
          identity: peer.peerId,
          request: (requestCbor: Buffer) =>
            transport.request(
              { peerId: peer.peerId, multiaddrs: [peer.multiaddr] },
              protocolId,
              requestCbor,
              requestTimeoutMs,
            ),
        })),
        excluded,
      };
    },
    catch: (cause) => cause,
  });
