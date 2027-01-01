import { type DaRequestResponseProtocol } from "@al-ft/midgard-core/da-transport";

/** One configured public DA peer endpoint. */
export type ReplicaPublicDaPeer = Readonly<{
  identity: string;
  peerId: string;
  multiaddr: string;
}>;

/** Minimal verified deployment admission needed to authorize direct ip4 dialing. */
export type ReplicaPublicDaAdmission = Readonly<{
  watcherConfig: Readonly<{
    targetNetwork: string;
    da: Readonly<{ peers: readonly ReplicaPublicDaPeer[] }>;
  }>;
  deploymentIdentity: Readonly<{
    network: string;
    hubOraclePolicyId: string;
  }>;
}>;

/** What one public DA libp2p request-response exchange carries. */
export type WatcherPublicDaRequest = Readonly<{
  peerIdentity: string;
  peerId: string;
  multiaddr: string;
  protocol: DaRequestResponseProtocol;
  protocolId: string;
  requestCbor: Buffer;
  timeoutMs: number;
  signal: AbortSignal;
  /**
   * The admitted config and its verified identity: the only
   * authority for dialing an ip4 peer, never a boolean bypass.
   */
  admission?: ReplicaPublicDaAdmission;
}>;

/**
 * One public DA request-response exchange. Implementations dial the supplied
 * public libp2p multiaddress and deployment-scoped protocol ID.
 */
export interface WatcherPublicDaLibp2pTransportV1 {
  request(request: WatcherPublicDaRequest): Promise<Uint8Array>;
}
