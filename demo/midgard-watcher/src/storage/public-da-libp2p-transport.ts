import {
  encodeWatcherPublicDaFrame,
  readWatcherPublicDaFrames,
  type WatcherPublicDaLibp2pFactory,
  WatcherPublicDaLibp2pTransport as ReplicaPublicDaLibp2pTransport,
  type WatcherPublicDaLibp2pTransportOptions,
} from "@al-ft/midgard-replica/da";

import type { VerifiedWatcherDeploymentIdentity } from "../runtime/deployment-identity.parse-trust-roots.js";
import { assertVerifiedWatcherDeploymentIdentity } from "../runtime/deployment-identity.verify-watcher-user-event-script-binding.js";

export {
  encodeWatcherPublicDaFrame,
  readWatcherPublicDaFrames,
  type WatcherPublicDaLibp2pFactory,
  type WatcherPublicDaLibp2pTransportOptions,
};

/** Challenger-bound public DA transport enforcing verified deployment identity on ip4 dials. */
export class WatcherPublicDaLibp2pTransport extends ReplicaPublicDaLibp2pTransport {
  constructor(options: WatcherPublicDaLibp2pTransportOptions = {}) {
    super({
      assertDeploymentIdentity: (identity) =>
        assertVerifiedWatcherDeploymentIdentity(
          identity as VerifiedWatcherDeploymentIdentity,
        ),
      ...options,
    });
  }
}

export const createWatcherPublicDaLibp2pTransport = async (
  options: WatcherPublicDaLibp2pTransportOptions = {},
): Promise<WatcherPublicDaLibp2pTransport> => {
  const transport = new WatcherPublicDaLibp2pTransport(options);
  await transport.start();
  return transport;
};
