import {
  type DaLibp2pPreflightReport,
  type DaProducerProbeTransport,
} from "./libp2p-producer.parse-committee-peers.js";
import { loadDaProducerPublicationManifestFromEnv } from "./libp2p-producer.parse-da-producer-publication-manifest.js";
import { skippedListenCheck } from "./libp2p-producer.preflight-helpers.js";
import {
  createDaLibp2pProducerProbeTransport,
  preflightStartupFailureReport,
  runDaLibp2pPreflight,
} from "./libp2p-producer.run-da-libp2p-preflight.js";

export const runDaLibp2pPreflightFromEnv = async (
  env: NodeJS.ProcessEnv = process.env,
): Promise<DaLibp2pPreflightReport> => {
  const manifest = await loadDaProducerPublicationManifestFromEnv(env);
  if (manifest === null) {
    return {
      configured: false,
      reachableCommitteePeers: 0,
      reachableCommitteeSignerIndexes: [],
      listenCheck: skippedListenCheck([], []),
      failures: [],
      passed: false,
      peerResults: [],
      reason: "no libp2p DA manifest configured",
    };
  }
  let transport: DaProducerProbeTransport;
  try {
    transport = await createDaLibp2pProducerProbeTransport(manifest);
  } catch (error) {
    return preflightStartupFailureReport({
      manifest,
      error,
    });
  }
  try {
    return await runDaLibp2pPreflight({ manifest, transport });
  } finally {
    await transport.close?.();
  }
};
