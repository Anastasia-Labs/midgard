import {
  type DaLibp2pPreflightMode,
  type DaLibp2pPreflightReport,
  type DaProducerProbeTransport,
} from "./libp2p-producer.parse-committee-peers.js";
import { loadDaProducerPublicationManifestFromEnv } from "./libp2p-producer.parse-da-producer-publication-manifest.js";
import {
  preflightWarnings,
  skippedListenCheck,
} from "./libp2p-producer.preflight-helpers.js";
import {
  createDaLibp2pProducerProbeTransport,
  preflightStartupFailureReport,
  runDaLibp2pPreflight,
} from "./libp2p-producer.run-da-libp2p-preflight.js";

export const runDaLibp2pPreflightFromEnv = async (
  env: NodeJS.ProcessEnv = process.env,
  options: {
    readonly mode?: DaLibp2pPreflightMode;
  } = {},
): Promise<DaLibp2pPreflightReport> => {
  const mode = options.mode ?? "bind-listen";
  const manifest = await loadDaProducerPublicationManifestFromEnv(env);
  if (manifest === null) {
    return {
      configured: false,
      mode,
      reachableCommitteePeers: 0,
      reachableCommitteeSignerIndexes: [],
      listenCheck: skippedListenCheck([], []),
      failures: [],
      warnings: preflightWarnings(mode),
      passed: false,
      peerResults: [],
      reason: "no libp2p DA manifest configured",
    };
  }
  let transport: DaProducerProbeTransport;
  try {
    transport = await createDaLibp2pProducerProbeTransport(manifest, { mode });
  } catch (error) {
    return preflightStartupFailureReport({
      manifest,
      mode,
      error,
    });
  }
  try {
    return await runDaLibp2pPreflight({ manifest, transport, mode });
  } finally {
    await transport.close?.();
  }
};
