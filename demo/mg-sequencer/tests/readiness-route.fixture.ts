import type { NativeMpfOwnerService } from "../src/services/mpf-native-owner/protocol.js";
import { makeTestNodeConfig } from "./helpers/test-node-config.js";

// Only the settings /readyz reads.
export const readinessNodeConfig = makeTestNodeConfig({
  READINESS_L1_PROVIDER_EVIDENCE_MAX_AGE_MS: 60_000,
  L1_PROVIDER_PREFLIGHT_TIMEOUT_MS: 1_000,
  READINESS_MAX_HEARTBEAT_AGE_MS: 60_000,
  READINESS_PENDING_POOL_MAX_TXS: 1_000,
  READINESS_PENDING_POOL_MAX_AGE_MS: 60_000,
  UNCONFIRMED_BLOCK_MAX_AGE_MS: 60_000,
  VALIDATION_WORKER_JOB_TIMEOUT_MS: 60_000,
  STATE_QUEUE_MUTATION_LEASE_MAX_HOLD_MS: 600_000,
});

export const responsiveOwner = {
  diagnostics: () =>
    Promise.resolve({
      ownerEpoch: Buffer.alloc(16, 1),
      durableRoot: "ab".repeat(32),
      cachedNodes: 0,
      cachedBytes: 0,
      activeGenerations: 0,
      generatedNodes: 0,
      generatedBytes: 0,
      rssBytes: 0,
      peakRssBytes: 0,
      childRestarts: 0,
    }),
} as unknown as NativeMpfOwnerService;
