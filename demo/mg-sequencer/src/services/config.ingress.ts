import { availableParallelism } from "node:os";

import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import { SUBMIT_BATCH_HTTP_BODY_MAX_BYTES } from "@al-ft/midgard-core/submit-batch";
import { Config } from "effect";

import { SUBMIT_HTTP_BODY_MAX_BYTES } from "../commands/http/submission-capacity.js";
import {
  DEFAULT_PENDING_POOL_MAX_BYTES,
  DEFAULT_PENDING_POOL_MAX_TXS,
  readinessPendingPoolLimit,
} from "./config.admission-backlog.js";
import { httpIngressConfig } from "./config.http-proxy-peers.js";
import { l2TxPeersConfig } from "./config.l2-tx-peers.js";
import { p2pNodeConfig } from "./config.p2p.js";
import {
  integerConfig,
  positiveSafeIntegerConfig,
  stringConfig,
} from "./config.parse.js";
import { softFeedRelayPeersConfig } from "./config.soft-feed.js";

export const DEFAULT_SUBMIT_INGRESS_WORKER_QUEUE = 512;
export const SUBMIT_INGRESS_MIN_IN_FLIGHT_BYTES = Math.max(
  SUBMIT_HTTP_BODY_MAX_BYTES,
  SUBMIT_BATCH_HTTP_BODY_MAX_BYTES,
);
export const defaultSubmitIngressWorkerPoolSize = (cpuCount: number): number =>
  Math.max(4, Math.min(32, cpuCount - 2));

/**
 * What the node serves and takes in: its HTTP API, the L2 peers it shares
 * transactions with, submission ingress and the pending pool,
 * readiness and telemetry.
 */
export const ingressConfig = Config.all([
  Config.all({
    PORT: integerConfig("PORT", 3000),
    /** The other operators' libp2p multiaddrs this node shares accepted L2
     * transactions with (`config.l2-tx-peers.ts`); empty turns sharing off. */
    L2_TX_PEERS: l2TxPeersConfig,
    /** Dedicated Tier-1 soft-feed relay multiaddrs (`config.soft-feed.ts`). */
    SOFT_FEED_RELAY_PEERS: softFeedRelayPeersConfig,
    PENDING_POOL_MAX_TXS: integerConfig(
      "PENDING_POOL_MAX_TXS",
      DEFAULT_PENDING_POOL_MAX_TXS,
    ),
    PENDING_POOL_MAX_BYTES: positiveSafeIntegerConfig(
      "PENDING_POOL_MAX_BYTES",
      DEFAULT_PENDING_POOL_MAX_BYTES,
    ),
    SUBMIT_INGRESS_MAX_CONCURRENCY: positiveSafeIntegerConfig(
      "SUBMIT_INGRESS_MAX_CONCURRENCY",
      4,
    ),
    /** Threads of the submit check pool (`services/submit-check-pool.ts`),
     * which checks `/submit`, `/submit/batch` and peer gossip alike: sized for cluster TPS. */
    SUBMIT_INGRESS_WORKER_POOL_SIZE: positiveSafeIntegerConfig(
      "SUBMIT_INGRESS_WORKER_POOL_SIZE",
      defaultSubmitIngressWorkerPoolSize(availableParallelism()),
    ),
    /** `/submit` requests read, queued for or in a submit check worker at
     * once, and the HTTP ingress's in-flight bound for `/submit`; past it a
     * request is answered 503. */
    SUBMIT_INGRESS_WORKER_QUEUE: positiveSafeIntegerConfig(
      "SUBMIT_INGRESS_WORKER_QUEUE",
      DEFAULT_SUBMIT_INGRESS_WORKER_QUEUE,
    ),
    /** Body bytes `/submit` requests hold while read, queued for or in a
     * submit check worker; a peer request's bytes are bounded on their own.
     * At least one largest submission body must fit. */
    SUBMIT_INGRESS_MAX_IN_FLIGHT_BYTES: integerConfig(
      "SUBMIT_INGRESS_MAX_IN_FLIGHT_BYTES",
      MIDGARD_CONSENSUS_LIMITS.maxDaPayloadBytes,
    ).pipe(
      Config.mapAttempt((value) => {
        if (
          !Number.isSafeInteger(value) ||
          value < SUBMIT_INGRESS_MIN_IN_FLIGHT_BYTES
        ) {
          throw new Error(
            `SUBMIT_INGRESS_MAX_IN_FLIGHT_BYTES must be a safe integer at least ${SUBMIT_INGRESS_MIN_IN_FLIGHT_BYTES.toString()}`,
          );
        }
        return value;
      }),
    ),
    MAX_SUBMIT_TX_CBOR_BYTES: integerConfig(
      "MAX_SUBMIT_TX_CBOR_BYTES",
      MIDGARD_CONSENSUS_LIMITS.maxTxCanonicalCborBytes,
    ).pipe(
      Config.mapAttempt((value) => {
        if (
          !Number.isSafeInteger(value) ||
          value <= 0 ||
          value > MIDGARD_CONSENSUS_LIMITS.maxTxCanonicalCborBytes
        ) {
          throw new Error(
            `MAX_SUBMIT_TX_CBOR_BYTES must be between 1 and ${MIDGARD_CONSENSUS_LIMITS.maxTxCanonicalCborBytes.toString()}`,
          );
        }
        return value;
      }),
    ),
    READINESS_MAX_HEARTBEAT_AGE_MS: integerConfig(
      "READINESS_MAX_HEARTBEAT_AGE_MS",
      120_000,
    ),
    READINESS_L1_PROVIDER_EVIDENCE_MAX_AGE_MS: positiveSafeIntegerConfig(
      "READINESS_L1_PROVIDER_EVIDENCE_MAX_AGE_MS",
      30_000,
    ),
    READINESS_PENDING_POOL_MAX_AGE_MS: integerConfig(
      "READINESS_PENDING_POOL_MAX_AGE_MS",
      120_000,
    ),
    PROM_METRICS_PORT: integerConfig("PROM_METRICS_PORT", 9464),
    OLTP_EXPORTER_URL: stringConfig(
      "OLTP_EXPORTER_URL",
      "http://0.0.0.0:4318/v1/traces",
    ),
  }),
  httpIngressConfig,
  p2pNodeConfig,
]).pipe(
  Config.map(([settings, httpIngress, p2pNode]) => ({
    ...settings,
    ...httpIngress,
    ...p2pNode,
    READINESS_PENDING_POOL_MAX_TXS: readinessPendingPoolLimit(
      settings.PENDING_POOL_MAX_TXS,
    ),
  })),
);
