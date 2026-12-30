import { encodeMidgardProofSubmission } from "@al-ft/midgard-core/cek-proof";

import { BenchmarkHttpClient } from "./lib/benchmark-http-client.mjs";
import {
  extractHistogram,
  extractMetricValue,
  sleep,
  sumMetricSeries,
} from "./throughput-valid-stress.create-runtime-sampler.mjs";
import {
  clientActiveMax,
  clientIpSpread,
  fanoutStatusTimeoutMs,
  httpConnections,
  httpPipelining,
  httpTimeoutMs,
  metricsEndpoint,
  retry503,
  retryDelayMs,
  scenarioClass,
  setHttpConnections,
  submitEndpoint,
  submitSocketPath,
  txStatusRetries,
  txStatusRetryDelayMs,
} from "./throughput-valid-stress.settings.mjs";

const benchmarkHttpClient = () =>
  new BenchmarkHttpClient({
    connections: httpConnections,
    pipelining: httpPipelining,
    timeoutMs: httpTimeoutMs,
    ...(submitSocketPath !== null
      ? {
          socketPath: submitSocketPath,
          socketOrigin: submitEndpoint,
          clientSpread: clientIpSpread,
          clientActiveMax,
        }
      : clientIpSpread !== null
        ? {
            localAddressOrigin: submitEndpoint,
            clientSpread: clientIpSpread,
            clientActiveMax,
          }
        : {}),
  });

export let httpClient = benchmarkHttpClient();

export const rebuildHttpClient = async ({ connections }) => {
  await httpClient.close();
  setHttpConnections(connections);
  httpClient = benchmarkHttpClient();
};

/**
 * Fetches raw Prometheus metrics text from the node.
 */
const fetchMetricsText = async () => {
  const resp = await httpClient.request(metricsEndpoint);
  if (!resp.ok) {
    throw new Error(`metrics endpoint returned ${resp.status}`);
  }
  return resp.body;
};

const metricSpecs = {
  submit: ["tx_count_total", "tx_count"],
  accept: ["validation_accept_count_total", "validation_accept_count"],
  reject: ["validation_reject_count_total", "validation_reject_count"],
  mempoolTx: ["mempool_tx_count"],
  validationQueueDepth: ["validation_queue_depth"],
  validationBatchSize: ["validation_batch_size"],
  validationPhaseBLatencyMs: ["validation_phase_b_latency_ms"],
  validationBatchDurationCount: ["validation_batch_duration_count"],
  validationBatchDurationSum: ["validation_batch_duration_sum"],
  validationPhaseBDurationCount: ["validation_phase_b_duration_count"],
  validationPhaseBDurationSum: ["validation_phase_b_duration_sum"],
  submitHandlerLatencyCount: ["submit_handler_latency_count"],
  submitHandlerLatencySum: ["submit_handler_latency_sum"],
  commitBlock: ["commit_block_count_total", "commit_block_count"],
  commitBlockTx: ["commit_block_tx_count_total", "commit_block_tx_count"],
  commitBlockNumTx: ["commit_block_num_tx_count"],
  mempoolOldestTxAgeMs: ["mempool_oldest_tx_age_ms"],
  commitWorkerDurationCount: ["commit_worker_duration_count"],
  commitWorkerDurationSum: ["commit_worker_duration_sum"],
  mergeBlock: ["merge_block_count_total", "merge_block_count"],
  mergeFailure: ["merge_failure_count_total", "merge_failure_count"],
  mergeDurationCount: ["merge_duration_count"],
  mergeDurationSum: ["merge_duration_sum"],
  blocksInQueue: ["blocks_in_queue"],
  unconfirmedSubmittedBlockPending: ["unconfirmed_submitted_block_pending"],
  unconfirmedSubmittedBlockAgeMs: ["unconfirmed_submitted_block_age_ms"],
};

const requiredStageMetricKeys = [
  "submit",
  "accept",
  "reject",
  "validationQueueDepth",
];

export const metricMissingKeys = (counters, keys = requiredStageMetricKeys) =>
  keys.filter((key) => counters.metricNames?.[key] === null);

/**
 * Fetches and parses the counters used by the workload monitor.
 */
export const readCounters = async () => {
  const text = await fetchMetricsText();
  const counters = { metricNames: {}, missingMetrics: [], histograms: {} };
  for (const [key, names] of Object.entries(metricSpecs)) {
    const extracted = extractMetricValue(text, names);
    counters[key] = extracted.value;
    counters.metricNames[key] = extracted.name;
    if (extracted.name === null) {
      counters.missingMetrics.push({ key, names });
    }
  }
  counters.submitRefusal = sumMetricSeries(text, [
    "submit_refusal_count_total",
    "submit_refusal_count",
  ]);
  counters.histograms.submitHandlerLatency = extractHistogram(
    text,
    "submit_handler_latency",
  );
  counters.histograms.validationBatchDuration = extractHistogram(
    text,
    "validation_batch_duration",
  );
  counters.histograms.validationPhaseBDuration = extractHistogram(
    text,
    "validation_phase_b_duration",
  );
  counters.histograms.commitWorkerDuration = extractHistogram(
    text,
    "commit_worker_duration",
  );
  counters.histograms.mergeDuration = extractHistogram(text, "merge_duration");
  counters.l1TipSlot = null;
  if (scenarioClass === "B") {
    try {
      const readiness = await httpClient.request(`${submitEndpoint}/readyz`);
      if (readiness.ok) {
        const body = readiness.json();
        const slot = Number(body?.localLedgerSlot?.currentSlot);
        counters.l1TipSlot = Number.isFinite(slot) ? slot : null;
      }
    } catch {
      counters.l1TipSlot = null;
    }
  }
  return counters;
};

/**
 * Fetches spendable UTxOs for a wallet address (from `MIDGARD_READ_URL` when
 * reads are served by `mg-node` separately from `mg-sequencer`).
 */
const readEndpoint = () =>
  (process.env.MIDGARD_READ_URL ?? submitEndpoint).replace(/\/+$/u, "");

export const fetchUtxos = async (address) => {
  const resp = await httpClient.request(
    `${readEndpoint()}/utxos?address=${encodeURIComponent(address)}`,
  );
  if (!resp.ok) {
    throw new Error(`utxos endpoint returned ${resp.status} for ${address}`);
  }
  const body = resp.json();
  if (!Array.isArray(body.utxos)) {
    return [];
  }
  return /** @type {NodeUtxo[]} */ (body.utxos);
};

/**
 * Fetches transaction status information from the node.
 */
export const fetchTxStatus = async (txIdHex) => {
  let attempt = 0;
  while (attempt <= txStatusRetries) {
    try {
      const resp = await httpClient.request(
        `${readEndpoint()}/tx-status?tx_hash=${encodeURIComponent(txIdHex)}`,
      );
      if (!resp.ok && resp.status !== 404) {
        if (
          (resp.status === 429 || resp.status === 503) &&
          attempt < txStatusRetries
        ) {
          attempt += 1;
          await sleep(txStatusRetryDelayMs);
          continue;
        }
        throw new Error(
          `tx-status endpoint returned ${resp.status} for ${txIdHex}`,
        );
      }
      let body = {};
      try {
        body = resp.json();
      } catch {
        // Keep fallback behavior below.
      }
      if (typeof body?.status === "string") {
        return body.status;
      }
      return resp.status === 404 ? "not_found" : "unknown";
    } catch (error) {
      if (attempt >= txStatusRetries) {
        throw error;
      }
      attempt += 1;
      await sleep(txStatusRetryDelayMs);
    }
  }
  return "unknown";
};

/**
 * Submits a CBOR transaction hex payload to the node.
 */
export const submitTxHex = async (
  txHex,
  {
    retryLimit = retry503,
    expectedTxIdHex = null,
    calibrationMode = false,
    endpoint = submitEndpoint,
  } = {},
) => {
  let attempt = 0;
  const attempts = [];
  while (attempt <= retryLimit) {
    const bodyBytes = encodeMidgardProofSubmission({
      transactionCbor: Buffer.from(txHex, "hex"),
    });
    const resp = await httpClient.request(`${endpoint}/submit`, {
      method: "POST",
      headers: { "content-type": "application/vnd.midgard.v1+cbor" },
      body: bodyBytes,
    });
    attempts.push({
      status: resp.status,
      ok: resp.ok,
      latencyMs: resp.latencyMs,
    });

    let responseTxId = null;
    try {
      const parsed = resp.json();
      responseTxId =
        typeof parsed?.txId === "string" ? parsed.txId.toLowerCase() : null;
    } catch {
      responseTxId = null;
    }

    if (
      resp.ok &&
      !calibrationMode &&
      expectedTxIdHex !== null &&
      responseTxId !== null &&
      responseTxId !== expectedTxIdHex
    ) {
      return {
        ok: false,
        status: resp.status,
        body: resp.body,
        latencyMs: resp.latencyMs,
        attempts,
        physicalAttemptCount: attempts.length,
        responseTxId,
        error: "duplicate_or_mismatched_response",
      };
    }

    if (resp.ok) {
      return {
        ok: true,
        status: resp.status,
        latencyMs: resp.latencyMs,
        attempts,
        physicalAttemptCount: attempts.length,
        responseTxId,
      };
    }

    const body = resp.body;
    if ((resp.status === 503 || resp.status === 429) && attempt < retryLimit) {
      attempt += 1;
      await sleep(retryDelayMs);
      continue;
    }

    return {
      ok: false,
      status: resp.status,
      body,
      latencyMs: resp.latencyMs,
      attempts,
      physicalAttemptCount: attempts.length,
      responseTxId,
    };
  }

  return {
    ok: false,
    status: 0,
    body: "retry loop exhausted",
    latencyMs: 0,
    attempts,
    physicalAttemptCount: attempts.length,
  };
};

/**
 * Waits until a transaction has passed validation or failed.
 */
export const waitForAcceptedTx = async (txIdHex, label) => {
  const startedAt = Date.now();
  while (Date.now() - startedAt <= fanoutStatusTimeoutMs) {
    const status = await fetchTxStatus(txIdHex);
    if (
      status === "accepted" ||
      status === "pending_commit" ||
      status === "committed"
    ) {
      return status;
    }
    if (status === "rejected") {
      throw new Error(`${label} ${txIdHex} was rejected`);
    }
    await sleep(txStatusRetryDelayMs);
  }
  throw new Error(
    `${label} ${txIdHex} did not reach accepted status within ${fanoutStatusTimeoutMs}ms`,
  );
};

export const closeHttpClient = async () => {
  await httpClient.close();
};
