import { mkdir, writeFile } from "node:fs/promises";
import { dirname, join, relative } from "node:path";

import { normalizeOgmiosHttpUrl } from "@al-ft/midgard-core/ogmios-slot";
import {
  fetchKupoAncestorPoint,
  normalizeKupoHttpUrl,
  type WebSocketFactory,
} from "mg-sequencer/l1-external/kupmios-history";

import { l1ProviderFailoverEnabled } from "../environment.js";
import {
  assertLoopbackEndpoint,
  type ChainPoint,
  fetchJson,
  type FetchLike,
  joinUrl,
  type LiveEconomicTransaction,
  type LiveKupoOutput,
  type LiveTip,
  nonNegativeInteger,
  ogmiosResult,
  parseTipPoint,
  record,
} from "./e2e-state-correction-local-authority.fetch-json.js";
import {
  openOgmiosSession,
  parseKupoOutputs,
  parseOgmiosEconomicTransaction,
} from "./e2e-state-correction-local-authority.open-ogmios-session.js";
import {
  type AuthenticatedL1TxObservation,
  E2E_AUTHENTICATED_L1_TX_OBSERVATION_SCHEMA_VERSION,
} from "./e2e-state-correction-reconciliation.final-snapshot.js";
import {
  parseKupoMatches,
  parseOgmiosBlock,
  parseOgmiosTip,
  sha256,
} from "./e2e-state-correction-reconciliation.parse-kupo-matches.js";

export type RawOgmiosBlockCapture = {
  readonly raw: unknown;
  readonly blockHeight: number;
  readonly point: ChainPoint;
  readonly economicTx: LiveEconomicTransaction;
};

export type RawOgmiosTipCapture = {
  readonly raw: unknown;
  readonly tip: LiveTip;
};

/**
 * Local Kupo + Ogmios capture client used by `e2e-state-correction-run` to
 * record raw chain responses and derive digest-bound L1 observations.
 */
export interface StateCorrectionL1CaptureClient {
  fetchKupoMatches(pattern: string): Promise<unknown>;
  fetchOgmiosBlock(
    txHash: string,
    includedAt: ChainPoint,
  ): Promise<RawOgmiosBlockCapture>;
  fetchOgmiosTip(): Promise<RawOgmiosTipCapture>;
}

const TIP_READ_ATTEMPTS = 5;

const queryRawBracketedTip = async ({
  ogmiosUrl,
  fetchImpl,
  timeoutMs,
}: {
  readonly ogmiosUrl: string;
  readonly fetchImpl: FetchLike;
  readonly timeoutMs: number;
}): Promise<RawOgmiosTipCapture> => {
  const query = async (method: string): Promise<unknown> =>
    await fetchJson({
      fetchImpl,
      url: normalizeOgmiosHttpUrl(ogmiosUrl),
      timeoutMs,
      init: {
        method: "POST",
        headers: { "content-type": "application/json" },
        body: JSON.stringify({
          jsonrpc: "2.0",
          method,
          id: "midgard-state-correction-runner-tip",
        }),
      },
    });
  for (let attempt = 0; attempt < TIP_READ_ATTEMPTS; attempt += 1) {
    const before = parseTipPoint(
      await query("queryNetwork/tip"),
      "live Ogmios tip",
    );
    const height = nonNegativeInteger(
      ogmiosResult(
        await query("queryNetwork/blockHeight"),
        "live Ogmios block height",
      ),
      "live Ogmios block height",
    );
    const after = parseTipPoint(
      await query("queryNetwork/tip"),
      "live Ogmios tip",
    );
    if (before.slot === after.slot && before.blockHash === after.blockHash) {
      const tip: LiveTip = { ...before, height };
      return {
        raw: {
          jsonrpc: "2.0",
          method: "queryNetwork/tip",
          result: {
            id: tip.blockHash,
            slot: Number(tip.slot),
            height: tip.height,
          },
        },
        tip,
      };
    }
  }
  throw new Error(
    `live Ogmios tip moved during each of ${TIP_READ_ATTEMPTS.toString()} block height reads`,
  );
};

const readRawOgmiosBlock = async ({
  kupoUrl,
  ogmiosUrl,
  txHash,
  includedAt,
  fetchImpl,
  webSocketFactory,
  timeoutMs,
}: {
  readonly kupoUrl: string;
  readonly ogmiosUrl: string;
  readonly txHash: string;
  readonly includedAt: ChainPoint;
  readonly fetchImpl: FetchLike;
  readonly webSocketFactory?: WebSocketFactory;
  readonly timeoutMs: number;
}): Promise<RawOgmiosBlockCapture> => {
  const ancestor = await fetchKupoAncestorPoint({
    kupoUrl,
    slot: Number(includedAt.slot),
    fetchImpl,
    timeoutMs,
  });
  const session = await openOgmiosSession({
    ogmiosUrl,
    timeoutMs,
    ...(webSocketFactory === undefined ? {} : { webSocketFactory }),
  });
  try {
    const found = record(
      await session.request("findIntersection", {
        points: [{ slot: ancestor.slot, id: ancestor.headerHash }],
      }),
      "Ogmios intersection",
    );
    if (found.intersection === undefined) {
      throw new Error(
        `Ogmios did not accept Kupo ancestor for transaction ${txHash}`,
      );
    }
    let acknowledgedIntersection = false;
    for (let scanned = 0; scanned < 1_000; scanned += 1) {
      const next = record(
        await session.request("nextBlock", {}),
        "Ogmios nextBlock",
      );
      if (next.direction === "backward") {
        if (acknowledgedIntersection) {
          throw new Error(
            `Ogmios rolled back while capturing block for ${txHash}`,
          );
        }
        acknowledgedIntersection = true;
        scanned -= 1;
        continue;
      }
      if (next.direction !== "forward") {
        throw new Error("Ogmios nextBlock has no direction");
      }
      const block = record(next.block, "Ogmios block");
      if (block.id !== includedAt.blockHash) {
        if (
          typeof block.slot === "number" &&
          block.slot > Number(includedAt.slot)
        ) {
          throw new Error(`Ogmios passed Kupo block for ${txHash}`);
        }
        continue;
      }
      if (block.slot?.toString() !== includedAt.slot) {
        throw new Error(`Ogmios block slot disagrees with Kupo for ${txHash}`);
      }
      if (!Array.isArray(block.transactions)) {
        throw new Error(`Ogmios block has no transactions for ${txHash}`);
      }
      const transaction = block.transactions.find(
        (entry) => record(entry, "Ogmios transaction").id === txHash,
      );
      if (transaction === undefined) {
        throw new Error(`Ogmios block does not contain ${txHash}`);
      }
      const raw = {
        jsonrpc: "2.0",
        method: "nextBlock",
        result: next,
      };
      const parsedBlock = parseOgmiosBlock(
        raw,
        `captured Ogmios block ${txHash}`,
      );
      const economicTx = parseOgmiosEconomicTransaction(
        transaction,
        txHash,
        `captured Ogmios transaction ${txHash}`,
      );
      return {
        raw,
        blockHeight: parsedBlock.height,
        point: parsedBlock.point,
        economicTx,
      };
    }
    throw new Error(`Ogmios did not reach block for ${txHash}`);
  } finally {
    session.close();
  }
};

export const createLocalKupmiosL1CaptureClient = (config: {
  readonly providerFailover: string | undefined;
  readonly kupoUrl: string;
  readonly ogmiosUrl: string;
  readonly timeoutMs?: number;
  readonly fetchImpl?: FetchLike;
  readonly webSocketFactory?: WebSocketFactory;
}): StateCorrectionL1CaptureClient => {
  if (l1ProviderFailoverEnabled(config.providerFailover)) {
    throw new Error("state-correction runner forbids L1 provider failover");
  }
  assertLoopbackEndpoint(config.kupoUrl, "the local Kupo endpoint (KUPO_PORT)");
  assertLoopbackEndpoint(
    config.ogmiosUrl,
    "the local Ogmios endpoint (OGMIOS_PORT)",
  );
  const fetchImpl = config.fetchImpl ?? fetch;
  const timeoutMs = config.timeoutMs ?? 20_000;
  const kupoUrl = normalizeKupoHttpUrl(config.kupoUrl);
  const ogmiosUrl = config.ogmiosUrl;
  return {
    fetchKupoMatches: async (pattern) =>
      await fetchJson({
        fetchImpl,
        url: joinUrl(kupoUrl, `/matches/${pattern}`),
        timeoutMs,
      }),
    fetchOgmiosBlock: async (txHash, includedAt) =>
      await readRawOgmiosBlock({
        kupoUrl,
        ogmiosUrl,
        txHash,
        includedAt,
        fetchImpl,
        ...(config.webSocketFactory === undefined
          ? {}
          : { webSocketFactory: config.webSocketFactory }),
        timeoutMs,
      }),
    fetchOgmiosTip: async () =>
      await queryRawBracketedTip({ ogmiosUrl, fetchImpl, timeoutMs }),
  };
};

export const writeJsonWithSha256 = async (
  filePath: string,
  value: unknown,
): Promise<{ readonly path: string; readonly sha256: string }> => {
  await mkdir(dirname(filePath), { recursive: true });
  const serialized = `${JSON.stringify(value, null, 2)}\n`;
  await writeFile(filePath, serialized, "utf8");
  return { path: filePath, sha256: sha256(serialized) };
};

export type CapturedL1TxObservation = {
  readonly observationPath: string;
  readonly observation: AuthenticatedL1TxObservation;
  readonly inclusionHeight: number;
  readonly kupoOutputIndex: number;
  readonly kupoOutputs: readonly LiveKupoOutput[];
  readonly economicTx: LiveEconomicTransaction;
};

const sleep = (ms: number): Promise<void> =>
  new Promise((resolve) => setTimeout(resolve, ms));

export const waitForOgmiosTipDepth = async ({
  client,
  referenceHeight,
  minConfirmationDepth,
  timeoutMs,
  pollIntervalMs = 2_000,
}: {
  readonly client: StateCorrectionL1CaptureClient;
  readonly referenceHeight: number;
  readonly minConfirmationDepth: number;
  readonly timeoutMs: number;
  readonly pollIntervalMs?: number;
}): Promise<RawOgmiosTipCapture> => {
  const deadline = Date.now() + timeoutMs;
  for (;;) {
    const capture = await client.fetchOgmiosTip();
    const parsedTip = parseOgmiosTip(capture.raw, "captured Ogmios tip");
    const depth = parsedTip.height - referenceHeight + 1;
    if (depth >= minConfirmationDepth) {
      return capture;
    }
    if (Date.now() >= deadline) {
      throw new Error(
        `live Ogmios tip height ${parsedTip.height.toString()} reached confirmation depth ${depth.toString()} over block height ${referenceHeight.toString()}, below required release depth ${minConfirmationDepth.toString()}`,
      );
    }
    await sleep(pollIntervalMs);
  }
};

export const captureAuthenticatedL1Observation = async ({
  client,
  runId,
  hubOraclePolicyId,
  txHash,
  outDir,
  minConfirmationDepth,
  finalityTimeoutMs = 15 * 60_000,
  pollIntervalMs = 2_000,
}: {
  readonly client: StateCorrectionL1CaptureClient;
  readonly runId: string;
  readonly hubOraclePolicyId: string;
  readonly txHash: string;
  readonly outDir: string;
  readonly minConfirmationDepth: number;
  readonly finalityTimeoutMs?: number;
  readonly pollIntervalMs?: number;
}): Promise<CapturedL1TxObservation> => {
  const rawKupoValue = await client.fetchKupoMatches(
    `*@${txHash}?resolve_hashes`,
  );
  const parsedMatches = parseKupoMatches(
    rawKupoValue,
    `captured Kupo matches ${txHash}`,
  );
  if (parsedMatches.length === 0) {
    throw new Error(`local Kupo returned no outputs for ${txHash}`);
  }
  const kupoPoint = parsedMatches[0]!.createdAt;
  for (const match of parsedMatches) {
    if (
      match.transactionId !== txHash ||
      match.createdAt.slot !== kupoPoint.slot ||
      match.createdAt.blockHash !== kupoPoint.blockHash
    ) {
      throw new Error(
        `local Kupo returned inconsistent outputs for transaction ${txHash}`,
      );
    }
  }
  const kupoOutputs = parseKupoOutputs(
    rawKupoValue,
    `captured Kupo outputs ${txHash}`,
  );
  const blockCapture = await client.fetchOgmiosBlock(txHash, kupoPoint);
  if (
    blockCapture.point.slot !== kupoPoint.slot ||
    blockCapture.point.blockHash !== kupoPoint.blockHash
  ) {
    throw new Error(`local Kupo/Ogmios inclusion disagreement for ${txHash}`);
  }
  const tipCapture = await waitForOgmiosTipDepth({
    client,
    referenceHeight: blockCapture.blockHeight,
    minConfirmationDepth,
    timeoutMs: finalityTimeoutMs,
    pollIntervalMs,
  });
  const confirmationDepth =
    tipCapture.tip.height - blockCapture.blockHeight + 1;

  const l1Dir = join(outDir, "l1");
  const rawDir = join(l1Dir, "raw");
  const [rawKupoFile, rawBlockFile, rawTipFile] = await Promise.all([
    writeJsonWithSha256(join(rawDir, `kupo-${txHash}.json`), rawKupoValue),
    writeJsonWithSha256(
      join(rawDir, `ogmios-block-${txHash}.json`),
      blockCapture.raw,
    ),
    writeJsonWithSha256(
      join(rawDir, `ogmios-tip-${txHash}.json`),
      tipCapture.raw,
    ),
  ]);
  const observationPath = join(l1Dir, `${txHash}.json`);
  const observation: AuthenticatedL1TxObservation = {
    schemaVersion: E2E_AUTHENTICATED_L1_TX_OBSERVATION_SCHEMA_VERSION,
    runId,
    network: "Preprod",
    hubOraclePolicyId,
    txHash,
    includedAt: kupoPoint,
    observedAtTip: {
      slot: tipCapture.tip.slot,
      blockHash: tipCapture.tip.blockHash,
      confirmationDepth,
    },
    authentication: {
      source: "local-kupmios-ogmios",
      kupoResponsePath: relative(l1Dir, rawKupoFile.path),
      kupoResponseSha256: rawKupoFile.sha256,
      ogmiosBlockResponsePath: relative(l1Dir, rawBlockFile.path),
      ogmiosBlockResponseSha256: rawBlockFile.sha256,
      ogmiosTipResponsePath: relative(l1Dir, rawTipFile.path),
      ogmiosTipResponseSha256: rawTipFile.sha256,
    },
  };
  await writeJsonWithSha256(observationPath, observation);
  return {
    observationPath,
    observation,
    inclusionHeight: blockCapture.blockHeight,
    kupoOutputIndex: parsedMatches[0]!.outputIndex,
    kupoOutputs,
    economicTx: blockCapture.economicTx,
  };
};
