import {
  ProviderCapabilityError,
  ProviderError,
  ProviderHttpError,
  ProviderPayloadError,
} from "../core/errors.js";
import type { TxStatus } from "../core/types.js";
import { isObject, normalizeTxIdHex, parseTxStatus } from "./payload.js";
import type { MidgardNodeTransport } from "./transport.js";

const TX_STATUS_BATCH_LIMIT = 100;

/** A tx the node acknowledged (200 or 202) and has not settled yet. */
export type AcknowledgedSubmittedTx = {
  readonly txHex: string;
  resubmitted: boolean;
};

export const readTxStatusBatch = async (
  transport: MidgardNodeTransport,
  txIds: readonly string[],
): Promise<readonly TxStatus[]> => {
  const endpoint = "/tx-status";
  const results: TxStatus[] = [];
  for (let offset = 0; offset < txIds.length; offset += TX_STATUS_BATCH_LIMIT) {
    const chunk = txIds.slice(offset, offset + TX_STATUS_BATCH_LIMIT);
    const { response, payload } = await transport.requestJson(endpoint, {
      method: "POST",
      headers: { "content-type": "application/json" },
      body: JSON.stringify({ txHashes: chunk }),
    });
    if (response.ok) {
      if (!isObject(payload) || !Array.isArray(payload.results)) {
        throw new ProviderPayloadError(
          endpoint,
          "POST /tx-status response must contain a results array",
          JSON.stringify(payload ?? null),
        );
      }
      if (payload.results.length !== chunk.length) {
        throw new ProviderPayloadError(
          endpoint,
          "POST /tx-status returned a different number of results than requested",
          `expected=${chunk.length.toString()} actual=${payload.results.length.toString()}`,
        );
      }
      for (let index = 0; index < chunk.length; index += 1) {
        const status = parseTxStatus(payload.results[index], endpoint);
        const expectedTxId = chunk[index]!;
        if (status.txId !== expectedTxId) {
          throw new ProviderPayloadError(
            endpoint,
            "POST /tx-status returned a different tx id than requested",
            `expected=${expectedTxId} actual=${status.txId}`,
          );
        }
        results.push(status);
      }
      continue;
    }
    if ([404, 405, 501].includes(response.status)) {
      throw new ProviderCapabilityError(
        endpoint,
        "POST /tx-status unavailable",
      );
    }
    throw new ProviderHttpError({
      endpoint,
      statusCode: response.status,
      message: "POST /tx-status failed",
      detail: JSON.stringify(payload ?? null),
    });
  }
  return results;
};

/**
 * Applies design D9 recovery for a single status read: returns `true` when the
 * tx was resubmitted and should be re-read from the node.
 */
export const recoverAcknowledgedTxStatus = async (
  status: TxStatus,
  acknowledged: Map<string, AcknowledgedSubmittedTx>,
  settledKinds: ReadonlySet<TxStatus["kind"]>,
  submitTx: (txHex: string) => Promise<unknown>,
): Promise<boolean> => {
  const ack = acknowledged.get(status.txId);
  if (ack === undefined) return false;
  if (settledKinds.has(status.kind)) {
    acknowledged.delete(status.txId);
    return false;
  }
  if (status.kind !== "not_found" || ack.resubmitted) return false;
  ack.resubmitted = true;
  try {
    await submitTx(ack.txHex);
    return true;
  } catch (error) {
    if (error instanceof ProviderError && error.retryable) {
      ack.resubmitted = false;
      return false;
    }
    throw error;
  }
};

export const getTxStatusesWithRecovery = async ({
  txIds,
  transport,
  acknowledged,
  settledKinds,
  submitTx,
}: {
  readonly txIds: readonly string[];
  readonly transport: MidgardNodeTransport;
  readonly acknowledged: Map<string, AcknowledgedSubmittedTx>;
  readonly settledKinds: ReadonlySet<TxStatus["kind"]>;
  readonly submitTx: (txHex: string) => Promise<unknown>;
}): Promise<readonly TxStatus[]> => {
  if (txIds.length === 0) return [];
  const normalized = txIds.map((txId) => normalizeTxIdHex(txId, "/tx-status"));
  const statuses = await readTxStatusBatch(transport, normalized);
  const resubmittedTxIds = new Set<string>();
  for (let index = 0; index < statuses.length; index += 1) {
    const status = statuses[index]!;
    if (
      await recoverAcknowledgedTxStatus(
        status,
        acknowledged,
        settledKinds,
        submitTx,
      )
    ) {
      resubmittedTxIds.add(status.txId);
    }
  }
  if (resubmittedTxIds.size === 0) return statuses;
  const refreshed = await readTxStatusBatch(transport, [...resubmittedTxIds]);
  const refreshedByTxId = new Map<string, TxStatus>();
  for (const status of refreshed) {
    refreshedByTxId.set(status.txId, status);
  }
  return statuses.map((status) => refreshedByTxId.get(status.txId) ?? status);
};
