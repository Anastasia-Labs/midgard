import { encodeMidgardProofSubmission } from "@al-ft/midgard-core/cek-proof";
import {
  computeMidgardNativeTxId,
  decodeMidgardNativeTxFullFromCanonicalCbor,
  encodeMidgardNativeTxCanonical,
  midgardAddressFromText,
} from "@al-ft/midgard-core/codec";

import {
  ProviderCapabilityError,
  ProviderHttpError,
  ProviderPayloadError,
} from "./core/errors.js";
import type {
  Address,
  MidgardProtocolParameters,
  MidgardUtxo,
  OutRef,
  SubmitAdmissionStatus,
  SubmitTxResult,
  TxStatus,
} from "./core/index.js";
import { normalizeOutRef } from "./core/out-ref.js";
import { fetchBlocksPage } from "./provider/blocks.js";
import {
  protocolInfoToParameters,
  requestedOutRefLabels,
  requireBatchUtxosByOutRefs,
  requireUtxoByOutRef,
} from "./provider/convenience.js";
import {
  providerDiagnostics,
  trimTrailingSlash,
} from "./provider/diagnostics.js";
import {
  isObject,
  normalizeTxIdHex,
  parseProtocolInfo,
  parseRedeemerBudgets,
  parseSubmitTxCanonicalCbor,
  parseSubmitTxResult,
  parseTxStatus,
  parseUtxoResponse,
  parseUtxosResponse,
  txOutRefCborHex,
} from "./provider/payload.js";
import {
  MidgardNodeTransport,
  unavailableProtocolInfoStatuses,
} from "./provider/transport.js";
import {
  getTxStatusesWithRecovery,
  recoverAcknowledgedTxStatus,
} from "./provider/tx-status-batch.js";
import type {
  MidgardBlocksPage,
  MidgardBlocksQueryOptions,
  MidgardNodeProviderOptions,
  MidgardProtocolInfo,
  MidgardProvider,
  MidgardRedeemerBudget,
  ProviderDiagnostics,
} from "./provider/types.js";
import { fetchAddressUtxos } from "./provider/utxos.js";

export type {
  MidgardBlocksPage,
  MidgardBlocksQueryOptions,
  MidgardBlockSummary,
  MidgardFetch,
  MidgardNodeProviderOptions,
  MidgardProtocolInfo,
  MidgardProvider,
  MidgardRedeemerBudget,
  ProtocolScriptLanguage,
  ProviderDiagnostics,
} from "./provider/types.js";

const midgardNodeProviderConstructorToken = Symbol(
  "MidgardNodeProvider.constructor",
);

/** How many acknowledged txs a provider keeps the bytes of, to resubmit one
 * the node lost; the oldest is forgotten first. */
const ACKNOWLEDGED_TX_CAPACITY = 1_024;

/** A tx the node acknowledged (200 or 202) and has not settled yet. */
type AcknowledgedTx = {
  readonly txHex: string;
  resubmitted: boolean;
};

/** A `/tx-status` answer after which the node keeps the tx for good. */
const settledTxStatusKinds: ReadonlySet<TxStatus["kind"]> = new Set([
  "accepted",
  "pending_commit",
  "committed",
  "rejected",
]);

/** The admission status a spent-input refusal resolves to, for each
 * `/tx-status` answer that means the node already holds the tx itself. */
const heldTxAdmissionStatus: Partial<
  Record<TxStatus["kind"], SubmitAdmissionStatus>
> = {
  queued: "queued",
  validating: "validating",
  accepted: "accepted",
  pending_commit: "accepted",
  committed: "accepted",
};

const normalizeAddressForUtxoQuery = (
  address: Address,
  endpoint: string,
): Address => {
  try {
    const normalized = address.trim();
    midgardAddressFromText(normalized);
    return normalized;
  } catch (cause) {
    throw new ProviderPayloadError(
      endpoint,
      "address must be a canonical Midgard address",
      cause instanceof Error ? cause.message : String(cause),
    );
  }
};

const submittedTxCanonicalCbor = (
  txCanonicalCborHex: string,
  endpoint: string,
  maxSubmitTxCborBytes: number,
): { readonly txCanonicalCbor: Buffer; readonly txId: string } => {
  const txCanonicalCbor = parseSubmitTxCanonicalCbor(
    txCanonicalCborHex,
    endpoint,
    maxSubmitTxCborBytes,
  );
  try {
    const tx = decodeMidgardNativeTxFullFromCanonicalCbor(txCanonicalCbor);
    if (!encodeMidgardNativeTxCanonical(tx).equals(txCanonicalCbor)) {
      throw new Error("transaction CBOR is not canonical");
    }
    return {
      txCanonicalCbor,
      txId: computeMidgardNativeTxId(tx).toString("hex"),
    };
  } catch (cause) {
    throw new ProviderPayloadError(
      endpoint,
      "tx_canonical_cbor must be a canonical Midgard native transaction",
      cause instanceof Error ? cause.message : String(cause),
    );
  }
};

export class MidgardNodeProvider implements MidgardProvider {
  readonly endpoint: string;
  private readonly transport: MidgardNodeTransport;
  private protocolInfoSource: ProviderDiagnostics["protocolInfoSource"] =
    "unknown";
  private cachedProtocolInfo?: MidgardProtocolInfo;
  private cachedProtocolInfoAtMs = 0;
  private protocolInfoInFlight?: Promise<MidgardProtocolInfo>;
  /** Acknowledged txs by id, oldest first (design D9: a 202 means accepted,
   * not stored, so the node can lose one). */
  private readonly acknowledged = new Map<string, AcknowledgedTx>();

  private constructor(
    options: MidgardNodeProviderOptions,
    token?: typeof midgardNodeProviderConstructorToken,
  ) {
    if (token !== midgardNodeProviderConstructorToken) {
      throw new ProviderCapabilityError(
        "constructor",
        "Use MidgardNodeProvider.create() so protocol-info is checked before use",
      );
    }
    this.endpoint = trimTrailingSlash(options.endpoint);
    this.transport = new MidgardNodeTransport(
      this.endpoint,
      options.fetch ?? fetch,
    );
  }

  static async create(
    options: MidgardNodeProviderOptions,
  ): Promise<MidgardNodeProvider> {
    const provider = new MidgardNodeProvider(
      options,
      midgardNodeProviderConstructorToken,
    );
    await provider.getProtocolInfo();
    return provider;
  }

  diagnostics(): ProviderDiagnostics {
    return providerDiagnostics({
      endpoint: this.endpoint,
      protocolInfoSource: this.protocolInfoSource,
    });
  }

  async getProtocolInfo(): Promise<MidgardProtocolInfo> {
    const endpoint = "/protocol-info";
    const { response, payload } = await this.transport.requestJson(endpoint);
    if (!response.ok) {
      if (unavailableProtocolInfoStatuses.has(response.status)) {
        throw new ProviderCapabilityError(
          endpoint,
          "GET /protocol-info is required but unavailable",
        );
      }
      throw new ProviderHttpError({
        endpoint,
        statusCode: response.status,
        message: "GET /protocol-info failed",
        detail: JSON.stringify(payload ?? null),
      });
    }
    const protocolInfo = parseProtocolInfo(payload, endpoint);
    this.protocolInfoSource = "node";
    this.cachedProtocolInfo = protocolInfo;
    this.cachedProtocolInfoAtMs = Date.now();
    return protocolInfo;
  }

  private async staticProtocolInfo(): Promise<MidgardProtocolInfo> {
    if (
      this.cachedProtocolInfo !== undefined &&
      Date.now() - this.cachedProtocolInfoAtMs < 60_000
    ) {
      return this.cachedProtocolInfo;
    }
    this.protocolInfoInFlight ??= this.getProtocolInfo().finally(() => {
      this.protocolInfoInFlight = undefined;
    });
    return this.protocolInfoInFlight;
  }

  async getProtocolParameters(): Promise<MidgardProtocolParameters> {
    return protocolInfoToParameters(await this.staticProtocolInfo());
  }

  async getCurrentSlot(): Promise<bigint> {
    return (await this.getProtocolInfo()).currentSlot;
  }

  async blocks(
    options?: MidgardBlocksQueryOptions,
  ): Promise<MidgardBlocksPage> {
    return fetchBlocksPage(this.transport, options);
  }

  async getUtxos(address: Address): Promise<readonly MidgardUtxo[]> {
    const endpoint = "/utxos";
    const requestedAddress = normalizeAddressForUtxoQuery(address, endpoint);
    return fetchAddressUtxos(this.transport, requestedAddress, endpoint);
  }

  async getUtxoByOutRef(outRef: OutRef): Promise<MidgardUtxo | undefined> {
    const endpoint = "/utxo";
    const requestedOutRef = normalizeOutRef(outRef);
    const { response, payload } = await this.transport.requestJson(
      endpoint,
      undefined,
      {
        txOutRef: txOutRefCborHex(requestedOutRef),
      },
    );
    if (response.status === 404) {
      return undefined;
    }
    if (!response.ok) {
      throw new ProviderHttpError({
        endpoint,
        statusCode: response.status,
        message: "GET /utxo failed",
        detail: JSON.stringify(payload ?? null),
      });
    }
    return requireUtxoByOutRef(
      parseUtxoResponse(payload, endpoint),
      requestedOutRef,
      endpoint,
    );
  }

  async getUtxosByOutRefs(
    outRefs: readonly OutRef[],
  ): Promise<readonly MidgardUtxo[]> {
    const endpoint = "/utxos?by-outrefs";
    const requestedLabels = requestedOutRefLabels(outRefs, endpoint);
    const { response, payload } = await this.transport.requestJson(
      "/utxos",
      {
        method: "POST",
        headers: { "content-type": "application/json" },
        body: JSON.stringify([...requestedLabels]),
      },
      {
        "by-outrefs": "",
      },
    );
    if (!response.ok) {
      throw new ProviderHttpError({
        endpoint,
        statusCode: response.status,
        message: "POST /utxos?by-outrefs failed",
        detail: JSON.stringify(payload ?? null),
      });
    }
    return requireBatchUtxosByOutRefs(
      parseUtxosResponse(
        payload,
        endpoint,
        "POST /utxos?by-outrefs response must contain an utxos array",
      ),
      requestedLabels,
      endpoint,
    );
  }

  async submitTx(txCanonicalCborHex: string): Promise<SubmitTxResult> {
    const endpoint = "/submit";
    const protocolInfo = await this.staticProtocolInfo();
    const submittedTx = submittedTxCanonicalCbor(
      txCanonicalCborHex,
      endpoint,
      protocolInfo.submissionLimits.maxSubmitTxCborBytes,
    );
    const body = encodeMidgardProofSubmission({
      transactionCbor: submittedTx.txCanonicalCbor,
    });
    const { response, payload } = await this.transport.requestJson(endpoint, {
      method: "POST",
      headers: {
        "content-type": "application/vnd.midgard.v1+cbor",
      },
      body,
    });
    if (
      response.status === 409 &&
      isObject(payload) &&
      payload.error === "E_INPUT_SPENT"
    ) {
      // The tx may itself be the one that spent the input: the node holds
      // it already, so the refusal is not a failure (design D6, D9).
      const status = await this.readTxStatus(submittedTx.txId);
      const held = heldTxAdmissionStatus[status.kind];
      if (held !== undefined) {
        this.remember(submittedTx.txId, txCanonicalCborHex);
        return {
          txId: submittedTx.txId,
          status: held,
          httpStatus: 200,
          duplicate: true,
        };
      }
    }
    if (response.status !== 200 && response.status !== 202) {
      const message = isObject(payload)
        ? typeof payload.error === "string"
          ? payload.error
          : `POST /submit failed with status ${response.status.toString()}`
        : `POST /submit failed with status ${response.status.toString()}`;
      throw new ProviderHttpError({
        endpoint,
        statusCode: response.status,
        message,
        detail: JSON.stringify(payload ?? null),
        retryable: response.status === 503 || response.status >= 500,
      });
    }
    const admission = parseSubmitTxResult(payload, response.status, endpoint);
    if (admission.txId !== submittedTx.txId) {
      throw new ProviderPayloadError(
        endpoint,
        "POST /submit returned a different tx id than the submitted tx",
        `expected=${submittedTx.txId} actual=${admission.txId}`,
      );
    }
    this.remember(submittedTx.txId, txCanonicalCborHex);
    return admission;
  }

  private remember(txId: string, txHex: string): void {
    if (this.acknowledged.has(txId)) return;
    this.acknowledged.set(txId, { txHex, resubmitted: false });
    if (this.acknowledged.size > ACKNOWLEDGED_TX_CAPACITY) {
      const oldest = this.acknowledged.keys().next();
      if (oldest.done !== true) this.acknowledged.delete(oldest.value);
    }
  }

  async evaluateTx(
    txCanonicalCborHex: string,
  ): Promise<readonly MidgardRedeemerBudget[]> {
    const endpoint = "/tx/evaluate";
    const protocolInfo = await this.staticProtocolInfo();
    const draft = submittedTxCanonicalCbor(
      txCanonicalCborHex,
      endpoint,
      protocolInfo.submissionLimits.maxSubmitTxCborBytes,
    );
    const { response, payload } = await this.transport.requestJson(endpoint, {
      method: "POST",
      headers: { "content-type": "application/vnd.midgard.v1+cbor" },
      body: encodeMidgardProofSubmission({
        transactionCbor: draft.txCanonicalCbor,
      }),
    });
    if (response.status !== 200) {
      const detail = isObject(payload)
        ? [payload.error, payload.detail]
            .filter((part) => typeof part === "string")
            .join(": ")
        : "";
      throw new ProviderHttpError({
        endpoint,
        statusCode: response.status,
        message:
          detail.length > 0
            ? detail
            : `POST ${endpoint} failed with status ${response.status.toString()}`,
        detail: JSON.stringify(payload ?? null),
        retryable: response.status === 503 || response.status >= 500,
      });
    }
    return parseRedeemerBudgets(payload, endpoint);
  }

  /**
   * Reads `/tx-status`. A tx this provider submitted that the node
   * acknowledged and then reports `not_found` was lost before the node
   * stored it (design D9): it is resubmitted once, and the status read
   * again. A resubmission that fails retryably (503, transport) is tried
   * again on the next read; any other failure is thrown.
   */
  async getTxStatus(txId: string): Promise<TxStatus> {
    const status = await this.readTxStatus(txId);
    const resubmitted = await recoverAcknowledgedTxStatus(
      status,
      this.acknowledged,
      settledTxStatusKinds,
      (txHex) => this.submitTx(txHex),
    );
    return resubmitted ? this.readTxStatus(txId) : status;
  }

  async getTxStatuses(txIds: readonly string[]): Promise<readonly TxStatus[]> {
    return getTxStatusesWithRecovery({
      txIds,
      transport: this.transport,
      acknowledged: this.acknowledged,
      settledKinds: settledTxStatusKinds,
      submitTx: (txHex) => this.submitTx(txHex),
    });
  }

  private async readTxStatus(txId: string): Promise<TxStatus> {
    const endpoint = "/tx-status";
    const requestedTxId = normalizeTxIdHex(txId, endpoint);
    const { response, payload } = await this.transport.requestJson(
      endpoint,
      undefined,
      {
        tx_hash: requestedTxId,
      },
    );
    const hasNotFoundStatus =
      response.status === 404 &&
      isObject(payload) &&
      payload.status === "not_found";
    if (response.ok || hasNotFoundStatus) {
      const status = parseTxStatus(payload, endpoint);
      if (status.txId !== requestedTxId) {
        throw new ProviderPayloadError(
          endpoint,
          "GET /tx-status returned a different tx id than requested",
          `expected=${requestedTxId} actual=${status.txId}`,
        );
      }
      return status;
    }
    if ([404, 405, 501].includes(response.status)) {
      throw new ProviderCapabilityError(endpoint, "GET /tx-status unavailable");
    }
    throw new ProviderHttpError({
      endpoint,
      statusCode: response.status,
      message: "GET /tx-status failed",
      detail: JSON.stringify(payload ?? null),
    });
  }
}
