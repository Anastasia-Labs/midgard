import { encodeMidgardProofSubmission } from "@al-ft/midgard-core/cek-proof";
import {
  computeMidgardNativeTxId,
  decodeMidgardNativeTxFullFromCanonicalCbor,
  encodeMidgardNativeTxCanonical,
  midgardAddressFromText,
} from "@al-ft/midgard-core/codec";

import { ProviderPayloadError } from "../core/errors.js";
import { type Address, utxoOutputCbor, utxoOutRefCbor } from "../core/index.js";
import {
  isObject,
  parseSubmitTxCanonicalCbor,
} from "./payload.validate-supported-script-languages.js";
import type {
  MidgardEvaluateTxOptions,
  MidgardRedeemerBudget,
} from "./types.js";

// Match mg-node's POST /tx/evaluate limits.
const MAX_ADDITIONAL_UTXOS = 256;
const MAX_EVALUATE_JSON_BODY_BYTES = 1_048_576;

const DECIMAL = /^(?:0|[1-9][0-9]*)$/u;

export const normalizeAddressForUtxoQuery = (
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

export const submittedTxCanonicalCbor = (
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

/** Builds the `POST /tx/evaluate` request init and optional query params. */
export const buildEvaluateTxRequest = (
  txCanonicalCbor: Buffer,
  options?: MidgardEvaluateTxOptions,
): Readonly<{ init: RequestInit; params?: Record<string, string> }> => {
  const params =
    options?.head === undefined ? undefined : { head: options.head };
  const additional = options?.additionalUtxos;
  const allowLedgerFallback = options?.allowLedgerFallback === true;
  if (
    additional !== undefined &&
    additional.length > 0 &&
    (!allowLedgerFallback || additional.length <= MAX_ADDITIONAL_UTXOS)
  ) {
    const body = JSON.stringify({
      txCbor: txCanonicalCbor.toString("hex"),
      additionalUtxos: additional.map((utxo) => ({
        outref: utxoOutRefCbor(utxo).toString("hex"),
        outputCbor: utxoOutputCbor(utxo).toString("hex"),
      })),
    });
    // All values are hex, so the string length is the UTF-8 byte length.
    if (!allowLedgerFallback || body.length <= MAX_EVALUATE_JSON_BODY_BYTES) {
      return {
        init: {
          method: "POST",
          headers: { "content-type": "application/json" },
          body,
        },
        params,
      };
    }
  }
  return {
    init: {
      method: "POST",
      headers: { "content-type": "application/vnd.midgard.v1+cbor" },
      body: encodeMidgardProofSubmission({
        transactionCbor: txCanonicalCbor,
      }),
    },
    params,
  };
};

/** Parses a `POST /tx/evaluate` 200 body. */
export const parseRedeemerBudgets = (
  payload: unknown,
  endpoint: string,
): readonly MidgardRedeemerBudget[] => {
  const invalid = (detail: string) =>
    new ProviderPayloadError(endpoint, "Invalid evaluation payload", detail);
  if (!isObject(payload) || !Array.isArray(payload.redeemers)) {
    throw invalid("expected { redeemers: [...] }");
  }
  return payload.redeemers.map((entry: unknown, position) => {
    if (!isObject(entry)) throw invalid(`redeemers[${position}]`);
    const { tag, index, memory, steps } = entry;
    if (
      typeof tag !== "number" ||
      !Number.isSafeInteger(tag) ||
      tag < 0 ||
      [index, memory, steps].some(
        (value) => typeof value !== "string" || !DECIMAL.test(value),
      )
    ) {
      throw invalid(`redeemers[${position}]`);
    }
    return {
      tag,
      index: BigInt(index as string),
      memory: BigInt(memory as string),
      steps: BigInt(steps as string),
    };
  });
};
