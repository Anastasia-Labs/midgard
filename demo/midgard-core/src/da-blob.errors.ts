import { MidgardTxCodecError } from "./codec/errors.js";

export type DaWireReasonCode =
  /** A CBOR reader refused the bytes: truncated input, a non-minimal head,
   * an indefinite length or an item of the wrong major type. */
  | "malformed_cbor"
  | "trailing_bytes"
  | "wrong_item_count"
  | "unknown_entry_kind"
  | "entry_too_large"
  | "blob_too_large"
  | "blob_inner_too_large"
  | "blob_envelope"
  | "blob_count"
  | "blob_length"
  | "duplicate_blob"
  | "block_too_large"
  | "wrong_version"
  | "field_length"
  | "signer_index"
  | "gossip_message_too_large";

export class DaWireError extends Error {
  readonly reasonCode: DaWireReasonCode;
  readonly cause?: unknown;

  constructor(
    reasonCode: DaWireReasonCode,
    message: string,
    options?: { readonly cause?: unknown },
  ) {
    super(message);
    this.name = "DaWireError";
    this.reasonCode = reasonCode;
    if (options?.cause !== undefined) {
      this.cause = options.cause;
    }
  }
}

export const failDaWire = (
  reasonCode: DaWireReasonCode,
  message: string,
  options?: { readonly cause?: unknown },
): never => {
  throw new DaWireError(reasonCode, message, options);
};

/** Runs a read over untrusted bytes, reporting a CBOR reader's refusal as
 * `malformed_cbor` so callers catch one error class. */
export const readDaWire = <T>(read: () => T): T => {
  try {
    return read();
  } catch (cause) {
    if (cause instanceof MidgardTxCodecError) {
      return failDaWire("malformed_cbor", cause.message, { cause });
    }
    throw cause;
  }
};
