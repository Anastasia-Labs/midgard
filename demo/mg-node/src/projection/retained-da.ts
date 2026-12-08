import type { ProjectionReadStmts } from "./read-stmts.js";
import {
  type RetainedDaPayloadMeta,
  type RetainedDaPayloadRow,
  toBuffer,
} from "./types.js";

export const queryRetainedDaPayloadRow = (
  stmts: ProjectionReadStmts,
  headerHash: Buffer,
): RetainedDaPayloadRow | undefined => {
  const row = stmts.selectRetainedPayload.get(headerHash) as
    | {
        header_hash: Uint8Array;
        payload_sha256: Uint8Array;
        payload_cbor: Uint8Array;
      }
    | undefined;
  return row === undefined
    ? undefined
    : {
        headerHash: toBuffer(row.header_hash),
        payloadSha256: toBuffer(row.payload_sha256),
        payloadCbor: toBuffer(row.payload_cbor),
      };
};

export const queryRetainedDaPayloadMetaRow = (
  stmts: ProjectionReadStmts,
  headerHash: Buffer,
): RetainedDaPayloadMeta | undefined => {
  const row = stmts.selectRetainedPayloadMeta.get(headerHash) as
    | { payload_sha256: Uint8Array; payload_bytes: number }
    | undefined;
  return row === undefined
    ? undefined
    : {
        payloadSha256: toBuffer(row.payload_sha256),
        payloadBytes: Number(row.payload_bytes),
      };
};

export const queryRetainedDaPayloadSha256Row = (
  stmts: ProjectionReadStmts,
  headerHash: Buffer,
): Buffer | undefined => {
  const row = stmts.selectRetainedPayloadSha256.get(headerHash) as
    | { payload_sha256: Uint8Array }
    | undefined;
  return row === undefined ? undefined : toBuffer(row.payload_sha256);
};
