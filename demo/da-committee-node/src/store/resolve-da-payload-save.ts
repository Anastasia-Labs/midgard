import type { PoolClient } from "pg";

import {
  type DaPayloadRecord,
  type DaStoredPayloadRecord,
} from "../domain.da-payload-record.js";
import { parseDaStoredPayloadRecord } from "../domain.parse-da-stored-payload-record.js";
import { daPayloadBytes, hasPayloadBytes } from "../store.committee-store.js";
import { withDerivedPayloadFetchStatus } from "../store.parse-decision-outbox-record.js";
import {
  hydrateDaPayloadRecord,
  type JsonRecordRow,
  updateDaPayloadMetadataOnlyWithClient,
  upsertDaPayloadWithClient,
} from "./postgres.assert-postgres-decision-retry.js";

const terminalPayloadStatuses = new Set<DaPayloadRecord["validationStatus"]>([
  "verified",
  "malformed_da",
  "root_mismatch",
  "conflicted",
]);

export const resolveDaPayloadSave = (
  existing: DaStoredPayloadRecord | undefined,
  record: DaStoredPayloadRecord,
): DaStoredPayloadRecord => {
  if (existing === undefined) {
    return withDerivedPayloadFetchStatus(record);
  }
  if (hasPayloadBytes(existing) && !hasPayloadBytes(record)) {
    return existing;
  }
  if (
    hasPayloadBytes(existing) &&
    hasPayloadBytes(record) &&
    existing.payloadSha256 !== record.payloadSha256
  ) {
    return {
      ...withDerivedPayloadFetchStatus(record),
      validationStatus: "conflicted",
      conflictStatus: "conflicting_bytes",
      validationError: `payload bytes conflict with existing sha256 ${existing.payloadSha256}`,
    };
  }
  if (
    hasPayloadBytes(existing) &&
    hasPayloadBytes(record) &&
    existing.payloadSha256 === record.payloadSha256 &&
    terminalPayloadStatuses.has(existing.validationStatus) &&
    !terminalPayloadStatuses.has(record.validationStatus)
  ) {
    return existing;
  }
  return withDerivedPayloadFetchStatus(record);
};

export const saveDaPayloadWithClient = async (
  client: PoolClient,
  record: DaPayloadRecord,
): Promise<DaStoredPayloadRecord> => {
  const canonical = parseDaStoredPayloadRecord(record);
  const incomingHasBytes = hasPayloadBytes(canonical);
  const result = await client.query<
    JsonRecordRow & { readonly has_payload_cbor?: boolean }
  >(
    incomingHasBytes
      ? "SELECT header_hash, record, (payload_cbor IS NOT NULL AND octet_length(payload_cbor) > 0) AS has_payload_cbor FROM committee_da_payloads WHERE header_hash = $1 FOR UPDATE"
      : "SELECT header_hash, record, payload_cbor FROM committee_da_payloads WHERE header_hash = $1 FOR UPDATE",
    [canonical.headerHash],
  );
  const row = result.rows[0];
  const existingHasBinary = row?.has_payload_cbor === true;
  let existing: DaStoredPayloadRecord | undefined;
  if (row !== undefined) {
    let existingBytes: Buffer | Uint8Array | null | undefined =
      row.payload_cbor;
    if (incomingHasBytes) {
      if (!existingHasBinary) {
        existingBytes = null;
      } else {
        const storedSha256 =
          typeof row.record === "object" &&
          row.record !== null &&
          typeof (row.record as Record<string, unknown>).payloadSha256 ===
            "string"
            ? ((row.record as Record<string, unknown>).payloadSha256 as string)
            : undefined;
        if (storedSha256 === canonical.payloadSha256) {
          existingBytes = daPayloadBytes(canonical);
        } else {
          const bytesResult = await client.query<{
            readonly payload_cbor: Buffer | null;
          }>(
            "SELECT payload_cbor FROM committee_da_payloads WHERE header_hash = $1",
            [canonical.headerHash],
          );
          existingBytes = bytesResult.rows[0]?.payload_cbor ?? null;
        }
      }
    }
    existing = hydrateDaPayloadRecord(row.record, existingBytes);
  }
  const saved = resolveDaPayloadSave(existing, canonical);
  if (existing !== undefined && saved === existing) return saved;
  if (
    incomingHasBytes &&
    existing !== undefined &&
    existingHasBinary &&
    existing.payloadSha256 === saved.payloadSha256
  ) {
    await updateDaPayloadMetadataOnlyWithClient(
      client,
      canonical.headerHash,
      saved,
    );
    return saved;
  }
  await upsertDaPayloadWithClient(client, canonical.headerHash, saved);
  return saved;
};
