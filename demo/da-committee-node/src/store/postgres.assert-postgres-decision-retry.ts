import { type PoolClient } from "pg";

import {
  type DaSignatureRecordV1,
  type DaStoredPayloadRecord,
  type StateQueueHeaderRecord,
} from "../domain.da-payload-record.js";
import {
  type DecisionOutboxRecord,
  type L1SourceState,
} from "../store.committee-store.js";
import {
  jsonReplacer,
  reviveStoredJson,
} from "../store.parse-stored-record-map.js";
import { mergeL1SourceState } from "../store.persisted-decision-transition.js";
import type { PostgresStoreInstanceLockEvents } from "./postgres.instance-lock.js";
import type { CommitteeStoreOpenChecks } from "./postgres.open-checks.js";
import { storedHeaderBlockTimeMs } from "./retention.block-time.js";

export type JsonRecordRow = {
  readonly record: unknown;
  readonly payload_cbor?: Buffer | Uint8Array | null;
  readonly deployment_fingerprint?: unknown;
  readonly evidence_hash?: unknown;
  readonly header_hash?: unknown;
  readonly commitment_digest?: unknown;
  readonly conflicting_commitment_digest?: unknown;
  readonly reporter_peer_id?: unknown;
  readonly signer_index?: unknown;
  readonly effect_id?: unknown;
};

/** The instance lock's events; see `PostgresStoreInstanceLock`. */
export type PostgresCommitteeStoreOptions = PostgresStoreInstanceLockEvents & {
  /** Checked, and the retirement floor re-bound, as the store opens. */
  readonly openChecks?: CommitteeStoreOpenChecks;
};

export const ensureL1SourceStateRow = async (
  client: PoolClient,
  proposed: L1SourceState,
): Promise<void> => {
  await client.query(
    `INSERT INTO committee_l1_source_state (id, record, updated_at)
     VALUES (1, $1::jsonb, NOW())
     ON CONFLICT (id) DO NOTHING`,
    [encodeRecord(proposed)],
  );
};

export const lockL1SourceState = async (
  client: PoolClient,
): Promise<L1SourceState> => {
  const result = await client.query<JsonRecordRow>(
    "SELECT record FROM committee_l1_source_state WHERE id = 1 FOR UPDATE",
  );
  const state = decodeRow<L1SourceState>(result.rows[0]);
  if (state === undefined) {
    throw new Error("decision outbox lacks durable L1 source state");
  }
  return state;
};

export const mergeLockedL1SourceState = async (
  client: PoolClient,
  proposed: L1SourceState,
): Promise<L1SourceState> => {
  await ensureL1SourceStateRow(client, proposed);
  const current = await lockL1SourceState(client);
  const merged = mergeL1SourceState(current, proposed);
  await client.query(
    `UPDATE committee_l1_source_state
     SET record = $1::jsonb, updated_at = NOW()
     WHERE id = 1`,
    [encodeRecord(merged)],
  );
  return merged;
};

export const upsertRecordWithClient = async <T>(
  client: PoolClient,
  tableName: string,
  headerHash: string,
  record: T,
): Promise<void> => {
  await client.query(
    `INSERT INTO ${tableName} (header_hash, record, updated_at)
     VALUES ($1, $2::jsonb, NOW())
     ON CONFLICT (header_hash) DO UPDATE SET
       record = EXCLUDED.record,
       updated_at = NOW()`,
    [headerHash, encodeRecord(record)],
  );
};

/** A stored payload row as its record, with the binary payload column put back. */
export const hydrateDaPayloadRecord = (
  record: unknown,
  payloadCbor?: Buffer | Uint8Array | null,
  options?: { readonly includeHex?: boolean },
): DaStoredPayloadRecord => {
  const decoded = decodeRecord<DaStoredPayloadRecord>(record);
  if (
    payloadCbor === undefined ||
    payloadCbor === null ||
    payloadCbor.length === 0
  )
    return decoded;
  const view = Buffer.isBuffer(payloadCbor)
    ? payloadCbor
    : Buffer.from(
        payloadCbor.buffer,
        payloadCbor.byteOffset,
        payloadCbor.byteLength,
      );
  return options?.includeHex === true
    ? { ...decoded, payloadCborHex: view.toString("hex") }
    : { ...decoded, payloadCbor: view };
};

export const daPayloadMetadataRow = (
  row:
    | {
        readonly record: unknown;
        readonly payload_byte_length: string | number | null;
      }
    | undefined,
):
  | {
      readonly record: DaStoredPayloadRecord;
      readonly payloadByteLength: number;
    }
  | undefined => {
  if (row === undefined) return undefined;
  const payloadByteLength = Number(row.payload_byte_length ?? 0);
  if (!Number.isSafeInteger(payloadByteLength) || payloadByteLength < 0) {
    return undefined;
  }
  return {
    record: decodeRecord<DaStoredPayloadRecord>(row.record),
    payloadByteLength,
  };
};

const VALID_PAYLOAD_STATUSES: ReadonlySet<string> = new Set([
  "fetched",
  "verified",
  "missing_da",
  "malformed_da",
  "root_mismatch",
  "conflicted",
]);

export const parseDaPayloadStatusRow = (
  row:
    | {
        readonly validation_status: string | null;
        readonly payload_sha256: string | null;
      }
    | undefined,
):
  | {
      readonly validationStatus: DaStoredPayloadRecord["validationStatus"];
      readonly payloadSha256: string;
    }
  | undefined => {
  if (
    row === undefined ||
    row.validation_status === null ||
    row.payload_sha256 === null ||
    !VALID_PAYLOAD_STATUSES.has(row.validation_status)
  )
    return undefined;
  return {
    validationStatus:
      row.validation_status as DaStoredPayloadRecord["validationStatus"],
    payloadSha256: row.payload_sha256,
  };
};

const storedPayloadJsonRecord = (
  record: DaStoredPayloadRecord,
  hasBinaryPayload: boolean,
): Record<string, unknown> => {
  const { payloadCbor: _omitted, ...rest } = record;
  return hasBinaryPayload ? { ...rest, payloadCborHex: "" } : rest;
};

export const upsertDaPayloadWithClient = async (
  client: PoolClient,
  headerHash: string,
  record: DaStoredPayloadRecord,
): Promise<void> => {
  const payloadCbor =
    record.payloadCbor !== undefined && record.payloadCbor.length > 0
      ? record.payloadCbor
      : record.payloadCborHex.length > 0
        ? Buffer.from(record.payloadCborHex, "hex")
        : null;
  const storedJson = storedPayloadJsonRecord(record, payloadCbor !== null);
  await client.query(
    `INSERT INTO committee_da_payloads (header_hash, record, payload_cbor, updated_at)
     VALUES ($1, $2::jsonb, $3, NOW())
     ON CONFLICT (header_hash) DO UPDATE SET
       record = EXCLUDED.record,
       payload_cbor = EXCLUDED.payload_cbor,
       updated_at = NOW()`,
    [headerHash, encodeRecord(storedJson), payloadCbor],
  );
};

export const updateDaPayloadMetadataOnlyWithClient = async (
  client: PoolClient,
  headerHash: string,
  record: DaStoredPayloadRecord,
): Promise<void> => {
  const storedJson = storedPayloadJsonRecord(record, true);
  await client.query(
    `UPDATE committee_da_payloads
     SET record = $2::jsonb, updated_at = NOW()
     WHERE header_hash = $1`,
    [headerHash, encodeRecord(storedJson)],
  );
};

export const upsertSignatureWithClient = async (
  client: PoolClient,
  record: DaSignatureRecordV1,
): Promise<void> => {
  // The member's own signature is its signed decision (class B): the
  // header's end time is kept in its row, for the obligations projection.
  const endTimeMs =
    record.source === "local" ? signedEndTimeMs(record).toString() : null;
  const header =
    record.source === "local"
      ? await client.query<{ record: unknown }>(
          "SELECT record FROM committee_state_queue_headers WHERE header_hash = $1",
          [record.headerHash],
        )
      : undefined;
  const stored =
    header?.rows[0] === undefined
      ? undefined
      : decodeRecord<StateQueueHeaderRecord>(header.rows[0].record);
  if (stored !== undefined && stored.headerHash !== record.headerHash)
    throw new Error("Signed decision clock names another stored header");
  if (stored !== undefined && stored.header.endTime.toString() !== endTimeMs)
    throw new Error(
      "Signed decision coverage disagrees with its authenticated stored header",
    );
  const blockTimeMs =
    stored === undefined ? null : storedHeaderBlockTimeMs(stored).toString();
  if (blockTimeMs !== null) {
    const existing = await client.query<{ block_time_ms: string }>(
      "SELECT block_time_ms FROM committee_da_signatures WHERE header_hash = $1 AND block_time_ms IS NOT NULL",
      [record.headerHash],
    );
    if (
      existing.rows.some((row) => row.block_time_ms.toString() !== blockTimeMs)
    )
      throw new Error(
        "Signed header has conflicting authenticated commit clocks",
      );
  }
  await client.query(
    `INSERT INTO committee_da_signatures
       (header_hash, commitment_digest, signer_index, record, end_time_ms, block_time_ms, updated_at)
     VALUES ($1, $2, $3, $4::jsonb, $5, $6, NOW())
     ON CONFLICT (header_hash, commitment_digest, signer_index) DO UPDATE SET
       record = EXCLUDED.record,
       end_time_ms = EXCLUDED.end_time_ms,
       block_time_ms = COALESCE(EXCLUDED.block_time_ms, committee_da_signatures.block_time_ms),
       updated_at = NOW()`,
    [
      record.headerHash,
      record.availabilityCommitmentDigest,
      record.signerIndex,
      encodeRecord(record),
      endTimeMs,
      blockTimeMs,
    ],
  );
};

const signedEndTimeMs = (record: DaSignatureRecordV1): bigint => {
  const text = record.validation.l1Header.endTime;
  if (!/^(0|[1-9][0-9]*)$/u.test(text))
    throw new Error(
      `local DA signature for ${record.headerHash} has no end time in milliseconds`,
    );
  return BigInt(text);
};

export const queryOne = async <T>(
  client: PoolClient,
  query: string,
  values: readonly unknown[],
): Promise<T | undefined> => {
  const result = await client.query<JsonRecordRow>(query, [...values]);
  return decodeRow<T>(result.rows[0]);
};

export const encodeRecord = (record: unknown): string =>
  JSON.stringify(record, jsonReplacer);

export const decodeRow = <T>(row: JsonRecordRow | undefined): T | undefined =>
  row === undefined ? undefined : decodeRecord<T>(row.record);

export const assertPostgresDecisionRetry = (
  existing: DecisionOutboxRecord | undefined,
  next: DecisionOutboxRecord,
): void => {
  if (existing === undefined) {
    return;
  }
  if (
    existing.effectId !== next.effectId ||
    existing.deploymentFingerprint !== next.deploymentFingerprint ||
    existing.sourceMode !== next.sourceMode ||
    existing.network !== next.network ||
    existing.effectKind !== next.effectKind ||
    existing.headerHash !== next.headerHash ||
    existing.stateQueueOutRef !== next.stateQueueOutRef ||
    existing.signerIndex !== next.signerIndex ||
    existing.createdAt !== next.createdAt ||
    next.attemptCount !== existing.attemptCount + 1
  ) {
    throw new Error("decision outbox retry does not match durable identity");
  }
};

export const assertPostgresDecisionSourceState = (
  effect: DecisionOutboxRecord,
  sourceState: L1SourceState,
): void => {
  const observation = sourceState.observations.find(
    ({ headerHash }) => headerHash === effect.headerHash,
  );
  if (
    sourceState.status !== "healthy" ||
    sourceState.sourceMode !== effect.sourceMode ||
    sourceState.network !== effect.network ||
    observation?.stateQueueOutRef !== effect.stateQueueOutRef ||
    observation.hasPersistedDecision !== true
  ) {
    throw new Error("decision outbox lacks matching durable L1 observation");
  }
};

export const assertPostgresDecisionSignature = (
  effect: DecisionOutboxRecord,
  signature: DaSignatureRecordV1 | undefined,
): void => {
  if (
    (effect.effectKind === "signature_publish" &&
      (signature === undefined ||
        signature.deploymentFingerprint !== effect.deploymentFingerprint ||
        signature.headerHash !== effect.headerHash ||
        signature.signerIndex !== effect.signerIndex ||
        signature.validation.stateQueueOutRef !== effect.stateQueueOutRef ||
        signature.l1ChainPoint.slot !== effect.slot ||
        signature.l1ChainPoint.blockHash !== effect.blockHash)) ||
    (effect.effectKind === "l1_reconcile" && signature !== undefined)
  ) {
    throw new Error("decision outbox signature does not match effect identity");
  }
};

/** A JSONB record as pg returned it, with its bigints revived in place. */
export const decodeRecord = <T>(record: unknown): T =>
  reviveStoredJson(record) as T;
