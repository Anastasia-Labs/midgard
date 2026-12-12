import { constants, zstdCompressSync, zstdDecompressSync } from "node:zlib";

import { encodeCbor, readCborArrayHeader } from "@al-ft/midgard-core/codec";
import { EVENT_LOG_MAX_BYTES } from "@al-ft/midgard-mpf-native";
import { Effect } from "effect";

import { sha256 } from "../sha256.js";
import * as DepositsDB from "./deposits.js";
import {
  Columns,
  MemberColumns,
  type MemberRecord,
  PENDING_BLOCK_FINALIZATION_VERSION,
  PendingBlockFinalizationReplayKind,
  type Row,
} from "./pendingBlockFinalizations.columns.js";
import {
  checkDeltaOutrefs,
  type LedgerDeltaInput,
  type NativeMpfReplayInput,
  parseLedgerDelta,
  type PendingBlockFinalization,
  type PendingBlockFinalizationMetadata,
} from "./pendingBlockFinalizations.parse-ledger-delta.js";
import {
  parseNativeMpfReplay,
  parsePendingBlockFinalizationMetadata,
} from "./pendingBlockFinalizations.parse-pending-block-finalization-metadata.js";
import { DatabaseError } from "./utils/common.js";
import { exactRecord } from "./utils/exact-record.js";
import { readProducedCbor, readSpentCbor } from "./utils/ledger.js";

export const parsePendingBlockFinalization = (
  value: unknown,
): PendingBlockFinalization => {
  const candidate = exactRecord(
    value,
    ["version", "metadata", "replay"],
    "PendingBlockFinalizationV1",
  );
  if (candidate.version !== PENDING_BLOCK_FINALIZATION_VERSION) {
    throw new Error(
      `PendingBlockFinalizationV1 version must equal ${PENDING_BLOCK_FINALIZATION_VERSION.toString()}`,
    );
  }
  const metadata = parsePendingBlockFinalizationMetadata(candidate.metadata);
  const replayCandidate = exactRecord(
    candidate.replay,
    (candidate.replay as { readonly kind?: unknown })?.kind ===
      PendingBlockFinalizationReplayKind.LedgerDeltaWithNativeMpf
      ? ["kind", "ledgerDelta", "nativeMpfReplay"]
      : ["kind", "ledgerDelta"],
    "PendingBlockFinalizationV1 replay",
  );
  const ledgerDelta = parseLedgerDelta(replayCandidate.ledgerDelta);
  if (replayCandidate.kind === PendingBlockFinalizationReplayKind.LedgerDelta) {
    return {
      version: PENDING_BLOCK_FINALIZATION_VERSION,
      metadata,
      replay: {
        kind: PendingBlockFinalizationReplayKind.LedgerDelta,
        ledgerDelta,
      },
    };
  }
  if (
    replayCandidate.kind !==
    PendingBlockFinalizationReplayKind.LedgerDeltaWithNativeMpf
  ) {
    throw new Error(
      "PendingBlockFinalizationV1 replay kind must be an exact V1 discriminator",
    );
  }
  const nativeMpfReplay = parseNativeMpfReplay(
    replayCandidate.nativeMpfReplay,
    metadata,
  );
  return {
    version: PENDING_BLOCK_FINALIZATION_VERSION,
    metadata,
    replay: {
      kind: PendingBlockFinalizationReplayKind.LedgerDeltaWithNativeMpf,
      ledgerDelta,
      nativeMpfReplay,
    },
  };
};

export const decodeNativeMpfReplay = (
  row: Row,
  metadata: PendingBlockFinalizationMetadata,
): NativeMpfReplayInput | undefined => {
  const values = [
    row[Columns.MPF_OWNER_SCHEMA],
    row[Columns.MPF_OWNER_BINARY_SHA256],
    row[Columns.MPF_REPLAY_BASE_ROOT],
    row[Columns.MPF_REPLAY_CANDIDATE_ROOT],
    row[Columns.MPF_REPLAY_EVENT_LOG],
    row[Columns.MPF_REPLAY_EVENT_LOG_DIGEST],
    row[Columns.MPF_REPLAY_EVENT_ROOTS],
    row[Columns.MPF_REPLAY_EVENT_COUNT],
  ];
  if (
    row[Columns.REPLAY_KIND] === PendingBlockFinalizationReplayKind.LedgerDelta
  ) {
    if (values.some((value) => value != null)) {
      throw new Error(
        "PendingBlockFinalizationV1 delta-only replay contains native MPF fields",
      );
    }
    return undefined;
  }
  if (
    row[Columns.REPLAY_KIND] !==
    PendingBlockFinalizationReplayKind.LedgerDeltaWithNativeMpf
  ) {
    throw new Error(
      "PendingBlockFinalizationV1 persisted replay kind is unsupported",
    );
  }
  if (values.some((value) => value == null)) {
    throw new Error(
      "PendingBlockFinalizationV1 native MPF replay fields are partially null",
    );
  }
  const replay: NativeMpfReplayInput = {
    schema: row[Columns.MPF_OWNER_SCHEMA] as 1,
    ownerBinarySha256: Buffer.from(row[Columns.MPF_OWNER_BINARY_SHA256]!),
    baseRoot: Buffer.from(row[Columns.MPF_REPLAY_BASE_ROOT]!),
    candidateRoot: Buffer.from(row[Columns.MPF_REPLAY_CANDIDATE_ROOT]!),
    eventLog: zstdDecompressSync(row[Columns.MPF_REPLAY_EVENT_LOG]!, {
      maxOutputLength: EVENT_LOG_MAX_BYTES,
    }),
    eventLogDigest: Buffer.from(row[Columns.MPF_REPLAY_EVENT_LOG_DIGEST]!),
    eventRoots: Buffer.from(row[Columns.MPF_REPLAY_EVENT_ROOTS]!),
    eventCount: row[Columns.MPF_REPLAY_EVENT_COUNT]!,
  };
  return parseNativeMpfReplay(replay, metadata);
};

// Store the two streams separately. Landing reads the delta without fetching
// the native replay log. Replay digests always cover the original bytes.
export const compressJournalBytes = (bytes: Buffer): Buffer =>
  zstdCompressSync(bytes, {
    params: { [constants.ZSTD_c_compressionLevel]: 1 },
  });

export const encodeLedgerDelta = ({
  spent,
  produced,
}: LedgerDeltaInput): Buffer =>
  compressJournalBytes(
    encodeCbor([spent, produced.map(({ outref, output }) => [outref, output])]),
  );

export const decodeLedgerDelta = (
  row: Pick<Row, Columns.LEDGER_DELTA>,
): LedgerDeltaInput => {
  const bytes = zstdDecompressSync(row[Columns.LEDGER_DELTA]);
  const pair = readCborArrayHeader(bytes, 0, "ledger_delta");
  if (pair.length !== 2) throw new Error("Expected a pair in ledger_delta");
  const { spent, nextOffset } = readSpentCbor(bytes, pair.nextOffset);
  const { produced, nextOffset: end } = readProducedCbor(bytes, nextOffset);
  if (end !== bytes.length) throw new Error("Trailing bytes in ledger_delta");
  if (
    spent.some((outref) => outref.length === 0) ||
    produced.some(
      ({ outref, output }) => outref.length === 0 || output.length === 0,
    )
  )
    throw new Error(
      "PendingBlockFinalizationV1 ledgerDelta fields must be non-empty bytes",
    );
  return checkDeltaOutrefs({ spent, produced });
};

export const pendingBlockFinalizationMetadataFromRow = (
  row: Row,
): PendingBlockFinalizationMetadata => ({
  hubOraclePolicyId: row[Columns.HUB_ORACLE_POLICY_ID],
  consensusProfileId: row[Columns.CONSENSUS_PROFILE_ID],
  stateQueueLeaseToken: row[Columns.STATE_QUEUE_LEASE_TOKEN],
  baseSnapshotId: row[Columns.BASE_SNAPSHOT_ID],
  baseTailOutRef: row[Columns.BASE_TAIL_OUT_REF],
  baseTailHeaderHash: row[Columns.BASE_TAIL_HEADER_HASH],
  baseTailDatumCbor: row[Columns.BASE_TAIL_DATUM_CBOR],
  baseRoots: {
    utxosRoot: row[Columns.BASE_UTXOS_ROOT],
    forcedTransactionsRoot: row[Columns.BASE_FORCED_TRANSACTIONS_ROOT],
    transactionsRoot: row[Columns.BASE_TRANSACTIONS_ROOT],
    depositsRoot: row[Columns.BASE_DEPOSITS_ROOT],
    withdrawalsRoot: row[Columns.BASE_WITHDRAWALS_ROOT],
  },
  blockStartTime: row[Columns.BLOCK_START_TIME],
  expectedRoots: {
    utxosRoot: row[Columns.EXPECTED_UTXOS_ROOT],
    forcedTransactionsRoot: row[Columns.EXPECTED_FORCED_TRANSACTIONS_ROOT],
    transactionsRoot: row[Columns.EXPECTED_TRANSACTIONS_ROOT],
    depositsRoot: row[Columns.EXPECTED_DEPOSITS_ROOT],
    withdrawalsRoot: row[Columns.EXPECTED_WITHDRAWALS_ROOT],
    transitionTraceRoot: row[Columns.EXPECTED_TRANSITION_TRACE_ROOT],
    eventToStepRoot: row[Columns.EXPECTED_EVENT_TO_STEP_ROOT],
  },
  expectedCounts: {
    withdrawalCount: row[Columns.EXPECTED_WITHDRAWAL_COUNT],
    forcedTransactionCount: row[Columns.EXPECTED_FORCED_TRANSACTION_COUNT],
    l2TransactionCount: row[Columns.EXPECTED_L2_TRANSACTION_COUNT],
    depositCount: row[Columns.EXPECTED_DEPOSIT_COUNT],
    totalEventCount: row[Columns.EXPECTED_TOTAL_EVENT_COUNT],
    transitionStepCount: row[Columns.EXPECTED_TRANSITION_STEP_COUNT],
  },
});

export const assertSameIdSet = (
  table: string,
  label: string,
  expected: readonly Buffer[],
  actual: readonly Buffer[],
): Effect.Effect<void, DatabaseError> =>
  Effect.gen(function* () {
    const expectedSet = new Set(expected.map((value) => value.toString("hex")));
    const actualSet = new Set(actual.map((value) => value.toString("hex")));
    if (
      expectedSet.size !== actualSet.size ||
      [...expectedSet].some((hex) => !actualSet.has(hex))
    ) {
      return yield* Effect.fail(
        new DatabaseError({
          table,
          message: `Refusing to prepare pending journal because ${label} ids do not match the provided payload entries`,
          cause: `expected=[${[...expectedSet].join(",")}],actual=[${[
            ...actualSet,
          ].join(",")}]`,
        }),
      );
    }
  });

export const depositMemberEntry = (
  headerHash: Buffer,
  entry: DepositsDB.Entry,
  ordinal: number,
): MemberRecord => {
  const payload = Buffer.from(entry[DepositsDB.Columns.INFO]);
  const memberId = Buffer.from(entry[DepositsDB.Columns.ID]);
  return {
    [MemberColumns.HEADER_HASH]: headerHash,
    [MemberColumns.MEMBER_ID]: memberId,
    [MemberColumns.ORDINAL]: ordinal,
    [MemberColumns.PAYLOAD_CBOR]: payload,
    [MemberColumns.PAYLOAD_SHA256]: sha256(payload),
    [MemberColumns.SOURCE_TABLE]: DepositsDB.tableName,
    [MemberColumns.SOURCE_ID]: memberId,
    [MemberColumns.SOURCE_TIMESTAMP]: entry[DepositsDB.Columns.INCLUSION_TIME],
  };
};
