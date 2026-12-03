import { MIDGARD_PROTOCOL_VERSION } from "@al-ft/midgard-core/consensus-profile";
import { unwrapDaPayload } from "@al-ft/midgard-core/da-payload-envelope";
import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { sha256 } from "@noble/hashes/sha2.js";

import type { PayloadCountSet, PayloadRootSet } from "../domain.js";
import { bytesToHex, hexToBytes, normalizeHex } from "../utils/hex.js";
import {
  type DaPayloadCountSet,
  type DaPayloadRootSet,
  DaPayloadValidationError,
  headerCommittedCounts,
  headerCommittedRoots,
  type PayloadVerificationOptions,
  readMonotonicNow,
  recordTiming,
  type VerifiedDaPayload,
} from "./payload.da-payload-validation-error.js";
import {
  countMismatches,
  hashBlockHeaderCbor,
  headerCborHex,
} from "./payload.source-event-fingerprints.js";
import {
  countedRoot,
  countedRootWithValues,
  decodeDaPayloadStrict,
} from "./payload.validate-proof-trace-coverage.js";

const asBufferView = (bytes: Uint8Array): Buffer =>
  Buffer.isBuffer(bytes)
    ? bytes
    : Buffer.from(bytes.buffer, bytes.byteOffset, bytes.byteLength);

export const computeDaPayloadRoots = async (
  payload: SDKDa.DaPayload,
): Promise<DaPayloadRootSet> => {
  const body = payload.block_body;
  const transactionValues: Buffer[] = [];
  for (const [, value] of body.transactions) {
    try {
      transactionValues.push(hexToBytes(value, "tx value"));
    } catch (cause) {
      throw new DaPayloadValidationError(
        "malformed_transaction",
        "failed to project full transaction CBOR to compact root value",
        { cause },
      );
    }
  }
  const [
    withdrawalsRoot,
    forcedTransactionsRoot,
    transactionsRoot,
    depositsRoot,
    transitionTraceRoot,
    eventToStepRoot,
    validationTracesRoot,
  ] = await Promise.all([
    countedRoot(SDK.ROOT_DOMAINS.withdrawals, body.withdrawals),
    countedRoot(
      SDK.ROOT_DOMAINS.forcedTransactionsV1,
      body.forced_transactions,
    ),
    countedRootWithValues(
      SDK.ROOT_DOMAINS.transactionsV1,
      body.transactions.map(([key]) => hexToBytes(key, "tx key")),
      transactionValues,
    ),
    countedRoot(SDK.ROOT_DOMAINS.deposits, body.deposits),
    countedRoot(SDK.ROOT_DOMAINS.transitionTrace, body.transition_trace),
    countedRoot(SDK.ROOT_DOMAINS.eventToStep, body.event_to_step),
    countedRoot(SDK.ROOT_DOMAINS.validationTraces, body.validation_traces),
  ]);
  return {
    // The payload carries no UTxO set: the post-state root is the header's,
    // and a wrong one is convicted by replay (transitionTrace).
    utxosRoot: body.header.utxosRoot,
    withdrawalsRoot,
    forcedTransactionsRoot,
    transactionsRoot,
    depositsRoot,
    transitionTraceRoot,
    eventToStepRoot,
    validationTracesRoot,
  };
};

export const verifyDaPayloadAgainstHeader = async (
  storedPayloadCbor: Uint8Array,
  expectedHeaderHash: string,
  header: SDK.Header,
  options: PayloadVerificationOptions,
): Promise<VerifiedDaPayload> => {
  if (options.payloadSchemaVersion !== Number(SDKDa.DA_PAYLOAD_VERSION)) {
    throw new DaPayloadValidationError(
      "wrong_version",
      `expected DA payload schema version ${SDKDa.DA_PAYLOAD_VERSION.toString()}, got ${String(options.payloadSchemaVersion)}`,
    );
  }
  const storedPayloadBuffer = asBufferView(storedPayloadCbor);
  const pre = options.preDecoded;
  let payloadSha256: string;
  let payloadBuffer: Buffer;
  if (pre !== undefined) {
    payloadSha256 = pre.payloadSha256;
    payloadBuffer = pre.innerBytes;
  } else {
    const hashStartedAt = readMonotonicNow(options.timing);
    payloadSha256 = bytesToHex(sha256(storedPayloadBuffer));
    recordTiming(options.timing, "stored_hash", hashStartedAt);
    try {
      payloadBuffer = (
        await unwrapDaPayload(storedPayloadBuffer, {
          maxPayloadBytes: DA_TRANSPORT_LIMITS.maxPayloadBytes,
          timing: options.timing,
        })
      ).innerBytes;
    } catch (cause) {
      throw new DaPayloadValidationError(
        "malformed_da",
        "failed to unwrap versioned DA payload bytes",
        { cause },
      );
    }
  }
  const normalizedHeaderHash = normalizeHex(expectedHeaderHash, {
    fieldName: "expected header hash",
    byteLength: 28,
  });
  const payload =
    pre?.payload ?? decodeDaPayloadStrict(payloadBuffer, options.timing);
  const semanticStartedAt = readMonotonicNow(options.timing);
  try {
    if (payload.block_body.header_hash !== normalizedHeaderHash) {
      throw new DaPayloadValidationError(
        "header_hash_mismatch",
        `payload header_hash ${payload.block_body.header_hash} does not match L1 header hash ${normalizedHeaderHash}`,
      );
    }
    if (hashBlockHeaderCbor(header) !== normalizedHeaderHash) {
      throw new DaPayloadValidationError(
        "header_hash_mismatch",
        `L1 V1 header body does not hash to expected header_hash ${normalizedHeaderHash}`,
      );
    }
    if (
      !pre?.skipHeaderComparison &&
      headerCborHex(payload.block_body.header) !== headerCborHex(header)
    ) {
      throw new DaPayloadValidationError(
        "header_mismatch",
        "payload embedded V1 header does not match the L1 header",
      );
    }
    if (header.protocolVersion !== BigInt(MIDGARD_PROTOCOL_VERSION)) {
      throw new DaPayloadValidationError(
        "version_mismatch",
        `V1 header protocol_version must equal ${MIDGARD_PROTOCOL_VERSION.toString()}, got ${header.protocolVersion.toString()}`,
      );
    }
    const roots = await computeDaPayloadRoots(payload);
    const counts = payload.block_body.counts;
    const rootMismatchFields = daPayloadRootMismatches(
      header,
      headerCommittedRoots(roots),
    );
    if (rootMismatchFields.length > 0) {
      throw new DaPayloadValidationError(
        "root_mismatch",
        `V1 DA payload roots do not match L1 header: ${rootMismatchFields.join(",")}`,
      );
    }
    const countMismatchFields = daPayloadCountMismatches(
      daPayloadHeaderCounts(header),
      headerCommittedCounts(counts),
    );
    if (countMismatchFields.length > 0) {
      throw new DaPayloadValidationError(
        "count_mismatch",
        `V1 DA payload counts do not match L1 header: ${countMismatchFields.join(",")}`,
      );
    }
    return {
      payload,
      storedPayloadCbor: storedPayloadBuffer,
      innerPayloadCbor: payloadBuffer,
      payloadSha256,
      roots,
      counts,
      validation: {
        payloadVersion: Number(payload.version),
        rootsMatch: true,
        stateQueueOutRef: options.stateQueueOutRef,
        headerHash: normalizedHeaderHash,
        // The body-built validation-trace pair, not the header's pinned one.
        rootSummary: roots,
        countSummary: counts,
        l1Header: {
          startTime: header.startTime.toString(),
          endTime: header.endTime.toString(),
          operatorVkey: header.operatorVkey,
          prevHeaderHash: header.prevHeaderHash,
          protocolVersion: header.protocolVersion.toString(),
        },
      },
    };
  } finally {
    recordTiming(options.timing, "semantic_validation", semanticStartedAt);
  }
};

export const daPayloadSha256 = (payloadCbor: Uint8Array): string =>
  bytesToHex(sha256(payloadCbor));

const rootMismatches = (
  header: SDK.Header,
  roots: PayloadRootSet,
): readonly string[] =>
  [
    header.withdrawalsRoot === roots.withdrawalsRoot
      ? undefined
      : "withdrawals_root",
    header.forcedTransactionsRoot === roots.forcedTransactionsRoot
      ? undefined
      : "forced_transactions_root",
    header.transactionsRoot === roots.transactionsRoot
      ? undefined
      : "transactions_root",
    header.depositsRoot === roots.depositsRoot ? undefined : "deposits_root",
    header.transitionTraceRoot === roots.transitionTraceRoot
      ? undefined
      : "transition_trace_root",
    header.eventToStepRoot === roots.eventToStepRoot
      ? undefined
      : "event_to_step_root",
  ].filter((field): field is string => field !== undefined);

const daPayloadRootMismatches = (
  header: SDK.Header,
  roots: DaPayloadRootSet,
): readonly string[] => [
  ...rootMismatches(header, roots),
  ...(header.validationTracesRoot === roots.validationTracesRoot
    ? []
    : ["validation_traces_root"]),
];

const headerCounts = (header: SDK.Header): PayloadCountSet => ({
  withdrawalCount: header.withdrawalCount,
  forcedTransactionCount: header.forcedTransactionCount,
  l2TransactionCount: header.l2TransactionCount,
  depositCount: header.depositCount,
  totalEventCount: header.totalEventCount,
  transitionStepCount: header.transitionStepCount,
});

const daPayloadHeaderCounts = (header: SDK.Header): DaPayloadCountSet => ({
  ...headerCounts(header),
  validationTraceCount: header.validationTraceCount,
});

const daPayloadCountMismatches = (
  expected: DaPayloadCountSet,
  actual: DaPayloadCountSet,
): readonly string[] => [
  ...countMismatches(expected, actual),
  ...(expected.validationTraceCount === actual.validationTraceCount
    ? []
    : ["validation_trace_count"]),
];
