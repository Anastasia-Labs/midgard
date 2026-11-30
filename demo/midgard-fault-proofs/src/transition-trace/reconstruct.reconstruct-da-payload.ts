import { aikenSerialisedPlutusDataCborPreservingMapOrder } from "@al-ft/midgard-core/plutus-data-cbor";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { transitionTraceError } from "./errors.js";
import { buildCountedRoot } from "./phas.js";
import {
  authenticateForcedTransactionPreimages,
  buildSourceEvents,
  ensureUniqueSourceFingerprints,
  headerCounts,
  headerRoots,
  rootMismatches,
} from "./reconstruct.authenticate-forced-transaction-preimages.js";
import {
  decodeTransactions,
  decodeTypedEntries,
  rawEntries,
  unwrapAndDecodeDaPayload,
  validateDecodedPayloadStrict,
  validateDenseTransitionTrace,
} from "./reconstruct.decode-transactions.js";
import {
  eventKeyFingerprint,
  normalizeHeaderHash,
  type PayloadRootSet,
  type ReconstructDaPayloadOptions,
  type TransitionTraceReconstruction,
} from "./reconstruct.transition-trace-reconstruction.js";

export const reconstructDaPayload = async ({
  payloadEnvelopeCbor,
  expectedHeaderHash,
  committedHeader,
}: ReconstructDaPayloadOptions): Promise<TransitionTraceReconstruction> => {
  let payloadCbor: Buffer;
  let decodedPayload: SDKDa.DaPayload;
  try {
    ({ payloadCbor, payload: decodedPayload } =
      await unwrapAndDecodeDaPayload(payloadEnvelopeCbor));
  } catch (cause) {
    if (cause instanceof SDKDa.DaPayloadNonCanonicalError) {
      throw transitionTraceError(
        "nonCanonicalPayload",
        "DA payload CBOR is not canonical for DaPayloadV1.",
        cause,
      );
    }
    throw transitionTraceError(
      "malformedPayload",
      "Failed to decode the mandatory DaPayloadEnvelopeV1.",
      cause,
    );
  }
  const payload = validateDecodedPayloadStrict(decodedPayload);
  const body = payload.block_body;
  const payloadBuffer = payloadCbor;
  const payloadEnvelopeBuffer = Buffer.isBuffer(payloadEnvelopeCbor)
    ? payloadEnvelopeCbor
    : Buffer.from(payloadEnvelopeCbor);
  const header = body.header;
  const headerHash = await Effect.runPromise(SDK.hashBlockHeader(header));
  if (headerHash !== body.header_hash) {
    throw transitionTraceError(
      "headerMismatch",
      `Embedded header hashes to ${headerHash}, but payload header_hash is ${body.header_hash}.`,
    );
  }
  if (
    expectedHeaderHash !== undefined &&
    normalizeHeaderHash(expectedHeaderHash, "expected header hash") !==
      body.header_hash
  ) {
    throw transitionTraceError(
      "headerMismatch",
      `Payload header_hash ${body.header_hash} does not match expected header_hash ${expectedHeaderHash}.`,
    );
  }
  if (
    committedHeader !== undefined &&
    Data.to(committedHeader as never, SDK.Header as never) !==
      Data.to(header as never, SDK.Header as never)
  ) {
    throw transitionTraceError(
      "headerMismatch",
      "Payload embedded header does not match the committed L1 header.",
    );
  }

  const rawTransactions = rawEntries("transactions", body.transactions);
  const [
    withdrawalsRootData,
    forcedTransactionsRootData,
    transactionsRootData,
    depositsRootData,
    transitionTraceRootData,
    eventToStepRootData,
  ] = await Promise.all([
    buildCountedRoot(
      SDK.ROOT_DOMAINS.withdrawals,
      rawEntries("withdrawals", body.withdrawals),
    ),
    buildCountedRoot(
      SDK.ROOT_DOMAINS.forcedTransactionsV1,
      rawEntries("forced_transactions", body.forced_transactions),
    ),
    buildCountedRoot(SDK.ROOT_DOMAINS.transactionsV1, rawTransactions),
    buildCountedRoot(
      SDK.ROOT_DOMAINS.deposits,
      rawEntries("deposits", body.deposits),
    ),
    buildCountedRoot(
      SDK.ROOT_DOMAINS.transitionTrace,
      rawEntries("transition_trace", body.transition_trace),
    ),
    buildCountedRoot(
      SDK.ROOT_DOMAINS.eventToStep,
      rawEntries("event_to_step", body.event_to_step),
    ),
  ]);
  const rootData = {
    withdrawals: withdrawalsRootData,
    forcedTransactions: forcedTransactionsRootData,
    transactions: transactionsRootData,
    deposits: depositsRootData,
    transitionTrace: transitionTraceRootData,
    eventToStep: eventToStepRootData,
  };
  // The header pins the validation-trace pair to the empty tree, so it
  // commits none of the body's members. Only check the body's declared count
  // against the already-validated entry array length; skip building a trie
  // whose root nothing commits.
  const validationTraceCount = BigInt(body.validation_traces.length);
  if (body.counts.validationTraceCount !== validationTraceCount) {
    throw transitionTraceError(
      "countMismatch",
      `Payload declares ${body.counts.validationTraceCount.toString()} validation traces but carries ${validationTraceCount.toString()}.`,
    );
  }
  const roots: PayloadRootSet = {
    withdrawalsRoot: rootData.withdrawals.root,
    forcedTransactionsRoot: rootData.forcedTransactions.root,
    transactionsRoot: rootData.transactions.root,
    depositsRoot: rootData.deposits.root,
    transitionTraceRoot: rootData.transitionTrace.root,
    eventToStepRoot: rootData.eventToStep.root,
    validationTracesRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
  };
  const mismatchedRoots = rootMismatches(headerRoots(header), roots);
  if (mismatchedRoots.length > 0) {
    throw transitionTraceError(
      "rootMismatch",
      `Payload roots do not match committed header: ${mismatchedRoots.join(
        ",",
      )}.`,
    );
  }
  if (header.validationTraceCount !== 0n) {
    throw transitionTraceError(
      "countMismatch",
      "Committed header validation_trace_count must be 0.",
    );
  }
  const counts = headerCounts(header);

  // da-hash-preimage is the one family for which canonical reconstruction is expected to
  // reject the payload. Detect it only after the raw transactions MPF/count
  // and embedded header have been authenticated against L1. This typed error
  // is therefore not a generic decode/fetch fallback: it proves an exact
  // committed source leaf is itself a total da-hash-preimage violation.
  const authenticatedSourceLeafDefect = rawTransactions.find(
    ({ key, value }) =>
      SDKFraudProof.daHashPreimageEvidenceFromCommittedLeaf({
        committedTxId: key.toString("hex"),
        committedLeafValue: value,
      }).isViolation,
  );
  if (authenticatedSourceLeafDefect !== undefined) {
    throw transitionTraceError(
      "authenticatedSourceLeafDefect",
      `L1-authenticated transactions_root contains a da-hash-preimage source-leaf defect at ${authenticatedSourceLeafDefect.key.toString("hex")}.`,
    );
  }

  const transactions = await decodeTransactions({
    entries: body.transactions,
    preimages: body.transaction_preimages,
  });

  const withdrawals = decodeTypedEntries<
    SDK.OutputReference,
    SDK.WithdrawalInfo
  >({
    fieldName: "withdrawals",
    entries: body.withdrawals,
    keySchema: SDK.OutputReference as never,
    valueSchema: SDK.WithdrawalInfoSchema,
    // The authenticated leaf is already serialiseData, including opaque map
    // pair order/multiplicity. Typed decoding validates the schema only.
    valueEncoder: (_value, raw) =>
      aikenSerialisedPlutusDataCborPreservingMapOrder(raw),
  });
  const decodedForcedTransactions = decodeTypedEntries<
    SDK.OutputReference,
    SDK.ForcedInclusionTxV1
  >({
    fieldName: "forced_transactions",
    entries: body.forced_transactions,
    keySchema: SDK.OutputReference as never,
    valueSchema: SDK.ForcedInclusionTxV1Schema,
  });
  const forcedTransactions = authenticateForcedTransactionPreimages(
    decodedForcedTransactions,
    body.forced_transaction_preimages,
  );
  const deposits = decodeTypedEntries<SDK.OutputReference, SDK.DepositInfo>({
    fieldName: "deposits",
    entries: body.deposits,
    keySchema: SDK.OutputReference as never,
    valueSchema: SDK.DepositInfoSchema,
    valueEncoder: (_value, raw) =>
      aikenSerialisedPlutusDataCborPreservingMapOrder(raw),
  });
  const transitionTrace = decodeTypedEntries<bigint, SDK.TransitionStep>({
    fieldName: "transition_trace",
    entries: body.transition_trace,
    keySchema: Data.Integer() as never,
    valueSchema: SDK.TransitionStepSchema,
  });
  validateDenseTransitionTrace(transitionTrace);
  const eventToStep = decodeTypedEntries<SDK.EventKey, SDK.EventToStepValue>({
    fieldName: "event_to_step",
    entries: body.event_to_step,
    keySchema: SDK.EventKeySchema,
    valueSchema: SDK.EventToStepValueSchema,
  });
  const sourceEvents = buildSourceEvents({
    withdrawals,
    forcedTransactions,
    transactions,
    deposits,
  });
  const sourceEventsByFingerprint =
    ensureUniqueSourceFingerprints(sourceEvents);
  const traceByStepIndex = new Map(
    transitionTrace.map((entry) => [entry.key, entry] as const),
  );
  const eventToStepByFingerprint = new Map(
    eventToStep.map(
      (entry) => [eventKeyFingerprint(entry.key), entry] as const,
    ),
  );

  return {
    payload,
    payloadEnvelopeCbor: payloadEnvelopeBuffer,
    payloadCbor: payloadBuffer,
    header,
    headerHash,
    roots,
    counts,
    withdrawals,
    forcedTransactions,
    transactions,
    deposits,
    transitionTrace,
    eventToStep,
    sourceEvents,
    sourceEventsByFingerprint,
    traceByStepIndex,
    eventToStepByFingerprint,
    rootData,
  };
};
