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
  validateDenseTransitionTrace,
  validateViewEntries,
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
  committedHeader: header,
}: ReconstructDaPayloadOptions): Promise<TransitionTraceReconstruction> => {
  let view: SDKDa.DaBlockView;
  let payloadSha256: string;
  try {
    view = await SDKDa.decodeDaBlockView(payloadEnvelopeCbor);
    payloadSha256 = await SDKDa.daBlockPayloadSha256(payloadEnvelopeCbor);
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
  validateViewEntries(view);
  const payloadEnvelopeBuffer = Buffer.isBuffer(payloadEnvelopeCbor)
    ? payloadEnvelopeCbor
    : Buffer.from(payloadEnvelopeCbor);
  const headerHash = await Effect.runPromise(SDK.hashBlockHeader(header));
  if (
    expectedHeaderHash !== undefined &&
    normalizeHeaderHash(expectedHeaderHash, "expected header hash") !==
      headerHash
  ) {
    throw transitionTraceError(
      "headerMismatch",
      `Committed header hashes to ${headerHash}, not the expected ${expectedHeaderHash}.`,
    );
  }

  const rawTransactions = rawEntries("transactions", view.transactions);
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
      rawEntries("withdrawals", view.withdrawals),
    ),
    buildCountedRoot(
      SDK.ROOT_DOMAINS.forcedTransactionsV1,
      rawEntries("forced_transactions", view.forced_transactions),
    ),
    buildCountedRoot(SDK.ROOT_DOMAINS.transactionsV1, rawTransactions),
    buildCountedRoot(
      SDK.ROOT_DOMAINS.deposits,
      rawEntries("deposits", view.deposits),
    ),
    buildCountedRoot(
      SDK.ROOT_DOMAINS.transitionTrace,
      rawEntries("transition_trace", view.transition_trace),
    ),
    buildCountedRoot(
      SDK.ROOT_DOMAINS.eventToStep,
      rawEntries("event_to_step", view.event_to_step),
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
  // The header pins the validation-trace pair to the empty tree.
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
  // have been authenticated against the L1 header. This typed error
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
    entries: view.transactions,
    preimages: view.transaction_preimages,
  });

  const withdrawals = decodeTypedEntries<
    SDK.OutputReference,
    SDK.WithdrawalInfo
  >({
    fieldName: "withdrawals",
    entries: view.withdrawals,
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
    entries: view.forced_transactions,
    keySchema: SDK.OutputReference as never,
    valueSchema: SDK.ForcedInclusionTxV1Schema,
  });
  const forcedTransactions = authenticateForcedTransactionPreimages(
    decodedForcedTransactions,
    view.forced_transaction_preimages,
  );
  const deposits = decodeTypedEntries<SDK.OutputReference, SDK.DepositInfo>({
    fieldName: "deposits",
    entries: view.deposits,
    keySchema: SDK.OutputReference as never,
    valueSchema: SDK.DepositInfoSchema,
    valueEncoder: (_value, raw) =>
      aikenSerialisedPlutusDataCborPreservingMapOrder(raw),
  });
  const transitionTrace = decodeTypedEntries<bigint, SDK.TransitionStep>({
    fieldName: "transition_trace",
    entries: view.transition_trace,
    keySchema: Data.Integer() as never,
    valueSchema: SDK.TransitionStepSchema,
  });
  validateDenseTransitionTrace(transitionTrace);
  const eventToStep = decodeTypedEntries<SDK.EventKey, SDK.EventToStepValue>({
    fieldName: "event_to_step",
    entries: view.event_to_step,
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
    view,
    payloadEnvelopeCbor: payloadEnvelopeBuffer,
    payloadSha256,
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
