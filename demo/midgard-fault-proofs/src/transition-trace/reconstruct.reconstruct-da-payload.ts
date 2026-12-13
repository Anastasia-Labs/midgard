import { DaWireError } from "@al-ft/midgard-core/da-blob";
import { aikenSerialisedPlutusDataCborPreservingMapOrder } from "@al-ft/midgard-core/plutus-data-cbor";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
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
import type { TransactionOpening } from "./transaction-opening.js";

export const reconstructDaPayload = (input: ReconstructDaPayloadOptions) =>
  reconstructOwnedDaPayload({
    ...input,
    payloadEnvelopeCbor: Buffer.from(input.payloadEnvelopeCbor),
  });

export const reconstructOwnedDaPayload = async (
  {
    payloadEnvelopeCbor,
    expectedHeaderHash,
    committedHeader: header,
    scratch,
  }: ReconstructDaPayloadOptions & { readonly payloadEnvelopeCbor: Buffer },
  opening?: TransactionOpening,
): Promise<TransitionTraceReconstruction> => {
  let view: SDKDa.DaBlockView;
  let payloadSha256: string;
  try {
    view = await SDKDa.decodeDaBlockView(payloadEnvelopeCbor);
    payloadSha256 = await SDKDa.daBlockPayloadSha256(payloadEnvelopeCbor);
  } catch (cause) {
    if (cause instanceof DaWireError) {
      throw transitionTraceError(
        "nonCanonicalPayload",
        "DA block framing or entries are not canonical.",
        cause,
      );
    }
    throw transitionTraceError(
      "malformedPayload",
      "Failed to decode DA block entries.",
      cause,
    );
  }
  validateViewEntries(view);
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
      scratch,
    ),
    buildCountedRoot(
      SDK.ROOT_DOMAINS.forcedTransactionsV1,
      rawEntries("forced_transactions", view.forced_transactions),
      scratch,
    ),
    opening?.roots.get(view) ??
      buildCountedRoot(
        SDK.ROOT_DOMAINS.transactionsV1,
        rawEntries("transactions", view.transactions),
        scratch,
      ),
    buildCountedRoot(
      SDK.ROOT_DOMAINS.deposits,
      rawEntries("deposits", view.deposits),
      scratch,
    ),
    buildCountedRoot(
      SDK.ROOT_DOMAINS.transitionTrace,
      rawEntries("transition_trace", view.transition_trace),
      scratch,
    ),
    buildCountedRoot(
      SDK.ROOT_DOMAINS.eventToStep,
      rawEntries("event_to_step", view.event_to_step),
      scratch,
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

  const transactions = await decodeTransactions(
    {
      entries: view.transactions,
      preimages: view.transaction_preimages,
    },
    opening,
  );

  const withdrawals = await decodeTypedEntries<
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
  const decodedForcedTransactions = await decodeTypedEntries<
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
  const deposits = await decodeTypedEntries<
    SDK.OutputReference,
    SDK.DepositInfo
  >({
    fieldName: "deposits",
    entries: view.deposits,
    keySchema: SDK.OutputReference as never,
    valueSchema: SDK.DepositInfoSchema,
    valueEncoder: (_value, raw) =>
      aikenSerialisedPlutusDataCborPreservingMapOrder(raw),
  });
  const transitionTrace = await decodeTypedEntries<bigint, SDK.TransitionStep>({
    fieldName: "transition_trace",
    entries: view.transition_trace,
    keySchema: Data.Integer() as never,
    valueSchema: SDK.TransitionStepSchema,
  });
  validateDenseTransitionTrace(transitionTrace);
  const eventToStep = await decodeTypedEntries<
    SDK.EventKey,
    SDK.EventToStepValue
  >({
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
    payloadEnvelopeCbor,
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
