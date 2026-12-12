import * as SDK from "@al-ft/midgard-sdk/core";
import { Effect } from "effect";

import * as ForcedTransactionsDB from "../database/forcedTransactions.js";
import { DatabaseError } from "../database/utils/common.js";
import * as Tx from "../database/utils/tx.js";
import { type NativeMpfOwnerClient } from "../services/mpf-native-owner/index.js";
import type { CommitTxDeltas } from "./commit-tx-deltas.js";
import { MpfError } from "./errors.js";
import type { ClassifiedForcedTransaction } from "./event-window.forced-verdict-for-rejection.js";
import { type RetainedEventToStepMember } from "./trace-events.js";
import { countedRootFromEncodedEntries } from "./transition-trace.apply-trace-ledger-ops-to-mpf.js";
import {
  type RetainedValidationTraceMember,
  type ValidationTraceBuildResult,
  validationTraceDescriptorError,
  validationTraceValueCbor,
} from "./validation-trace.js";

/**
 * A block's validation traces: one member for each included forced
 * transaction and each normal transaction, under the event key the transition
 * trace encoded for it. `eventMembers` holds every source event's key once,
 * in source order: withdrawals, forced transactions, L2 transactions,
 * deposits.
 */
export const buildValidationTraces = (input: {
  readonly eventMembers: readonly RetainedEventToStepMember[];
  readonly withdrawalCount: number;
  readonly forcedEntries: readonly ForcedTransactionsDB.Entry[];
  readonly classifiedForced: readonly ClassifiedForcedTransaction[];
  readonly normalTxs: readonly Tx.EntryWithTimeStamp[];
  readonly material: CommitTxDeltas["material"];
  readonly nativeClient: NativeMpfOwnerClient;
}): Effect.Effect<ValidationTraceBuildResult, MpfError | DatabaseError> =>
  Effect.gen(function* () {
    if (input.forcedEntries.length + input.normalTxs.length === 0) {
      return {
        validationTracesRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
        validationTraceMembers: [],
        validationTraceCount: 0,
      };
    }
    const forcedOffset = input.withdrawalCount;
    const normalOffset = forcedOffset + input.forcedEntries.length;
    const forcedByOrderId = new Map(
      input.classifiedForced.map((classified) => [
        classified.entry[ForcedTransactionsDB.Columns.TX_ORDER_ID].toString(
          "hex",
        ),
        classified,
      ]),
    );
    const forcedValidationInputs = yield* Effect.forEach(
      input.forcedEntries,
      (entry) =>
        Effect.gen(function* () {
          const classified = forcedByOrderId.get(
            entry[ForcedTransactionsDB.Columns.TX_ORDER_ID].toString("hex"),
          );
          const canonicalTransactionCbor =
            entry[ForcedTransactionsDB.Columns.NATIVE_TX_CBOR];
          if (classified === undefined || canonicalTransactionCbor == null) {
            return yield* Effect.fail(
              new DatabaseError({
                table: ForcedTransactionsDB.tableName,
                message:
                  "V1 forced transaction is missing validation-trace source material",
                cause: `tx_order_id=${entry[
                  ForcedTransactionsDB.Columns.TX_ORDER_ID
                ].toString("hex")}`,
              }),
            );
          }
          return {
            canonicalTransactionCbor: Buffer.from(canonicalTransactionCbor),
            sourceKind: "forced" as const,
            verdict:
              classified.rejectionCode === null
                ? ("accepted" as const)
                : ("rejected" as const),
            rejectionReason: classified.rejectionReason,
          };
        }),
    );
    const validationTraceMembers = yield* Effect.try({
      try: (): RetainedValidationTraceMember[] => [
        ...forcedValidationInputs.map((forced, index) => {
          const { eventKey, keyCbor } =
            input.eventMembers[forcedOffset + index]!;
          const valueCbor = validationTraceValueCbor({
            ...forced,
            eventKeyCbor: keyCbor,
          });
          return { eventKey, keyCbor, valueCbor };
        }),
        ...input.normalTxs.map((entry, index) => {
          const { eventKey, keyCbor } =
            input.eventMembers[normalOffset + index]!;
          const valueCbor =
            input.material.get(entry[Tx.Columns.TX_ID].toString("hex"))
              ?.traceValue ??
            validationTraceValueCbor({
              eventKeyCbor: keyCbor,
              canonicalTransactionCbor: Buffer.from(entry[Tx.Columns.TX]),
              sourceKind: "normal",
              verdict: "accepted",
              rejectionReason: null,
            });
          return { eventKey, keyCbor, valueCbor };
        }),
      ],
      catch: validationTraceDescriptorError,
    });
    const validationTracesRoot = yield* countedRootFromEncodedEntries(
      SDK.ROOT_DOMAINS.validationTraces,
      validationTraceMembers.map((member) => ({
        key: member.keyCbor,
        value: member.valueCbor,
      })),
      input.nativeClient,
    );
    return {
      validationTracesRoot,
      validationTraceMembers,
      validationTraceCount: validationTraceMembers.length,
    };
  });
