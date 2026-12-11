import {
  encodeMidgardForcedTxCanonical,
  materializeMidgardForcedTxFromCanonical,
} from "@al-ft/midgard-core/codec";
import {
  encodeEventToStepValueCbor,
  encodeTransitionIntegerCbor,
  encodeTransitionStepCbor,
} from "@al-ft/midgard-fault-proofs/block-replay";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { countsFromLengths, headerFor } from "./da-payload.record.js";
import { rebind } from "./helpers/foreign-block.js";
import { buildPlaceholderValidationTraceMembers } from "./helpers/placeholder-validation-trace.js";
import { buildNativeTx } from "./native-transaction-integration.build-native-tx.js";
import { ALWAYS_SUCCEEDS_SPEND_SCRIPT_HEX } from "./native-transaction-integration.script-witness-item-to-versioned.js";

// A real canonical rejected forced transaction leaves the ledger unchanged but
// commits nonempty transaction, transition, mapping and validation roots.
export const fixture = async (
  options: {
    readonly withProgram?: boolean;
    readonly orderByte?: string;
    /** A forced transaction to carry instead, rejected with `rejection`. */
    readonly forced?: {
      readonly cbor: Buffer;
      readonly reason: SDK.RejectionReason;
    };
  } = {},
) => {
  const transaction = materializeMidgardForcedTxFromCanonical(
    buildNativeTx({
      spendInputOutRefs: [],
      referenceInputOutRefs: [],
      scriptWitnessItems:
        options.withProgram !== true
          ? []
          : [
              {
                language: "PlutusV3",
                scriptBytes: Buffer.from(
                  ALWAYS_SUCCEEDS_SPEND_SCRIPT_HEX,
                  "hex",
                ),
              },
            ],
    }).tx,
  );
  const cbor =
    options.forced?.cbor ?? encodeMidgardForcedTxCanonical(transaction);
  const reason = options.forced?.reason ?? "EmptyInputs";
  const { encodeForcedInclusionValueV1 } = await import(
    "../src/database/forcedTransactions.js"
  );
  const encoded = await Effect.runPromise(
    encodeForcedInclusionValueV1({
      nativeTxCbor: cbor,
      verdict: { ForcedTxInvalid: { reason } },
    }),
  );
  const orderId = {
    transactionId: (options.orderByte ?? "5a").repeat(32),
    outputIndex: 0n,
  };
  const key = Data.to(orderId, SDK.OutputReference);
  const eventKey: SDK.EventKey = {
    ForcedTransactionEventKey: { tx_order_id: orderId },
  };
  const eventCbor = Data.to(eventKey, SDK.EventKey);
  const roots = Object.fromEntries(
    [
      "utxosRoot",
      "withdrawalsRoot",
      "forcedTransactionsRoot",
      "transactionsRoot",
      "depositsRoot",
      "transitionTraceRoot",
      "eventToStepRoot",
      "validationTracesRoot",
    ].map((key) => [key, SDK.EMPTY_MERKLE_TREE_ROOT]),
  ) as Parameters<typeof headerFor>[0];
  const counts = {
    ...countsFromLengths({ forcedTransactions: 1 }),
    validationTraceCount: 1n,
  };
  const header = headerFor(roots, counts);
  const [member] = await Effect.runPromise(
    buildPlaceholderValidationTraceMembers({
      transactions: [
        {
          eventKey,
          canonicalTransactionCbor: cbor,
          sourceKind: "forced",
          verdict: "rejected",
          rejectionReason: reason,
        },
      ],
    }),
  );
  if (member === undefined) throw new Error("missing fixture trace");
  return rebind({
    header,
    forcedTransactions: [
      { key, value: encoded.value.toString("hex"), tx: cbor.toString("hex") },
    ],
    transitionTrace: [
      [
        encodeTransitionIntegerCbor(0n).toString("hex"),
        encodeTransitionStepCbor({
          schema_version: 1n,
          step_index: 0n,
          event_key: eventKey,
          phase: "ForcedTransaction",
          pre_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          post_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
          pre_fees_collected: 0n,
          post_fees_collected: 0n,
        }).toString("hex"),
      ],
    ],
    eventToStep: [
      [
        eventCbor,
        encodeEventToStepValueCbor({
          step_index: 0n,
          phase: "ForcedTransaction",
        }).toString("hex"),
      ],
    ],
    validationTraces: [[eventCbor, member.valueCbor.toString("hex")]],
  });
};
