/** Independent descriptor vectors for forced-transaction and codec tests.
 * The V1 block header always carries an empty validation tree. */
import { encodeTransitionEventKeyCbor } from "@al-ft/midgard-fault-proofs/block-replay";
import {
  type EventKey,
  type RejectionReason,
  ValidationTraceDescriptor,
} from "@al-ft/midgard-sdk/core";
import { validationTraceDescriptorDataFromCore } from "@al-ft/midgard-sdk/da";
import {
  placeholderValidationTraceDescriptorV1,
  validationTransactionCommitmentV1,
} from "@al-ft/midgard-validation/validation-machine";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";

type Transaction = {
  readonly eventKey: EventKey;
  readonly canonicalTransactionCbor: Buffer;
  readonly sourceKind: "normal" | "forced";
  readonly verdict: "accepted" | "rejected";
  readonly rejectionReason: RejectionReason | null;
};

export const buildPlaceholderValidationTraceMembers = (input: {
  readonly transactions: readonly Transaction[];
}) =>
  Effect.forEach(input.transactions, (transaction) =>
    Effect.gen(function* () {
      const keyCbor = encodeTransitionEventKeyCbor(transaction.eventKey);
      const valueCbor = yield* Effect.try({
        try: () => {
          const descriptor = placeholderValidationTraceDescriptorV1(
            {
              eventKeyCbor: keyCbor,
              transactionCommitment:
                validationTransactionCommitmentV1(transaction),
            },
            transaction.verdict,
            transaction.rejectionReason,
          );
          return Buffer.from(
            Data.to(
              validationTraceDescriptorDataFromCore(descriptor),
              ValidationTraceDescriptor,
            ),
            "hex",
          );
        },
        catch: (cause) =>
          new Error("Failed to derive a placeholder validation descriptor", {
            cause,
          }),
      });
      return { eventKey: transaction.eventKey, keyCbor, valueCbor };
    }),
  );
