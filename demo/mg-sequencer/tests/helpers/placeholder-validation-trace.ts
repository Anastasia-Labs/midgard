/** The retained validation-trace members of a block a test builds by hand. */
import { Effect } from "effect";

import {
  eventKeyCbor,
  type ValidationTraceTransactionInput,
} from "../../src/mpf/trace-events.js";
import {
  type RetainedValidationTraceMember,
  validationTraceDescriptorError,
  validationTraceValueCbor,
} from "../../src/mpf/validation-trace.js";

/** Each transaction's member: its event key and placeholder descriptor. */
export const buildPlaceholderValidationTraceMembers = (input: {
  readonly transactions: readonly ValidationTraceTransactionInput[];
}) =>
  Effect.forEach(
    input.transactions,
    (transaction): Effect.Effect<RetainedValidationTraceMember, unknown> =>
      Effect.gen(function* () {
        const keyCbor = yield* eventKeyCbor(transaction.eventKey);
        const valueCbor = yield* Effect.try({
          try: () =>
            validationTraceValueCbor({ ...transaction, eventKeyCbor: keyCbor }),
          catch: validationTraceDescriptorError,
        });
        return { eventKey: transaction.eventKey, keyCbor, valueCbor };
      }),
  );
