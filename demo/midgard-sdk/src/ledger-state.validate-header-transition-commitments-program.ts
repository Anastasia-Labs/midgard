import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import { asDataType } from "@al-ft/midgard-core/lucid-data";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { DataCoercionError } from "./common.js";
import { DaAvailabilityChallengeStatusSchema } from "./da-availability-state.js";
import { EMPTY_MERKLE_TREE_ROOT } from "./ledger-constants.js";
import {
  Header,
  headerEventCount,
  HeaderSchema,
  HeaderTransitionCommitments,
  HeaderTransitionCommitmentsError,
  headerTransitionCommitmentsError,
  type MakeHeaderTransitionCommitmentsInput,
  type ValidateHeaderTransitionCommitmentsInput,
  validateSourceRootCount,
} from "./ledger-state.header-schema.js";

export const validateHeaderTransitionCommitmentsProgram = (
  input: ValidateHeaderTransitionCommitmentsInput,
): Effect.Effect<
  HeaderTransitionCommitments,
  HeaderTransitionCommitmentsError
> =>
  Effect.gen(function* () {
    const commitments: HeaderTransitionCommitments = {
      forcedTransactionsRoot: input.forcedTransactionsRoot,
      transitionTraceRoot: input.transitionTraceRoot,
      eventToStepRoot: input.eventToStepRoot,
      withdrawalCount: input.withdrawalCount,
      forcedTransactionCount: input.forcedTransactionCount,
      l2TransactionCount: input.l2TransactionCount,
      depositCount: input.depositCount,
    };
    const events = headerEventCount(commitments);
    const countEntries = [
      [
        "withdrawalCount",
        commitments.withdrawalCount,
        MIDGARD_CONSENSUS_LIMITS.maxWithdrawalCount,
      ],
      [
        "forcedTransactionCount",
        commitments.forcedTransactionCount,
        MIDGARD_CONSENSUS_LIMITS.maxForcedTransactionCount,
      ],
      [
        "l2TransactionCount",
        commitments.l2TransactionCount,
        MIDGARD_CONSENSUS_LIMITS.maxL2TransactionCount,
      ],
      [
        "depositCount",
        commitments.depositCount,
        MIDGARD_CONSENSUS_LIMITS.maxDepositCount,
      ],
    ] as const;
    for (const [field, count, maximum] of countEntries) {
      if (count < 0n) {
        return yield* Effect.fail(
          headerTransitionCommitmentsError(
            "Header transition commitment counts must be non-negative",
            `${field}=${count.toString()}`,
          ),
        );
      }
      if (count > BigInt(maximum)) {
        return yield* Effect.fail(
          headerTransitionCommitmentsError(
            "Header transition commitment count exceeds the compiled consensus bound",
            `${field}=${count.toString()},maximum=${maximum.toString()}`,
          ),
        );
      }
    }
    yield* validateSourceRootCount(
      "withdrawals",
      input.withdrawalsRoot,
      commitments.withdrawalCount,
    );
    yield* validateSourceRootCount(
      "forced_transactions",
      commitments.forcedTransactionsRoot,
      commitments.forcedTransactionCount,
    );
    yield* validateSourceRootCount(
      "transactions",
      input.transactionsRoot,
      commitments.l2TransactionCount,
    );
    yield* validateSourceRootCount(
      "deposits",
      input.depositsRoot,
      commitments.depositCount,
    );

    const hasTransitionEvents = events > 0n;
    if (hasTransitionEvents) {
      if (commitments.transitionTraceRoot === EMPTY_MERKLE_TREE_ROOT) {
        return yield* Effect.fail(
          headerTransitionCommitmentsError(
            "Refusing non-empty transition counts with an empty transition_trace_root",
            `total_event_count=${events.toString()}`,
          ),
        );
      }
      if (commitments.eventToStepRoot === EMPTY_MERKLE_TREE_ROOT) {
        return yield* Effect.fail(
          headerTransitionCommitmentsError(
            "Refusing non-empty transition counts with an empty event_to_step_root",
            `total_event_count=${events.toString()}`,
          ),
        );
      }
    } else if (
      commitments.transitionTraceRoot !== EMPTY_MERKLE_TREE_ROOT ||
      commitments.eventToStepRoot !== EMPTY_MERKLE_TREE_ROOT
    ) {
      return yield* Effect.fail(
        headerTransitionCommitmentsError(
          "Empty transition counts must use empty transition roots",
          `transition_trace_root=${commitments.transitionTraceRoot},event_to_step_root=${commitments.eventToStepRoot}`,
        ),
      );
    }

    return commitments;
  });

export const makeHeaderTransitionCommitmentsProgram = (
  input: MakeHeaderTransitionCommitmentsInput,
): Effect.Effect<
  HeaderTransitionCommitments,
  HeaderTransitionCommitmentsError
> =>
  validateHeaderTransitionCommitmentsProgram({
    ...input,
    transitionTraceRoot: input.transitionTraceRoot ?? EMPTY_MERKLE_TREE_ROOT,
    eventToStepRoot: input.eventToStepRoot ?? EMPTY_MERKLE_TREE_ROOT,
  });

/**
 * A committed block's state-queue datum. `header.startTime`/`header.endTime`
 * are the event window the block covers; `block_time` is when it was
 * committed: the commit transaction's inclusive validity upper bound (POSIX
 * ms). A catch-up block covers a
 * window that ends before its commit time; every clock (maturity, DA
 * deadlines, fraud-record maturity) reads `block_time`.
 */
export const StateQueueNodeSchema = Data.Object({
  header: HeaderSchema,
  block_time: Data.Integer(),
  da_commitment: Data.Bytes(),
  availability_challenge: Data.Nullable(DaAvailabilityChallengeStatusSchema),
  proven_fraud: Data.Nullable(Data.Bytes({ minLength: 32, maxLength: 32 })),
});

export type StateQueueNode = Data.Static<typeof StateQueueNodeSchema>;

export const StateQueueNode = asDataType<StateQueueNode>(StateQueueNodeSchema);

export const castStateQueueNodeToData = (node: StateQueueNode): unknown =>
  Data.castTo(node, StateQueueNode);

const assertCanonicalCbor = (
  bytes: Uint8Array,
  canonicalHex: string,
  format: string,
): void => {
  if (Buffer.from(bytes).toString("hex") !== canonicalHex) {
    throw new Error(`${format} CBOR must use its exact canonical encoding`);
  }
};

export const encodeHeaderCbor = (header: Header): Buffer => {
  return Buffer.from(Data.to(header, Header), "hex");
};

export const decodeHeaderCbor = (bytes: Uint8Array): Header => {
  const header = Data.from(Buffer.from(bytes).toString("hex"), Header);
  const canonicalHex = Data.to(header, Header);
  assertCanonicalCbor(bytes, canonicalHex, "HeaderV1");
  return header;
};

export const encodeStateQueueNodeCbor = (node: StateQueueNode): Buffer => {
  return Buffer.from(Data.to(node, StateQueueNode), "hex");
};

export const decodeStateQueueNodeCbor = (bytes: Uint8Array): StateQueueNode => {
  const node = Data.from(Buffer.from(bytes).toString("hex"), StateQueueNode);
  const canonicalHex = Data.to(node, StateQueueNode);
  assertCanonicalCbor(bytes, canonicalHex, "StateQueueNodeV1");
  return node;
};

export const getHeaderFromStateQueueDatum = (nodeDatum: {
  readonly data: Parameters<typeof Data.castFrom>[0];
}): Effect.Effect<Header, DataCoercionError> =>
  Effect.try({
    try: () => Data.castFrom(nodeDatum.data, StateQueueNode).header,
    catch: (cause) =>
      new DataCoercionError({
        message: "Failed coercing block's datum data to `StateQueueNodeV1`",
        cause,
      }),
  });

export const getStateQueueNodeFromStateQueueDatum = (nodeDatum: {
  readonly data: Parameters<typeof Data.castFrom>[0];
}): Effect.Effect<StateQueueNode, DataCoercionError> =>
  Effect.try({
    try: () => Data.castFrom(nodeDatum.data, StateQueueNode),
    catch: (cause) =>
      new DataCoercionError({
        message: "Failed coercing block's datum data to `StateQueueNodeV1`",
        cause,
      }),
  });
