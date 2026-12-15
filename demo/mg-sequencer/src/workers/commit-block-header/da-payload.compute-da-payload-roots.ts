import { setImmediate } from "node:timers/promises";

import * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKDa from "@al-ft/midgard-sdk/da";
import { Effect } from "effect";

import { currentScratchRuntime } from "../../mpf/engine-config.js";
import { type MpfError } from "../../mpf/index.js";
import { countedRootFromEncodedEntries } from "../../mpf/transition-trace.apply-trace-ledger-ops-to-mpf.js";

export type PayloadRootSet = {
  readonly utxosRoot: string;
  readonly withdrawalsRoot: string;
  readonly forcedTransactionsRoot: string;
  readonly transactionsRoot: string;
  readonly depositsRoot: string;
  readonly transitionTraceRoot: string;
  readonly eventToStepRoot: string;
  readonly validationTracesRoot: string;
};

/**
 * Six roots are reconstructed from the blobs. Replay checks the post-state
 * root, and the header pins the validation-trace root to the empty tree.
 */
export const computeDaPayloadRoots = (
  lists: SDKDa.DaBlockView,
  utxosRoot: string,
): Effect.Effect<PayloadRootSet, MpfError> =>
  Effect.gen(function* () {
    const [
      withdrawalsRoot,
      forcedTransactionsRoot,
      transactionsRoot,
      depositsRoot,
      transitionTraceRoot,
      eventToStepRoot,
    ] = yield* Effect.all(
      [
        authenticatedPayloadRoot(
          SDK.ROOT_DOMAINS.withdrawals,
          lists.withdrawals,
        ),
        authenticatedPayloadRoot(
          SDK.ROOT_DOMAINS.forcedTransactionsV1,
          lists.forced_transactions,
        ),
        authenticatedPayloadRoot(
          SDK.ROOT_DOMAINS.transactionsV1,
          lists.transactions,
        ),
        authenticatedPayloadRoot(SDK.ROOT_DOMAINS.deposits, lists.deposits),
        authenticatedPayloadRoot(
          SDK.ROOT_DOMAINS.transitionTrace,
          lists.transition_trace,
        ),
        authenticatedPayloadRoot(
          SDK.ROOT_DOMAINS.eventToStep,
          lists.event_to_step,
        ),
      ],
      { concurrency: "unbounded" },
    );
    return {
      utxosRoot,
      withdrawalsRoot,
      forcedTransactionsRoot,
      transactionsRoot,
      depositsRoot,
      transitionTraceRoot,
      eventToStepRoot,
      validationTracesRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    };
  });

const authenticatedPayloadRoot = (
  domain: SDK.RootDomain,
  entries: readonly SDKDa.DaPayloadEntry[],
): Effect.Effect<string, MpfError> =>
  Effect.gen(function* () {
    const { build } = yield* currentScratchRuntime;
    const encoded: { key: Buffer; value: Buffer }[] = [];
    let lastYieldMs = performance.now();
    for (const [key, value] of entries) {
      if (performance.now() - lastYieldMs >= 8) {
        yield* Effect.promise(() => setImmediate());
        lastYieldMs = performance.now();
      }
      encoded.push({
        key: Buffer.from(key, "hex"),
        value: Buffer.from(value, "hex"),
      });
    }
    return yield* countedRootFromEncodedEntries(
      domain,
      encoded,
      build === undefined ? undefined : { buildScratchRoot: build },
    );
  });

/** The header commits to counts computed from the same lists as the roots. */
export const countMismatches = (
  header: SDK.Header,
  view: SDKDa.DaBlockView,
): readonly string[] => {
  const total =
    view.deposits.length +
    view.withdrawals.length +
    view.forced_transactions.length +
    view.transactions.length;
  const counts = {
    depositCount: BigInt(view.deposits.length),
    withdrawalCount: BigInt(view.withdrawals.length),
    forcedTransactionCount: BigInt(view.forced_transactions.length),
    l2TransactionCount: BigInt(view.transactions.length),
    totalEventCount: BigInt(total),
    transitionStepCount: BigInt(view.transition_trace.length),
    validationTraceCount: 0n,
  };
  return (Object.keys(counts) as (keyof typeof counts)[]).filter(
    (key) => counts[key] !== header[key],
  );
};

export const rootMismatches = (
  expected: PayloadRootSet,
  actual: PayloadRootSet,
): readonly string[] =>
  [
    expected.utxosRoot === actual.utxosRoot ? null : "utxos_root",
    expected.withdrawalsRoot === actual.withdrawalsRoot
      ? null
      : "withdrawals_root",
    expected.forcedTransactionsRoot === actual.forcedTransactionsRoot
      ? null
      : "forced_transactions_root",
    expected.transactionsRoot === actual.transactionsRoot
      ? null
      : "transactions_root",
    expected.depositsRoot === actual.depositsRoot ? null : "deposits_root",
    expected.transitionTraceRoot === actual.transitionTraceRoot
      ? null
      : "transition_trace_root",
    expected.eventToStepRoot === actual.eventToStepRoot
      ? null
      : "event_to_step_root",
    expected.validationTracesRoot === actual.validationTracesRoot
      ? null
      : "validation_traces_root",
  ].filter((field): field is string => field !== null);
