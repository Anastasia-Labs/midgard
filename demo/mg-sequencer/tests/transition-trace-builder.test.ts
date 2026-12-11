import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import * as SDK from "@al-ft/midgard-sdk/core";
import { it } from "@effect/vitest";
import { Effect } from "effect";
import { describe, expect } from "vitest";

import {
  buildTransitionTraceResult as buildTransitionTraceResultFromMpf,
  MidgardMpf,
  type MpfBatchOp,
  type TransitionTraceSourceEvent,
} from "../src/mpf/index.js";
import {
  depositEventKey,
  forcedTransactionEventKey,
  l2TransactionEventKey,
  withdrawalEventKey,
} from "./helpers/transition-fixtures.js";
import {
  buildTransitionTraceResult,
  expectIncrementalTraceMatchesSnapshot,
  initialUtxo,
  makeLedgerMpf,
  noOpEvent,
  output,
  outRef,
} from "./transition-trace-builder.snapshot-trace-oracle.js";

describe("transition trace builder", () => {
  it.effect("always emits the exact V1 transition-step schema", () =>
    Effect.gen(function* () {
      const ledgerMpf = yield* makeLedgerMpf([initialUtxo(10)]);
      const result = yield* buildTransitionTraceResultFromMpf({
        ledgerMpf,
        sourceEvents: [
          noOpEvent("ForcedTransaction", forcedTransactionEventKey(2)),
        ],
        withdrawalCount: 0,
        forcedTransactionCount: 1,
        l2TransactionCount: 0,
        depositCount: 0,
      });

      expect(result.transitionTraceMembers).toHaveLength(1);
      expect(result.transitionTraceMembers[0]!.value.schema_version).toBe(1n);
    }),
  );

  it.effect(
    "replays every transition step with byte-identical scratch and fromList roots",
    () =>
      Effect.gen(function* () {
        const initialUtxos = [initialUtxo(10), initialUtxo(20)];
        const sourceEvents: TransitionTraceSourceEvent[] = [
          noOpEvent("Withdrawal", withdrawalEventKey(1)),
          noOpEvent("ForcedTransaction", forcedTransactionEventKey(2)),
          {
            phase: "L2Transaction",
            eventKey: l2TransactionEventKey(3),
            fee: 0n,
            ledgerOps: [
              { type: "delete", key: outRef(10) },
              { type: "insert", key: outRef(11), value: output(11) },
            ],
          },
          {
            phase: "Deposit",
            eventKey: depositEventKey(4),
            fee: 0n,
            ledgerOps: [{ type: "insert", key: outRef(12), value: output(12) }],
          },
        ];
        const initialOps: MpfBatchOp[] = initialUtxos.map((entry) => ({
          type: "insert",
          key: entry.outref,
          value: entry.output,
        }));
        const scratch = yield* MidgardMpf.createScratch("trace-scratch");
        yield* scratch.applyBatch(initialOps);
        const fromList = yield* MidgardMpf.createScratchFromList(
          "trace-fromlist",
          initialUtxos.map((entry) => ({
            key: entry.outref,
            value: entry.output,
          })),
        );

        const scratchResult = yield* buildTransitionTraceResultFromMpf({
          ledgerMpf: scratch,
          sourceEvents,
          withdrawalCount: 1,
          forcedTransactionCount: 1,
          l2TransactionCount: 1,
          depositCount: 1,
        });
        const fromListResult = yield* buildTransitionTraceResultFromMpf({
          ledgerMpf: fromList,
          sourceEvents,
          withdrawalCount: 1,
          forcedTransactionCount: 1,
          l2TransactionCount: 1,
          depositCount: 1,
        });

        expect(fromListResult.finalUtxosRoot).toBe(
          scratchResult.finalUtxosRoot,
        );
        expect(fromListResult.transitionTraceRoot).toBe(
          scratchResult.transitionTraceRoot,
        );
        expect(fromListResult.eventToStepRoot).toBe(
          scratchResult.eventToStepRoot,
        );
        const proof = yield* fromList.prove(outRef(12));
        expect((yield* fromList.verify(proof, true)).toString("hex")).toBe(
          scratchResult.finalUtxosRoot,
        );
        yield* scratch.close();
        yield* fromList.close();
      }),
  );

  it.effect(
    "incremental MPF builder matches the full-snapshot builder for a multi-event fixture",
    () =>
      Effect.gen(function* () {
        const initialUtxos = [initialUtxo(10), initialUtxo(20)];
        const sourceEvents: TransitionTraceSourceEvent[] = [
          noOpEvent("Withdrawal", withdrawalEventKey(1)),
          noOpEvent("ForcedTransaction", forcedTransactionEventKey(2)),
          {
            phase: "L2Transaction",
            eventKey: l2TransactionEventKey(3),
            fee: 0n,
            ledgerOps: [
              { type: "delete", key: outRef(10) },
              { type: "insert", key: outRef(11), value: output(11) },
            ],
          },
          {
            phase: "Deposit",
            eventKey: depositEventKey(4),
            fee: 0n,
            ledgerOps: [{ type: "insert", key: outRef(12), value: output(12) }],
          },
        ];

        yield* expectIncrementalTraceMatchesSnapshot({
          initialUtxos,
          sourceEvents,
          withdrawalCount: 1,
          forcedTransactionCount: 1,
          l2TransactionCount: 1,
          depositCount: 1,
        });
      }),
  );

  it.effect(
    "preserves snapshot semantics for delete-insert, insert-delete, and no-op events",
    () =>
      Effect.gen(function* () {
        const result = yield* expectIncrementalTraceMatchesSnapshot({
          initialUtxos: [initialUtxo(30)],
          sourceEvents: [
            {
              phase: "L2Transaction",
              eventKey: l2TransactionEventKey(10),
              fee: 0n,
              ledgerOps: [
                { type: "delete", key: outRef(30) },
                { type: "insert", key: outRef(30), value: output(31) },
              ],
            },
            {
              phase: "L2Transaction",
              eventKey: l2TransactionEventKey(11),
              fee: 0n,
              ledgerOps: [
                { type: "insert", key: outRef(32), value: output(32) },
                { type: "delete", key: outRef(32) },
              ],
            },
            noOpEvent("L2Transaction", l2TransactionEventKey(12)),
          ],
          withdrawalCount: 0,
          forcedTransactionCount: 0,
          l2TransactionCount: 3,
          depositCount: 0,
        });

        const [deleteInsert, insertDelete, noOp] =
          result.transitionTraceMembers.map((member) => member.value);
        expect(deleteInsert!.pre_utxos_root).not.toBe(
          deleteInsert!.post_utxos_root,
        );
        expect(insertDelete!.pre_utxos_root).toBe(
          insertDelete!.post_utxos_root,
        );
        expect(noOp!.pre_utxos_root).toBe(noOp!.post_utxos_root);
        expect(result.finalUtxosRoot).toBe(noOp!.post_utxos_root);
      }),
  );

  it.effect(
    "incremental builder rejects missing deletes without moving root",
    () =>
      Effect.gen(function* () {
        const ledgerMpf = yield* makeLedgerMpf([initialUtxo(40)]);
        const before = yield* ledgerMpf.rootHex();
        const result = yield* buildTransitionTraceResultFromMpf({
          ledgerMpf,
          sourceEvents: [
            {
              phase: "L2Transaction",
              eventKey: l2TransactionEventKey(20),
              fee: 0n,
              ledgerOps: [{ type: "delete", key: outRef(41) }],
            },
          ],
          withdrawalCount: 0,
          forcedTransactionCount: 0,
          l2TransactionCount: 1,
          depositCount: 0,
        }).pipe(Effect.either);

        expect(result._tag).toBe("Left");
        expect(yield* ledgerMpf.rootHex()).toBe(before);
      }),
  );

  it.effect(
    "incremental builder rejects duplicate inserts without moving root",
    () =>
      Effect.gen(function* () {
        const ledgerMpf = yield* makeLedgerMpf([initialUtxo(42)]);
        const before = yield* ledgerMpf.rootHex();
        const result = yield* buildTransitionTraceResultFromMpf({
          ledgerMpf,
          sourceEvents: [
            {
              phase: "L2Transaction",
              eventKey: l2TransactionEventKey(21),
              fee: 0n,
              ledgerOps: [
                { type: "insert", key: outRef(42), value: output(43) },
              ],
            },
          ],
          withdrawalCount: 0,
          forcedTransactionCount: 0,
          l2TransactionCount: 1,
          depositCount: 0,
        }).pipe(Effect.either);

        expect(result._tag).toBe("Left");
        expect(yield* ledgerMpf.rootHex()).toBe(before);
      }),
  );

  it.effect(
    "failed incremental trace construction restores the failed event pre-root",
    () =>
      Effect.gen(function* () {
        const ledgerMpf = yield* makeLedgerMpf([]);
        const expectedPreFailedEventMpf = yield* makeLedgerMpf([]);
        yield* expectedPreFailedEventMpf.applyBatch([
          { type: "insert", key: outRef(50), value: output(50) },
        ]);
        const expectedPreFailedEventRoot =
          yield* expectedPreFailedEventMpf.rootHex();

        const result = yield* buildTransitionTraceResultFromMpf({
          ledgerMpf,
          sourceEvents: [
            {
              phase: "L2Transaction",
              eventKey: l2TransactionEventKey(30),
              fee: 0n,
              ledgerOps: [
                { type: "insert", key: outRef(50), value: output(50) },
              ],
            },
            {
              phase: "L2Transaction",
              eventKey: l2TransactionEventKey(31),
              fee: 0n,
              ledgerOps: [
                { type: "insert", key: outRef(50), value: output(51) },
              ],
            },
          ],
          withdrawalCount: 0,
          forcedTransactionCount: 0,
          l2TransactionCount: 2,
          depositCount: 0,
        }).pipe(Effect.either);

        expect(result._tag).toBe("Left");
        expect(yield* ledgerMpf.rootHex()).toBe(expectedPreFailedEventRoot);
      }),
  );

  it.effect(
    "updates the scratch trie root and live entries after an incremental trace succeeds",
    () =>
      Effect.gen(function* () {
        const ledgerMpf = yield* MidgardMpf.createScratch("transition-trace");
        yield* ledgerMpf.applyBatch([
          { type: "insert", key: outRef(60), value: output(60) },
        ]);
        const result = yield* buildTransitionTraceResultFromMpf({
          ledgerMpf,
          sourceEvents: [
            {
              phase: "L2Transaction",
              eventKey: l2TransactionEventKey(40),
              fee: 0n,
              ledgerOps: [
                { type: "delete", key: outRef(60) },
                { type: "insert", key: outRef(61), value: output(61) },
              ],
            },
          ],
          withdrawalCount: 0,
          forcedTransactionCount: 0,
          l2TransactionCount: 1,
          depositCount: 0,
        });

        expect(yield* ledgerMpf.rootHex()).toBe(result.finalUtxosRoot);
        expect((yield* ledgerMpf.get(outRef(60)))._tag).toBe("None");
        expect((yield* ledgerMpf.get(outRef(61)))._tag).toBe("Some");
        yield* ledgerMpf.close();
      }),
  );

  it.effect(
    "builds exact phase order and one event-to-step member per source",
    () =>
      Effect.gen(function* () {
        const events: TransitionTraceSourceEvent[] = [
          noOpEvent("Withdrawal", withdrawalEventKey(1)),
          noOpEvent("ForcedTransaction", forcedTransactionEventKey(2)),
          {
            phase: "L2Transaction",
            eventKey: l2TransactionEventKey(3),
            fee: 0n,
            ledgerOps: [
              { type: "delete", key: outRef(10) },
              { type: "insert", key: outRef(11), value: output(11) },
            ],
          },
          {
            phase: "Deposit",
            eventKey: depositEventKey(4),
            fee: 0n,
            ledgerOps: [{ type: "insert", key: outRef(12), value: output(12) }],
          },
        ];

        const result = yield* buildTransitionTraceResult({
          initialUtxos: [initialUtxo(10)],
          sourceEvents: events,
          withdrawalCount: 1,
          forcedTransactionCount: 1,
          l2TransactionCount: 1,
          depositCount: 1,
        });

        expect(
          result.transitionTraceMembers.map((member) => member.value.phase),
        ).toEqual([
          "Withdrawal",
          "ForcedTransaction",
          "L2Transaction",
          "Deposit",
        ]);
        expect(
          result.transitionTraceMembers.map(
            (member) => member.value.step_index,
          ),
        ).toEqual([0n, 1n, 2n, 3n]);
        expect(
          result.eventToStepMembers.map((member) => member.value.step_index),
        ).toEqual([0n, 1n, 2n, 3n]);
        expect(result.transitionTraceRoot).not.toBe(SDK.EMPTY_MERKLE_TREE_ROOT);
        expect(result.eventToStepRoot).not.toBe(SDK.EMPTY_MERKLE_TREE_ROOT);
        expect(result.totalEventCount).toBe(4);
        expect(result.transitionStepCount).toBe(4);

        const [withdrawalStep, forcedStep, l2Step, depositStep] =
          result.transitionTraceMembers.map((member) => member.value);
        expect(withdrawalStep!.pre_utxos_root).toBe(
          withdrawalStep!.post_utxos_root,
        );
        expect(forcedStep!.pre_utxos_root).toBe(forcedStep!.post_utxos_root);
        expect(l2Step!.pre_utxos_root).not.toBe(l2Step!.post_utxos_root);
        expect(depositStep!.pre_utxos_root).not.toBe(
          depositStep!.post_utxos_root,
        );
        expect(result.finalUtxosRoot).toBe(depositStep!.post_utxos_root);
      }),
  );

  it.effect("rejects a same-block deposit spend before deposits execute", () =>
    Effect.gen(function* () {
      const result = yield* buildTransitionTraceResult({
        initialUtxos: [],
        sourceEvents: [
          {
            phase: "L2Transaction",
            eventKey: l2TransactionEventKey(1),
            fee: 0n,
            ledgerOps: [{ type: "delete", key: outRef(20) }],
          },
          {
            phase: "Deposit",
            eventKey: depositEventKey(2),
            fee: 0n,
            ledgerOps: [{ type: "insert", key: outRef(20), value: output(20) }],
          },
        ],
        withdrawalCount: 0,
        forcedTransactionCount: 0,
        l2TransactionCount: 1,
        depositCount: 1,
      }).pipe(Effect.either);

      expect(result._tag).toBe("Left");
    }),
  );

  it.effect("changes the trace root when an intermediate root changes", () =>
    Effect.gen(function* () {
      const build = (value: Buffer) =>
        buildTransitionTraceResult({
          initialUtxos: [],
          sourceEvents: [
            {
              phase: "L2Transaction",
              eventKey: l2TransactionEventKey(1),
              fee: 0n,
              ledgerOps: [{ type: "insert", key: outRef(30), value }],
            },
            {
              phase: "L2Transaction",
              eventKey: l2TransactionEventKey(2),
              fee: 0n,
              ledgerOps: [{ type: "delete", key: outRef(30) }],
            },
          ],
          withdrawalCount: 0,
          forcedTransactionCount: 0,
          l2TransactionCount: 2,
          depositCount: 0,
        });
      const left = yield* build(output(30));
      const right = yield* build(output(31));

      expect(left.finalUtxosRoot).toBe(right.finalUtxosRoot);
      expect(left.transitionTraceRoot).not.toBe(right.transitionTraceRoot);
    }),
  );

  it.effect("changes the event-to-step root when step indexes change", () =>
    Effect.gen(function* () {
      const build = (sourceEvents: readonly TransitionTraceSourceEvent[]) =>
        buildTransitionTraceResult({
          initialUtxos: [],
          sourceEvents,
          withdrawalCount: sourceEvents.filter(
            (event) => event.phase === "Withdrawal",
          ).length,
          forcedTransactionCount: 0,
          l2TransactionCount: 0,
          depositCount: sourceEvents.filter(
            (event) => event.phase === "Deposit",
          ).length,
        });
      const first = noOpEvent("Withdrawal", withdrawalEventKey(1));
      const second = noOpEvent("Withdrawal", withdrawalEventKey(2));
      const left = yield* build([first, second]);
      const right = yield* build([second, first]);

      expect(left.eventToStepRoot).not.toBe(right.eventToStepRoot);
    }),
  );

  it.effect("rejects duplicate source keys before root construction", () =>
    Effect.gen(function* () {
      const duplicate = withdrawalEventKey(1);
      const result = yield* buildTransitionTraceResult({
        initialUtxos: [],
        sourceEvents: [
          noOpEvent("Withdrawal", duplicate),
          noOpEvent("Withdrawal", duplicate),
        ],
        withdrawalCount: 2,
        forcedTransactionCount: 0,
        l2TransactionCount: 0,
        depositCount: 0,
      }).pipe(Effect.either);

      expect(result._tag).toBe("Left");
    }),
  );

  it.effect(
    "rejects source counts and actual ledger operations above the V1 consensus profile",
    () =>
      Effect.gen(function* () {
        const excessiveSourceCount = yield* buildTransitionTraceResult({
          initialUtxos: [],
          sourceEvents: [],
          withdrawalCount: MIDGARD_CONSENSUS_LIMITS.maxWithdrawalCount + 1,
          forcedTransactionCount: 0,
          l2TransactionCount: 0,
          depositCount: 0,
        }).pipe(Effect.either);
        expect(excessiveSourceCount._tag).toBe("Left");

        const excessiveOperations = yield* buildTransitionTraceResult({
          initialUtxos: [],
          sourceEvents: [
            {
              phase: "L2Transaction",
              eventKey: l2TransactionEventKey(99),
              fee: 0n,
              ledgerOps: Array.from(
                {
                  length: MIDGARD_CONSENSUS_LIMITS.maxLedgerOperationCount + 1,
                },
                () => ({ type: "delete" as const, key: outRef(1) }),
              ),
            },
          ],
          withdrawalCount: 0,
          forcedTransactionCount: 0,
          l2TransactionCount: 1,
          depositCount: 0,
        }).pipe(Effect.either);
        expect(excessiveOperations._tag).toBe("Left");
      }),
  );

  it.effect("rejects duplicate forced transaction order event keys", () =>
    Effect.gen(function* () {
      const duplicate = forcedTransactionEventKey(1);
      const result = yield* buildTransitionTraceResult({
        initialUtxos: [],
        sourceEvents: [
          noOpEvent("ForcedTransaction", duplicate),
          noOpEvent("ForcedTransaction", duplicate),
        ],
        withdrawalCount: 0,
        forcedTransactionCount: 2,
        l2TransactionCount: 0,
        depositCount: 0,
      }).pipe(Effect.either);

      expect(result._tag).toBe("Left");
    }),
  );

  it.effect("rejects non-canonical phase ordering", () =>
    Effect.gen(function* () {
      const result = yield* buildTransitionTraceResult({
        initialUtxos: [],
        sourceEvents: [
          noOpEvent("Deposit", depositEventKey(1)),
          noOpEvent("L2Transaction", l2TransactionEventKey(2)),
        ],
        withdrawalCount: 0,
        forcedTransactionCount: 0,
        l2TransactionCount: 1,
        depositCount: 1,
      }).pipe(Effect.either);

      expect(result._tag).toBe("Left");
    }),
  );

  it.effect("rejects source count mismatches", () =>
    Effect.gen(function* () {
      const result = yield* buildTransitionTraceResult({
        initialUtxos: [],
        sourceEvents: [noOpEvent("Withdrawal", withdrawalEventKey(1))],
        withdrawalCount: 1,
        forcedTransactionCount: 0,
        l2TransactionCount: 0,
        depositCount: 0,
        expectedTotalEventCount: 2,
      }).pipe(Effect.either);

      expect(result._tag).toBe("Left");
    }),
  );
});
