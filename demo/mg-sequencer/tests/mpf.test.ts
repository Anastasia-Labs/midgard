import * as SDK from "@al-ft/midgard-sdk/core";
import { it } from "@effect/vitest";
import { Data as LucidData } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect } from "vitest";

import * as Ledger from "../src/database/utils/ledger.js";
import * as Tx from "../src/database/utils/tx.js";
import {
  acceptedTransactionLedgerWitnesses,
  rejectedForcedTransactionLedgerWitnesses,
} from "../src/mpf/event-window.js";
import {
  encodeEventToStepValueCbor,
  encodeTransitionEventKeyCbor,
  encodeTransitionIntegerCbor,
  encodeTransitionPhaseCbor,
  encodeTransitionStepCbor,
  estimateMpfStoredValueBytes,
  keyValuePhasNonMembershipProof,
  keyValuePhasProof,
  keyValuePhasRoot,
  keyValuePhasRootWithCount,
  MidgardMpf,
  type MpfBatchOp,
  refuseMalformedMempoolCandidates,
  setMpfScratchBuild,
  verifyKeyValuePhasMembershipProof,
  verifyKeyValuePhasNonMembershipProof,
} from "../src/mpf/index.js";
import type { DecodedMempoolTxForCommit } from "../src/mpf/mempool-order.js";

const key1 = Buffer.from("01", "hex");
const key2 = Buffer.from("02", "hex");
const key3 = Buffer.from("03", "hex");
const value1 = Buffer.from("aa", "hex");
const value2 = Buffer.from("bb", "hex");
const value3 = Buffer.from("cc", "hex");
const makeTxHash = (byte: number) => Buffer.alloc(32, byte);
const makeOutRef = (byte: number) => Buffer.from([byte, 0]);
const makeDecodedMempoolTx = ({
  txHash,
  spent,
  produced,
}: {
  readonly txHash: Buffer;
  readonly spent: readonly Buffer[];
  readonly produced: readonly Buffer[];
}): DecodedMempoolTxForCommit => ({
  entry: {
    [Tx.Columns.TX_ID]: txHash,
    [Tx.Columns.TX]: txHash,
    [Tx.Columns.TIMESTAMPTZ]: new Date(0),
  },
  txHash,
  txCbor: txHash,
  spent,
  produced: produced.map((outRef) => ({
    [Ledger.Columns.OUTREF]: outRef,
    [Ledger.Columns.OUTPUT]: Buffer.from("01", "hex"),
  })),
});

describe("Midgard scratch MPF wrapper and PHAS proofs", () => {
  it("conservatively estimates raw path-cache nodes without JSON encoding", () => {
    const values = [
      {
        __kind: "Leaf",
        prefix: "abc",
        key: "01".repeat(32),
        value: "ff".repeat(4_096),
      },
      {
        __kind: "Branch",
        prefix: "",
        children: Array.from({ length: 16 }, (_, index) =>
          index % 3 === 0 ? index.toString(16).repeat(64) : null,
        ),
        size: 1_000_000,
      },
    ];
    for (const value of values) {
      expect(estimateMpfStoredValueBytes(value)).toBeGreaterThanOrEqual(
        Buffer.byteLength(JSON.stringify(value)),
      );
    }
  });

  it("matches Lucid canonical Plutus CBOR for every transition variant and integer boundary", () => {
    const lucidEncode = (value: unknown, schema: unknown): string =>
      LucidData.to(value as never, schema as never);
    const outputReference: SDK.OutputReference = {
      transactionId: "11".repeat(32),
      outputIndex: 24n,
    };
    const eventKeys: readonly SDK.EventKey[] = [
      { WithdrawalEventKey: { withdrawal_id: outputReference } },
      { ForcedTransactionEventKey: { tx_order_id: outputReference } },
      { L2TransactionEventKey: { tx_id: "22".repeat(32) } },
      { DepositEventKey: { deposit_id: outputReference } },
    ];
    const phases: readonly SDK.TransitionPhase[] = [
      "Withdrawal",
      "ForcedTransaction",
      "L2Transaction",
      "Deposit",
    ];
    const integerBoundaries = [
      0n,
      23n,
      24n,
      255n,
      256n,
      65_535n,
      65_536n,
      4_294_967_295n,
      4_294_967_296n,
      18_446_744_073_709_551_615n,
      18_446_744_073_709_551_616n,
      -1n,
      -24n,
      -25n,
      -256n,
      -257n,
      -18_446_744_073_709_551_616n,
      -18_446_744_073_709_551_617n,
    ];
    for (const integer of integerBoundaries) {
      expect(encodeTransitionIntegerCbor(integer).toString("hex")).toBe(
        lucidEncode(integer, LucidData.Integer()),
      );
    }
    for (const [index, eventKey] of eventKeys.entries()) {
      const phase = phases[index]!;
      expect(encodeTransitionEventKeyCbor(eventKey).toString("hex")).toBe(
        lucidEncode(eventKey, SDK.EventKeySchema),
      );
      expect(encodeTransitionPhaseCbor(phase).toString("hex")).toBe(
        lucidEncode(phase, SDK.TransitionPhaseSchema),
      );
      const eventToStep: SDK.EventToStepValue = {
        step_index: integerBoundaries[index + 1]!,
        phase,
      };
      expect(encodeEventToStepValueCbor(eventToStep).toString("hex")).toBe(
        lucidEncode(eventToStep, SDK.EventToStepValueSchema),
      );
      const transitionStep: SDK.TransitionStep = {
        schema_version: 1n,
        step_index: integerBoundaries[index + 1]!,
        event_key: eventKey,
        phase,
        pre_utxos_root: "33".repeat(32),
        post_utxos_root: "44".repeat(32),
        pre_fees_collected: 0n,
        post_fees_collected: 0n,
      };
      expect(encodeTransitionStepCbor(transitionStep).toString("hex")).toBe(
        lucidEncode(transitionStep, SDK.TransitionStepSchema),
      );
    }
  });

  it.effect("initializes scratch tries to the Midgard MPF empty root", () =>
    Effect.gen(function* () {
      const mpf = yield* MidgardMpf.createScratch("test-mpf");
      const root = yield* mpf.root();
      const rootHex = yield* mpf.rootHex();
      const rootIsEmpty = yield* mpf.rootIsEmpty();
      yield* mpf.close();

      expect(root).toStrictEqual(
        Buffer.from(SDK.EMPTY_MERKLE_TREE_ROOT, "hex"),
      );
      expect(rootHex).toBe(SDK.EMPTY_MERKLE_TREE_ROOT);
      expect(rootIsEmpty).toBe(true);
    }),
  );

  it.effect("rejects duplicate inserts and missing deletes", () =>
    Effect.gen(function* () {
      const mpf = yield* MidgardMpf.createScratch("test-mpf");
      yield* mpf.insert(key1, value1);
      const duplicate = yield* mpf.insert(key1, value1).pipe(Effect.either);
      const missingDelete = yield* mpf.delete(key2).pipe(Effect.either);

      expect(duplicate._tag).toBe("Left");
      expect(missingDelete._tag).toBe("Left");
    }),
  );

  it.effect(
    "normalizes a delete-to-empty root to the canonical Midgard empty root",
    () =>
      Effect.gen(function* () {
        const mpf = yield* MidgardMpf.createScratch("test-mpf-empty-delete");
        yield* mpf.insert(key3, value3);
        yield* mpf.delete(key3);
        const rootHex = yield* mpf.rootHex();
        yield* mpf.close();

        expect(rootHex).toBe(SDK.EMPTY_MERKLE_TREE_ROOT);
      }),
  );

  it.effect("applies batches deterministically and preserves old roots", () =>
    Effect.gen(function* () {
      const mpf = yield* MidgardMpf.createScratch("test-mpf");
      const ops: MpfBatchOp[] = [
        { type: "insert", key: key1, value: value1 },
        { type: "insert", key: key2, value: value2 },
      ];
      yield* mpf.applyBatch(ops);
      const firstRoot = yield* mpf.root();
      yield* mpf.delete(key1);
      const secondRoot = yield* mpf.rootHex();
      yield* mpf.resetToRoot(firstRoot);
      const restored = yield* mpf.get(key1);

      expect(firstRoot.toString("hex")).not.toBe(secondRoot);
      expect(restored._tag).toBe("Some");
    }),
  );

  it.effect(
    "produces the same root for the same inserts in different orders",
    () =>
      Effect.gen(function* () {
        const left = yield* MidgardMpf.createScratch("left");
        const right = yield* MidgardMpf.createScratch("right");

        yield* left.applyBatch([
          { type: "insert", key: key1, value: value1 },
          { type: "insert", key: key2, value: value2 },
        ]);
        yield* right.applyBatch([
          { type: "insert", key: key2, value: value2 },
          { type: "insert", key: key1, value: value1 },
        ]);

        expect(yield* left.rootHex()).toBe(yield* right.rootHex());
      }),
  );

  it.effect("rolls back a failed batch to its starting root", () =>
    Effect.gen(function* () {
      const mpf = yield* MidgardMpf.createScratch("test-mpf");
      yield* mpf.insert(key1, value1);
      const before = yield* mpf.rootHex();
      const result = yield* mpf
        .applyBatch([
          { type: "insert", key: key2, value: value2 },
          { type: "insert", key: key1, value: value1 },
        ])
        .pipe(Effect.either);
      const after = yield* mpf.rootHex();
      const key2AfterFailure = yield* mpf.get(key2);

      expect(result._tag).toBe("Left");
      expect(after).toBe(before);
      expect(key2AfterFailure._tag).toBe("None");
    }),
  );

  it.effect("creates and verifies membership proofs", () =>
    Effect.gen(function* () {
      const mpf = yield* MidgardMpf.createScratch("test-mpf");
      yield* mpf.insert(key1, value1);
      const proof = yield* mpf.prove(key1);
      const root = yield* mpf.root();
      const verifiedRoot = yield* mpf.verify(proof, true);

      expect(proof.cbor.length).toBeGreaterThan(0);
      expect(verifiedRoot).toStrictEqual(root);
    }),
  );

  it.effect("builds PHAS roots and proofs without runtime fromList", () =>
    Effect.gen(function* () {
      const phasKey = Buffer.from("4101", "hex");
      const phasValue = Buffer.from("41aa", "hex");
      const root = yield* keyValuePhasRoot([phasKey], [phasValue]);
      const proof = yield* keyValuePhasProof([phasKey], [phasValue], phasKey);

      expect(root).not.toBe(SDK.EMPTY_MERKLE_TREE_ROOT);
      expect(proof).toBeDefined();
    }),
  );

  it.effect("canonicalizes PHAS root inputs and commits the item count", () =>
    Effect.gen(function* () {
      const left = yield* keyValuePhasRootWithCount(
        [key2, key1],
        [value2, value1],
      );
      const right = yield* keyValuePhasRootWithCount(
        [key1, key2],
        [value1, value2],
      );

      expect(left.root).toBe(right.root);
      expect(left.count).toBe(2n);
      expect(left.entries.map((entry) => entry.key.toString("hex"))).toEqual([
        "01",
        "02",
      ]);
    }),
  );

  it.effect("rejects duplicate PHAS root keys before root construction", () =>
    Effect.gen(function* () {
      const result = yield* keyValuePhasRoot(
        [key1, key1],
        [value1, value2],
      ).pipe(Effect.either);

      expect(result._tag).toBe("Left");
    }),
  );

  it.effect("builds and verifies PHAS non-membership proofs", () =>
    Effect.gen(function* () {
      const root = yield* keyValuePhasRoot([key1], [value1]);
      const proof = yield* keyValuePhasNonMembershipProof(
        [key1],
        [value1],
        key2,
      );
      const membership = yield* keyValuePhasProof([key1], [value1], key1);

      yield* verifyKeyValuePhasNonMembershipProof({
        root,
        key: key2,
        proof,
      });
      yield* verifyKeyValuePhasMembershipProof({
        root,
        key: key1,
        value: value1,
        proof: membership,
      });

      const presentKey = yield* verifyKeyValuePhasNonMembershipProof({
        root,
        key: key1,
        proof,
      }).pipe(Effect.either);

      expect(presentKey._tag).toBe("Left");
    }),
  );

  it.effect(
    "verifies PHAS non-membership through a skipped non-terminal leaf",
    () =>
      Effect.gen(function* () {
        const keys = [
          Buffer.from("phas-leaf-skip-16"),
          Buffer.from("phas-leaf-skip-42"),
        ];
        const values = [Buffer.from("a"), Buffer.from("c")];
        const absent = Buffer.from("phas-leaf-skip-0");
        const root = yield* keyValuePhasRoot(keys, values);
        const proof = yield* keyValuePhasNonMembershipProof(
          keys,
          values,
          absent,
        );
        expect(proof).toHaveLength(2);
        expect(proof[0]).toMatchObject({ Leaf: { skip: 1n } });

        yield* verifyKeyValuePhasNonMembershipProof({
          root,
          key: absent,
          proof,
        });
      }),
  );

  it.effect("rejects PHAS membership proofs with the wrong value", () =>
    Effect.gen(function* () {
      const root = yield* keyValuePhasRoot([key1], [value1]);
      const proof = yield* keyValuePhasProof([key1], [value1], key1);
      const result = yield* verifyKeyValuePhasMembershipProof({
        root,
        key: key1,
        value: value2,
        proof,
      }).pipe(Effect.either);

      expect(result._tag).toBe("Left");
    }),
  );

  it.effect("proves insert and fromList scratch roots are byte-identical", () =>
    Effect.gen(function* () {
      const keys = [
        Buffer.from("100000", "hex"),
        Buffer.from("100001", "hex"),
        Buffer.from("10ffff", "hex"),
        Buffer.from("f00000", "hex"),
      ];
      const values = keys.map((_, index) => Buffer.alloc(8, index + 1));
      setMpfScratchBuild("insert");
      const insertRoot = yield* keyValuePhasRoot(keys, values);
      setMpfScratchBuild("fromlist");
      const fromListRoot = yield* keyValuePhasRoot(keys, values);
      const proof = yield* keyValuePhasProof(keys, values, keys[2]!);
      yield* verifyKeyValuePhasMembershipProof({
        root: fromListRoot,
        key: keys[2]!,
        value: values[2]!,
        proof,
      });
      setMpfScratchBuild("insert");

      expect(fromListRoot).toBe(insertRoot);
    }),
  );

  it.effect("fails closed on duplicate normal L2 transaction ids", () =>
    Effect.gen(function* () {
      const txHash = makeTxHash(3);
      const result = yield* refuseMalformedMempoolCandidates([
        makeDecodedMempoolTx({
          txHash,
          spent: [makeOutRef(3)],
          produced: [makeOutRef(4)],
        }),
        makeDecodedMempoolTx({
          txHash,
          spent: [makeOutRef(5)],
          produced: [makeOutRef(6)],
        }),
      ]).pipe(Effect.either);

      expect(result._tag).toBe("Left");
    }),
  );

  it.effect(
    "fails closed when an applied transaction's input is absent from the state before it",
    () =>
      Effect.gen(function* () {
        const present = "aa".repeat(36);
        const absent = "bb".repeat(36);
        const state = new Map([[present, Buffer.from("01", "hex")]]);
        const subject = { table: "test", txIdHex: "cc".repeat(32) };

        const witnesses = yield* acceptedTransactionLedgerWitnesses(
          state,
          subject,
          [present, present],
        );
        expect(witnesses.map((entry) => entry.outRef.toString("hex"))).toEqual([
          present,
        ]);

        const result = yield* acceptedTransactionLedgerWitnesses(
          state,
          subject,
          [present, absent],
        ).pipe(Effect.either);
        expect(result._tag).toBe("Left");
        expect(
          rejectedForcedTransactionLedgerWitnesses(state, [
            present,
            absent,
          ]).map((entry) => entry.outRef.toString("hex")),
        ).toEqual([present]);
      }),
  );
});
