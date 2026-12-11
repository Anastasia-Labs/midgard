/**
 * The DA client's content of a block (`commitDaEntries`), from the input the
 * old payload's sections take, and the entry sizes the planner reads:
 *
 * - transactions in block order; entries in kind order, each kind in the
 *   order the commit step holds it, with no transaction root value and no
 *   validation-trace member;
 * - an unclassified withdrawal fails it as it fails the old sections;
 * - each kind's size is its encoded length, across every CBOR length-head
 *   boundary of every part.
 */
import { type DaEntry, encodeDaEntry } from "@al-ft/midgard-core/da-blob";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import {
  DepositsDB,
  ForcedTransactionsDB,
  WithdrawalsDB,
} from "../src/database/index.js";
import type {
  RetainedEventToStepMember,
  RetainedTransitionTraceMember,
} from "../src/mpf/index.js";
import {
  commitDaPayloadSections,
  type DaPayloadBlockContent,
} from "../src/workers/commit-block-header/submission.assert-pre-submit-da-payload-size.js";
import {
  commitDaEntries,
  daForcedTransactionEntryBytes,
  daKeyedEntryBytes,
  type DaKeyedEntryKind,
  daTransactionEntryBytes,
} from "../src/workers/utils/commit-da-entries.js";
import { mkCandidate, traceFor } from "./helpers/commit-da-frame-fixtures.js";

const bytes = (hexText: string) => Buffer.from(hexText, "hex");
const hex = (value: Uint8Array) => Buffer.from(value).toString("hex");

const withdrawal = (id: string, info: string | null) =>
  ({
    [WithdrawalsDB.Columns.ID]: bytes(id),
    [WithdrawalsDB.Columns.SETTLEMENT_EVENT_INFO]:
      info === null ? null : bytes(info),
  }) as unknown as WithdrawalsDB.Entry;

const deposit = (id: string, info: string) =>
  ({
    [DepositsDB.Columns.ID]: bytes(id),
    [DepositsDB.Columns.INFO]: bytes(info),
  }) as unknown as DepositsDB.Entry;

const forced = (orderId: string, value: string, tx: string) =>
  ({
    [ForcedTransactionsDB.Columns.TX_ORDER_ID]: bytes(orderId),
    [ForcedTransactionsDB.Columns.FORCED_INCLUSION_VALUE]: bytes(value),
    [ForcedTransactionsDB.Columns.NATIVE_TX_CBOR]: bytes(tx),
  }) as unknown as ForcedTransactionsDB.Entry;

const member = <Member>(key: string, value: string) =>
  ({ keyCbor: bytes(key), valueCbor: bytes(value) }) as unknown as Member;

// Each kind out of key order, so a sort anywhere shows.
const content: DaPayloadBlockContent = {
  processedMempoolTxs: [mkCandidate(9), mkCandidate(3)],
  includedWithdrawalEntries: [withdrawal("b1", "b2"), withdrawal("a1", "a2")],
  includedDepositEntries: [deposit("d9", "da"), deposit("d1", "d2")],
  includedForcedTransactionEntries: [
    forced("f9", "fa", "fb"),
    forced("f1", "f2", "f3"),
  ],
  transitionTraceMembers: [
    member<RetainedTransitionTraceMember>("49", "4a"),
    member<RetainedTransitionTraceMember>("41", "42"),
  ],
  eventToStepMembers: [
    member<RetainedEventToStepMember>("59", "5a"),
    member<RetainedEventToStepMember>("51", "52"),
  ],
  validationTraceMembers: [traceFor(9, 4), traceFor(3, 4)],
  transactionRootValues: new Map([
    [mkCandidate(9).tx_id.toString("hex"), bytes("ee")],
  ]),
};

const run = <A, E>(effect: Effect.Effect<A, E>) => Effect.runPromise(effect);

describe("a block's DA client content", () => {
  it("is its transactions in block order and its entries in kind order, each kind as the commit step holds it", async () => {
    const built = await run(commitDaEntries(content));
    expect(built.transactions.map((tx) => [hex(tx.id), hex(tx.bytes)])).toEqual(
      content.processedMempoolTxs.map((tx) => [hex(tx.tx_id), hex(tx.tx)]),
    );
    const k = (
      kind: DaKeyedEntryKind,
      key: string,
      value: string,
    ): DaEntry => ({
      kind,
      key: bytes(key),
      value: bytes(value),
    });
    const expected: DaEntry[] = [
      k("withdrawal", "b1", "b2"),
      k("withdrawal", "a1", "a2"),
      k("deposit", "d9", "da"),
      k("deposit", "d1", "d2"),
      {
        kind: "forcedTransaction",
        key: bytes("f9"),
        value: bytes("fa"),
        tx: bytes("fb"),
      },
      {
        kind: "forcedTransaction",
        key: bytes("f1"),
        value: bytes("f2"),
        tx: bytes("f3"),
      },
      k("transitionStep", "49", "4a"),
      k("transitionStep", "41", "42"),
      k("eventToStep", "59", "5a"),
      k("eventToStep", "51", "52"),
    ];
    expect(built.entries.map((entry) => hex(encodeDaEntry(entry)))).toEqual(
      expected.map((entry) => hex(encodeDaEntry(entry))),
    );
  });

  it("fails on a withdrawal with no settlement event info, as the old payload's sections do", async () => {
    const unclassified = {
      ...content,
      includedWithdrawalEntries: [
        withdrawal("a1", "a2"),
        withdrawal("c1", null),
      ],
    };
    const fields = (error: {
      _tag: string;
      table: string;
      message: string;
      cause?: unknown;
    }) => ({
      tag: error._tag,
      table: error.table,
      message: error.message,
      cause: error.cause,
    });
    const today = await run(Effect.flip(commitDaPayloadSections(unclassified)));
    const built = await run(Effect.flip(commitDaEntries(unclassified)));
    expect(fields(built)).toEqual(fields(today));
    expect(built.cause).toBe("withdrawal_event_id=c1");
  });
});

// Both sides of each length at which a CBOR byte-string head grows (24, 256
// and 65,536 bytes), and the empty and one-byte parts.
const PART_LENGTHS = [0, 1, 23, 24, 255, 256, 65_535, 65_536];
const part = (length: number) => Buffer.alloc(length, 0xa5);
const KEYED_KINDS: readonly DaKeyedEntryKind[] = [
  "withdrawal",
  "deposit",
  "transitionStep",
  "eventToStep",
];

describe("a DA entry's size", () => {
  it("is a transaction entry's encoded length", () => {
    for (const length of PART_LENGTHS)
      expect(daTransactionEntryBytes(length)).toBe(
        encodeDaEntry({ kind: "transaction", tx: part(length) }).length,
      );
  });

  it("is a key-value entry's encoded length, for each part", () => {
    for (const kind of KEYED_KINDS)
      for (const length of PART_LENGTHS)
        for (const [key, value] of [
          [length, 1],
          [1, length],
          [length, length],
        ] as const)
          expect(daKeyedEntryBytes(kind, key, value)).toBe(
            encodeDaEntry({ kind, key: part(key), value: part(value) }).length,
          );
  });

  it("is a forced transaction entry's encoded length, for each part", () => {
    for (const length of PART_LENGTHS)
      for (const [key, value, tx] of [
        [length, 1, 1],
        [1, length, 1],
        [1, 1, length],
        [length, length, length],
      ] as const)
        expect(daForcedTransactionEntryBytes(key, value, tx)).toBe(
          encodeDaEntry({
            kind: "forcedTransaction",
            key: part(key),
            value: part(value),
            tx: part(tx),
          }).length,
        );
  });
});
