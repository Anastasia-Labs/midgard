import { dirname } from "node:path";

import * as SDK from "@al-ft/midgard-sdk/core";
import { Effect } from "effect";
import * as FS from "fs";

import * as DepositsDB from "../database/deposits.js";
import * as ForcedTransactionsDB from "../database/forcedTransactions.js";
import * as MempoolLedgerDB from "../database/mempoolLedger.js";
import { DatabaseError } from "../database/utils/common.js";
import * as Ledger from "../database/utils/ledger.js";
import * as WithdrawalsDB from "../database/withdrawals.js";
import { MpfError } from "./errors.js";
import {
  ledgerEntryToInsertBatchOp,
  ledgerOutputToInsertBatchOp,
} from "./ledger-delta.js";
import { materializeUtxoPayloadEntries } from "./payload-size.js";
import { type ProcessMpfsConfig } from "./process-config.js";
import {
  type CorpusHexEntry,
  type CorpusLedgerOp,
  type MpfReplayCorpusBlock,
} from "./replay-corpus.js";
import { type TransitionTraceSourceEvent } from "./trace-events.js";
import {
  countedRootFromEncodedEntries,
  type TransitionTraceBuildResult,
} from "./transition-trace.apply-trace-ledger-ops-to-mpf.js";
import { type MpfBatchOp, type MpfInsertBatchOp } from "./types.js";

/** Appends the block to the MPF replay corpus at `recordCorpusPath`. */
export const recordReplayCorpusBlock = ({
  recordCorpusPath,
  baseLedger,
  transitionLedgerOps,
  rawInsertedLedgerOutputsByOutRef,
  includedDepositEntries,
  includedForcedTransactionEntries,
  includedWithdrawalEntries,
  sourceEvents,
  transactionSourceOps,
  transitionTraceBuild,
  utxoRoot,
  txRoot,
}: {
  readonly recordCorpusPath: string;
  readonly baseLedger: ProcessMpfsConfig["baseLedger"];
  readonly transitionLedgerOps: readonly MpfBatchOp[];
  readonly rawInsertedLedgerOutputsByOutRef: ReadonlyMap<string, Buffer>;
  readonly includedDepositEntries: readonly DepositsDB.Entry[];
  readonly includedForcedTransactionEntries: readonly ForcedTransactionsDB.Entry[];
  readonly includedWithdrawalEntries: readonly WithdrawalsDB.Entry[];
  readonly sourceEvents: readonly TransitionTraceSourceEvent[];
  readonly transactionSourceOps: readonly MpfInsertBatchOp[];
  readonly transitionTraceBuild: TransitionTraceBuildResult;
  readonly utxoRoot: string;
  readonly txRoot: string;
}) =>
  Effect.gen(function* () {
    // The corpus records the whole base ledger by its purpose, in out-ref
    // order.
    const initialLedgerEntries: Ledger.MinimalEntry[] = [];
    yield* Effect.tryPromise({
      try: async () => {
        for await (const { outRef, output } of baseLedger.entries())
          initialLedgerEntries.push({
            [Ledger.Columns.OUTREF]: outRef,
            [Ledger.Columns.OUTPUT]: output,
          });
      },
      catch: (cause) =>
        new DatabaseError({
          table: MempoolLedgerDB.tableName,
          message: "Failed to read the base ledger for the replay corpus",
          cause,
        }),
    });
    initialLedgerEntries.sort((left, right) =>
      Buffer.compare(left[Ledger.Columns.OUTREF], right[Ledger.Columns.OUTREF]),
    );
    const finalUtxoEntries = materializeUtxoPayloadEntries(
      initialLedgerEntries,
      transitionLedgerOps,
      rawInsertedLedgerOutputsByOutRef,
    );
    const deposits = includedDepositEntries.map((entry) => ({
      key: Buffer.from(entry[DepositsDB.Columns.ID]),
      value: Buffer.from(entry[DepositsDB.Columns.INFO]),
    }));
    const forcedTransactions = includedForcedTransactionEntries.map(
      (entry) => ({
        key: Buffer.from(entry[ForcedTransactionsDB.Columns.TX_ORDER_ID]),
        value: Buffer.from(
          entry[ForcedTransactionsDB.Columns.FORCED_INCLUSION_VALUE],
        ),
      }),
    );
    const withdrawals = includedWithdrawalEntries.flatMap((entry) => {
      const value = entry[WithdrawalsDB.Columns.SETTLEMENT_EVENT_INFO];
      return value === null
        ? []
        : [
            {
              key: Buffer.from(entry[WithdrawalsDB.Columns.ID]),
              value: Buffer.from(value),
            },
          ];
    });
    const [depositsRoot, withdrawalsRoot, forcedTransactionsRoot] =
      yield* Effect.all(
        [
          countedRootFromEncodedEntries(SDK.ROOT_DOMAINS.deposits, deposits),
          countedRootFromEncodedEntries(
            SDK.ROOT_DOMAINS.withdrawals,
            withdrawals,
          ),
          countedRootFromEncodedEntries(
            SDK.ROOT_DOMAINS.forcedTransactionsV1,
            forcedTransactions,
          ),
        ],
        { concurrency: 1 },
      );
    const encodeEntry = (entry: {
      readonly key: Buffer;
      readonly value: Buffer;
    }): CorpusHexEntry => ({
      key: entry.key.toString("hex"),
      value: entry.value.toString("hex"),
    });
    const encodeOp = (op: MpfBatchOp): CorpusLedgerOp =>
      op.type === "insert"
        ? {
            type: "insert",
            key: op.key.toString("hex"),
            value: op.value.toString("hex"),
          }
        : { type: "delete", key: op.key.toString("hex") };
    const block: MpfReplayCorpusBlock = {
      version: 1,
      label: `commit-${Date.now().toString()}`,
      initialLedgerEntries: initialLedgerEntries.map((entry) =>
        encodeEntry(ledgerEntryToInsertBatchOp(entry)),
      ),
      sourceEvents: sourceEvents.map((event, index) => ({
        phase: event.phase,
        eventKeyCbor:
          transitionTraceBuild.eventToStepMembers[index]!.keyCbor.toString(
            "hex",
          ),
        ledgerOps: event.ledgerOps.map(encodeOp),
        fee: event.fee.toString(),
      })),
      transactionOps: transactionSourceOps.map(encodeEntry),
      deposits: deposits.map(encodeEntry),
      withdrawals: withdrawals.map(encodeEntry),
      forcedTransactions: forcedTransactions.map(encodeEntry),
      finalUtxoEntries: finalUtxoEntries.map((entry) =>
        encodeEntry(
          ledgerOutputToInsertBatchOp({
            outRef: entry.outref,
            outputCbor: entry.output,
          }),
        ),
      ),
      expected: {
        utxoRoot,
        txRoot,
        transitionTraceRoot: transitionTraceBuild.transitionTraceRoot,
        eventToStepRoot: transitionTraceBuild.eventToStepRoot,
        depositsRoot,
        withdrawalsRoot,
        forcedTransactionsRoot,
        transitionRoots: transitionTraceBuild.transitionTraceMembers.map(
          (member) => ({
            pre: member.value.pre_utxos_root,
            post: member.value.post_utxos_root,
          }),
        ),
      },
    };
    yield* Effect.try({
      try: () => {
        FS.mkdirSync(dirname(recordCorpusPath), { recursive: true });
        FS.appendFileSync(recordCorpusPath, `${JSON.stringify(block)}\n`);
      },
      catch: (cause) =>
        MpfError.rootBuild("MPF replay corpus record tap", cause),
    });
  });
