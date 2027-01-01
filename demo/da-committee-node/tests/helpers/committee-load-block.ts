import { createHash } from "node:crypto";
import { readFile, writeFile } from "node:fs/promises";
import { join } from "node:path";
import { DatabaseSync } from "node:sqlite";
import { deserialize, Serializer } from "node:v8";

import { encodeCborInteger } from "@al-ft/midgard-core/codec/cbor";
import { computeHash28 } from "@al-ft/midgard-core/codec/hash";
import type { DaBlobClientBlock } from "@al-ft/midgard-da/blob-client";
import {
  encodeScratchRootRequest,
  type NativeChildRpc,
  requestScratchRoot,
} from "@al-ft/midgard-mpf-native";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { loadTransaction } from "./committee-load-tx.js";

type Leaf = { key: Buffer; value: Buffer };

/** Prepare distinct signed transactions and their two canonical trace entries
 * before the timed run. Only the six roots checked by DA are constructed.
 * The UTxO roots stand in for sequencer execution. */
export const prepareMixedBlocks = async (
  directory: string,
  rpc: NativeChildRpc,
  blockCount: number,
  size: number,
  redeemerBytes: number,
) => {
  const root = async (domain: SDK.RootDomain, leaves: Leaf[]) =>
    Effect.runPromise(
      SDK.commitCountedRootProgram({
        domain,
        phasRoot: await requestScratchRoot(
          rpc,
          encodeScratchRootRequest(leaves),
        ),
        count: BigInt(leaves.length),
      }),
    );
  let prevHeaderHash = "00".repeat(28);
  let state = SDK.EMPTY_MERKLE_TREE_ROOT;
  // Uniqueness includes warm-up. Store ids on disk, since a two-hour
  // run has more entries than a JS Set supports. Only read our own files.
  const unique = new DatabaseSync(join(directory, "ids.sqlite"));
  const file = (index: number) => join(directory, String(index));
  try {
    unique.exec("CREATE TABLE ids(id BLOB PRIMARY KEY) WITHOUT ROWID");
    const insert = unique.prepare("INSERT INTO ids VALUES (?)");
    for (let round = 0; round < blockCount; round++) {
      const prevUtxosRoot = state;
      const {
        transactions,
        leaves,
        steps,
        events,
        totalFees,
        finalRoot,
        entries,
      } = mixedEntries(size, redeemerBytes, round * size, prevUtxosRoot);
      state = finalRoot;
      unique.exec("BEGIN");
      for (const { id } of transactions) insert.run(id);
      unique.exec("COMMIT");
      const blockSlot = BigInt(1001 + round);
      const fields = {
        prevUtxosRoot,
        utxosRoot: state,
        transactionsRoot: await root(SDK.ROOT_DOMAINS.transactionsV1, leaves),
        transitionTraceRoot: await root(
          SDK.ROOT_DOMAINS.transitionTrace,
          steps,
        ),
        eventToStepRoot: await root(SDK.ROOT_DOMAINS.eventToStep, events),
        depositsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
        withdrawalsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
        forcedTransactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
        l2TransactionCount: BigInt(size),
        withdrawalCount: 0n,
        forcedTransactionCount: 0n,
        depositCount: 0n,
        startTime: blockSlot * 1000n - 1n,
        endTime: blockSlot * 1000n + 999n,
        totalFees,
        prevHeaderHash,
        operatorVkey: "01".repeat(28),
      };
      await Effect.runPromise(
        SDK.validateHeaderTransitionCommitmentsProgram(fields),
      );
      const header = SDK.encodeHeaderCbor(fields);
      prevHeaderHash = computeHash28(header).toString("hex");
      // Repack the generator's sparse views into filled Buffer pools.
      // Serializer preserves each pool across the disk round trip. With
      // serialize() a single MessagePort batch would clone a whole block.
      const encoder = new Serializer();
      encoder.writeHeader();
      encoder.writeValue({
        blockTimeMs: Number(fields.endTime),
        header: Buffer.from(header),
        transactions: transactions.map(({ id, bytes }) => ({
          id: Buffer.from(id),
          bytes: Buffer.from(bytes),
        })),
        entries: entries.map(({ kind, key, value }) => ({
          kind,
          key: Buffer.from(key),
          value: Buffer.from(value),
        })),
      } satisfies DaBlobClientBlock);
      await writeFile(file(round), encoder.releaseBuffer());
    }
  } finally {
    unique.close();
  }
  return async (index: number): Promise<DaBlobClientBlock> =>
    deserialize(await readFile(file(index))) as DaBlobClientBlock;
};

export function mixedEntries(
  size: number,
  redeemerBytes: number,
  offset = 0,
  initialRoot = SDK.EMPTY_MERKLE_TREE_ROOT,
) {
  // Derive Plutus Data CBOR envelopes once from SDK schemas instead of
  // invoking WASM `Data.to` twice per transaction across 10k-tx blocks.
  const sentinel = Buffer.alloc(32, 0xaa);
  const evTemplate = Buffer.from(
    Data.to(
      { L2TransactionEventKey: { tx_id: sentinel.toString("hex") } },
      SDK.EventKey,
    ),
    "hex",
  );
  const evPos = evTemplate.indexOf(sentinel);
  const evPrefix = evTemplate.subarray(0, evPos);
  const evSuffix = evTemplate.subarray(evPos + 32);

  const stepTemplate = Buffer.from(
    Data.to({ step_index: 0n, phase: "L2Transaction" }, SDK.EventToStepValue),
    "hex",
  );
  const stepPos = stepTemplate.indexOf(encodeCborInteger(0n), 3);
  const stepPrefix = stepTemplate.subarray(0, stepPos);
  const stepSuffix = stepTemplate.subarray(stepPos + 1);

  let state = initialRoot;
  const transactions = [];
  const leaves: Leaf[] = [];
  const steps: Leaf[] = [];
  const events: Leaf[] = [];
  let totalFees = 0n;
  for (let index = 0; index < size; index++) {
    const { txId, txCbor, fee } = loadTransaction(
      offset + index,
      redeemerBytes,
    );
    transactions.push({ id: txId, bytes: txCbor });
    leaves.push({ key: txId, value: SDK.encodeTransactionRootValue(txCbor) });
    const before = state;
    state = createHash("sha256").update(txId).digest("hex");
    const step = {
      step_index: BigInt(index),
      phase: "L2Transaction" as const,
    };
    const event = { L2TransactionEventKey: { tx_id: txId.toString("hex") } };
    const stepIndexCbor = encodeCborInteger(step.step_index);
    steps.push({
      key: stepIndexCbor,
      value: SDK.encodeTransitionStepCbor({
        ...step,
        schema_version: SDK.TRANSITION_STEP_SCHEMA_VERSION,
        event_key: event,
        pre_utxos_root: before,
        post_utxos_root: state,
        pre_fees_collected: totalFees,
        post_fees_collected: totalFees + fee,
      }),
    });
    events.push({
      key: Buffer.concat([evPrefix, txId, evSuffix]),
      value: Buffer.concat([stepPrefix, stepIndexCbor, stepSuffix]),
    });
    totalFees += fee;
  }
  return {
    transactions,
    leaves,
    steps,
    events,
    totalFees,
    finalRoot: state,
    entries: steps.flatMap((step, i) => [
      { kind: "transitionStep" as const, ...step },
      { kind: "eventToStep" as const, ...events[i]! },
    ]),
  };
}
