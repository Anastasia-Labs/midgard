import { encodeMidgardSpendInputItem } from "@al-ft/midgard-core/codec";
import { type DaEntry, encodeDaBlockBytes } from "@al-ft/midgard-core/da-blob";
import { hashBlockHeader, type Header } from "@al-ft/midgard-sdk/core";
import { makeNativeTx } from "@al-ft/midgard-validation/tests/validation-fixtures";
import { Effect } from "effect";

import type { ProjectionBlock } from "../../src/projection/bulk-write.js";

/**
 * These fixtures exercise SQLite after replay. Use real canonical transaction
 * preimages, ids and compressed blobs, with synthetic roots and no signatures.
 */
export const bulkProjectionBlock = async (
  spent: readonly Buffer[],
  outputs: readonly Buffer[],
): Promise<ProjectionBlock> => {
  const produced = new Map<string, Buffer>();
  const transactions: [string, string][] = [];
  function* entries(): Generator<DaEntry> {
    for (const [i, output] of outputs.entries()) {
      const { txId, txCbor } = makeNativeTx({
        spendInputs: i === outputs.length - 1 ? spent.slice(i) : [spent[i]!],
        outputs: [output],
        omitVkeyWitness: true,
      });
      const outRef = encodeMidgardSpendInputItem({ txId, outputIndex: 0 });
      produced.set(outRef.toString("hex"), output);
      transactions.push([txId.toString("hex"), txCbor.toString("hex")]);
      yield { kind: "transaction", tx: txCbor };
    }
  }
  const payloadEnvelopeCbor = await encodeDaBlockBytes(entries());
  const count = BigInt(transactions.length);
  const header: Header = {
    prevHeaderHash: "aa".repeat(28),
    prevUtxosRoot: "11".repeat(32),
    utxosRoot: "22".repeat(32),
    transactionsRoot: "33".repeat(32),
    depositsRoot: "00".repeat(32),
    withdrawalsRoot: "00".repeat(32),
    forcedTransactionsRoot: "00".repeat(32),
    transitionTraceRoot: "44".repeat(32),
    eventToStepRoot: "55".repeat(32),
    validationTracesRoot: "66".repeat(32),
    l2TransactionCount: count,
    depositCount: 0n,
    withdrawalCount: 0n,
    forcedTransactionCount: 0n,
    totalEventCount: count,
    transitionStepCount: count,
    validationTraceCount: count,
    startTime: 10_000n,
    endTime: 30_000n,
    blockSlot: 0n,
    expectedNetworkId: 0n,
    minFeeA: 0n,
    minFeeB: 0n,
    totalFees: 0n,
    operatorVkey: "77".repeat(28),
    protocolVersion: 1n,
  };
  return {
    header,
    headerHash: await Effect.runPromise(hashBlockHeader(header)),
    prevHeaderHash: header.prevHeaderHash,
    blockTimeMs: Number(header.endTime),
    anchorSlot: 1_000,
    anchorHeight: 100,
    headLevel: "landed",
    spent: spent.map((outRef) => outRef.toString("hex")),
    produced,
    txIds: transactions.map(([id]) => id),
    transactions,
    depositIds: [],
    withdrawalIds: [],
    forcedTxIds: [],
    view: {
      deposits: [],
      withdrawals: [],
      forced_transactions: [],
      forced_transaction_preimages: [],
    },
    payloadEnvelopeCbor,
  };
};
