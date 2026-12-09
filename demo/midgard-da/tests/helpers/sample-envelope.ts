import { wrapDaPayload } from "@al-ft/midgard-core/da-payload-envelope";
import * as SDKCore from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKQueue from "@al-ft/midgard-sdk/state-queue";

export const makeSampleEnvelope = async (
  nonce: number,
  opts: {
    readonly startTime?: bigint;
    readonly mode?: "identity" | "zstd";
    readonly withDeposit?: boolean;
  } = {},
): Promise<{
  readonly headerHash: string;
  readonly envelopeCbor: Buffer;
  readonly innerCbor: Buffer;
}> => {
  const startTime =
    opts.startTime ?? BigInt(1_700_000_000_000 + nonce * 10_000);
  const withDeposit = opts.withDeposit ?? false;
  const header: SDKCore.Header = {
    prevUtxosRoot: SDKCore.EMPTY_MERKLE_TREE_ROOT,
    utxosRoot: SDKCore.EMPTY_MERKLE_TREE_ROOT,
    withdrawalsRoot: SDKCore.EMPTY_MERKLE_TREE_ROOT,
    ...SDKCore.EMPTY_HEADER_TRANSITION_COMMITMENTS,
    transactionsRoot: SDKCore.EMPTY_MERKLE_TREE_ROOT,
    depositsRoot: withDeposit
      ? "aa".repeat(32)
      : SDKCore.EMPTY_MERKLE_TREE_ROOT,
    transitionTraceRoot: withDeposit
      ? "bb".repeat(32)
      : SDKCore.EMPTY_MERKLE_TREE_ROOT,
    eventToStepRoot: withDeposit
      ? "cc".repeat(32)
      : SDKCore.EMPTY_MERKLE_TREE_ROOT,
    depositCount: withDeposit ? 1n : 0n,
    totalEventCount: withDeposit ? 1n : 0n,
    transitionStepCount: withDeposit ? 1n : 0n,
    startTime,
    endTime: startTime + 5_000n,
    blockSlot: BigInt(100 + nonce),
    expectedNetworkId: 0n,
    minFeeA: 0n,
    minFeeB: 0n,
    totalFees: 0n,
    prevHeaderHash: SDKCore.GENESIS_HEADER_HASH,
    operatorVkey: "33".repeat(28),
    protocolVersion: 1n,
  };
  const headerHash = SDKQueue.stateQueueHeaderHash(header);
  const innerCbor = SDKDa.encodeDaPayload({
    version: SDKDa.DA_PAYLOAD_VERSION,
    block_body: {
      header_hash: headerHash,
      header,
      withdrawals: [],
      forced_transactions: [],
      transactions: [],
      transaction_preimages: [],
      forced_transaction_preimages: [],
      deposits: withDeposit ? [["01", "02"]] : [],
      transition_trace: [],
      event_to_step: [],
      validation_traces: [],
      validation_trace_witnesses: [],
      counts: {
        withdrawalCount: 0n,
        forcedTransactionCount: 0n,
        l2TransactionCount: 0n,
        depositCount: withDeposit ? 1n : 0n,
        totalEventCount: withDeposit ? 1n : 0n,
        transitionStepCount: withDeposit ? 1n : 0n,
        validationTraceCount: 0n,
      },
    },
  });
  const mode = opts.mode ?? "zstd";
  const envelopeCbor = await wrapDaPayload(
    innerCbor,
    mode === "zstd" ? { mode: "zstd", zstdLevel: 3 } : { mode: "identity" },
  );
  return { headerHash, envelopeCbor, innerCbor };
};
