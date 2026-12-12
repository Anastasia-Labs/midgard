import * as SDKDa from "@al-ft/midgard-sdk/da";
import { Effect, Option } from "effect";

import { readRetainedBlock } from "../da/retained-block.js";
import { DatabaseError } from "../database/utils/common.js";
import { Database, NodeConfig } from "../services/index.js";
import { type BlockTxPayload } from "./utils.submit-recovery-options.js";

/** Fetch the transactions of a block from its retained blobs. */
export const fetchFirstBlockTxs = (
  headerHash: Buffer,
): Effect.Effect<
  {
    txs: readonly BlockTxPayload[];
    txHashes: readonly Buffer[];
  },
  DatabaseError,
  Database | NodeConfig
> =>
  Effect.gen(function* () {
    const stored = yield* readRetainedBlock(headerHash);
    if (Option.isNone(stored)) {
      return { txs: [], txHashes: [] };
    }
    const view = yield* Effect.tryPromise({
      try: () => SDKDa.decodeDaBlockView(stored.value),
      catch: (cause) =>
        new DatabaseError({
          table: "node_block_manifests",
          message: `Failed to decode retained DA payload for merge header ${headerHash.toString("hex")}`,
          cause,
        }),
    });
    const txHashes = view.transactions.map(([key]) => Buffer.from(key, "hex"));
    if (txHashes.length === 0) {
      return { txs: [], txHashes };
    }
    const preimageById = new Map<string, Buffer>();
    for (const [key, value] of view.transaction_preimages) {
      preimageById.set(key.toLowerCase(), Buffer.from(value, "hex"));
    }
    const txs: BlockTxPayload[] = [];
    for (const txHash of txHashes) {
      const txCbor = preimageById.get(txHash.toString("hex"));
      if (txCbor !== undefined) {
        txs.push({
          txId: txHash,
          txCbor,
        });
      }
    }
    return { txs, txHashes };
  });
