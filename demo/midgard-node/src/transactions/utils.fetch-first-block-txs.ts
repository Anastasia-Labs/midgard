import * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { fromHex } from "@lucid-evolution/lucid";
import { Effect, Option } from "effect";

import { decodeStoredPayload } from "../da/stored-payload.js";
import * as DaPayloadsDB from "../database/daPayloads.js";
import { DatabaseError } from "../database/utils/common.js";
import { Database } from "../services/index.js";
import { type BlockTxPayload } from "./utils.submit-recovery-options.js";

/**
 * Fetch transactions of the first block directly from its retained `da_payloads`
 * row (decoupled from `BlocksDB` / `ImmutableDB`).
 *
 * @param firstBlockUTxO - UTxO of the first block in queue.
 * @returns An Effect that resolves to an array of transactions, and block's
 *          header hash.
 */
export const fetchFirstBlockTxs = (
  firstBlockUTxO: SDKStateQueue.StateQueueUTxO,
): Effect.Effect<
  {
    txs: readonly BlockTxPayload[];
    txHashes: readonly Buffer[];
    headerHash: Buffer;
  },
  SDK.HashingError | SDK.DataCoercionError | DatabaseError,
  Database
> =>
  Effect.gen(function* () {
    const blockHeader = yield* SDK.getHeaderFromStateQueueDatum(
      firstBlockUTxO.datum,
    );
    const headerHash: Buffer = yield* SDK.hashBlockHeader(blockHeader).pipe(
      Effect.map((hh) => Buffer.from(fromHex(hh))),
    );
    const stored = yield* DaPayloadsDB.retrieveByHeaderHash(headerHash);
    if (Option.isNone(stored)) {
      return { txs: [], txHashes: [], headerHash };
    }
    const payload = yield* Effect.tryPromise({
      try: () =>
        decodeStoredPayload({
          payloadCbor: stored.value[DaPayloadsDB.Columns.PAYLOAD_CBOR],
          schemaVersion: stored.value[DaPayloadsDB.Columns.VERSION],
        }),
      catch: (cause) =>
        new DatabaseError({
          table: DaPayloadsDB.tableName,
          message: `Failed to decode retained DA payload for merge header ${headerHash.toString("hex")}`,
          cause,
        }),
    });
    const txHashes = payload.block_body.transactions.map(([key]) =>
      Buffer.from(key, "hex"),
    );
    if (txHashes.length === 0) {
      return { txs: [], txHashes, headerHash };
    }
    const preimageById = new Map<string, Buffer>();
    for (const [key, value] of payload.block_body.transaction_preimages) {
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
    return { txs, txHashes, headerHash };
  });
