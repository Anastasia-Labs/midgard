/**
 * Worker-thread entrypoint for parallel stateless L2 transaction validation
 * during `replayBlockEvents` (shared by `mg-node`, `mg-challenger`, and
 * `mg-sequencer` foreign-block import).
 */
import { parentPort } from "node:worker_threads";

import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";

import {
  type StatelessL2BlockParams,
  type StatelessL2Result,
  type StatelessL2TxItem,
  validateStatelessL2Tx,
} from "./block-replay.stateless-l2.js";

export type BlockReplayWorkerRequest = Readonly<{
  id: number;
  params: StatelessL2BlockParams;
  items: readonly StatelessL2TxItem[];
}>;

export type BlockReplayWorkerReply = Readonly<{
  id: number;
  results: readonly StatelessL2Result[];
}>;

const port = parentPort;
if (port === null) {
  throw new Error("block-replay worker requires a parentPort");
}

port.on("message", ({ id, params, items }: BlockReplayWorkerRequest) => {
  const results = items.map((item) => validateStatelessL2Tx(item, params));
  const reply: BlockReplayWorkerReply = { id, results };
  port.postMessage(reply);
});

void ledgerEd25519SignatureReady().then(
  () => port.postMessage({ ready: true }),
  (error: unknown) => {
    setImmediate(() => {
      throw error;
    });
  },
);
