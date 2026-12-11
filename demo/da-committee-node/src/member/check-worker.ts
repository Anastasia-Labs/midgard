// A check worker: runs the per-blob checks and builds commitments for the
// member's main thread, one job at a time.
import { parentPort } from "node:worker_threads";

import { midgardBlake2bReady } from "@al-ft/midgard-core/codec";
import { DaWireError } from "@al-ft/midgard-core/da-blob";
import { buildDaCommitmentV1 } from "@al-ft/midgard-core/da-commitment";

import {
  BlobCheckRefusal,
  checkBlob,
  DA_LEAF_ROOTS,
} from "../da/blob-check.js";
import type { CheckJob, CheckReply } from "./check-protocol.js";

const answer = async (
  job: CheckJob,
): Promise<{ reply: CheckReply; transfer: ArrayBuffer[] }> => {
  try {
    // Hashing falls back to a slower implementation until this resolves.
    await midgardBlake2bReady;
    if (job.kind === "commitment") {
      const { commitment, cbor } = buildDaCommitmentV1(job);
      return {
        reply: { id: job.id, kind: "committed", commitment, cbor },
        transfer: [],
      };
    }
    const result = await checkBlob(job.blob);
    return {
      reply: { id: job.id, kind: "passed", result },
      // Each request owns its whole buffer.
      transfer: DA_LEAF_ROOTS.map(
        (root) => result.requests[root].buffer as ArrayBuffer,
      ),
    };
  } catch (error) {
    if (error instanceof BlobCheckRefusal || error instanceof DaWireError) {
      return { reply: { id: job.id, kind: "refused" }, transfer: [] };
    }
    return {
      reply: {
        id: job.id,
        kind: "failed",
        error: error instanceof Error ? error : new Error(String(error)),
      },
      transfer: [],
    };
  }
};

const port = parentPort;
if (port === null) {
  throw new Error("the check worker runs on a worker thread");
}
port.on("message", (job: CheckJob) => {
  void answer(job).then(({ reply, transfer }) => {
    port.postMessage(reply, transfer);
  });
});
