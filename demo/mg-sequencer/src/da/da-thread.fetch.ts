import type { DaBlobRetainedDaSource } from "@al-ft/midgard-fault-proofs/transition-trace/fetch";
import { daPayloadAvailabilityBinding } from "@al-ft/midgard-sdk/da";
import { Effect, Ref } from "effect";

import { Globals } from "../services/globals.globals.js";
import type {
  DaFetchBlock,
  DaFetchReply,
  DaFetchRequest,
} from "./da-thread.messages.js";

/** Refuse substituted manifests inside the multi-peer reader, so it can
 * still ask another member for this header. */
export const createDaCommitteeFetch =
  (
    source: Pick<DaBlobRetainedDaSource, "fetchPayloadByHeaderHash">,
  ): DaFetchBlock =>
  async ({ headerHash, daCommitment, availabilityChallenge, authority }) => {
    const result = await source.fetchPayloadByHeaderHash(headerHash, {
      verifyPayload: async (payload) =>
        daPayloadAvailabilityBinding({
          headerHash,
          daCommitment,
          availabilityChallenge,
          authority,
          payload,
        }) === "bound"
          ? { ok: true }
          : {
              ok: false,
              reason: "manifest does not match the on-chain commitment",
            },
    });
    if (!result.ok)
      throw new Error("no committee member supplied the committed block");
    return result.payloadEnvelopeCbor;
  };

export const fetchFromCommittee = (request: DaFetchRequest) =>
  Effect.gen(function* () {
    const globals = yield* Globals;
    const host = yield* Ref.get(globals.DA_THREAD);
    if (host === undefined)
      return yield* Effect.fail(new Error("committee reader unavailable"));
    return yield* Effect.tryPromise(async () => {
      await host.start();
      const port = host.sealPort();
      try {
        return await new Promise<Buffer>((resolve, reject) => {
          port.once("close", () =>
            reject(new Error("committee reader stopped")),
          );
          port.once("message", (reply: DaFetchReply) => {
            if (reply.type === "fetched")
              resolve(
                Buffer.from(
                  reply.bytes.buffer,
                  reply.bytes.byteOffset,
                  reply.bytes.byteLength,
                ),
              );
            else reject(new Error(reply.message));
          });
          port.postMessage(request);
        });
      } finally {
        port.close();
      }
    });
  });
