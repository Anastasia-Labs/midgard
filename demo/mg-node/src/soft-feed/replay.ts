import { withDaRequestDeadline } from "@al-ft/midgard-core/da-request-deadline";
import {
  decodeDaStreamFrames,
  writeDaStreamFrame,
} from "@al-ft/midgard-core/da-stream-codec";
import {
  SOFT_FEED_MAX_MESSAGE_BYTES,
  SOFT_FEED_REPLAY_PAGE,
  softFeedReplayRequest,
} from "@al-ft/midgard-core/soft-feed";
import type { Libp2p } from "libp2p";

/** One bounded stream at a time. Apply while reading so a late join never
 * buffers the backlog, and stop on a gap, a view change or a full overlay. */
export const readSoftFeedPage = async (
  node: Libp2p,
  peer: Parameters<Libp2p["dialProtocol"]>[0],
  protocol: string,
  signer: string,
  parent: string,
  after: bigint,
  apply: (wire: Buffer) => Promise<boolean>,
) =>
  withDaRequestDeadline({
    timeoutMs: 10_000,
    open: (signal) => node.dialProtocol(peer, protocol, { signal }),
    abort: (stream, error) => stream.abort(error),
    run: async (stream, signal) => {
      try {
        await writeDaStreamFrame(
          stream,
          softFeedReplayRequest(signer, parent, after),
          { close: true },
        );
        let count = 0;
        for await (const wire of decodeDaStreamFrames(stream, {
          maxFrameBytes: SOFT_FEED_MAX_MESSAGE_BYTES,
        })) {
          signal.throwIfAborted();
          if (++count > SOFT_FEED_REPLAY_PAGE || !(await apply(wire))) {
            stream.abort(new Error("Soft feed replay stopped"));
            return false;
          }
        }
        return count === SOFT_FEED_REPLAY_PAGE;
      } catch (error) {
        stream.abort(error instanceof Error ? error : new Error(String(error)));
        throw error;
      }
    },
  });
