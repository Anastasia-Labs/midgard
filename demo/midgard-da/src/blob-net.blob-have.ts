import {
  DA_BLOB_HAVE_MAX_IDS,
  DA_PEER_REMEMBERED_BLOB_IDS,
  DaBlobProtocol,
  daBlobProtocolId,
} from "@al-ft/midgard-core/da-blob";
import {
  DaBlobProtocolFrames,
  decodeDaBlobHave,
  encodeDaBlobHave,
} from "@al-ft/midgard-core/da-messages";
import {
  decodeDaStreamFrames,
  writeDaStreamFrame,
} from "@al-ft/midgard-core/da-stream-codec";
import type { Connection, PeerId, Stream } from "@libp2p/interface";

import type { DaProtocolHost } from "./blob-net.requests.js";

/** Receives `blob-have`: `onHave` gets each frame's ids, in the order the
 * peer sent them. A malformed frame resets the stream. A connection carries
 * one inbound `blob-have` stream; libp2p resets a second one. Resolves with
 * a function that stops serving. */
export const serveDaBlobHave = async (
  node: DaProtocolHost,
  deploymentFingerprint: string | Uint8Array,
  onHave: (peer: PeerId, blobIds: Buffer[]) => void,
): Promise<() => Promise<void>> => {
  const protocol = daBlobProtocolId(
    deploymentFingerprint,
    DaBlobProtocol.blobHave,
  );
  await node.handle(
    protocol,
    async (stream, connection) => {
      for await (const frame of decodeDaStreamFrames(
        stream,
        DaBlobProtocolFrames.blobHave,
      )) {
        onHave(connection.remotePeer, decodeDaBlobHave(frame));
      }
    },
    { maxInboundStreams: 1 },
  );
  return () => node.unhandle(protocol);
};

export type DaBlobHaveSender = {
  /** Queues ids to announce. Ids not yet sent go out together, at most
   * `DA_BLOB_HAVE_MAX_IDS` a frame; past `DA_PEER_REMEMBERED_BLOB_IDS`
   * waiting, the oldest are dropped. */
  announce(blobIds: readonly Uint8Array[]): void;
};

/** Sends `blob-have` on one connection over one stream, opened on the first
 * announcement, for the life of the connection. Once the stream fails,
 * announcements are dropped: the connection is closing or the peer reset the
 * stream. */
export const openDaBlobHaveSender = (
  connection: Connection,
  deploymentFingerprint: string | Uint8Array,
): DaBlobHaveSender => {
  const protocol = daBlobProtocolId(
    deploymentFingerprint,
    DaBlobProtocol.blobHave,
  );
  const queue: Uint8Array[] = [];
  let stream: Promise<Stream> | undefined;
  let sending = false;

  const send = async () => {
    stream ??= connection.newStream(protocol);
    const open = await stream;
    while (queue.length > 0) {
      await writeDaStreamFrame(
        open,
        encodeDaBlobHave(queue.splice(0, DA_BLOB_HAVE_MAX_IDS)),
        DaBlobProtocolFrames.blobHave,
      );
    }
  };

  return {
    announce(blobIds) {
      queue.push(...blobIds);
      queue.splice(0, queue.length - DA_PEER_REMEMBERED_BLOB_IDS);
      if (sending) {
        return;
      }
      sending = true;
      void send()
        .catch(() => {
          queue.length = 0;
        })
        .finally(() => {
          sending = false;
        });
    },
  };
};
