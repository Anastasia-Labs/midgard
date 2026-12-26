import { noise } from "@chainsafe/libp2p-noise";
import { yamux } from "@chainsafe/libp2p-yamux";
import type {
  ConnectionGater,
  ServiceMap,
  Stream,
  StreamHandler,
} from "@libp2p/interface";
import { tcp } from "@libp2p/tcp";
import { createLibp2p, type Libp2p, type Libp2pOptions } from "libp2p";
import { afterEach } from "vitest";

/** The muxer limits a node runs with; callers pass the committee node's. */
export type Libp2pNodeLimits = {
  readonly maxStreamsPerPeer: number;
  readonly maxChunkBytes: number;
};

/** Starts real libp2p nodes on 127.0.0.1 with the given muxer limits, and
 * stops every one of them after each test. */
export const libp2pNodes = (limits: Libp2pNodeLimits) => {
  let started: Libp2p<ServiceMap>[] = [];
  afterEach(async () => {
    const stopping = started;
    started = [];
    await Promise.all(stopping.map((node) => node.stop()));
  });
  return async <T extends ServiceMap = ServiceMap>(
    options: {
      readonly connectionGater?: ConnectionGater;
      readonly peerStore?: Libp2pOptions<T>["peerStore"];
      readonly services?: Libp2pOptions<T>["services"];
    } = {},
  ): Promise<Libp2p<T>> => {
    const node = await createLibp2p<T>({
      ...(options.connectionGater === undefined
        ? {}
        : { connectionGater: options.connectionGater }),
      addresses: { listen: ["/ip4/127.0.0.1/tcp/0"] },
      transports: [tcp()],
      connectionEncrypters: [noise()],
      streamMuxers: [
        yamux({
          maxInboundStreams: limits.maxStreamsPerPeer,
          maxOutboundStreams: limits.maxStreamsPerPeer,
          maxMessageSize: limits.maxChunkBytes,
        }),
      ],
      ...(options.peerStore === undefined
        ? {}
        : { peerStore: options.peerStore }),
      ...(options.services === undefined ? {} : { services: options.services }),
    });
    started.push(node as Libp2p<ServiceMap>);
    return node;
  };
};

/** A promise with its resolve function, for waiting on an event. */
export const deferred = <T = void>() => {
  let resolve!: (value: T) => void;
  const promise = new Promise<T>((settle) => {
    resolve = settle;
  });
  return { promise, resolve };
};

/** Registers a raw handler and hands each inbound stream to the test. */
export const captureStreams = async (
  node: Pick<Libp2p, "handle">,
  protocol: string,
  onStream: StreamHandler = () => undefined,
): Promise<Stream[]> => {
  const streams: Stream[] = [];
  await node.handle(protocol, (stream, connection) => {
    streams.push(stream);
    return onStream(stream, connection);
  });
  return streams;
};

/** Resolves when the stream closes, whichever way. */
export const streamClosed = (stream: Stream): Promise<void> =>
  stream.status === "open"
    ? new Promise((resolve) => {
        stream.addEventListener(
          "close",
          () => {
            resolve();
          },
          { once: true },
        );
      })
    : Promise.resolve();
