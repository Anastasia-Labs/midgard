import {
  DA_BLOB_HAVE_MAX_IDS,
  DA_PEER_REMEMBERED_BLOB_IDS,
  DaBlobProtocol,
  daBlobProtocolId,
} from "@al-ft/midgard-core/da-blob";
import {
  DaBlobProtocolFrames,
  decodeDaBlobHave,
} from "@al-ft/midgard-core/da-messages";
import { decodeDaStreamFrames } from "@al-ft/midgard-core/da-stream-codec";
import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";
import {
  deferred,
  libp2pNodes,
  streamClosed,
} from "@al-ft/midgard-test-support/libp2p-nodes";
import type { Connection, PeerId, Stream } from "@libp2p/interface";
import { afterAll, afterEach, describe, expect, it, vi } from "vitest";

import { openDaBlobHaveSender, serveDaBlobHave } from "../src/blob-net.js";

const FINGERPRINT = "cd".repeat(28);
const BLOB_HAVE = daBlobProtocolId(FINGERPRINT, DaBlobProtocol.blobHave);

const startNode = libp2pNodes(DA_TRANSPORT_LIMITS);

/** Ids numbered from `from`, so order and membership read as numbers. */
const ids = (count: number, from: number) =>
  Array.from({ length: count }, (_, index) => {
    const id = Buffer.alloc(32);
    id.writeUInt32BE(from + index);
    return id;
  });
const numbers = (count: number, from: number) =>
  Array.from({ length: count }, (_, index) => from + index);
const numberOf = (id: Buffer) => id.readUInt32BE(0);

/** Records what `serveDaBlobHave` hands over and lets a test wait for it. */
const haveLog = () => {
  const frames: { peer: PeerId; ids: number[] }[] = [];
  const waits: { count: number; resolve: () => void }[] = [];
  const received = () => frames.flatMap((frame) => frame.ids);
  return {
    frames,
    received,
    onHave: (peer: PeerId, blobIds: Buffer[]) => {
      frames.push({ peer, ids: blobIds.map(numberOf) });
      for (const wait of waits) {
        if (received().length >= wait.count) {
          wait.resolve();
        }
      }
    },
    until: (count: number) =>
      new Promise<void>((resolve) => {
        if (received().length >= count) {
          resolve();
        } else {
          waits.push({ count, resolve });
        }
      }),
  };
};

const blobHaveStreams = (connection: Connection) =>
  connection.streams.filter((stream) => stream.protocol === BLOB_HAVE);

const nextTurn = () => new Promise((resolve) => setImmediate(resolve));

/** Two nodes and their one connection, as each side holds it. */
const connectedPair = async () => {
  const [sender, receiver] = await Promise.all([startNode(), startNode()]);
  const inbound = new Promise<Connection>((resolve) => {
    receiver.addEventListener(
      "connection:open",
      (event) => {
        resolve(event.detail);
      },
      { once: true },
    );
  });
  const connection = await sender.dial(receiver.getMultiaddrs());
  return { sender, receiver, connection, inbound: await inbound };
};

const lengthPrefixed = (payload: Buffer) => {
  const prefix = Buffer.alloc(4);
  prefix.writeUInt32BE(payload.length);
  return Buffer.concat([prefix, payload]);
};

describe("blob-have", () => {
  const unhandled = vi.fn();
  process.on("unhandledRejection", unhandled);
  afterAll(() => {
    process.off("unhandledRejection", unhandled);
  });
  afterEach(() => {
    expect(unhandled).not.toHaveBeenCalled();
    unhandled.mockClear();
  });

  it("delivers ids in the order announced, across several frames", async () => {
    const { sender, receiver, connection } = await connectedPair();
    const log = haveLog();
    await serveDaBlobHave(receiver, FINGERPRINT, log.onHave);
    const have = openDaBlobHaveSender(connection, FINGERPRINT);

    have.announce(ids(10, 0));
    await log.until(10);
    have.announce(ids(10, 10));
    have.announce(ids(10, 20));
    await log.until(30);

    expect(log.received()).toEqual(numbers(30, 0));
    expect(log.frames.length).toBeGreaterThan(1);
    expect(log.frames.every((frame) => frame.peer.equals(sender.peerId))).toBe(
      true,
    );
  });

  it("flushes an announcement queued just after the previous write finishes", async () => {
    const { receiver, connection } = await connectedPair();
    const log = haveLog();
    await serveDaBlobHave(receiver, FINGERPRINT, log.onHave);
    const have = openDaBlobHaveSender(connection, FINGERPRINT);
    have.announce(ids(1, 0));
    await log.until(1);

    const stream = blobHaveStreams(connection)[0]!;
    const send = stream.send.bind(stream);
    vi.spyOn(stream, "send").mockImplementationOnce((bytes) => {
      const accepted = send(bytes);
      // Run after the await of the write, before any chained cleanup.
      queueMicrotask(() => queueMicrotask(() => have.announce(ids(1, 2))));
      return accepted;
    });
    have.announce(ids(1, 1));
    await vi.waitFor(() => expect(log.received()).toEqual([0, 1, 2]));
  });

  it("delivers more than 2,048 ids in frames of at most 2,048, keeping the newest of those waiting", async () => {
    const { receiver, connection } = await connectedPair();
    const log = haveLog();
    await serveDaBlobHave(receiver, FINGERPRINT, log.onHave);
    const have = openDaBlobHaveSender(connection, FINGERPRINT);

    have.announce(ids(3_000, 0));
    await log.until(DA_PEER_REMEMBERED_BLOB_IDS);
    have.announce(ids(DA_BLOB_HAVE_MAX_IDS, 3_000));
    await log.until(DA_PEER_REMEMBERED_BLOB_IDS + DA_BLOB_HAVE_MAX_IDS);

    expect(log.received()).toEqual([
      ...numbers(
        DA_PEER_REMEMBERED_BLOB_IDS,
        3_000 - DA_PEER_REMEMBERED_BLOB_IDS,
      ),
      ...numbers(DA_BLOB_HAVE_MAX_IDS, 3_000),
    ]);
    expect(
      log.frames.every((frame) => frame.ids.length <= DA_BLOB_HAVE_MAX_IDS),
    ).toBe(true);
  });

  it("keeps only the newest 2,048 ids for a receiver that stops reading", async () => {
    const { receiver, connection } = await connectedPair();
    const inbound = deferred<Stream>();
    await receiver.handle(BLOB_HAVE, (stream) => {
      stream.pause();
      inbound.resolve(stream);
    });
    const have = openDaBlobHaveSender(connection, FINGERPRINT);

    // Fill the stream's flow-control window until the sender has to wait.
    let next = 0;
    let outbound: Stream | undefined;
    for (
      let turn = 0;
      turn < 64 && outbound?.writableNeedsDrain !== true;
      turn += 1
    ) {
      have.announce(ids(DA_BLOB_HAVE_MAX_IDS, next));
      next += DA_BLOB_HAVE_MAX_IDS;
      await nextTurn();
      [outbound] = blobHaveStreams(connection);
    }
    expect(outbound?.writableNeedsDrain).toBe(true);
    const burstStart = next;

    for (let batch = 0; batch < 4; batch += 1) {
      have.announce(ids(DA_BLOB_HAVE_MAX_IDS, next));
      next += DA_BLOB_HAVE_MAX_IDS;
    }

    const stream = await inbound.promise;
    const received: number[] = [];
    stream.resume();
    for await (const frame of decodeDaStreamFrames(
      stream,
      DaBlobProtocolFrames.blobHave,
    )) {
      received.push(...decodeDaBlobHave(frame).map(numberOf));
      if (received.at(-1) === next - 1) {
        break;
      }
    }
    // Ids queued while the stream was opening may be dropped the same way,
    // so of those only the order is checked.
    const split = received.findIndex((id) => id >= burstStart);
    expect(
      received
        .slice(0, split)
        .every((id, index, all) => index === 0 || id > all[index - 1]),
    ).toBe(true);
    expect(received.slice(split)).toEqual(
      numbers(DA_PEER_REMEMBERED_BLOB_IDS, next - DA_PEER_REMEMBERED_BLOB_IDS),
    );
  });

  it.each([
    ["ids of the wrong length", lengthPrefixed(Buffer.alloc(33))],
    ["an empty frame", lengthPrefixed(Buffer.alloc(0))],
    [
      "a frame longer than 2,048 ids",
      lengthPrefixed(Buffer.alloc((DA_BLOB_HAVE_MAX_IDS + 1) * 32)),
    ],
  ])("resets the stream on %s", async (_, bytes) => {
    const { receiver, connection } = await connectedPair();
    const onHave = vi.fn();
    await serveDaBlobHave(receiver, FINGERPRINT, onHave);

    const raw = await connection.newStream(BLOB_HAVE);
    raw.send(bytes);
    await streamClosed(raw);

    expect(raw.status).toBe("reset");
    expect(onHave).not.toHaveBeenCalled();
    expect(connection.status).toBe("open");
  });

  it("resets a second inbound stream from the same connection and keeps the first", async () => {
    const { receiver, connection } = await connectedPair();
    const log = haveLog();
    await serveDaBlobHave(receiver, FINGERPRINT, log.onHave);
    const have = openDaBlobHaveSender(connection, FINGERPRINT);
    have.announce(ids(1, 0));
    await log.until(1);

    const second = await connection.newStream(BLOB_HAVE);
    await streamClosed(second);
    expect(second.status).toBe("reset");

    have.announce(ids(1, 1));
    await log.until(2);
    expect(log.received()).toEqual([0, 1]);
  });

  it("opens a new stream for a recovery announcement after a reset", async () => {
    const { receiver, connection, inbound } = await connectedPair();
    const log = haveLog();
    await serveDaBlobHave(receiver, FINGERPRINT, log.onHave);
    const have = openDaBlobHaveSender(connection, FINGERPRINT);
    have.announce(ids(1, 0));
    await log.until(1);
    const [first] = blobHaveStreams(connection);
    blobHaveStreams(inbound)[0]!.abort(new Error("stream reset"));
    await streamClosed(first!);
    expect(connection.status).toBe("open");
    have.announce(ids(1, 1));
    await vi.waitFor(() => expect(log.received()).toEqual([0, 1]));
  });

  it("keeps one stream for the life of the connection, and both ends close with it", async () => {
    const {
      receiver,
      connection,
      inbound: inboundConnection,
    } = await connectedPair();
    const log = haveLog();
    await serveDaBlobHave(receiver, FINGERPRINT, log.onHave);
    const have = openDaBlobHaveSender(connection, FINGERPRINT);

    have.announce(ids(5, 0));
    await log.until(5);
    const [outbound] = blobHaveStreams(connection);
    const [inbound] = blobHaveStreams(inboundConnection);
    for (let round = 1; round < 3; round += 1) {
      have.announce(ids(5, round * 5));
      await log.until((round + 1) * 5);
      for (const [streams, stream] of [
        [blobHaveStreams(connection), outbound],
        [blobHaveStreams(inboundConnection), inbound],
      ] as const) {
        expect(streams).toHaveLength(1);
        expect(streams[0] === stream && stream.status === "open").toBe(true);
      }
    }

    await connection.close();
    await Promise.all([streamClosed(outbound), streamClosed(inbound)]);
    expect(outbound.status).not.toBe("open");
    expect(inbound.status).not.toBe("open");

    have.announce(ids(5, 15));
    for (let turn = 0; turn < 5; turn += 1) {
      await nextTurn();
    }
    expect(log.received()).toEqual(numbers(15, 0));
  });

  it("announces both ways over one connection at the same time", async () => {
    const {
      sender,
      receiver,
      connection,
      inbound: back,
    } = await connectedPair();
    const atReceiver = haveLog();
    const atSender = haveLog();
    await serveDaBlobHave(receiver, FINGERPRINT, atReceiver.onHave);
    await serveDaBlobHave(sender, FINGERPRINT, atSender.onHave);

    const forth = openDaBlobHaveSender(connection, FINGERPRINT);
    const backward = openDaBlobHaveSender(back, FINGERPRINT);
    forth.announce(ids(100, 0));
    backward.announce(ids(100, 1_000));
    await Promise.all([atReceiver.until(100), atSender.until(100)]);

    expect(atReceiver.received()).toEqual(numbers(100, 0));
    expect(atSender.received()).toEqual(numbers(100, 1_000));
    expect(
      blobHaveStreams(connection)
        .map((stream) => stream.direction)
        .sort(),
    ).toEqual(["inbound", "outbound"]);
  });
});
