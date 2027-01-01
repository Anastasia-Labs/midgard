/**
 * The DA thread's serving function (`src/da/da-thread.serve.ts`) and the
 * commit worker's seal client (`src/da/da-thread.seal-client.ts`), over real
 * `MessageChannel` ports, with a recording client in place of the DA client.
 */
import { once } from "node:events";
import { MessageChannel } from "node:worker_threads";

import { DaError } from "@al-ft/midgard-da";
import type { DaBlobClientProof } from "@al-ft/midgard-da/blob-client";
import { afterEach, describe, expect, it } from "vitest";

import type { DaFetchReply } from "../src/da/da-thread.messages.js";
import {
  daBlockStream,
  daSealClient,
} from "../src/da/da-thread.seal-client.js";
import {
  block,
  closeOpenPorts,
  deferred,
  hex,
  proof,
  recordingClient,
  serveOverChannel,
  transaction,
  turns,
} from "./da-thread.test-support.js";

afterEach(closeOpenPorts);

const expectSameProof = (
  got: DaBlobClientProof,
  expected: DaBlobClientProof,
): void => {
  expect(Buffer.compare(got.daCommitment, expected.daCommitment)).toBe(0);
  expect(Buffer.compare(got.packedWitnesses, expected.packedWitnesses)).toBe(0);
  const withoutBytes = (value: DaBlobClientProof) => ({
    ...value,
    daCommitment: undefined,
    packedWitnesses: undefined,
  });
  expect(withoutBytes(got)).toStrictEqual(withoutBytes(expected));
};

/** What `pending` rejects with. The handler is attached at once, so a
 * rejection that comes before the test awaits it is not left unhandled. */
const failureOf = (pending: Promise<unknown>): Promise<unknown> =>
  pending.then(
    () => undefined,
    (error: unknown) => error,
  );

/** A seal that waits for its signal and fails as the client fails an
 * aborted seal. */
const untilAborted = (signal?: AbortSignal): Promise<DaBlobClientProof> =>
  new Promise((_, reject) =>
    signal?.addEventListener("abort", () =>
      reject(new DaError("aborted", "the seal was aborted")),
    ),
  );

describe("the DA thread requests", () => {
  it("orders selected groups, mark and paired trace before seal", async () => {
    const [a, b] = [transaction(1), transaction(2)];
    const { client, events } = recordingClient({
      accept: (batch) => turns(hex(batch[0]!.id) === hex(a.id) ? 8 : 0),
      mark: () => turns(4),
      seal: () => Promise.resolve(proof(3)),
    });
    const cut = { count: 2, byteLength: 101, digest: new Uint8Array(32) };
    const served = serveOverChannel({
      ...client,
      transactionCuts: () => (events.at(-1) === "marked" ? [cut] : []),
    });
    const port = served.sealPort();
    const sent = block(3);
    const seal = daSealClient(port);
    port.postMessage({ type: "selected", transactions: [a], final: false });
    port.postMessage({ type: "selected", transactions: [b], final: true });
    const stream = daBlockStream(port)!;
    expect(await stream.transactionCuts()).toEqual([cut]);
    port.postMessage({ type: "trace", entries: [], final: true });
    stream.nextBlock();
    expect(await stream.transactionCuts()).toEqual([]);
    await seal(sent);
    expect(events).toEqual([
      `accept ${hex(a.id)}`,
      `accepted ${hex(a.id)}`,
      `accept ${hex(b.id)}`,
      `accepted ${hex(b.id)}`,
      "mark",
      "marked",
      "trace 0 true",
      "advanced",
      `seal ${hex(sent.header)}`,
    ]);
  });
  it("abandons offers when a worker closes before seal", async () => {
    const { client, recorded } = recordingClient();
    const port = serveOverChannel(client).sealPort();
    const tx = transaction(1);
    port.postMessage({ type: "selected", transactions: [tx], final: false });
    await recorded(`accepted ${hex(tx.id)}`);
    port.close();
    await recorded("discarded");
  });

  it("keeps offering ordered groups after a refusal", async () => {
    const [bad, good] = [transaction(4), transaction(5)];
    const { client, events, batches, recorded } = recordingClient({
      accept: (batch) =>
        hex(batch[0]!.id) === hex(bad.id)
          ? Promise.reject(new Error("the blob store is full"))
          : Promise.resolve(),
    });
    const served = serveOverChannel(client);
    const port = served.sealPort();
    port.postMessage({ type: "selected", transactions: [bad], final: false });
    port.postMessage({ type: "selected", transactions: [good], final: true });
    await recorded("marked");
    expect(events).toEqual([
      `accept ${hex(bad.id)}`,
      `refused ${hex(bad.id)}`,
      `accept ${hex(good.id)}`,
      `accepted ${hex(good.id)}`,
      "mark",
      "marked",
    ]);
    expect(Buffer.compare(batches[1]![0]!.bytes, good.bytes)).toBe(0);
  });

  it("transfers a fetched block but leaves shared slabs attached", async () => {
    const full = Buffer.alloc(16_384, 0x44);
    const slab = Buffer.alloc(32, 0x22);
    const shared = slab.subarray(3, 9);
    const { client } = recordingClient();
    for (const bytes of [full, shared]) {
      const expected = Buffer.from(bytes);
      const served = serveOverChannel(client, undefined, async () => bytes);
      const port = served.sealPort();
      const reply = once(port, "message");
      port.postMessage({ type: "fetch" });
      const [result] = (await reply) as [DaFetchReply];
      if (result.type !== "fetched") throw new Error(result.message);
      expect(Buffer.from(result.bytes)).toEqual(expected);
      expect(result.bytes.buffer.byteLength).toBe(expected.length);
    }
    expect(full.byteLength).toBe(0);
    expect(slab).toEqual(Buffer.alloc(32, 0x22));
  });

  it("answers a health request with the client's health, by request id", async () => {
    const { client } = recordingClient();
    const served = serveOverChannel(client);
    await served.served;
    served.request({ type: "health", requestId: 41 });

    expect(await served.envelope("health")).toStrictEqual({
      type: "health",
      requestId: 41,
      health: client.health(),
    });
  });

  it("stops the client on shutdown, releases the thread, then acknowledges and takes no more requests", async () => {
    const { client, events, batches, record } = recordingClient();
    const served = serveOverChannel(client, async () => {
      await turns(2);
      record("released");
    });
    await served.served;
    const closed = once(served.main, "close");
    served.request({ type: "shutdown" });
    served.request({ type: "health", requestId: 12 });
    await served.envelope("shutdown_ack");
    record("acknowledged");
    await closed;

    expect(events).toEqual(["stop", "stopped", "released", "acknowledged"]);
    expect(batches).toHaveLength(0);
  });
});

describe("a seal over a commit worker's seal port", () => {
  it("returns the client's proof unchanged and hands the client the block whole", async () => {
    const sealed = proof(7);
    const { client, seals } = recordingClient({
      seal: () => Promise.resolve(sealed),
    });
    const served = serveOverChannel(client);
    await served.served;
    const sample = block(7);
    const { id: key, bytes: value } = sample.transactions[0]!;
    const sent = {
      ...sample,
      entries: [
        ...sample.entries,
        { kind: "deposit", key, value },
        { kind: "forcedTransaction", key, value, tx: value.subarray(3) },
        { kind: "transitionStep", key, value },
        { kind: "eventToStep", key: value, value: key },
      ] as const,
    };
    const expected = structuredClone(sent);
    expectSameProof(await daSealClient(served.sealPort())(sent), sealed);
    expect(sent).toStrictEqual(expected);

    const [received] = seals;
    expect(Buffer.compare(received!.block.header, sent.header)).toBe(0);
    expect(received!.block.transactions).toHaveLength(2);
    for (const [index, tx] of sent.transactions.entries()) {
      const got = received!.block.transactions[index]!;
      expect(Buffer.compare(got.id, tx.id)).toBe(0);
      expect(Buffer.compare(got.bytes, tx.bytes)).toBe(0);
    }
    expect(received!.block.entries).toStrictEqual(sent.entries);
  });

  it.each([
    {
      name: "a retryable DaError",
      thrown: new DaError("quorum_not_reached", "2 of 3 signed", {
        retryable: true,
      }),
      expected: {
        code: "quorum_not_reached",
        message: "2 of 3 signed",
        retryable: true,
      },
    },
    {
      name: "a final DaError",
      thrown: new DaError("invalid_input", "the header is already sealing"),
      expected: {
        code: "invalid_input",
        message: "the header is already sealing",
        retryable: false,
      },
    },
    {
      name: "the thread's own failure",
      thrown: new Error("the manifest store is down"),
      expected: {
        code: "transport",
        message: "the manifest store is down",
        retryable: true,
      },
    },
  ])(
    "fails as a DaError with the code and retryable of $name",
    async ({ thrown, expected }) => {
      const { client } = recordingClient({
        seal: () => Promise.reject(thrown),
      });
      const served = serveOverChannel(client);
      await served.served;

      const failure = await failureOf(
        daSealClient(served.sealPort())(block(8)),
      );
      expect(failure).toBeInstanceOf(DaError);
      expect(failure).toMatchObject(expected);
    },
  );

  it("aborts the client's seal when the commit worker's end closes, and seals the same header again on a new port", async () => {
    const sealed = proof(9);
    // As the client does: one seal of a header at a time.
    const sealing = new Set<string>();
    const { client, seals, recorded } = recordingClient({
      seal: (sent, signal) => {
        const key = hex(sent.header);
        if (sealing.has(key)) {
          return Promise.reject(
            new DaError("invalid_input", "the header is already sealing"),
          );
        }
        sealing.add(key);
        const first = seals.length === 1;
        const done = first ? untilAborted(signal) : Promise.resolve(sealed);
        return done.finally(() => sealing.delete(key));
      },
    });
    const served = serveOverChannel(client);
    await served.served;
    const sent = block(9);
    const firstPort = served.sealPort();
    const first = failureOf(daSealClient(firstPort)(sent));
    await recorded(`seal ${hex(sent.header)}`);
    const signal = seals[0]!.signal!;
    expect(signal.aborted).toBe(false);

    const aborted = once(signal, "abort");
    firstPort.close();
    await aborted;
    expect(await first).toMatchObject({ code: "transport", retryable: true });

    expectSameProof(await daSealClient(served.sealPort())(sent), sealed);
  });

  it("cancels only the seal whose caller aborted", async () => {
    const sealed = proof(10);
    const second = deferred<DaBlobClientProof>();
    const { client, seals, recorded } = recordingClient({
      seal: (_sent, signal) =>
        seals.length === 1 ? untilAborted(signal) : second.promise,
    });
    const served = serveOverChannel(client);
    await served.served;
    const seal = daSealClient(served.sealPort());
    const [blockA, blockB] = [block(10), block(11)];
    const caller = new AbortController();
    const sealA = seal(blockA, caller.signal);
    const sealB = seal(blockB);
    await recorded(`seal ${hex(blockB.header)}`);
    const [signalA, signalB] = [seals[0]!.signal!, seals[1]!.signal!];

    const cancelled = once(signalA, "abort");
    caller.abort();
    await expect(sealA).rejects.toMatchObject({ code: "aborted" });
    await cancelled;
    expect(signalB.aborted).toBe(false);

    second.resolve(sealed);
    expectSameProof(await sealB, sealed);
  });

  it("rejects every seal in flight as retryable when the DA thread's end closes", async () => {
    const { port1: daEnd, port2: workerEnd } = new MessageChannel();
    const seal = daSealClient(workerEnd);
    const requests: unknown[] = [];
    const both = deferred();
    daEnd.on("message", (request: unknown) => {
      requests.push(request);
      if (requests.length === 2) both.resolve();
    });
    const failures = [seal(block(12)), seal(block(13))].map(failureOf);
    await both.promise;

    daEnd.close();
    for (const failure of failures) {
      expect(await failure).toMatchObject({
        code: "transport",
        retryable: true,
      });
    }
    await expect(seal(block(14))).rejects.toMatchObject({
      code: "transport",
      retryable: true,
    });
  });
});
