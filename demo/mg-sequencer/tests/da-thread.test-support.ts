/**
 * A DA client that records what it is asked, and the DA thread's serving
 * function run over a real `MessageChannel`, for the DA thread's tests.
 */
import { setImmediate as nextTurn } from "node:timers/promises";
import { MessageChannel, type MessagePort } from "node:worker_threads";

import type {
  DaBlobClient,
  DaBlobClientBlock,
  DaBlobClientProof,
  DaBlobClientTransaction,
} from "@al-ft/midgard-da/blob-client";

import type {
  DaFetchBlock,
  DaThreadEnvelope,
  DaThreadRequest,
} from "../src/da/da-thread.messages.js";
import { serveDaThread } from "../src/da/da-thread.serve.js";

export type Deferred<T> = {
  readonly promise: Promise<T>;
  readonly resolve: (value: T) => void;
  readonly reject: (error: unknown) => void;
};

export const deferred = <T = void>(): Deferred<T> => {
  let resolve: (value: T) => void = () => undefined;
  let reject: (error: unknown) => void = () => undefined;
  const promise = new Promise<T>((res, rej) => {
    resolve = res;
    reject = rej;
  });
  return { promise, resolve, reject };
};

/** Lets `count` turns of the event loop pass, so a message already posted
 * is delivered. */
export const turns = async (count: number): Promise<void> => {
  for (let turn = 0; turn < count; turn += 1) {
    await nextTurn();
  }
};

export const hex = (bytes: Uint8Array): string =>
  Buffer.from(bytes).toString("hex");

const batchLabel = (batch: readonly DaBlobClientTransaction[]): string =>
  batch.map((transaction) => hex(transaction.id)).join(",");

/**
 * A client whose calls are lines of `events`: `accept <ids>` when an accept
 * starts, then `accepted <ids>` or `refused <ids>`; `mark` then `marked`;
 * `seal <header>`; `stop` then `stopped`. Tests add their own lines with
 * `record`.
 */
export const recordingClient = (
  behavior: {
    readonly accept?: (
      batch: readonly DaBlobClientTransaction[],
    ) => Promise<void>;
    readonly mark?: () => Promise<void>;
    readonly seal?: (
      block: DaBlobClientBlock,
      signal?: AbortSignal,
    ) => Promise<DaBlobClientProof>;
  } = {},
) => {
  const events: string[] = [];
  const batches: (readonly DaBlobClientTransaction[])[] = [];
  const seals: { block: DaBlobClientBlock; signal?: AbortSignal }[] = [];
  const waiters: { event: string; resolve: () => void }[] = [];
  const record = (event: string): void => {
    events.push(event);
    for (const waiter of waiters.filter((w) => w.event === event)) {
      waiters.splice(waiters.indexOf(waiter), 1);
      waiter.resolve();
    }
  };
  const client: DaBlobClient = {
    advanceSelection: async () => record("advanced"),
    discardSelection: async () => record("discarded"),
    transactionCuts: () => [],
    accept: async (batch) => {
      batches.push(batch);
      record(`accept ${batchLabel(batch)}`);
      try {
        await behavior.accept?.(batch);
      } catch (error) {
        record(`refused ${batchLabel(batch)}`);
        throw error;
      }
      record(`accepted ${batchLabel(batch)}`);
    },
    trace: async (entries, final) => {
      record(`trace ${entries.length} ${String(final)}`);
    },
    mark: async () => {
      record("mark");
      await behavior.mark?.();
      record("marked");
    },
    seal: (block, signal) => {
      seals.push({ block, signal });
      record(`seal ${hex(block.header)}`);
      return behavior.seal === undefined
        ? Promise.reject(new Error("this client seals nothing"))
        : behavior.seal(block, signal);
    },
    health: () => ({
      outstandingBlobs: 3,
      cuttingStopped: false,
      uploadedBlobBytes: 0,
      recoveryRounds: 1,
      firstHopPeers: [{ peerId: "peer-a", connected: true, behind: false }],
    }),
    stop: async () => {
      record("stop");
      await nextTurn();
      record("stopped");
    },
  };
  /** Resolves once `event` was recorded. */
  const recorded = (event: string): Promise<void> =>
    events.includes(event)
      ? Promise.resolve()
      : new Promise((resolve) => waiters.push({ event, resolve }));
  return { client, events, batches, seals, record, recorded };
};

/** Every port a test opened, closed after it. */
const openPorts: MessagePort[] = [];

export const closeOpenPorts = (): void => {
  for (const port of openPorts.splice(0)) {
    port.close();
  }
};

/**
 * Serves `client` on one end of a new channel and gives the main thread's
 * end.
 */
export const serveOverChannel = (
  client: DaBlobClient,
  onShutdown: () => Promise<void> = () => Promise.resolve(),
  fetchBlock?: DaFetchBlock,
) => {
  const { port1: main, port2: thread } = new MessageChannel();
  openPorts.push(main, thread);
  const envelopes: DaThreadEnvelope[] = [];
  const waiters: {
    type: DaThreadEnvelope["type"];
    resolve: (envelope: DaThreadEnvelope) => void;
  }[] = [];
  main.on("message", (envelope: DaThreadEnvelope) => {
    envelopes.push(envelope);
    for (const waiter of waiters.filter((w) => w.type === envelope.type)) {
      waiters.splice(waiters.indexOf(waiter), 1);
      waiter.resolve(envelope);
    }
  });
  const served = serveDaThread(thread, client, onShutdown, fetchBlock);
  const request = (message: DaThreadRequest): void => {
    main.postMessage(message);
  };
  /** The first envelope of `type`, received or to come. */
  const envelope = (
    type: DaThreadEnvelope["type"],
  ): Promise<DaThreadEnvelope> => {
    const received = envelopes.find((e) => e.type === type);
    return received !== undefined
      ? Promise.resolve(received)
      : new Promise((resolve) => waiters.push({ type, resolve }));
  };
  /** A new seal port: one end handed to the DA side, the other returned as
   * a commit worker holds it. */
  const sealPort = (): MessagePort => {
    const { port1: daEnd, port2: workerEnd } = new MessageChannel();
    openPorts.push(workerEnd);
    main.postMessage({ type: "seal-port", port: daEnd }, [daEnd]);
    return workerEnd;
  };
  return { main, envelopes, served, request, envelope, sealPort };
};

const bytes = (length: number, seed: number): Uint8Array =>
  Uint8Array.from({ length }, (_, index) => (seed + index * 7) % 256);

export const transaction = (seed: number): DaBlobClientTransaction => ({
  id: bytes(32, seed),
  bytes: bytes(400 + seed, seed + 1),
});

/** A block as the commit step hands it to a seal: its header, its
 * transactions and its entries. */
export const block = (seed: number): DaBlobClientBlock => {
  const transactions = [transaction(seed), transaction(seed + 1)];
  return {
    header: bytes(180, seed),
    blockTimeMs: 999,
    transactions,
    entries: [
      ...transactions.map((tx) => ({
        kind: "transaction" as const,
        tx: tx.id,
      })),
      { kind: "withdrawal", key: bytes(36, seed + 2), value: bytes(90, seed) },
    ],
  };
};

/** A proof as the client returns one: a 28-byte header hash, a 32-byte
 * commitment, three 65-byte witnesses and two tranches. */
export const proof = (seed: number): DaBlobClientProof => ({
  headerHash: hex(bytes(28, seed)),
  daCommitment: bytes(32, seed + 3),
  commitment: {
    version: 1n,
    deployment_identity: hex(bytes(28, seed + 4)),
    header_hash: hex(bytes(28, seed)),
    payload_byte_length: 70_000n + BigInt(seed),
    response_geometry: {
      chunk_byte_length: 1024n,
      tranche_byte_length: 65_536n,
      max_tranche_count: 64n,
    },
    tranche_descriptors: [0n, 1n].map((index) => ({
      tranche_index: index,
      start_offset: index * 65_536n,
      byte_length: index === 0n ? 65_536n : 4_464n + BigInt(seed),
      chunk_count: index === 0n ? 64n : 5n,
      chunk_commitment: hex(bytes(32, seed + Number(index))),
      terminal_accumulator: hex(bytes(32, seed + 9 + Number(index))),
    })),
  },
  packedWitnesses: bytes(3 * 65, seed + 5),
  daParamsOutRef: { txHash: hex(bytes(32, seed + 6)), outputIndex: 0 },
  poolOutRef: { txHash: hex(bytes(32, seed + 8)), outputIndex: 2 },
});
