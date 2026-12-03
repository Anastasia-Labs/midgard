import { wrapDaPayload } from "@al-ft/midgard-core/da-payload-envelope";
import * as SDKCore from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKQueue from "@al-ft/midgard-sdk/state-queue";
import { describe, expect, it } from "vitest";

import {
  plutusConstr,
  serialisePlutusData,
  skipCborItem,
} from "../src/engine/plutus-data.js";
import {
  CommitteeDaBackend,
  createDaReadSnapshot,
  DaError,
  HttpCelestiaRpcAdapter,
  InMemoryDaBackend,
} from "../src/index.js";

const DEPLOYMENT_ID = "11".repeat(28);
const VERIFIER_HASH = "22".repeat(28);
const GEOMETRY = {
  chunkByteLength: 14_020,
  trancheByteLength: 4 * 1024 * 1024,
  maxTrancheCount: 16,
} as const;

const makeSampleEnvelope = async (seed: number, startTimeOverride?: bigint) => {
  const header: SDKCore.Header = {
    prevUtxosRoot: SDKCore.EMPTY_MERKLE_TREE_ROOT,
    utxosRoot: SDKCore.EMPTY_MERKLE_TREE_ROOT,
    withdrawalsRoot: SDKCore.EMPTY_MERKLE_TREE_ROOT,
    forcedTransactionsRoot: SDKCore.EMPTY_MERKLE_TREE_ROOT,
    transactionsRoot: SDKCore.EMPTY_MERKLE_TREE_ROOT,
    depositsRoot: SDKCore.EMPTY_MERKLE_TREE_ROOT,
    transitionTraceRoot: SDKCore.EMPTY_MERKLE_TREE_ROOT,
    eventToStepRoot: SDKCore.EMPTY_MERKLE_TREE_ROOT,
    validationTracesRoot: SDKCore.EMPTY_MERKLE_TREE_ROOT,
    withdrawalCount: 0n,
    forcedTransactionCount: 0n,
    l2TransactionCount: 0n,
    depositCount: 0n,
    totalEventCount: 0n,
    transitionStepCount: 0n,
    validationTraceCount: 0n,
    startTime: startTimeOverride ?? BigInt(1_700_000_000_000 + seed * 10_000),
    endTime:
      (startTimeOverride ?? BigInt(1_700_000_000_000 + seed * 10_000)) + 5_000n,
    blockSlot: BigInt(100 + seed),
    expectedNetworkId: 0n,
    minFeeA: 0n,
    minFeeB: 0n,
    prevHeaderHash: SDKCore.GENESIS_HEADER_HASH,
    operatorVkey: "ab".repeat(28),
    protocolVersion: 1n,
  };
  const headerHash = SDKQueue.stateQueueHeaderHash(header);
  const innerCbor = SDKDa.encodeDaPayload({
    version: SDKDa.DA_PAYLOAD_VERSION,
    block_body: {
      header_hash: headerHash,
      header,
      deposits: [],
      withdrawals: [],
      forced_transactions: [],
      transactions: [],
      transaction_preimages: [],
      forced_transaction_preimages: [],
      transition_trace: [],
      event_to_step: [],
      validation_traces: [],
      validation_trace_witnesses: [],
      counts: {
        depositCount: 0n,
        withdrawalCount: 0n,
        forcedTransactionCount: 0n,
        l2TransactionCount: 0n,
        totalEventCount: 0n,
        transitionStepCount: 0n,
        validationTraceCount: 0n,
      },
    },
  });
  const envelopeCbor = await wrapDaPayload(innerCbor, {
    mode: "zstd",
    zstdLevel: 3,
  });
  return { headerHash, envelopeCbor };
};

const makeRpc = (handler: () => Promise<Response>) =>
  new HttpCelestiaRpcAdapter({
    url: "http://127.0.0.1:26658",
    fetchImpl: handler as typeof globalThis.fetch,
  });

describe("DA adapter edge cases and retryability", () => {
  it("validates HTTP RPC config, HTTP status retryability, JSON-RPC -32601, and non-object JSON", async () => {
    expect(
      () =>
        new HttpCelestiaRpcAdapter({
          url: "http://127.0.0.1:26658",
          timeoutMs: 0,
        }),
    ).toThrow(DaError);

    await expect(
      makeRpc(
        async () => new Response("unauthorized", { status: 401 }),
      ).getNetworkHeadHeight(),
    ).rejects.toMatchObject({ code: "transport", retryable: false });
    await expect(
      makeRpc(
        async () => new Response("rate limit", { status: 429 }),
      ).getNetworkHeadHeight(),
    ).rejects.toMatchObject({ code: "transport", retryable: true });
    await expect(
      makeRpc(
        async () =>
          new Response(
            JSON.stringify({
              jsonrpc: "2.0",
              id: 1,
              result: { header: { height: "5" } },
              error: null,
            }),
            { status: 200 },
          ),
      ).getNetworkHeadHeight(),
    ).resolves.toBe(5n);

    // JSON-RPC -32601 "Method not found" must NOT be misclassified as retryable not_found
    await expect(
      makeRpc(
        async () =>
          new Response(
            JSON.stringify({
              jsonrpc: "2.0",
              id: 1,
              error: { code: -32601, message: "Method not found" },
            }),
            { status: 200 },
          ),
      ).getBlob({
        height: 1n,
        namespaceBase64: "AAAA",
        commitmentBase64: "AAAA",
      }),
    ).rejects.toMatchObject({ code: "transport", retryable: false });

    // Non-object JSON response throws typed DaError("transport") instead of TypeError
    await expect(
      makeRpc(
        async () => new Response("null", { status: 200 }),
      ).getNetworkHeadHeight(),
    ).rejects.toMatchObject({ code: "transport", retryable: true });
  });

  it("skips CBOR uint64 values above MAX_SAFE_INTEGER inside embedded headers", async () => {
    const bigIntCbor = serialisePlutusData(
      plutusConstr(0, [(1n << 60n) + 7n, -((1n << 60n) + 9n)]),
    );
    expect(skipCborItem(bigIntCbor, 0)).toBe(bigIntCbor.length);

    const mem = new InMemoryDaBackend({ scheme: "celestia-v1" });
    const { headerHash, envelopeCbor } = await makeSampleEnvelope(
      1,
      (1n << 55n) + 123n,
    );
    const proof = await mem.publish({
      headerHash,
      payloadEnvelopeCbor: envelopeCbor,
    });
    const fetched = await mem.fetch({
      headerHash,
      daCommitment: proof.daCommitment,
    });
    expect(fetched.headerHash).toBe(headerHash);
  });

  it("keeps fetch retryable when one committee peer is Byzantine and another is offline", async () => {
    const backend = new CommitteeDaBackend({
      deploymentIdentity: DEPLOYMENT_ID,
      verifierScriptHash: VERIFIER_HASH,
      responseGeometry: GEOMETRY,
      libp2p: {
        peers: [{ peerId: "byzantine" }, { peerId: "offline" }],
        submitPayload: async () => ({ accepted: false, detail: "unused" }),
        fetchPayload: async (peer) => {
          if (peer.peerId === "byzantine") return Buffer.from([1, 2, 3]);
          throw new Error("connection refused");
        },
      },
    });
    const headerHash = "aa".repeat(28);
    await expect(
      backend.fetch({ headerHash, daCommitment: Buffer.alloc(32, 7) }),
    ).rejects.toMatchObject({ code: "not_found", retryable: true });
  });

  it("handles empty blob corruption in InMemoryDaBackend and snapshot async timeout, abort cleanup, and Published separation", async () => {
    const mem = new InMemoryDaBackend({ scheme: "celestia-v1" });
    const { headerHash: h5, envelopeCbor: e5 } = await makeSampleEnvelope(5);
    const proof5 = await mem.publish({
      headerHash: h5,
      payloadEnvelopeCbor: e5,
    });

    mem.corrupt(h5, Buffer.alloc(0));
    await expect(
      mem.fetch({ headerHash: h5, daCommitment: proof5.daCommitment }),
    ).rejects.toMatchObject({ code: "envelope_invalid", retryable: false });
    mem.restore(h5);

    let calls = 0;
    let abortedCount = 0;
    const snap = createDaReadSnapshot({
      ...mem,
      fetch: async (ref, opts) => {
        calls += 1;
        if (calls === 1) {
          return new Promise((_, reject) => {
            opts?.signal?.addEventListener(
              "abort",
              () => {
                abortedCount += 1;
                reject(new DaError("aborted", "aborted"));
              },
              { once: true },
            );
          });
        }
        return mem.fetch(ref, opts);
      },
      preflight: () => mem.preflight(),
    });

    // Invalid timeoutMs rejects asynchronously rather than throwing synchronously
    await expect(
      snap.fetch(
        { headerHash: h5, daCommitment: proof5.daCommitment },
        { timeoutMs: 0 },
      ),
    ).rejects.toMatchObject({ code: "config" });

    // Aborting the sole waiter aborts and evicts the stuck inflight call so retries succeed
    const ac = new AbortController();
    const first = snap.fetch(
      { headerHash: h5, daCommitment: proof5.daCommitment },
      { signal: ac.signal },
    );
    ac.abort();
    await expect(first).rejects.toMatchObject({ code: "aborted" });
    expect(abortedCount).toBe(1);

    const recovered = await snap.fetch({
      headerHash: h5,
      daCommitment: proof5.daCommitment,
    });
    expect(recovered.headerHash).toBe(h5);
    expect(calls).toBe(2);
  });
});
