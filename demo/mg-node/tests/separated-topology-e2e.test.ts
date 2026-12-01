import { once } from "node:events";
import { mkdtempSync, rmSync } from "node:fs";
import { createServer, type Server } from "node:http";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { Worker } from "node:worker_threads";

import {
  decodeMidgardUtxo,
  LucidMidgard,
  MidgardNodeProvider,
  outRefToCbor,
} from "@al-ft/lucid-midgard";
import { encodeMidgardTxOutput } from "@al-ft/midgard-core/codec";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import * as SDK from "@al-ft/midgard-sdk/core";
import { describe, expect, it } from "vitest";

import { startMgNodeRuntime } from "../src/runtime.js";
import {
  ALICE_ADDR,
  ALICE_ADDR_BYTES,
  BOB_ADDR_BYTES,
  buildTestBlock,
  MutableTestChainSource,
  queuedFrom,
} from "./support/chain-fixture.js";
import {
  CONFIRMED_GENESIS,
  makeOutRef,
  PLUTUS_V3_ALWAYS_SUCCEEDS,
  PLUTUS_V3_SCRIPT_ADDR_BYTES,
  SOFT_FEED_PROTOCOL_INFO as PROTOCOL_INFO,
} from "./support/soft-feed-fixture.js";

const percentile = (samples: readonly number[], p: number): number => {
  const sorted = [...samples].sort((a, b) => a - b);
  return (
    sorted[Math.min(sorted.length - 1, Math.floor(sorted.length * p))] ?? 0
  );
};

const closeServer = (server: Server): Promise<void> =>
  new Promise((resolve, reject) => {
    server.closeAllConnections();
    server.close((err) => (err ? reject(err) : resolve()));
  });

/**
 * Runs the slimmed `mg-sequencer` HTTP stub in its own OS thread / event loop
 * so `mg-node` read/evaluate storms never contend with `mg-sequencer`'s loop.
 */
const startIsolatedSequencerWorker = async (
  txId: string,
): Promise<{
  readonly url: string;
  readonly stats: () => Promise<{
    readonly submitCount: number;
    readonly nonSubmitReadHits: number;
  }>;
  readonly resetReadHits: () => Promise<void>;
  readonly close: () => Promise<void>;
}> => {
  const workerSource = `
    const { createServer } = require("node:http");
    const { parentPort, workerData } = require("node:worker_threads");
    let submitCount = 0;
    let nonSubmitReadHits = 0;
    const server = createServer((req, res) => {
      const path = (req.url || "/").split("?")[0];
      if (req.method === "POST" && path === "/submit") {
        req.resume();
        req.once("end", () => {
          submitCount += 1;
          res.writeHead(202, { "content-type": "application/json" });
          res.end(JSON.stringify({ txId: workerData.txId, status: "queued", duplicate: false }));
        });
        return;
      }
      if (req.method === "GET" && path === "/healthz") {
        res.writeHead(200, { "content-type": "application/json" });
        res.end(JSON.stringify({ status: "ok" }));
        return;
      }
      nonSubmitReadHits += 1;
      res.writeHead(404, { "content-type": "application/json" });
      res.end(JSON.stringify({ error: "Endpoint not found" }));
    });
    server.listen(0, "127.0.0.1", () => {
      parentPort.postMessage({ type: "ready", port: server.address().port });
    });
    parentPort.on("message", (msg) => {
      if (msg.type === "stats") {
        parentPort.postMessage({ type: "stats", id: msg.id, submitCount, nonSubmitReadHits });
      } else if (msg.type === "resetReadHits") {
        nonSubmitReadHits = 0;
        parentPort.postMessage({ type: "resetReadHits", id: msg.id });
      } else if (msg.type === "close") {
        server.closeAllConnections();
        server.close(() => parentPort.postMessage({ type: "closed", id: msg.id }));
      }
    });
  `;
  const worker = new Worker(workerSource, {
    eval: true,
    workerData: { txId },
  });
  let nextId = 1;
  const rpc = <T>(type: string): Promise<T> =>
    new Promise((resolve, reject) => {
      const id = nextId++;
      const onMessage = (msg: { id?: number } & T) => {
        if (msg.id === id) {
          worker.off("message", onMessage);
          resolve(msg);
        }
      };
      worker.on("message", onMessage);
      worker.once("error", reject);
      worker.postMessage({ type, id });
    });
  const ready = await new Promise<{ port: number }>((resolve, reject) => {
    worker.once("message", (msg: { type: string; port: number }) =>
      msg.type === "ready"
        ? resolve({ port: msg.port })
        : reject(new Error(`Unexpected worker message: ${msg.type}`)),
    );
    worker.once("error", reject);
  });
  return {
    url: `http://127.0.0.1:${ready.port}`,
    stats: () => rpc("stats"),
    resetReadHits: async () => {
      await rpc("resetReadHits");
    },
    close: async () => {
      await rpc("close");
      await worker.terminate();
    },
  };
};

describe("separated mg-sequencer + mg-node load isolation (#1009)", () => {
  it("keeps mg-sequencer /submit latency isolated under heavy concurrent mg-node reads and local Rust Plutus /tx/evaluate traffic", async () => {
    const dataDir = mkdtempSync(join(tmpdir(), "mg-node-load-iso-"));
    const depositTxHash = "d5".repeat(32);
    const depositOutRef = makeOutRef(depositTxHash, 0);

    const b1 = await buildTestBlock({
      prevHeaderHash: SDK.GENESIS_HEADER_HASH,
      preLedger: new Map(),
      endTime: 10_000n,
      actions: [
        {
          kind: "deposit",
          outRef: depositOutRef,
          txHashHex: depositTxHash,
          outputIndex: 0,
          addressBytes: ALICE_ADDR_BYTES,
        },
      ],
    });
    const b2 = await buildTestBlock({
      prevHeaderHash: b1.headerHash,
      preLedger: b1.postLedger,
      endTime: 20_000n,
      actions: [
        {
          kind: "tx",
          spend: [depositOutRef],
          recipientBytes: BOB_ADDR_BYTES,
        },
      ],
    });

    const chain = new MutableTestChainSource();
    chain.addBlock(b1);
    chain.addBlock(b2);
    chain.setCanonical({
      tipHeight: 100,
      tipSlot: 1_000,
      confirmed: CONFIRMED_GENESIS,
      queue: [
        queuedFrom(b1, "safe", 980, 98),
        queuedFrom(b2, "landed", 990, 99),
      ],
    });

    const sequencer = await startIsolatedSequencerWorker(b2.txIds[0]!);
    const sequencerUrl = sequencer.url;

    // Overloaded primary sequencer (503) to exercise multi-operator failover.
    const failingPrimary = createServer((req, res) => {
      req.resume();
      req.once("end", () => {
        res.writeHead(503, { "content-type": "application/json" });
        res.end(JSON.stringify({ error: "Sequencer overloaded" }));
      });
    });
    failingPrimary.listen(0, "127.0.0.1");
    await once(failingPrimary, "listening");
    const failAddr = failingPrimary.address();
    if (failAddr === null || typeof failAddr === "string") {
      throw new Error("Expected TCP address for failing primary");
    }
    const failingUrl = `http://127.0.0.1:${failAddr.port}`;

    const runtime = await startMgNodeRuntime({
      dataDir,
      source: chain.source(),
      l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
      protocolInfo: PROTOCOL_INFO,
      http: { host: "127.0.0.1", port: 0 },
      submit: {
        endpoints: [
          { operatorKey: "aa".repeat(28), url: failingUrl },
          { operatorKey: "bb".repeat(28), url: sequencerUrl },
        ],
      },
    });

    try {
      expect((await runtime.sync()).status).toBe("synced");
      const mgNodeUrl = `http://${runtime.httpAddress!.host}:${runtime.httpAddress!.port}`;

      // 1. Verify mg-sequencer rejects stripped public read/evaluate routes with 404.
      for (const [method, path] of [
        ["GET", `/utxos?address=${encodeURIComponent(ALICE_ADDR)}`],
        ["GET", `/tx-status?tx_hash=${"00".repeat(32)}`],
        ["GET", "/blocks"],
        ["POST", "/tx/evaluate"],
      ] as const) {
        const res = await fetch(`${sequencerUrl}${path}`, { method });
        expect(res.status, `sequencer ${method} ${path}`).toBe(404);
      }
      await sequencer.resetReadHits();

      // 2. Build a real Plutus V3 transaction evaluated locally on mg-node via additionalUtxos.
      const provider = await MidgardNodeProvider.create({
        endpoint: mgNodeUrl,
        submitEndpoint: sequencerUrl,
      });
      const chainedOutRef = { txHash: "77".repeat(32), outputIndex: 0 };
      const chainedScriptUtxo = decodeMidgardUtxo({
        outRef: chainedOutRef,
        outRefCbor: outRefToCbor(chainedOutRef),
        outputCbor: encodeMidgardTxOutput({
          address: PLUTUS_V3_SCRIPT_ADDR_BYTES,
          value: { lovelace: 2_000_000n, assets: new Map() },
        }),
      });
      const lucid = await LucidMidgard.new(provider, {
        network: "Preprod",
        networkId: 0,
      });
      const draftPlutusTx = await lucid
        .newTx()
        .attach.Script({
          kind: "plutus-v3",
          language: "PlutusV3",
          script: PLUTUS_V3_ALWAYS_SUCCEEDS,
        })
        .collectFrom([chainedScriptUtxo], {
          data: Buffer.from([0x80]),
          exUnits: { mem: 1n, steps: 1n },
        })
        .pay.ToAddress(ALICE_ADDR, { lovelace: 2_000_000n })
        .complete({ fee: 0n, localValidation: "none" });
      const draftPlutusTxHex = draftPlutusTx.toCBOR();

      const submitBody = Buffer.from(draftPlutusTxHex, "hex");
      const measureSubmits = async (count: number): Promise<number[]> => {
        const latencies: number[] = [];
        for (let i = 0; i < count; i += 1) {
          const t0 = performance.now();
          const res = await fetch(`${sequencerUrl}/submit`, {
            method: "POST",
            headers: {
              "content-type": "application/vnd.midgard.v1+cbor",
              "content-length": String(submitBody.length),
            },
            body: submitBody,
          });
          expect(res.status).toBe(202);
          await res.arrayBuffer();
          latencies.push(performance.now() - t0);
        }
        return latencies;
      };

      const baselineLatencies = await measureSubmits(40);
      const baselineP95 = percentile(baselineLatencies, 0.95);

      // 3. Blast mg-node with 240 concurrent reads + local Rust Plutus /tx/evaluate
      // calls while simultaneously submitting 40 transactions to the isolated mg-sequencer thread.
      const stormPromises = Array.from({ length: 240 }, async (_, idx) => {
        const kind = idx % 4;
        if (kind === 0) {
          const res = await fetch(
            `${mgNodeUrl}/utxos?address=${encodeURIComponent(ALICE_ADDR)}`,
          );
          expect(res.status).toBe(200);
          return res.json();
        }
        if (kind === 1) {
          const res = await fetch(
            `${mgNodeUrl}/tx-status?tx_hash=${b2.txIds[0]!}`,
          );
          expect(res.status).toBe(200);
          return res.json();
        }
        if (kind === 2) {
          const res = await fetch(`${mgNodeUrl}/blocks?limit=10`);
          expect(res.status).toBe(200);
          return res.json();
        }
        const budgets = await provider.evaluateTx(draftPlutusTxHex, {
          additionalUtxos: [chainedScriptUtxo],
        });
        expect(budgets).toHaveLength(1);
        expect(budgets[0]!.steps).toBeGreaterThan(0n);
        return budgets;
      });

      const [underStormLatencies, stormResults] = await Promise.all([
        measureSubmits(40),
        Promise.all(stormPromises),
      ]);
      expect(stormResults).toHaveLength(240);

      // 4. Verify mg-node failover POST /submit bypasses failing primary (503) to mg-sequencer (202).
      const failoverRes = await fetch(`${mgNodeUrl}/submit`, {
        method: "POST",
        headers: {
          "content-type": "application/vnd.midgard.v1+cbor",
          "content-length": String(submitBody.length),
        },
        body: submitBody,
      });
      expect(failoverRes.status).toBe(202);

      // 5. Strict architectural isolation assertions:
      const finalStats = await sequencer.stats();
      expect(finalStats.nonSubmitReadHits).toBe(0);
      expect(finalStats.submitCount).toBe(81);
      const stormP95 = percentile(underStormLatencies, 0.95);
      expect(stormP95).toBeLessThan(Math.max(250, baselineP95 * 20));
    } finally {
      await runtime.close();
      await sequencer.close();
      await closeServer(failingPrimary);
      rmSync(dataDir, { recursive: true, force: true });
    }
  }, 60_000);
});
