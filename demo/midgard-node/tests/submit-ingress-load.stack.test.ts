// The load harness end to end against a real node in process: the client
// offers a corpus to the production `/submit` behind the production ingress,
// and the pending pool holds what it admits. The node's own tx-queue
// processor never runs here, so nothing is judged.

import fs from "node:fs";
import os from "node:os";
import path from "node:path";

import { Emulator, generateSeedPhrase, Lucid } from "@lucid-evolution/lucid";
import { afterAll, describe, expect, it } from "vitest";

import { runLoad } from "../scripts/submit-ingress-load.client.mjs";
import {
  buildCorpus,
  parseJunkMix,
  readCorpus,
} from "../scripts/submit-ingress-load.corpus.mjs";
import { DEFAULT_HTTP_RATE_LIMITS } from "../src/services/http-rate-limits.js";
import { operatorFromSeed, startShardNode } from "./helpers/l2-peer-node.js";

const scratch = fs.mkdtempSync(path.join(os.tmpdir(), "submit-ingress-stack-"));
afterAll(() => fs.rmSync(scratch, { recursive: true, force: true }));

describe("submit-ingress load harness against an in-process node", () => {
  it("admits the corpus through /submit into the pending pool", async () => {
    const directory = path.join(scratch, "corpus");
    buildCorpus({
      directory,
      seed: "stack-test",
      validCount: 60,
      junkMix: parseJunkMix(
        "bad-cbor=0.1,bad-signature=0.05,low-fee=0.05,missing-input=0.05,double-spend=0.05",
      ),
      keyCount: 16,
    });
    const corpus = readCorpus(directory);
    const operator = operatorFromSeed(generateSeedPhrase());
    const node = await startShardNode({
      operator,
      activeOperators: [operator.keyHash],
      lucid: await Lucid(new Emulator([]), "Custom"),
      // The harness measures ingress, so the per-client and global write
      // limits (4 admissions/s by default) stay out of the way here. The
      // client stands behind a trusted proxy, as behind the nginx edge: each
      // request counts against its synthetic client address, so one socket
      // peer's four-request concurrency bound does not apply.
      config: {
        MIN_FEE_A: 1n,
        MIN_FEE_B: 2_000n,
        HTTP_TRUSTED_PROXY_PEERS: ["127.0.0.1"],
      },
      ingressPolicy: { ...DEFAULT_HTTP_RATE_LIMITS, enabled: false },
    });
    try {
      const load = await runLoad({
        requests: corpus.requests,
        target: { url: new URL(node.url) },
        ratePerSecond: 200,
        durationMs: 30_000,
      });
      // Ingress refuses what it can judge alone: bad CBOR, a bad signature
      // and a low fee (Phase A), and a second spender of an input a pending
      // tx has claimed. A missing input is admitted: the node's ledger view
      // stays cold here (its tx-queue processor never runs), so only
      // validation can refuse it.
      const counts = corpus.manifest.counts;
      const queued = counts.valid + counts["missing-input"];
      expect({ sent: load.sent, completed: load.completed }).toEqual({
        sent: corpus.requests.length,
        completed: corpus.requests.length,
      });
      expect(load.byKind).toEqual({
        valid: { "202 queued": counts.valid },
        "missing-input": { "202 queued": counts["missing-input"] },
        "bad-cbor": {
          "400 Invalid canonical transaction CBOR payload": counts["bad-cbor"],
        },
        "bad-signature": {
          "400 E_INVALID_SIGNATURE": counts["bad-signature"],
        },
        "low-fee": { "400 E_MIN_FEE": counts["low-fee"] },
        "double-spend": { "409 E_INPUT_SPENT": counts["double-spend"] },
      });
      expect(load.admitted).toBe(queued);
      const held = await node.admissions();
      expect(held).toHaveLength(queued);
      expect(new Set(held.map((row) => row.status))).toEqual(
        new Set(["queued"]),
      );
    } finally {
      await node.close();
    }
  });
});
