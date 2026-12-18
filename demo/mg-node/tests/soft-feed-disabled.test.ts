import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import { describe, expect, it } from "vitest";

import { startMgNodeRuntime } from "../src/runtime.js";
import { ALICE_ADDR, MutableTestChainSource } from "./support/chain-fixture.js";
import { SOFT_FEED_PROTOCOL_INFO as PROTOCOL_INFO } from "./support/soft-feed-fixture.js";

describe("mg-node with the soft feed off", () => {
  it("rejects ?head=soft with 409 when the soft feed is disabled", async () => {
    const dataDir = mkdtempSync(join(tmpdir(), "mg-node-no-soft-"));
    const runtime = await startMgNodeRuntime({
      dataDir,
      source: new MutableTestChainSource().source(),
      l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
      protocolInfo: PROTOCOL_INFO,
      http: { port: 0 },
      softFeed: { enabled: false },
    });
    try {
      const base = `http://127.0.0.1:${runtime.httpAddress!.port}`;
      const utxos = await fetch(
        `${base}/utxos?address=${encodeURIComponent(ALICE_ADDR)}&head=soft`,
      );
      expect(utxos.status).toBe(409);
      const evaluation = await fetch(`${base}/tx/evaluate?head=soft`, {
        method: "POST",
      });
      expect(evaluation.status).toBe(409);
    } finally {
      await runtime.close();
      rmSync(dataDir, { recursive: true, force: true });
    }
  });
});
