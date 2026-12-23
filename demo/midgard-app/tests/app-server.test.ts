/**
 * The running server against a deployed emulator scene: what a wallet's owner
 * is given to sign lands on Cardano as asked.
 */
import { request as httpRequest } from "node:http";

import {
  fetchDepositUTxOsProgram,
  fetchWithdrawalUTxOsProgram,
  type UserL1View,
} from "@al-ft/midgard-sdk/users";
import { loadUserDeployment } from "@al-ft/midgard-user-cli";
import {
  SCENE_TIMEOUT_MS,
  setupUserCliHarness,
  stubNode,
  type UserCliHarness,
} from "@al-ft/midgard-user-cli/test-support/user-cli";
import { type LucidEvolution, utxoToCore } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { beforeAll, describe, expect, it, onTestFinished, vi } from "vitest";

import { type Bridge, createBridge } from "../src/server/bridge.js";
import { type BuiltTransaction, MIN_MOVE_LOVELACE } from "../src/shared/api.js";
import { signWithdrawal } from "../src/web/chain/withdrawal.js";
import { startServer } from "./support/app-server.js";
import { openAccount, testConfig } from "./support/browser-wallet.js";
import { nodeRefusal } from "./support/node-refusal.js";

const TEST_TIMEOUT_MS = 180_000;

let harness: UserCliHarness;
let bridge: Bridge;
let openView: (seedPhrase?: string) => Promise<UserL1View>;
/** How long ago Cardano's latest block was: the ledger's clock stands still since. */
let blockAgeMs = 0;

beforeAll(async () => {
  harness = await setupUserCliHarness();
  const deployment = await loadUserDeployment(harness.manifestPath);
  const { deps } = harness.deps();
  openView = (seedPhrase) =>
    deps.openL1View({
      access: { kind: "blockfrost", projectId: "unused", url: "http://unused" },
      network: deployment.network,
      slotConfig: deployment.slotConfig,
      seedPhrase,
    });
  bridge = await createBridge({
    deployment,
    openView: () => openView(),
    now: () => harness.scene.clock.now() + blockAgeMs,
  });
}, SCENE_TIMEOUT_MS);

const startBridgeServer = async () => {
  const { request, post } = await startServer({ bridge });
  return {
    request,
    post,
    /** As the page does: asked to wait, it waits that long and asks again. */
    build: async (path: string, body: unknown) => {
      for (let waits = 0; ; waits += 1) {
        const answer = await post(path, body);
        if (answer.status !== 503 || waits === 5) return answer;
        await harness.scene.clock.sleep(answer.body.retryAfterMs as number);
      }
    },
  };
};

/** What the page reads from the user's CIP-30 wallet. */
const walletCoins = async (wallet: LucidEvolution) => ({
  changeAddress: await wallet.wallet().address(),
  utxos: (await wallet.wallet().getUtxos()).map((utxo) =>
    utxoToCore(utxo).to_cbor_hex(),
  ),
});

/** What the wallet's `signTx` returns. */
const signTx = async (wallet: LucidEvolution, txCbor: string) =>
  wallet.fromTx(txCbor).partialSign.withWallet();

/** How the SDK reads one of the scene's event lists. */
const listed = ({
  list,
  retention,
}: UserCliHarness["scene"]["pair"]["deposit"]) => ({
  policyId: list.policyId,
  address: list.spendingScriptAddress,
  retentionAddress: retention.spendingScriptAddress,
  inlineLimitBytes: harness.scene.bounds.inlineLimitBytes,
});

const wantBuilt = (answer: { status: number; body: unknown }) => {
  expect(answer).toMatchObject({ status: 200 });
  return answer.body as BuiltTransaction;
};

describe("moving funds", () => {
  it(
    "lands a deposit for the Midgard address and amount asked for, long after Cardano's latest block",
    async () => {
      blockAgeMs = 90_000;
      onTestFinished(() => {
        blockAgeMs = 0;
      });
      const { post, build } = await startBridgeServer();
      const wallet = (await openView(harness.scene.user.seedPhrase)).lucid;
      const { address: l2Address } = await openAccount(1);
      const built = wantBuilt(
        await build("/api/deposit", {
          ...(await walletCoins(wallet)),
          l2Address,
          lovelace: "25000000",
        }),
      );
      const sent = await post("/api/submit", {
        txHash: built.txHash,
        witnessSet: await signTx(wallet, built.txCbor),
      });
      expect(sent).toEqual({ status: 200, body: { txHash: built.txHash } });
      harness.scene.emulator.awaitBlock();

      const deposits = await Effect.runPromise(
        fetchDepositUTxOsProgram(wallet, listed(harness.scene.pair.deposit)),
      );
      const deposit = deposits.find(
        ({ utxo }) => utxo.txHash === built.txHash,
      )!;
      expect(deposit.idCbor.toString("hex")).toBe(built.eventId);
      expect(deposit.utxo.assets.lovelace).toBe(
        25_000_000n + BigInt(built.heldLovelace),
      );
      expect(deposit.inclusionTime.getTime()).toBe(built.inclusionTime);
    },
    TEST_TIMEOUT_MS,
  );

  it(
    "lands the smallest withdrawal signed only by the account key, and refuses a forged one",
    async () => {
      const { post, build } = await startBridgeServer();
      const wallet = (await openView(harness.scene.user.seedPhrase)).lucid;
      const account = await openAccount(1);
      const coin = { txHash: "0c".repeat(32), outputIndex: 1 };
      const request = await signWithdrawal({
        node: stubNode(harness.hubOraclePolicyId, {
          address: account.address,
          assets: { lovelace: MIN_MOVE_LOVELACE },
        }),
        hubOraclePolicyId: harness.hubOraclePolicyId,
        account,
        coin,
        l1Address: harness.scene.user.address,
      });
      const coins = await walletCoins(wallet);
      const [publicKey, signature] = request.signature;
      expect(
        await post("/api/withdrawal", {
          ...coins,
          ...request,
          signature: [publicKey, signature.replace(/^../u, "00")],
        }),
      ).toMatchObject({
        status: 400,
        body: { error: expect.stringContaining("not signed by its owner") },
      });

      const built = wantBuilt(
        await build("/api/withdrawal", { ...coins, ...request }),
      );
      const sent = await post("/api/submit", {
        txHash: built.txHash,
        witnessSet: await signTx(wallet, built.txCbor),
      });
      expect(sent.status).toBe(200);
      harness.scene.emulator.awaitBlock();
      const withdrawals = await Effect.runPromise(
        fetchWithdrawalUTxOsProgram(
          wallet,
          listed(harness.scene.pair.withdrawal),
        ),
      );
      expect(withdrawals.map(({ idCbor }) => idCbor.toString("hex"))).toContain(
        built.eventId,
      );
    },
    TEST_TIMEOUT_MS,
  );

  it(
    "tells a transaction Cardano refused from one it may have received",
    async () => {
      const { post, build } = await startBridgeServer();
      const wallet = (await openView(harness.scene.user.seedPhrase)).lucid;
      const built = wantBuilt(
        await build("/api/deposit", {
          ...(await walletCoins(wallet)),
          l2Address: (await openAccount(1)).address,
          lovelace: "25000000",
        }),
      );
      const signed = {
        txHash: built.txHash,
        witnessSet: await signTx(wallet, built.txCbor),
      };
      const submitTx = vi.spyOn(harness.scene.emulator, "submitTx");
      try {
        submitTx.mockRejectedValueOnce(nodeRefusal());
        expect((await post("/api/submit", signed)).status).toBe(409);
        submitTx.mockRejectedValueOnce(new Error("socket hang up"));
        expect((await post("/api/submit", signed)).status).toBe(502);
      } finally {
        submitTx.mockRestore();
      }
    },
    TEST_TIMEOUT_MS,
  );

  it(
    "sends nothing it did not build, and explains a poor wallet",
    async () => {
      const { post, build } = await startBridgeServer();
      const wallet = (await openView(harness.scene.user.seedPhrase)).lucid;
      const own = await wallet
        .newTx()
        .pay.ToAddress(harness.scene.user.address, { lovelace: 2_000_000n })
        .complete({ localUPLCEval: true });
      expect(
        await post("/api/submit", {
          txHash: own.toHash(),
          witnessSet: await signTx(wallet, own.toCBOR()),
        }),
      ).toMatchObject({ status: 410 });
      expect(
        await build("/api/deposit", {
          ...(await walletCoins(wallet)),
          l2Address: (await openAccount(1)).address,
          lovelace: "900000000000",
        }),
      ).toMatchObject({
        status: 422,
        body: { error: expect.stringContaining("does not hold enough ADA") },
      });
    },
    TEST_TIMEOUT_MS,
  );
});

describe("the server", () => {
  it("serves every page route with the settings embedded as inert text", async () => {
    const nodeUrl = "https://node.example.org";
    const { request } = await startServer({
      config: { ...testConfig, network: "</script><script>alert(1)" },
    });
    const page = await request("/block/whatever");
    expect(page.status).toBe(200);
    expect(page.text).not.toContain("</script><script>");
    expect(page.headers.get("content-security-policy")).toContain(
      `connect-src 'self' ${nodeUrl};`,
    );
    const asset = await request("/assets/app-1a2b.js");
    expect(asset.headers.get("cache-control")).toContain("immutable");
    expect((await request("/assets/gone.js")).status).toBe(404);
  });

  it("refuses oversized, mistyped and malformed requests", async () => {
    const { request, post } = await startServer();
    const big = JSON.stringify({ witnessSet: "00".repeat(400_000) });
    expect((await request("/api/submit", { body: big })).status).toBe(413);
    expect(
      (
        await request("/api/submit", {
          body: "{}",
          headers: { "Content-Type": "text/plain" },
        })
      ).status,
    ).toBe(415);
    expect((await request("/api/submit", { body: "{" })).status).toBe(400);
    expect((await request("/api/deposit")).status).toBe(405);
    const deposit = {
      changeAddress: harness.scene.user.address,
      utxos: ["00"],
      l2Address: harness.scene.user.address,
      lovelace: "1000000",
    };
    for (const wrong of [
      { lovelace: "-1" },
      { lovelace: "1.5" },
      { lovelace: 1_000_000 },
      { utxos: Array.from({ length: 101 }, () => "00") },
      { utxos: ["zz"] },
      { changeAddress: "addr1mainnet" },
    ])
      expect(
        await post("/api/deposit", { ...deposit, ...wrong }),
      ).toMatchObject({ status: 400 });
  });

  it("routes a path as it was sent, as the ingress limits it", async () => {
    const { port } = await startServer();
    const post = (path: string) =>
      new Promise<number | undefined>((resolve, reject) => {
        httpRequest(
          {
            port,
            path,
            method: "POST",
            headers: { "Content-Type": "application/json" },
          },
          (response) => {
            response.resume();
            resolve(response.statusCode);
          },
        )
          .once("error", reject)
          .end("{");
      });
    expect(await post("/api/submit?x=1")).toBe(400);
    for (const path of ["/api\\submit", "//x/api/submit", "/x/../api/submit"])
      expect(await post(path)).not.toBe(400);
  });
});
