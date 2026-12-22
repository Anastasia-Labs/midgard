/**
 * The running server against a deployed emulator scene: what a wallet's owner
 * is given to sign lands on Cardano as asked, and the faucet keeps its limits.
 */
import { mkdirSync, mkdtempSync, writeFileSync } from "node:fs";
import { type Server } from "node:http";
import { type AddressInfo } from "node:net";
import { tmpdir } from "node:os";
import { join } from "node:path";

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
import {
  generateEmulatorAccount,
  type LucidEvolution,
  utxoToCore,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { afterEach, beforeAll, describe, expect, it } from "vitest";

import { createAppServer } from "../src/server/app-server.js";
import { type Bridge, createBridge } from "../src/server/bridge.js";
import { createFaucet } from "../src/server/faucet.js";
import { openFaucetLedger } from "../src/server/faucet-ledger.js";
import { loadSite } from "../src/server/site.js";
import { type BuiltTransaction } from "../src/shared/api.js";
import { signWithdrawal } from "../src/web/chain/withdrawal.js";
import { openAccount, testConfig } from "./support/browser-wallet.js";

const TEST_TIMEOUT_MS = 180_000;
const DAY_MS = 86_400_000;
const DRIP = 5_000_000n;

let harness: UserCliHarness;
let bridge: Bridge;
let openView: (seedPhrase?: string) => Promise<UserL1View>;
const servers: Server[] = [];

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
  bridge = createBridge({
    deployment,
    openView: () => openView(),
    now: harness.scene.clock.now,
  });
}, SCENE_TIMEOUT_MS);

afterEach(() => {
  for (const server of servers.splice(0)) server.close();
});

const siteDirectory = () => {
  const directory = mkdtempSync(join(tmpdir(), "midgard-app-site-"));
  mkdirSync(join(directory, "assets"));
  writeFileSync(
    join(directory, "index.html"),
    "<!doctype html><html><head></head><body></body></html>",
  );
  writeFileSync(join(directory, "assets", "app-1a2b.js"), "export {};");
  return directory;
};

type Request = {
  readonly body?: unknown;
  readonly headers?: Readonly<Record<string, string>>;
};

const startServer = async ({
  trustedProxyPeers = [],
  faucet = null,
  config = testConfig,
}: {
  readonly trustedProxyPeers?: readonly string[];
  readonly faucet?: Parameters<typeof createAppServer>[0]["faucet"];
  readonly config?: Parameters<typeof loadSite>[1];
} = {}) => {
  const server = createAppServer({
    site: await loadSite(siteDirectory(), config),
    nodeUrl: config.nodeUrl,
    trustedProxyPeers,
    bridge,
    faucet,
    status: async () => ({ cardano: { ok: false } }),
  });
  servers.push(server);
  await new Promise<void>((resolve) => {
    server.listen(0, "127.0.0.1", resolve);
  });
  const { port } = server.address() as AddressInfo;
  const request = async (path: string, { body, headers }: Request = {}) => {
    const response = await fetch(`http://127.0.0.1:${port.toString()}${path}`, {
      headers: { "Content-Type": "application/json", ...headers },
      ...(body === undefined
        ? {}
        : {
            method: "POST",
            body: typeof body === "string" ? body : JSON.stringify(body),
          }),
    });
    return {
      status: response.status,
      headers: response.headers,
      text: await response.text(),
    };
  };
  const post = async (path: string, body: unknown, headers = {}) => {
    const { status, text } = await request(path, { body, headers });
    return { status, body: JSON.parse(text) as Record<string, unknown> };
  };
  return {
    request,
    post,
    /** As the page does: asked to wait, it waits that long and asks once more. */
    build: async (path: string, body: unknown) => {
      const answer = await post(path, body);
      if (answer.status !== 503) return answer;
      await harness.scene.clock.sleep(answer.body.retryAfterMs as number);
      return post(path, body);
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
    "lands a deposit for the Midgard address and amount asked for",
    async () => {
      const { post, build } = await startServer();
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
    "lands a withdrawal signed only by the account key, and refuses a forged one",
    async () => {
      const { post, build } = await startServer();
      const wallet = (await openView(harness.scene.user.seedPhrase)).lucid;
      const account = await openAccount(1);
      const coin = { txHash: "0c".repeat(32), outputIndex: 1 };
      const request = await signWithdrawal({
        node: stubNode(harness.hubOraclePolicyId, {
          address: account.address,
          assets: { lovelace: 9_000_000n },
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
    "sends nothing it did not build, and explains a poor wallet",
    async () => {
      const { post, build } = await startServer();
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

describe("the faucet", () => {
  const newAddress = () => generateEmulatorAccount({}).address;

  /** A server whose faucet remembers in `ledgerFile`, `later` ms from now. */
  const startFaucet = async ({
    ledgerFile,
    later = 0,
    trustedProxyPeers,
    dailyLovelace = 100n * DRIP,
  }: {
    readonly ledgerFile: string;
    readonly later?: number;
    readonly trustedProxyPeers?: readonly string[];
    readonly dailyLovelace?: bigint;
  }) => {
    const ledger = await openFaucetLedger({
      file: ledgerFile,
      dripLovelace: DRIP,
      dailyLovelace,
      now: () => Date.now() + later,
    });
    const { post } = await startServer({
      trustedProxyPeers,
      faucet: createFaucet({
        openWallet: async () =>
          (await openView(harness.scene.user.seedPhrase)).lucid,
        ledger,
        dripLovelace: DRIP,
      }),
    });
    return async (address: string, clientIp?: string) => {
      const answer = await post(
        "/api/faucet",
        { address },
        clientIp === undefined ? {} : { "X-Midgard-Client-IP": clientIp },
      );
      harness.scene.emulator.awaitBlock();
      return answer;
    };
  };
  const ledgerFile = () =>
    join(mkdtempSync(join(tmpdir(), "midgard-app-faucet-")), "ledger.json");

  it(
    "pays one drip per wallet and per client a day, also after a restart",
    async () => {
      const file = ledgerFile();
      const trustedProxyPeers = ["127.0.0.1"];
      const ask = await startFaucet({ ledgerFile: file, trustedProxyPeers });
      const [first, second, third] = [newAddress(), newAddress(), newAddress()];
      expect(await ask(first, "198.51.100.1")).toMatchObject({
        status: 200,
        body: { lovelace: DRIP.toString() },
      });
      const { lucid } = await openView();
      expect((await lucid.utxosAt(first))[0]?.assets).toEqual({
        lovelace: DRIP,
      });
      expect(await ask(first, "198.51.100.2")).toMatchObject({
        status: 429,
        body: { error: expect.stringContaining("This wallet already") },
      });
      expect(await ask(second, "198.51.100.1")).toMatchObject({
        status: 429,
        body: { error: expect.stringContaining("Someone on your network") },
      });
      // A refusal costs nothing: the same wallet may ask from elsewhere.
      expect(await ask(second, "2001:db8:1:1::1")).toMatchObject({
        status: 200,
      });

      const restarted = await startFaucet({
        ledgerFile: file,
        trustedProxyPeers,
      });
      expect(await restarted(first, "198.51.100.3")).toMatchObject({
        status: 429,
      });
      // One home holds a whole /64 of IPv6 addresses.
      expect(await restarted(third, "2001:db8:1:1:ffff::9")).toMatchObject({
        status: 429,
      });

      const nextDay = await startFaucet({
        ledgerFile: file,
        trustedProxyPeers,
        later: DAY_MS,
      });
      expect(await nextDay(first, "198.51.100.1")).toMatchObject({
        status: 200,
      });
    },
    TEST_TIMEOUT_MS,
  );

  it(
    "ignores a client address that did not come from the ingress",
    async () => {
      const ask = await startFaucet({ ledgerFile: ledgerFile() });
      expect(await ask(newAddress(), "198.51.100.1")).toMatchObject({
        status: 200,
      });
      expect(await ask(newAddress(), "198.51.100.2")).toMatchObject({
        status: 429,
      });
      // The ingress always names the client; without that, nobody is paid.
      const misconfigured = await startFaucet({
        ledgerFile: ledgerFile(),
        trustedProxyPeers: ["127.0.0.1"],
      });
      expect(await misconfigured(newAddress())).toMatchObject({ status: 503 });
    },
    TEST_TIMEOUT_MS,
  );

  it(
    "stops at the daily total, even for requests that arrive together",
    async () => {
      const ask = await startFaucet({
        ledgerFile: ledgerFile(),
        trustedProxyPeers: ["127.0.0.1"],
        dailyLovelace: 2n * DRIP,
      });
      const answers = await Promise.all(
        [1, 2, 3, 4].map((host) =>
          ask(newAddress(), `203.0.113.${host.toString()}`),
        ),
      );
      expect(answers.map(({ status }) => status).sort()).toEqual([
        200, 200, 429, 429,
      ]);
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
});
