/** The faucet behind the running server: whom it pays, and how often. */
import { mkdtempSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import {
  Emulator,
  generateEmulatorAccount,
  Lucid,
  OgmiosJsonRpcError,
} from "@lucid-evolution/lucid";
import { describe, expect, it, vi } from "vitest";

import { createFaucet } from "../src/server/faucet.js";
import { openFaucetLedger } from "../src/server/faucet-ledger.js";
import { startServer } from "./support/app-server.js";

const DAY_MS = 86_400_000;
const DRIP = 5_000_000n;
const owner = generateEmulatorAccount({ lovelace: 1_000_000_000n });
const emulator = new Emulator([owner]);
const openWallet = async () => {
  const lucid = await Lucid(emulator, "Custom");
  lucid.selectWallet.fromSeed(owner.seedPhrase);
  return lucid;
};

/** How the Cardano node, through Ogmios, answers a transaction it refuses. */
const nodeRefusal = () =>
  new OgmiosJsonRpcError({
    code: 3117,
    message: "The transaction contains unknown UTxO references as inputs.",
    method: "submitTransaction",
    id: null,
  });

describe("the faucet", () => {
  const newAddress = () => generateEmulatorAccount({}).address;

  /** A server whose faucet remembers in `ledgerFile`, `later` ms from now. */
  const startFaucet = async ({
    ledgerFile,
    later = 0,
    behindIngress,
    dailyLovelace = 100n * DRIP,
  }: {
    readonly ledgerFile: string;
    readonly later?: number;
    readonly behindIngress?: boolean;
    readonly dailyLovelace?: bigint;
  }) => {
    const ledger = await openFaucetLedger({
      file: ledgerFile,
      dripLovelace: DRIP,
      dailyLovelace,
      now: () => Date.now() + later,
    });
    const { post } = await startServer({
      behindIngress,
      faucet: createFaucet({
        openWallet,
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
      emulator.awaitBlock();
      return answer;
    };
  };
  const ledgerFile = () =>
    join(mkdtempSync(join(tmpdir(), "midgard-app-faucet-")), "ledger.json");

  it("pays one drip per address and per client a day, also after a restart", async () => {
    const file = ledgerFile();
    const ask = await startFaucet({ ledgerFile: file, behindIngress: true });
    const [first, second, third] = [newAddress(), newAddress(), newAddress()];
    expect(await ask(first, "198.51.100.1")).toMatchObject({
      status: 200,
      body: { lovelace: DRIP.toString() },
    });
    expect((await emulator.getUtxos(first))[0]?.assets).toEqual({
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
      behindIngress: true,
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
      behindIngress: true,
      later: DAY_MS,
    });
    expect(await nextDay(first, "198.51.100.1")).toMatchObject({
      status: 200,
    });
  });

  it("ignores a client address that did not come from the ingress", async () => {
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
      behindIngress: true,
    });
    expect(await misconfigured(newAddress())).toMatchObject({ status: 503 });
  });

  it("stops at the daily total, even for requests that arrive together", async () => {
    const ask = await startFaucet({
      ledgerFile: ledgerFile(),
      behindIngress: true,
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
  });

  it("gives the limits back only when Cardano refused the payment", async () => {
    const ask = await startFaucet({
      ledgerFile: ledgerFile(),
      behindIngress: true,
    });
    const address = newAddress();
    const submitTx = vi.spyOn(emulator, "submitTx");
    try {
      submitTx.mockRejectedValueOnce(nodeRefusal());
      expect((await ask(address, "198.51.100.1")).status).toBe(502);
      submitTx.mockRejectedValueOnce(new Error("socket hang up"));
      expect((await ask(address, "198.51.100.1")).status).toBe(502);
    } finally {
      submitTx.mockRestore();
    }
    expect((await ask(address, "198.51.100.1")).status).toBe(429);
  });
});
