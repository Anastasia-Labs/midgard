/** What an account may spend, on a device that has seen nothing of it yet. */
import { beforeEach, expect, it, vi } from "vitest";

import { testConfig } from "./support/browser-wallet.js";

vi.mock("../src/web/config.js", () => ({ config: testConfig }));
vi.mock("../src/web/load-chain.js", () => ({
  loadChain: () =>
    Promise.resolve({
      midgardProvider: () => Promise.resolve({}),
      coinsOf: () =>
        Promise.resolve([
          { txHash: "aa", outputIndex: 0, lovelace: 7n, plain: true },
          { txHash: "bb", outputIndex: 1, lovelace: 5n, plain: true },
          { txHash: "cc", outputIndex: 0, lovelace: 3n, plain: false },
        ]),
    }),
}));
vi.stubGlobal("addEventListener", () => undefined);
vi.stubGlobal("localStorage", { getItem: () => null });

const { readFunds } = await import("../src/web/wallet/funds.js");

const withdrawal = (l2OutRef: string, status: string) => ({
  eventId: `event of ${l2OutRef}`,
  l2OutRef,
  status,
  validity: null,
  inclusionTime: "2026-01-01T00:00:00Z",
  cardanoTxHash: "dd",
  blockTime: null,
  headerHash: null,
  headLevel: null,
  assets: { lovelace: "5" },
});

let answers: Readonly<Record<string, unknown>>;
beforeEach(() => {
  answers = {
    "/protocol-info": { timing: { eventWaitMs: 1, blockMaturityMs: 1 } },
  };
  vi.stubGlobal("fetch", (url: URL) => {
    const body = answers[url.pathname];
    return Promise.resolve(
      Response.json(body ?? {}, { status: body === undefined ? 429 : 200 }),
    );
  });
});

it("does not spend a coin another device asked to withdraw", async () => {
  answers = {
    ...answers,
    "/withdrawals": {
      withdrawals: [
        withdrawal("bb#1", "awaiting"),
        withdrawal("aa#0", "refunded"),
      ],
      nextCursor: null,
    },
  };
  const funds = await readFunds("addr_test1me");
  expect([...funds.reserved]).toEqual(["bb#1"]);
  expect(funds).toMatchObject({ total: 15n, leaving: 5n, spendable: 7n });
});

it("spends nothing when it cannot learn what is leaving", async () => {
  await expect(readFunds("addr_test1me")).rejects.toThrow("Too many requests");
});
