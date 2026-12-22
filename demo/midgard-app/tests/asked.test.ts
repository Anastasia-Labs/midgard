/** What this device asked for, with the site open in two tabs. */
import { beforeEach, expect, it, vi } from "vitest";

import { type Activity } from "../src/web/activity.js";
import { testConfig } from "./support/browser-wallet.js";

vi.mock("../src/web/config.js", () => ({ config: testConfig }));

const ME = "addr_test1me";
const send = (txHash: string): Activity => ({
  kind: "send",
  txHash,
  at: 1,
  lovelace: "5",
  to: "addr_test1friend",
  fee: "1",
});

const stored = new Map<string, string>();

/** The page's modules, loaded anew over the same browser storage. */
const openTab = async () => {
  vi.resetModules();
  return {
    ...(await import("../src/web/asked.js")),
    ...(await import("../src/web/storage.js")),
  };
};

beforeEach(() => {
  stored.clear();
  vi.stubGlobal("addEventListener", () => undefined);
  vi.stubGlobal("localStorage", {
    getItem: (key: string) => stored.get(key) ?? null,
    setItem: (key: string, value: string) => stored.set(key, value),
  });
});

it("keeps what each of two open tabs asked for", async () => {
  const [first, second] = [await openTab(), await openTab()];
  first.recordActivity(ME, send("aa"));
  second.recordActivity(ME, send("bb"));
  first.recordActivity(ME, send("cc"));
  second.forgetActivity(ME, "aa");
  const { deviceStore } = await openTab();
  expect(deviceStore.read(`activity:${ME}`)).toEqual([send("cc"), send("bb")]);
});
