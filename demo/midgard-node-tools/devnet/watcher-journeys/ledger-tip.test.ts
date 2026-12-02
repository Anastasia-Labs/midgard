import { createServer } from "node:http";
import type { AddressInfo } from "node:net";

import { describe, expect, it } from "vitest";

import { awaitLedgerTipSlot, readOgmiosTipSlot } from "./ledger-tip.js";
import {
  isTransientTransportError,
  readThroughTransportFailures,
} from "./transport-failure.js";

const fetchFailed = () =>
  new TypeError("fetch failed", { cause: new Error("ECONNREFUSED") });

describe("ledger tip wait", () => {
  it("returns once the tip reaches the target slot", async () => {
    const tips = [100, 100, 118, 131];
    const slept: number[] = [];
    await expect(
      awaitLedgerTipSlot({
        targetSlot: 130,
        readTipSlot: async () => tips.shift() ?? 131,
        timeoutMs: 60_000,
        pollMs: 250,
        now: () => 0,
        sleep: async (ms) => {
          slept.push(ms);
        },
      }),
    ).resolves.toBe(131);
    expect(slept).toEqual([250, 250, 250]);
  });

  it("does not wait when the tip is already past the target", async () => {
    let reads = 0;
    await expect(
      awaitLedgerTipSlot({
        targetSlot: 130,
        readTipSlot: async () => {
          reads += 1;
          return 140;
        },
        timeoutMs: 1,
        now: () => 0,
        sleep: async () => {
          throw new Error("must not sleep");
        },
      }),
    ).resolves.toBe(140);
    expect(reads).toBe(1);
  });

  it("fails once the tip stalls past the deadline", async () => {
    let clock = 0;
    await expect(
      awaitLedgerTipSlot({
        targetSlot: 130,
        readTipSlot: async () => 100,
        timeoutMs: 5_000,
        pollMs: 1_000,
        now: () => clock,
        sleep: async (ms) => {
          clock += ms;
        },
      }),
    ).rejects.toThrow("stalled at slot 100 before reaching slot 130");
  });

  it("reads through a transport blip while waiting for the tip", async () => {
    const reads: Array<() => number> = [
      () => 100,
      () => {
        throw fetchFailed();
      },
      () => 131,
    ];
    await expect(
      awaitLedgerTipSlot({
        targetSlot: 130,
        readTipSlot: async () => (reads.shift() ?? (() => 131))(),
        timeoutMs: 60_000,
        now: () => 0,
        sleep: async () => undefined,
      }),
    ).resolves.toBe(131);
  });
});

describe("transport retry", () => {
  it("classifies only lost answers as transport errors", () => {
    expect(isTransientTransportError(fetchFailed())).toBe(true);
    expect(isTransientTransportError(new TypeError("terminated"))).toBe(true);
    expect(
      isTransientTransportError(
        new DOMException("The operation was aborted", "TimeoutError"),
      ),
    ).toBe(true);
    expect(
      isTransientTransportError(new Error("Ogmios did not report a tip slot")),
    ).toBe(false);
    expect(
      isTransientTransportError(new TypeError("x is not a function")),
    ).toBe(false);
    expect(isTransientTransportError("fetch failed")).toBe(false);
  });

  it("rethrows any other error at once", async () => {
    let calls = 0;
    const answer = new Error("Ogmios did not report a block height");
    await expect(
      readThroughTransportFailures(
        async () => {
          calls += 1;
          throw answer;
        },
        { boundMs: 5_000, pause: async () => undefined, now: () => 0 },
      ),
    ).rejects.toBe(answer);
    expect(calls).toBe(1);
  });

  it("gives up at the bound by rethrowing the last transport failure", async () => {
    let clock = 0;
    const failures: Error[] = [];
    const failure = await readThroughTransportFailures(
      async () => {
        const error = fetchFailed();
        failures.push(error);
        throw error;
      },
      {
        boundMs: 5_000,
        pause: async () => {
          clock += 1_000;
        },
        now: () => clock,
      },
    ).catch((error: unknown) => error);
    expect(failure).toBe(failures.at(-1));
    expect(clock).toBe(5_000);
  });

  it("aborts a tip read whose connection never answers", async () => {
    const server = createServer(() => {
      // Never answers.
    });
    await new Promise<void>((resolve) =>
      server.listen(0, "127.0.0.1", resolve),
    );
    const { port } = server.address() as AddressInfo;
    try {
      const failure = await readOgmiosTipSlot(`http://127.0.0.1:${port}`, {
        timeoutMs: 200,
      }).catch((error: unknown) => error);
      expect(isTransientTransportError(failure)).toBe(true);
    } finally {
      server.closeAllConnections();
      await new Promise((resolve) => server.close(resolve));
    }
  }, 10_000);
});
