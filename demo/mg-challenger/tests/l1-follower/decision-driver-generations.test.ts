/**
 * The decision driver's handled-generation marker (`follower-generation.ts`)
 * and its pull by generation:
 *
 * - push and pull meet in one handler that deduplicates by generation;
 * - a pull of a generation this process already handled handles nothing
 *   again;
 * - only a transient failure (the store busy, a connection refused) is
 *   retried on a timer; any other is named and waits for the next rewind.
 */
import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import {
  decodeBlock,
  type FactStore,
  type Point,
} from "@al-ft/midgard-l1-follower";
import {
  SIM_ORIGIN,
  SimChain,
  type SimTx,
  simUniverse,
} from "@al-ft/midgard-l1-follower/testing";
import { readHandledFollowerGeneration } from "@al-ft/midgard-replica/l1-follower";
import { afterAll, afterEach, describe, expect, it } from "vitest";

import {
  createWatcherDecisionDriver,
  WATCHER_DECISION_PASS_FAILED,
  type WatcherDecisionDriver,
} from "../../src/runtime/watcher-runtime.decision-driver.js";
import {
  commitTx,
  initTx,
  queueState,
} from "../support/l1-follower-state-queue-traffic.js";
import {
  AUTHORITY,
  type Collaborators,
  collaborators,
  D,
  K,
  openStore,
  RELEASE_DEPTH,
  SOURCE_ID,
  until,
} from "../support/l1-follower-store-reset.js";

const scratch = mkdtempSync(join(tmpdir(), "watcher-driver-generations-"));
const opened: (() => Promise<void>)[] = [];
afterEach(async () => {
  for (const close of opened.splice(0).reverse()) await close();
});
afterAll(async () => {
  rmSync(scratch, { recursive: true, force: true });
});

/** node:sqlite's SQLITE_BUSY: the transient store failure. */
const storeBusy = (): Error =>
  Object.assign(new Error("the fact store is locked"), {
    code: "ERR_SQLITE_ERROR",
    errcode: 5,
  });

/** A failure no classifier recognises: not transient. */
const storeBroken = (): Error => new Error("the fact row is malformed");

const driverOn = (
  store: FactStore,
  c: Collaborators,
  options: Readonly<{
    retryDelayMs: number;
    rewound?: number[];
  }>,
): WatcherDecisionDriver => {
  const driver = createWatcherDecisionDriver(
    {
      store,
      onFollowerChange: () => () => undefined,
      authority: AUTHORITY,
      sourceId: SOURCE_ID,
      releaseDepth: RELEASE_DEPTH,
      bridge: c.bridge as never,
      availability: c.availability as never,
      onRewind: (generation) => options.rewound?.push(generation),
      retryDelayMs: options.retryDelayMs,
    },
    { atTip: () => true, started: () => true },
  );
  opened.push(() => driver.close());
  return driver;
};

const decided = async (driver: WatcherDecisionDriver, c: Collaborators) => {
  const dispatched = c.seen.dispatched.length;
  driver.wake();
  await until(
    "a decision",
    () =>
      c.seen.dispatched.length > dispatched && driver.readiness().length === 0,
  );
  await driver.idle();
};

/**
 * A store at a protocol chain's tip: the init, a commit, then `blocks`
 * empty blocks. A first driver decided there (the marker is at generation
 * 0); the returned chain extends it.
 */
const decidedStore = async (name: string, blocks = 6) => {
  const store = openStore(join(scratch, `${name}.db`));
  opened.push(() => store.close());
  const chain = new SimChain(simUniverse(), SIM_ORIGIN);
  const forward = async (txs: readonly SimTx[] = []) =>
    expect(
      (await store.applyBlock(decodeBlock(chain.forward(txs).encoded.raw)))
        .kind,
    ).toBe("applied");
  expect((await store.start()).kind).toBe("ready");
  expect((await store.initialize(SIM_ORIGIN)).kind).toBe("initialized");
  await forward([initTx(D)]);
  await forward([commitTx(queueState(chain, D)!, D)]);
  for (let i = 0; i < blocks; i += 1) await forward();
  const c = collaborators();
  const first = driverOn(store, c, { retryDelayMs: 10 });
  await decided(first, c);
  await first.close();
  const marker = () => readHandledFollowerGeneration(store);
  expect(await marker()).toBe(0);
  /** Rolls the chain and the store back `depth` blocks; returns the target. */
  const rewind = async (depth: number): Promise<Point> => {
    chain.backward(depth);
    const target = chain.tip.point;
    expect((await store.rewind(target)).kind).toBe("rewound");
    return target;
  };
  return { store, chain, c, forward, marker, rewind };
};

describe("the decision driver's handled generation", () => {
  it("handles a pulled generation once: a push of the next generation that lands first covers it", async () => {
    const s = await decidedStore("merge-before-dedupe", 8);
    // Generation 1, unheard, to a low target (as deep as k allows); the
    // chain grows again.
    const low = await s.rewind(K);
    for (let i = 0; i < 5; i += 1) await s.forward();
    const rewound: number[] = [];
    const driver = driverOn(s.store, s.c, {
      retryDelayMs: 10,
      rewound,
    });
    // Generation 2, pushed, to a higher target: its pass pulls generation 1.
    const high = await s.rewind(2);
    expect(high.slot).toBeGreaterThan(low.slot);
    await until("the pass", () => driver.readiness().length === 0);
    await driver.idle();
    expect(rewound).toEqual([2]);
    expect(await s.marker()).toBe(2);
  });
});

describe("the decision driver's failure classes", () => {
  it("does not retry a decision pass that failed with a non-transient failure, and retries a transient one", async () => {
    const s = await decidedStore("pass-fails-by-class");
    let failure: (() => Error) | undefined = storeBroken;
    let passes = 0;
    const store = new Proxy(s.store, {
      get(target, key, receiver) {
        const value = Reflect.get(target, key, receiver) as unknown;
        if (typeof value !== "function") return value;
        if (key !== "rewindsSince")
          return (value as (...a: unknown[]) => unknown).bind(target);
        return (...args: unknown[]) => {
          passes += 1;
          if (passes > 50) throw new Error("retried without bound");
          const make = failure;
          if (make !== undefined) return Promise.reject(make());
          return (value as (...a: unknown[]) => unknown).apply(target, args);
        };
      },
    });
    const driver = driverOn(store, s.c, { retryDelayMs: 10 });
    driver.wake();
    await until("the failed pass named", () =>
      driver
        .readiness()
        .some(({ reason }) => reason === WATCHER_DECISION_PASS_FAILED),
    );
    await driver.idle();
    const afterFirst = passes;
    await new Promise((resolve) => setTimeout(resolve, 200));
    await driver.idle();
    expect(passes).toBe(afterFirst);
    expect(driver.readiness()[0]?.detail).toContain("(not transient");

    // A transient failure is retried one delay later, and recovers.
    failure = storeBusy;
    driver.wake();
    await until("the transient failure named", () =>
      driver.readiness().some(({ detail }) => detail.includes("is locked")),
    );
    const transientAt = passes;
    failure = undefined;
    await until("readiness", () => driver.readiness().length === 0);
    await driver.idle();
    expect(passes).toBeGreaterThan(transientAt);
  });

  it("runs again without naming a failure when a rewind broke the pass", async () => {
    const s = await decidedStore("rewind-breaks-pass");
    const reconcile = s.c.bridge.reconcileAndDispatch;
    const named: string[] = [];
    let interrupted = false;
    const driver = driverOn(
      s.store,
      {
        ...s.c,
        bridge: {
          ...s.c.bridge,
          reconcileAndDispatch: async (observation) => {
            if (!interrupted) {
              interrupted = true;
              await s.rewind(1);
              throw storeBroken();
            }
            named.push(...driver.readiness().map(({ reason }) => reason));
            return await reconcile(observation);
          },
        },
      },
      { retryDelayMs: 10 },
    );
    driver.wake();
    await until("the next pass", () => driver.readiness().length === 0);
    await driver.idle();
    expect(named).not.toContain(WATCHER_DECISION_PASS_FAILED);
    expect(driver.status()).toMatchObject({ rewinds: 1, lastError: null });
  });
});
