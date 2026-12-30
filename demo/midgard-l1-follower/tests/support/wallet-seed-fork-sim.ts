import fc from "fast-check";
import { describe, expect, it } from "vitest";

import { seedWallets, type WalletSeeder } from "../../src/index.js";
import {
  forkCorpus,
  type ForkRunOptions,
  forkScenarioArbitrary,
  type ForkWalletSeed,
  runForkScenario,
  type ScenarioTraffic,
  simUniverse,
  type SimUtxo,
} from "../../src/testing/index.js";
import { FIXTURE_PROJECTION, SIM_K } from "./fork-sim.js";

/** An own wallet: an enterprise key address, tracked by address only. */
export const WALLET = Buffer.concat([Buffer.of(0x60), Buffer.alloc(28, 0x77)]);
/** A wallet the role adds after the origin (untracked until then). */
export const ADDED = Buffer.concat([Buffer.of(0x60), Buffer.alloc(28, 0x66)]);

const preOrigin = (n: number, address: Buffer): SimUtxo => {
  const txHash = Buffer.alloc(32, 0xdd);
  txHash.writeUInt16BE(n, 30);
  return {
    outRef: { txHash, index: n % 3 },
    output: {
      address,
      lovelace: BigInt(n + 1) * 1_000_000n,
      ...(n === 2
        ? {
            assets: new Map([["5f".repeat(28), new Map([["01", 5n]])]]),
            datum: Buffer.from([0xd8, 0x79, 0x9f, 0x02, 0xff]),
          }
        : {}),
    },
  };
};

/** Pre-origin UTxOs: six at the wallet, two at an address nothing tracks. */
const PRE_ORIGIN: readonly SimUtxo[] = [
  ...Array.from({ length: 6 }, (_, n) => preOrigin(n, WALLET)),
  preOrigin(6, simUniverse().untrackedAddress),
  preOrigin(7, simUniverse().untrackedAddress),
];

const pay = (address: Buffer, lovelace: number) => ({
  address,
  lovelace: BigInt(lovelace) * 1_000_000n,
});

/**
 * Payments into the wallets, so they also hold post-origin outputs: to the
 * added wallet alone (a tx the follower does not store while the wallet is
 * untracked), to the own wallet, or to both (a stored tx whose output to the
 * added wallet gets no row while that wallet is untracked).
 */
const walletTraffic: ScenarioTraffic = ({ chain, rng }) => {
  if (!rng.chance(0.5)) return [];
  const shape = rng.range(0, 2);
  const outputs =
    shape === 0
      ? [pay(ADDED, rng.range(1, 9))]
      : shape === 1
        ? [pay(WALLET, rng.range(1, 9))]
        : [pay(WALLET, rng.range(1, 9)), pay(ADDED, rng.range(1, 9))];
  return [{ inputs: [chain.outsideInput()], nonce: chain.nonce(), outputs }];
};

export const WALLET_SEED_PROJECTIONS = [
  FIXTURE_PROJECTION,
  { name: "wallet-traffic", traffic: walletTraffic },
];

export const WALLET_SEED: ForkWalletSeed = {
  wallets: [WALLET],
  preOrigin: PRE_ORIGIN,
  startAfter: 3,
  added: { wallets: [ADDED], atEvent: 6 },
};

/** The plan's literal reading: seed once, never again after a rewind. */
export const seedOnce: ForkWalletSeed["seeder"] = ({
  store,
  ledger,
  wallets,
}) => {
  let done = false;
  const seeder: WalletSeeder = {
    owed: () => (done ? [] : wallets),
    ready: () => done,
    status: () =>
      done
        ? { kind: "ready" }
        : { kind: "pending", reason: "not_initialized", detail: "", wallets },
    addWallets: () => undefined,
    step: async () => {
      if (done) return { kind: "ready" };
      const result = await seedWallets(store, ledger, wallets);
      if (result.kind === "pending") return { ...result, wallets };
      done = true;
      return { kind: "ready" };
    },
    close: () => undefined,
  };
  return seeder;
};

export const WALLET_SEED_CORPUS = forkCorpus(SIM_K);

export type WalletSeedTotals = Record<
  | "seedRows"
  | "rewindsBelowSeed"
  | "seedUnspends"
  | "seedRowsRewound"
  | "postOriginSeeds"
  | "storedTxSeeds"
  | "orphanedSeeds",
  number
>;

export const zeroWalletSeedTotals = (): WalletSeedTotals => ({
  seedRows: 0,
  rewindsBelowSeed: 0,
  seedUnspends: 0,
  seedRowsRewound: 0,
  postOriginSeeds: 0,
  storedTxSeeds: 0,
  orphanedSeeds: 0,
});

export const addWalletSeedTotals = (
  totals: WalletSeedTotals,
  stats: WalletSeedTotals,
): void => {
  for (const key of Object.keys(totals) as (keyof WalletSeedTotals)[])
    totals[key] += stats[key];
};

export const registerWalletSeedForkSimSuite = (adapter: {
  readonly name: string;
  readonly open: ForkRunOptions["open"];
  readonly runs: number;
}): void => {
  describe(`LSQ wallet seed under the fork simulator (${adapter.name})`, () => {
    it("rewinds the seed rows above each target, keeps the rest, and re-seeds", async () => {
      const totals = zeroWalletSeedTotals();
      for (const { name, scenario } of WALLET_SEED_CORPUS) {
        const outcome = await runForkScenario(scenario, {
          open: adapter.open,
          k: SIM_K,
          projections: WALLET_SEED_PROJECTIONS,
          walletSeed: WALLET_SEED,
        });
        expect(outcome, name).toMatchObject({ ok: true });
        addWalletSeedTotals(totals, outcome.stats);
      }
      // The corpus must exercise what it claims: seeds, rewinds below a seed
      // point that delete seed rows, seed rows made live again, post-origin
      // seeds of an added wallet (some from stored txs), and post-origin
      // seeds whose creating tx a fork orphaned.
      expect(totals.seedRows).toBeGreaterThan(WALLET_SEED_CORPUS.length);
      expect(totals.rewindsBelowSeed).toBeGreaterThan(0);
      expect(totals.seedRowsRewound).toBeGreaterThan(0);
      expect(totals.seedUnspends).toBeGreaterThan(0);
      expect(totals.postOriginSeeds).toBeGreaterThan(0);
      expect(totals.storedTxSeeds).toBeGreaterThan(0);
      expect(totals.orphanedSeeds).toBeGreaterThan(0);
      console.info(`corpus: ${JSON.stringify(totals)}`);
    });

    it(`holds for ${adapter.runs} random scenarios (fast-check)`, async () => {
      const totals = zeroWalletSeedTotals();
      await fc.assert(
        fc.asyncProperty(forkScenarioArbitrary(SIM_K), async (scenario) => {
          const outcome = await runForkScenario(scenario, {
            open: adapter.open,
            k: SIM_K,
            projections: WALLET_SEED_PROJECTIONS,
            walletSeed: WALLET_SEED,
          });
          if (!outcome.ok)
            throw new Error(`step ${outcome.step}: ${outcome.reason}`);
          addWalletSeedTotals(totals, outcome.stats);
        }),
        { numRuns: adapter.runs, seed: 0x0f4_5eed },
      );
      expect(totals.seedRowsRewound).toBeGreaterThan(0);
    });
  });
};
