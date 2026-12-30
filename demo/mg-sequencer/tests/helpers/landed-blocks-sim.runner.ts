/**
 * Shared runner harness for the landed-block fork simulator suites
 * (`landed-blocks-fork-sim.test.ts`, `landed-blocks-fork-sim-long.test.ts`,
 * `landed-blocks-fork-sim-random.test.ts`).
 */
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

import {
  type ForkRunOptions,
  type ForkScenario,
  runForkScenario,
} from "@al-ft/midgard-l1-follower/testing";
import { encodeNativeMpfEventLog } from "@al-ft/midgard-mpf-native";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Effect, Metric, Runtime } from "effect";
import { expect } from "vitest";

import { fullScanCounter } from "../../src/database/confirmedLedger.js";
import { queueTerminalProjection } from "../../src/l1-queue-terminals/projection.js";
import { readLedgerOutputs } from "../../src/landed-blocks/ledger-outputs.js";
import { ledgerOutputToInsertBatchOp } from "../../src/mpf/ledger-delta.js";
import type { NodeConfig } from "../../src/services/config.js";
import type { Database } from "../../src/services/database.js";
import { provideDatabaseLayers, resetApplicationTables } from "../utils.js";
import { insertDeposits } from "./event-rows.js";
import { landedBlocksSimProjection } from "./landed-blocks-sim.js";
import { newSimMempool } from "./landed-blocks-sim.mempool.js";
import { newSimOwnBook } from "./landed-blocks-sim.own.js";
import {
  type LandedSimStats,
  type SimOwner,
} from "./landed-blocks-sim.ports.js";
import { newSimRegistry } from "./landed-blocks-sim.traffic.js";
import { type SimUniverse } from "./landed-blocks-sim.universe.js";
import { installLedger } from "./ledger-install.js";
import {
  nativeOwnerBinaryPath,
  nativeOwnerBinarySha256,
} from "./native-owner-binary.js";
import { createOwnerService, seedOwnerLedger } from "./native-owner-ledger.js";
import { SIM_QUEUE_CONFIG } from "./state-queue-sim.fixtures.js";

export const SIM_K = 6;

const binarySha256 = nativeOwnerBinarySha256();

/** A native owner at the genesis root, in a fresh directory, reading
 * ledger outputs from the node's database as the node does. */
const openOwner = async (
  runtime: Runtime.Runtime<Database | NodeConfig>,
  universe: SimUniverse,
): Promise<SimOwner & { dispose: () => Promise<void> }> => {
  const readOutputs = (outRefs: readonly string[]) =>
    Runtime.runPromise(runtime)(readLedgerOutputs(outRefs));
  const directory = await mkdtemp(join(tmpdir(), "midgard-landed-sim-"));
  const options = {
    levelPath: join(directory, "ledger"),
    binaryPath: nativeOwnerBinaryPath,
    binarySha256,
  };
  await seedOwnerLedger(options.levelPath, SDK.EMPTY_MERKLE_TREE_ROOT);
  const first = await createOwnerService(
    options.levelPath,
    options,
    readOutputs,
  );
  const handle = await first.fork(SDK.EMPTY_MERKLE_TREE_ROOT);
  const applied = await first.applyEvents(
    handle,
    encodeNativeMpfEventLog(SDK.EMPTY_MERKLE_TREE_ROOT, [
      universe.genesis.map((entry) =>
        ledgerOutputToInsertBatchOp({
          outRef: entry.outref,
          outputCbor: entry.output,
        }),
      ),
    ]),
  );
  expect(applied.candidateRoot).toBe(universe.root(0, 0));
  await first.promote(handle);
  const owner = {
    current: first,
    reopen: async () => {
      await owner.current.close();
      owner.current = await createOwnerService(
        options.levelPath,
        options,
        readOutputs,
      );
    },
    dispose: async () => {
      await owner.current.close();
      await rm(directory, { recursive: true, force: true });
    },
  };
  return owner;
};

const fullScans = Metric.value(fullScanCounter).pipe(
  Effect.map(({ count }) => count),
);

export const runLandedBlocksScenario = (
  runtime: Runtime.Runtime<Database | NodeConfig>,
  universe: SimUniverse,
  scenario: ForkScenario,
  open: ForkRunOptions["open"],
  stats: LandedSimStats,
  label: string,
  node: Readonly<{
    offlineFor: number;
    lateFor: number;
    mergeHeavy: boolean;
  }> = {
    // Corpus scenarios 0-9 start with the node down. The rule ignores the
    // engine name: both engines must run the same inputs.
    offlineFor: /:corpus:\d$/.test(label) ? 8 : 0,
    lateFor: 6,
    mergeHeavy: false,
  },
) =>
  Effect.gen(function* () {
    yield* resetApplicationTables;
    // The node installs the genesis ledger: both ledgers hold the genesis
    // outputs and the frontier is at genesis.
    yield* installLedger({
      headerHash: SDK.GENESIS_HEADER_HASH,
      endTimeMs: 0n,
      entries: universe.genesis,
    });
    yield* insertDeposits(universe.deposits.map(({ row }) => row));
    const scans = yield* fullScans;
    const outcome = yield* Effect.acquireUseRelease(
      Effect.promise(() => openOwner(runtime, universe)),
      (owner) =>
        Effect.promise(() =>
          runForkScenario(scenario, {
            open,
            k: SIM_K,
            projections: [
              landedBlocksSimProjection({
                universe,
                registry: newSimRegistry(),
                runtime,
                owner,
                mempool: newSimMempool(),
                stats,
                label,
                book: newSimOwnBook(),
                ...node,
                includes: new Map(),
                lateUntil: new Map(),
                published: { position: null },
              }),
              queueTerminalProjection(SIM_QUEUE_CONFIG),
            ],
          }),
        ),
      (owner) => Effect.promise(() => owner.dispose()),
    );
    if (!outcome.ok)
      return yield* Effect.die(
        new Error(`${label} step ${outcome.step}: ${outcome.reason}`),
      );
    expect({ label, fullScans: (yield* fullScans) - scans }).toEqual({
      label,
      fullScans: 0,
    });
    return outcome.stats.prunes;
  });

export const inLandedSimNode = <A>(
  work: (
    runtime: Runtime.Runtime<Database | NodeConfig>,
  ) => Effect.Effect<A, unknown, Database | NodeConfig>,
) =>
  Effect.runPromise(
    provideDatabaseLayers(
      Effect.gen(function* () {
        const runtime = yield* Effect.runtime<Database | NodeConfig>();
        return yield* work(runtime);
      }),
    ),
  );

export const expectLandedSimCoverage = (
  label: string,
  stats: LandedSimStats,
  prunes: number,
  fields: readonly (keyof LandedSimStats)[],
): void => {
  console.info(label, JSON.stringify(stats));
  expect(prunes).toBeGreaterThan(0);
  for (const field of fields)
    expect({ field, count: stats[field] > 0 }).toEqual({ field, count: true });
};
