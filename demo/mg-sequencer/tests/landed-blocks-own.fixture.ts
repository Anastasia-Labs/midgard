/**
 * The own-landed-block test's fixture: a genesis
 * ledger, an own block A on it with its journal and a foreign block F on A,
 * their landed queue, and stub landed-block ports over the node database
 * that record replays and rebases (held pending: the driver's recompute
 * never runs here), serve a set queue history, and read and persist ledgers
 * in a memory ledger store retaining the genesis ledger. A node runs landed
 * processing once it installed its ledger (`installGenesis`).
 */
import {
  createLedgerStore,
  createMemoryLedgerStorage,
  type LedgerStore,
} from "@al-ft/midgard-fault-proofs/ledger-store";
import type { View } from "@al-ft/midgard-l1-follower";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { Data } from "@lucid-evolution/lucid";
import { Effect, Metric } from "effect";

import { ConfirmedLedgerDB } from "../src/database/index.js";
import type * as Ledger from "../src/database/utils/ledger.js";
import type {
  LandedStateQueue,
  LandedStateQueueElement,
} from "../src/l1-state-queue/index.js";
import { LANDED_BLOCK_REBASE_PENDING } from "../src/landed-blocks/holds.js";
import {
  type LandedBlockPorts,
  type OwnJournal,
} from "../src/landed-blocks/ports.js";
import type {
  Replayed,
  ReplayInput,
  ReplayOutcome,
} from "../src/landed-blocks/replay.js";
import { landedBlockLocalFaultCounter } from "../src/landed-blocks/replay-outcome-hold.js";
import { computeLedgerMpfRootFromLedgerEntries } from "../src/mpf/ledger-hydration.js";
import { NodeConfig } from "../src/services/config.make-config.js";
import type { Database } from "../src/services/database.js";
import { withFollowerWrite } from "../src/services/follower-write-gate.js";
import { rootDatum } from "./helpers/landed-blocks-sim.traffic.js";
import { simDigest, simOutput } from "./helpers/landed-blocks-sim.universe.js";
import { installLedger } from "./helpers/ledger-install.js";
import {
  hex32,
  NODE_PREFIX,
  nodeDatum,
  ROOT_ASSET,
  simHeader,
} from "./helpers/state-queue-sim.fixtures.js";
import { makeOutRefCbor } from "./midgard-output-helpers.js";
import { provideDatabaseLayers, resetApplicationTables } from "./utils.js";

export const hex = (value: Uint8Array) => Buffer.from(value).toString("hex");

export const entry = (
  label: string,
  lovelace: bigint,
): Ledger.MinimalEntry => ({
  outref: makeOutRefCbor(simDigest(`own:${label}`), 0),
  output: simOutput(lovelace),
});

export const G0 = entry("g0", 2_000_000n);
export const G1 = entry("g1", 2_000_001n);
export const A1 = entry("a1", 3_000_000n);
export const F1 = entry("f1", 4_000_000n);
const B1 = entry("b1", 5_000_000n);
export const GENESIS = [G0, G1];
export const AFTER_A = [G1, A1];
export const AFTER_F = [A1, F1];

export const rootOf = (entries: readonly Ledger.MinimalEntry[]) =>
  Effect.runPromise(computeLedgerMpfRootFromLedgerEntries([...entries]));

/** A memory ledger store retaining the ledger of `entries`, if given, and
 * otherwise only the empty ledger. */
export const ledgerStoreOf = async (
  entries?: readonly Ledger.MinimalEntry[],
): Promise<LedgerStore> => {
  const store = createLedgerStore(createMemoryLedgerStorage());
  if (entries !== undefined) await admitLedger(store, entries);
  return store;
};

/** Has `store` retain the ledger of `entries`. */
export const admitLedger = async (
  store: LedgerStore,
  entries: readonly Ledger.MinimalEntry[],
): Promise<void> => {
  await store.admit(
    entries.map((item) => ({ outRef: item.outref, output: item.output })),
    await rootOf(entries),
  );
};

/** What opening `root` in the harness's ledger store ends in: "opened", or
 * the refusal's name. */
export const opening = (state: Pick<Harness, "ledgers">, root: string) =>
  Effect.promise(async () =>
    (await state.ledgers).at(root).then(
      () => "opened",
      (error: unknown) => (error as Error).name,
    ),
  );

/** `landed_block_local_fault` alarms of `kind` raised so far. */
export const localFaultAlarms = (
  kind: "local_fault" | "incomplete" = "local_fault",
) =>
  Metric.value(Metric.tagged(landedBlockLocalFaultCounter, "kind", kind)).pipe(
    Effect.map(({ count }) => count),
  );

export const sortedKeys = (entries: readonly Ledger.MinimalEntry[]) =>
  entries.map((item) => `${hex(item.outref)}=${hex(item.output)}`).sort();

const VIEW: View = {
  generation: 1,
  point: { slot: 1, hash: Buffer.alloc(32) },
  height: 1,
};

export const element = (
  index: number,
  datum: Buffer,
  assetName: string,
  headerHash: string,
  endTimeMs: bigint,
): LandedStateQueueElement => ({
  outRef: `${hex32(index)}#0`,
  element: {
    utxo: {
      txHash: hex32(index),
      outputIndex: 0,
      address:
        "addr_test1wqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqq",
      assets: { lovelace: 5_000_000n },
    },
    datum: SDK.linkedListDatumToNodeView(
      Data.from(datum.toString("hex"), SDK.LinkedListDatum),
      assetName,
    ),
    assetName,
  },
  headerHash,
  endTimeMs,
  blockTimeMs: endTimeMs,
  daStatus: null,
  problems: [],
  created: null,
});

/** A queue output as the history retains it, created at `slot`. */
export const createdAt = (
  element: LandedStateQueueElement,
  slot: number,
): LandedStateQueueElement => ({ ...element, created: { slot, txIndex: 0 } });

export type Block = Readonly<{ hash: string; header: SDK.Header }>;

export const block = (
  nonce: number,
  parent: Readonly<{ hash: string; root: string; endTime: bigint }>,
  utxosRoot: string,
): Block => {
  const header: SDK.Header = {
    ...simHeader(nonce, parent.hash),
    prevUtxosRoot: parent.root,
    utxosRoot,
    startTime: parent.endTime,
    endTime: parent.endTime + 1_000n,
  };
  return { hash: SDKStateQueue.stateQueueHeaderHash(header), header };
};

/** The landed queue: the root's confirmed state, then `nodes` in order. */
export const queueOf = (
  root: SDK.ConfirmedState,
  nodes: readonly Block[],
): LandedStateQueue => ({
  view: VIEW,
  healthy: true,
  reason: null,
  detail: null,
  root: element(
    0,
    rootDatum(root, nodes[0]?.hash ?? null),
    ROOT_ASSET,
    root.headerHash,
    root.endTime,
  ),
  nodes: nodes.map((node, index) =>
    element(
      index + 1,
      nodeDatum(node.header, null, nodes[index + 1]?.hash ?? null),
      NODE_PREFIX + node.hash,
      node.hash,
      node.header.endTime,
    ),
  ),
  strays: [],
  policyOutputCount: nodes.length + 1,
});

export const confirmedAt = (target: Block | "genesis", root: string) =>
  target === "genesis"
    ? {
        headerHash: SDK.GENESIS_HEADER_HASH,
        prevHeaderHash: SDK.GENESIS_HEADER_HASH,
        utxoRoot: root,
        startTime: 0n,
        endTime: 0n,
        protocolVersion: 1n,
        eventBlocksCount: 0n,
        mmrRoot: "00".repeat(32),
      }
    : {
        headerHash: target.hash,
        prevHeaderHash: target.header.prevHeaderHash,
        utxoRoot: target.header.utxosRoot,
        startTime: target.header.startTime,
        endTime: target.header.endTime,
        protocolVersion: 1n,
        eventBlocksCount: 0n,
        mmrRoot: "00".repeat(32),
      };

export type Harness = {
  journals: Map<string, OwnJournal>;
  /** The retained queue outputs `queueHistory` serves. */
  history: LandedStateQueueElement[];
  replays: ReplayInput[];
  rebaseRequests: number;
  /** When set, every replay also inserts this entry, ending at another
   * root than its header's. */
  replayExtra: Ledger.MinimalEntry | undefined;
  /** When set, what every replay ends with instead of replaying. */
  replayEnds: Effect.Effect<ReplayOutcome, unknown> | undefined;
  /** Whether the follower is still at the run's view when it writes. */
  viewHeld: boolean;
  /** The ledger store `retainedLedger` reads and `persistLedger` writes. */
  ledgers: Promise<LedgerStore>;
};

export const harness = (): Harness => ({
  journals: new Map(),
  history: [],
  replays: [],
  rebaseRequests: 0,
  replayExtra: undefined,
  replayEnds: undefined,
  viewHeld: true,
  ledgers: ledgerStoreOf(GENESIS),
});

/** A replay ending at `after` by the delta `spent`/`produced`, naming no
 * event or transaction. */
export const replayedOutcome = (
  after: Replayed["after"],
  spent: readonly Buffer[],
  produced: readonly Ledger.MinimalEntry[],
): Replayed => ({
  kind: "replayed",
  after,
  spent,
  produced,
  depositIds: [],
  withdrawals: [],
  forcedIds: [],
  named: { events: [], forced: [] },
  txIds: [],
  scriptChecks: {
    context: {
      blockTimeMs: 0,
      blockSlot: 0n,
      expectedNetworkId: 0n,
      minFeeA: 0n,
      minFeeB: 0n,
      l1SlotConfig: { zeroTime: 0, zeroSlot: 0, slotLength: 1_000 },
    },
    checks: [],
    outputs: new Map(),
  },
});

export const ports = (state: Harness): LandedBlockPorts<never> => ({
  confirmView: () => Effect.sync(() => state.viewHeld),
  queueHistory: () => Effect.sync(() => state.history),
  write: (work) => withFollowerWrite(work),
  replay: (input) =>
    Effect.gen(function* () {
      state.replays.push(input);
      if (state.replayEnds !== undefined) return yield* state.replayEnds;
      const produced = [
        F1,
        ...(state.replayExtra === undefined ? [] : [state.replayExtra]),
      ];
      const after = yield* Effect.promise(() =>
        input.parent.apply([
          { type: "delete", outRef: G1.outref },
          ...produced.map(({ outref, output }) => ({
            type: "insert" as const,
            outRef: outref,
            output,
          })),
        ]),
      );
      return replayedOutcome(after, [G1.outref], produced);
    }),
  retainedLedger: (root) =>
    Effect.tryPromise({
      try: async () => (await state.ledgers).at(root),
      catch: (cause) => cause,
    }),
  persistLedger: (ledger) =>
    Effect.tryPromise({
      try: async () => (await state.ledgers).persist(ledger),
      catch: (cause) => cause,
    }),
  ownJournal: (headerHash) => Effect.succeed(state.journals.get(headerHash)),
  // A driver rebase this fixture records and never runs: it stays pending.
  rebase: () =>
    Effect.sync(() => {
      state.rebaseRequests += 1;
      return {
        reason: LANDED_BLOCK_REBASE_PENDING,
        detail: "the driver's rebase has not run",
      };
    }),
});

export type Fixture = Readonly<{
  genesisRoot: string;
  genesisState: SDK.ConfirmedState;
  a: Block;
  journalA: OwnJournal;
  f: Block;
}>;

export const fixture = async (): Promise<Fixture> => {
  const genesisRoot = await rootOf(GENESIS);
  const a = block(
    1,
    { hash: SDK.GENESIS_HEADER_HASH, root: genesisRoot, endTime: 0n },
    await rootOf(AFTER_A),
  );
  const f = block(
    2,
    { hash: a.hash, root: a.header.utxosRoot, endTime: a.header.endTime },
    await rootOf(AFTER_F),
  );
  return {
    genesisRoot,
    genesisState: confirmedAt("genesis", genesisRoot),
    a,
    f,
    journalA: {
      baseTailHeaderHash: SDK.GENESIS_HEADER_HASH,
      baseUtxosRoot: genesisRoot,
      expectedUtxosRoot: a.header.utxosRoot,
      spent: [G0.outref],
      produced: [A1],
      depositIds: [],
      withdrawals: [],
      forcedIds: [],
      txIds: [simDigest("own:tx-a")],
    },
  };
};

/** `a`, own block `b` on it with its journal, and a harness that holds
 * both journals. */
export const ownBlockOnA = async ({
  a,
  journalA,
}: Pick<Fixture, "a" | "journalA">) => {
  const b = block(
    3,
    { hash: a.hash, root: a.header.utxosRoot, endTime: a.header.endTime },
    await rootOf([G1, B1]),
  );
  const state = harness();
  state.journals.set(a.hash, journalA);
  state.journals.set(b.hash, {
    baseTailHeaderHash: a.hash,
    baseUtxosRoot: a.header.utxosRoot,
    expectedUtxosRoot: b.header.utxosRoot,
    spent: [A1.outref],
    produced: [B1],
    depositIds: [],
    withdrawals: [],
    forcedIds: [],
    txIds: [simDigest("own:tx-b")],
  });
  return { b, state };
};

export const inNode = <A>(
  work: Effect.Effect<A, unknown, Database | NodeConfig>,
) =>
  Effect.runPromise(
    provideDatabaseLayers(
      Effect.gen(function* () {
        yield* resetApplicationTables;
        return yield* work;
      }),
    ),
  );

/**
 * Installs the genesis ledger, the ledger at the fixture chain's genesis
 * header, into the harness's ledger store as a node without a ledger stamp
 * takes it in from a snapshot peer: both ledgers hold it, the frontier and
 * the anchor are at genesis.
 */
const installGenesis = (state: Pick<Harness, "ledgers">) =>
  Effect.gen(function* () {
    yield* installLedger({
      headerHash: SDK.GENESIS_HEADER_HASH,
      endTimeMs: 0n,
      entries: GENESIS,
      node: yield* Effect.promise(() => state.ledgers),
    });
  });

/** `inNode` on a node that installed the genesis ledger (`installGenesis`). */
export const inInstalledNode =
  (state: Pick<Harness, "ledgers">) =>
  <A>(work: Effect.Effect<A, unknown, Database | NodeConfig>) =>
    inNode(Effect.andThen(installGenesis(state), work));

export const confirmedKeys = ConfirmedLedgerDB.retrieve.pipe(
  Effect.map((entries) => sortedKeys(entries)),
);
