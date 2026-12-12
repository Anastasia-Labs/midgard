import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import {
  SIM_ORIGIN,
  SimChain,
  type SimTx,
  simUniverse,
} from "@al-ft/midgard-l1-follower/testing";
import { createFollowerReplicaChainSource } from "@al-ft/midgard-replica";
import { readWatcherObservation } from "@al-ft/midgard-replica/l1-follower";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";
import { expect, it } from "vitest";

import {
  commitTx,
  initTx,
  linkOf,
  mergeTx,
  queueState,
} from "../support/l1-follower-state-queue-traffic.js";
import {
  applyAll,
  AUTHORITY,
  D,
  K,
  openStore,
  RELEASE_DEPTH,
  SOURCE_ID,
} from "../support/l1-follower-store-reset.js";
import {
  GENESIS,
  genesisInitTx,
  replaySource,
} from "../support/replay-source-fixture.js";

// Synthetic chain framing and the real follower projection; no Plutus execution.
it("reads the confirmed root from the admitted queue point and revokes it on a rewind", async () => {
  const store = openStore(":memory:");
  await store.start();
  await store.initialize(SIM_ORIGIN);
  const chain = new SimChain(simUniverse(), SIM_ORIGIN);
  const event = chain.forward([genesisInitTx()]).event;
  let rewindPoint = chain.tip.point;
  const events = [event];
  for (let index = 0; index < 8; index += 1) {
    events.push(chain.forward([]).event);
    if (index === 5) rewindPoint = chain.tip.point;
  }
  await applyAll(store, events);
  const input = {
    authority: AUTHORITY,
    sourceId: SOURCE_ID,
    depth: RELEASE_DEPTH,
    releaseDepth: RELEASE_DEPTH,
  };
  const observed = await readWatcherObservation(store, input);
  if (observed.kind !== "ok")
    throw new Error(`observation: ${observed.reason}`);
  const source = replaySource(store);
  try {
    const confirmed = await source.confirmed(observed.observation);
    expect(confirmed.state).toEqual(GENESIS);
    expect(confirmed.current()).toBe(true);
    expect((await store.rewind(rewindPoint)).kind).toBe("rewound");
    expect(confirmed.current()).toBe(false);
    await expect(source.confirmed(observed.observation)).rejects.toThrow(
      "checkpoint observation left the canonical chain",
    );
  } finally {
    source.close();
    await store.close();
  }
});

it("reads a header's availability status from its latest queue node", async () => {
  const store = openStore(":memory:");
  await store.start();
  await store.initialize(SIM_ORIGIN);
  const chain = new SimChain(simUniverse(), SIM_ORIGIN);
  const state = () => {
    const live = queueState(chain, D);
    if (live === null) throw new Error("the model queue is not initialized");
    return live;
  };
  await applyAll(store, [chain.forward([initTx(D)]).event]);
  await applyAll(store, [chain.forward([commitTx(state(), D)]).event]);
  const header = state().tailHeaderHash as string;
  const source = replaySource(store);
  try {
    expect(await source.daBinding(header)).toEqual({
      daCommitment: expect.stringMatching(/^[0-9a-f]{64}$/),
      availabilityChallenge: null,
    });
    await expect(source.daBinding("ee".repeat(28))).rejects.toThrow(
      "authenticated admission is unavailable",
    );
    source.close();
    await expect(source.daBinding(header)).rejects.toThrow(
      "the follower replay source is closed",
    );
  } finally {
    source.close();
    await store.close();
  }
});

it("reads the historical confirmed state at depth k+1 while a newer merge is reversible", async () => {
  const store = openStore(":memory:");
  await store.start();
  await store.initialize(SIM_ORIGIN);
  const replay = replaySource(store);
  const source = createFollowerReplicaChainSource({
    store,
    replaySource: replay,
    releaseDepth: RELEASE_DEPTH,
    securityParameter: K,
    l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
  });
  const chain = new SimChain(simUniverse(), SIM_ORIGIN);
  const forward = async (...txs: SimTx[]) =>
    applyAll(store, [chain.forward(txs).event]);

  // The simulator's merge changes the root link but leaves its data alone.
  // Put the actual oldest queued header in the new confirmed-state datum.
  const merge = async () => {
    const live = queueState(chain, D)!;
    const tx = mergeTx(live, D);
    const first = (await source.readCanonicalState())!.queue[0]!;
    const state = {
      ...GENESIS,
      headerHash: first.headerHash,
      prevHeaderHash: first.header.prevHeaderHash,
      utxoRoot: first.header.utxosRoot,
      startTime: first.header.startTime,
      endTime: first.header.endTime,
      protocolVersion: first.header.protocolVersion,
    };
    const datum = Data.to(
      {
        data: { Root: { data: Data.castTo(state, SDK.ConfirmedState) } },
        link: linkOf(live.ordered[1]!),
      },
      SDK.LinkedListDatum,
    );
    await forward({
      ...tx,
      outputs: [{ ...tx.outputs[0]!, datum: Buffer.from(datum, "hex") }],
    });
    return { headerHash: first.headerHash, utxosRoot: state.utxoRoot };
  };

  try {
    await forward(genesisInitTx());
    await forward(commitTx(queueState(chain, D)!, D));
    const landed = await source.readCanonicalState();
    expect(landed?.queue[0]?.headLevel).toBe("landed");
    expect(await source.readCanonicalState()).toBe(landed);
    expect(Object.isFrozen(landed?.queue[0]?.header)).toBe(true);

    const parent = chain.tip.point;
    const append = chain.forward([commitTx(queueState(chain, D)!, D)]).event;
    await applyAll(store, [append]);
    const promoted = await source.readCanonicalState();
    expect(promoted?.queue[0]?.headLevel).toBe("safe");
    // The same block after a rewind belongs to a new generation.
    expect((await store.rewind(parent)).kind).toBe("rewound");
    await applyAll(store, [append]);
    expect(await source.readCanonicalState()).not.toBe(promoted);
    const first = await merge();
    const second = await merge();
    for (let i = 0; i < K - 2; i++) await forward();

    // At depth k the first header has long been queued but its merge is reversible.
    expect((await source.readCanonicalState())?.finalAnchor?.headerHash).toBe(
      GENESIS.headerHash,
    );
    await forward();
    const beforePrune = await source.readCanonicalState();
    await store.prune();
    const atBoundary = await source.readCanonicalState();
    expect(atBoundary).not.toBe(beforePrune);
    expect(atBoundary?.finalAnchor).toEqual(first);
    expect(atBoundary?.confirmed.headerHash).toBe(second.headerHash);
    expect(atBoundary?.confirmed.isFinal).toBe(false);

    // Undo precisely k blocks. The first merge survives and the second
    // header is queued again, so the second merge must never become final.
    chain.backward(K);
    expect((await store.rewind(chain.tip.point)).kind).toBe("rewound");
    for (let i = 0; i < K; i++) await forward();
    const afterFork = await source.readCanonicalState();
    expect(afterFork?.confirmed.headerHash).toBe(first.headerHash);
    expect(afterFork?.confirmed.isFinal).toBe(true);
    expect(afterFork?.queue[0]?.headerHash).toBe(second.headerHash);
  } finally {
    replay.close();
    await store.close();
  }
});
