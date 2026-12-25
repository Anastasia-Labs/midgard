import { makeOutput } from "@al-ft/midgard-validation/tests/validation-fixtures";

import { makeExtendedRng } from "./adversarial-fuzz.config.js";
import { buildAll49DirBMatrixScenarios } from "./adversarial-fuzz.dir-b-all.js";
import {
  assembleBaseB0B1,
  assembleChildBlock,
  type AssembledMutator,
  buildCrossFaultTx,
  buildHonestB1Data,
  CROSS_FAULTS,
  FORCED_DIR_B_CHOICES,
  type L1Timing,
  l2Ev,
  outRefOf,
  type OwnedOutRef,
  planChainEndTimes,
  staleTransitionMutator,
  verifyHonestEvents,
} from "./adversarial-fuzz.multiblock.helpers.js";
import { buildBlockLevelScenarios } from "./adversarial-fuzz.mutations-block.js";
import { buildEarlyPhaseP345Scenarios } from "./adversarial-fuzz.mutations-early-p345.js";
import { entryLovelace } from "./adversarial-fuzz.tx-helpers.js";
import type {
  AdversarialScenario,
  SinglePartyFaultCategory,
} from "./adversarial-fuzz.types.js";
import {
  type BlockAssemblyEvent,
  createFuzzWorld,
  makeSignedNativeTx,
} from "./adversarial-fuzz.world-builder.js";

const spendOwned = (target: OwnedOutRef, recipient: Buffer) =>
  makeSignedNativeTx({
    spendInputs: [target.outRef],
    outputs: [makeOutput(target.lovelace, recipient)],
    signers: [target.owner.privateKey],
  });

const buildThreeBlockCrossScenario = (
  seed: number,
  variant: "dirA" | "spentInB1" | "forcedDirB" | "transitionTrace",
): AdversarialScenario => {
  const pickRng = makeExtendedRng(seed);
  const fault = pickRng.pick(CROSS_FAULTS);
  const forcedChoice = pickRng.pick(FORCED_DIR_B_CHOICES);
  const meta: Readonly<{
    id: string;
    label: string;
    expected: SinglePartyFaultCategory;
    summary: string;
  }> =
    variant === "dirA"
      ? {
          id: `multiblock-3block-cross-state-${fault}-${seed.toString()}`,
          label: `3-block live replay: B1 honest -> B2 ${fault} spending B1 UTxO`,
          expected: fault,
          summary: `3-block live replay: B2 spends B1 UTxO with ${fault}`,
        }
      : variant === "spentInB1"
        ? {
            id: `multiblock-3block-spent-in-b1-${seed.toString()}`,
            label:
              "3-block live replay: B1 spends B0 UTxO -> B2 re-spends it (nonExistentInput)",
            expected: "nonExistentInput",
            summary:
              "3-block live replay: B2 re-spends B0 UTxO already consumed in B1",
          }
        : variant === "forcedDirB"
          ? {
              id: `multiblock-3block-forced-dir-b-${forcedChoice.category}-${seed.toString()}`,
              label: `3-block Direction B: B2 wrongfully rejects forced tx on B1 UTxO (${forcedChoice.label})`,
              expected: forcedChoice.category,
              summary: `3-block Direction B: forced tx on B1 UTxO rejected as ${forcedChoice.label}`,
            }
          : {
              id: `multiblock-3block-transition-trace-${seed.toString()}`,
              label:
                "3-block live replay: B2 stale transitionTrace post_utxos_root on B1 UTxO spend",
              expected: "transitionTrace",
              summary:
                "3-block live replay: B2 commits stale B1 utxosRoot as post_utxos_root",
            };
  return {
    id: meta.id,
    label: meta.label,
    seed,
    family: "multi_block",
    direction: "multi_block",
    expectedCategories: [meta.expected],
    mode: "watcher_e2e",
    build: async (ctx) => {
      const rng = makeExtendedRng(seed);
      const world = createFuzzWorld(rng);
      const b1Data = buildHonestB1Data(world, rng);
      let b2Events: BlockAssemblyEvent[];
      let l1Timing: L1Timing | undefined;
      let extraMutate: AssembledMutator | undefined;
      if (variant === "dirA") {
        b2Events = [
          l2Ev(buildCrossFaultTx(world, rng, b1Data.createdPrimary, fault)),
        ];
      } else if (variant === "spentInB1") {
        b2Events = [
          l2Ev(
            spendOwned(
              {
                outRef: b1Data.spentInB1.outRef,
                lovelace: entryLovelace(b1Data.spentInB1.output),
                owner: world.primaryKey,
              },
              world.secondaryKey.addressBytes,
            ),
          ),
        ];
      } else if (variant === "forcedDirB") {
        const validForced = spendOwned(
          b1Data.createdPrimary,
          world.secondaryKey.addressBytes,
        );
        const minted = await ctx.mintForcedTxOrder({
          submittedTxCbor: validForced.forcedCbor,
        });
        l1Timing = {
          blockIndex: 2,
          inclusionTimesMs: [minted.inclusionTimeMs],
        };
        b2Events = [
          {
            kind: "forced",
            txOrderId: minted.txOrderId,
            txId: validForced.txId,
            forcedCbor: validForced.forcedCbor,
            verdict: { ForcedTxInvalid: { reason: forcedChoice.reason } },
          },
        ];
      } else {
        b2Events = [
          l2Ev(
            spendOwned(b1Data.createdPrimary, world.secondaryKey.addressBytes),
          ),
        ];
        extraMutate = staleTransitionMutator;
      }
      const [t0, t1, t2] = await planChainEndTimes(ctx, 3, l1Timing);
      const { b0, b1, b1Ledger } = await assembleBaseB0B1(
        ctx,
        world,
        b1Data.events,
        t0!,
        t1!,
        `cross-${variant}-b1`,
      );
      const b2 = await assembleChildBlock(
        ctx,
        world,
        b1,
        b1Ledger,
        b2Events,
        t2!,
        extraMutate,
      );
      return {
        predecessor: b0,
        predecessorLedger: world.predecessorLedger,
        honestBlocks: [
          { block: b1, ledgerAfter: b1Ledger, replayThroughLedgerStore: true },
        ],
        candidate: b2.block,
        mutationSummary: meta.summary,
      };
    },
  };
};

const buildNonTailPeelingScenario = (
  seed: number,
  options?: Readonly<{
    readonly idPrefix?: string;
    readonly family?: "multi_block" | "restart";
    readonly direction?: "multi_block" | "restart";
    readonly restartAfterTx?: number;
  }>,
): AdversarialScenario => {
  const fault = makeExtendedRng(seed).pick([
    "valueNotPreserved",
    "minAda",
    "missingSignature",
  ] as const);
  return {
    id: `${options?.idPrefix ?? "multiblock-4block-non-tail-peeling"}-${seed.toString()}`,
    label: `4-block non-tail peeling (B0->B1 honest->B2 ${fault}->B3 descendant)`,
    seed,
    family: options?.family ?? "multi_block",
    direction: options?.direction ?? "multi_block",
    expectedCategories: [fault],
    ...(options?.restartAfterTx === undefined
      ? {}
      : { restartAfterTx: options.restartAfterTx }),
    mode: "watcher_e2e",
    build: async (ctx) => {
      const rng = makeExtendedRng(seed);
      const world = createFuzzWorld(rng);
      const b1Data = buildHonestB1Data(world, rng);
      const b1Events: BlockAssemblyEvent[] = [...b1Data.events];
      const includeDeposit = rng.int(2) === 0;
      let b1L1: L1Timing | undefined;
      if (includeDeposit) {
        const dep = await ctx.mintDeposit({
          l2Address: world.primaryKey.addressBech32,
          lovelace: rng.bigintBetween(2_000_000n, 5_000_000n),
        });
        b1L1 = { blockIndex: 1, inclusionTimesMs: [dep.inclusionTimeMs] };
        b1Events.push({
          kind: "deposit",
          depositId: dep.order.event.id,
          depositEvent: dep.order.event,
          outRef: dep.outRefCbor,
          output: dep.outputCbor,
        });
      }
      const [t0, t1, t2, t3] = await planChainEndTimes(ctx, 4, b1L1);
      const { b0, b1, b1Ledger } = await assembleBaseB0B1(
        ctx,
        world,
        b1Events,
        t0!,
        t1!,
        "peel-b1",
      );
      const b2 = await assembleChildBlock(
        ctx,
        world,
        b1,
        b1Ledger,
        [l2Ev(buildCrossFaultTx(world, rng, b1Data.createdPrimary, fault))],
        t2!,
      );
      const pk3 = world.pubkeyEntries[3]!;
      const descTx = spendOwned(
        {
          outRef: pk3.outRef,
          lovelace: entryLovelace(pk3.output),
          owner: world.primaryKey,
        },
        world.secondaryKey.addressBytes,
      );
      const b3 = await assembleChildBlock(
        ctx,
        world,
        b2.block,
        b2.ledgerAfter,
        [l2Ev(descTx)],
        t3!,
      );
      return {
        predecessor: b0,
        predecessorLedger: world.predecessorLedger,
        honestBlocks: [
          {
            block: b1,
            ledgerAfter: b1Ledger,
            replayThroughLedgerStore: !includeDeposit,
          },
        ],
        candidate: b2.block,
        descendantBlocks: [b3.block],
        mutationSummary: `non-tail peeling: B1 honest (${includeDeposit ? "L2+deposit" : "L2-replayed"}), B2 ${fault}, B3 descendant`,
      };
    },
  };
};

const buildTwoHonestChainScenario = (seed: number): AdversarialScenario => {
  const fault = makeExtendedRng(seed).pick(CROSS_FAULTS);
  return {
    id: `multiblock-4block-two-honest-${fault}-${seed.toString()}`,
    label: `4-block chain: B1 honest (L2) -> B2 honest (L2+deposit+forced) -> B3 ${fault}`,
    seed,
    family: "multi_block",
    direction: "multi_block",
    expectedCategories: [fault],
    mode: "watcher_e2e",
    build: async (ctx) => {
      const rng = makeExtendedRng(seed);
      const world = createFuzzWorld(rng);
      const b1Data = buildHonestB1Data(world, rng);
      const depLov = rng.bigintBetween(3_000_000n, 6_000_000n);
      const dep = await ctx.mintDeposit({
        l2Address: world.primaryKey.addressBech32,
        lovelace: depLov,
      });
      const b2Forced = spendOwned(
        b1Data.createdSecondary,
        world.keys[2]!.addressBytes,
      );
      const mintedForced = await ctx.mintForcedTxOrder({
        submittedTxCbor: b2Forced.forcedCbor,
      });
      const [t0, t1, t2, t3] = await planChainEndTimes(ctx, 4, {
        blockIndex: 2,
        inclusionTimesMs: [dep.inclusionTimeMs, mintedForced.inclusionTimeMs],
      });
      const { b0, b1, b1Ledger } = await assembleBaseB0B1(
        ctx,
        world,
        b1Data.events,
        t0!,
        t1!,
        "two-honest-b1",
      );
      const b2L2 = spendOwned(
        b1Data.createdPrimary,
        world.primaryKey.addressBytes,
      );
      const b2Events: BlockAssemblyEvent[] = [
        {
          kind: "forced",
          txOrderId: mintedForced.txOrderId,
          txId: b2Forced.txId,
          forcedCbor: b2Forced.forcedCbor,
          verdict: "ForcedTxValid",
        },
        l2Ev(b2L2),
        {
          kind: "deposit",
          depositId: dep.order.event.id,
          depositEvent: dep.order.event,
          outRef: dep.outRefCbor,
          output: dep.outputCbor,
        },
      ];
      await verifyHonestEvents(ctx, world, b1Ledger, b2Events, t2!, "b2");
      const b2 = await assembleChildBlock(
        ctx,
        world,
        b1,
        b1Ledger,
        b2Events,
        t2!,
      );
      const spendDep = rng.int(2) === 0;
      const b3Target: OwnedOutRef = spendDep
        ? { outRef: dep.outRefCbor, lovelace: depLov, owner: world.primaryKey }
        : {
            outRef: outRefOf(b2L2.txId, 0),
            lovelace: b1Data.createdPrimary.lovelace,
            owner: world.primaryKey,
          };
      const b3 = await assembleChildBlock(
        ctx,
        world,
        b2.block,
        b2.ledgerAfter,
        [l2Ev(buildCrossFaultTx(world, rng, b3Target, fault))],
        t3!,
      );
      return {
        predecessor: b0,
        predecessorLedger: world.predecessorLedger,
        honestBlocks: [
          { block: b1, ledgerAfter: b1Ledger, replayThroughLedgerStore: true },
          {
            block: b2.block,
            ledgerAfter: b2.ledgerAfter,
            replayThroughLedgerStore: false,
          },
        ],
        candidate: b3.block,
        mutationSummary: `4-block chain: B1+B2 honest -> B3 ${fault} on B2 ${spendDep ? "deposit" : "L2"} UTxO`,
      };
    },
  };
};

export const buildMultiBlockChainScenarios = (
  seed: number,
): readonly AdversarialScenario[] => {
  const rng = makeExtendedRng(seed);
  return Object.freeze([
    buildThreeBlockCrossScenario(rng.int(0x7fff_ffff), "dirA"),
    buildThreeBlockCrossScenario(rng.int(0x7fff_ffff), "spentInB1"),
    buildThreeBlockCrossScenario(rng.int(0x7fff_ffff), "forcedDirB"),
    buildThreeBlockCrossScenario(rng.int(0x7fff_ffff), "transitionTrace"),
    buildNonTailPeelingScenario(rng.int(0x7fff_ffff)),
    buildTwoHonestChainScenario(rng.int(0x7fff_ffff)),
  ]);
};

export const buildCrashRestartScenarios = (
  seed: number,
): readonly AdversarialScenario[] => {
  const rng = makeExtendedRng(seed);
  const blockAndDirAPool = [
    ...buildBlockLevelScenarios(rng.int(0x7fff_ffff)),
    ...buildEarlyPhaseP345Scenarios(rng.int(0x7fff_ffff)),
  ];
  const dirBPool = buildAll49DirBMatrixScenarios(rng.int(0x7fff_ffff));
  const specs: readonly Readonly<{
    family: SinglePartyFaultCategory;
    dir?: "A" | "B";
    maxK: number;
  }>[] = [
    { family: "doubleSpend", maxK: 2 },
    { family: "transitionTrace", maxK: 3 },
    { family: "valueNotPreserved", dir: "A", maxK: 3 },
    { family: "minFee", dir: "B", maxK: 3 },
    { family: "networkId", dir: "B", maxK: 3 },
  ];
  const wrapped = specs.map(({ family, dir, maxK }) => {
    const base =
      dir === "B"
        ? dirBPool.find((s) => s.expectedCategories.includes(family))
        : blockAndDirAPool.find(
            (s) =>
              s.family === family && (dir === undefined || s.direction === dir),
          );
    if (base === undefined) {
      throw new Error(`Missing restart base scenario: ${family}`);
    }
    const k = 1 + rng.int(maxK);
    return {
      ...base,
      id: `restart-${base.id}-after-${k.toString()}`,
      label: `Mid-proof restart (after tx ${k.toString()}): ${base.label}`,
      family: "restart" as const,
      direction: "restart" as const,
      expectedCategories: base.expectedCategories,
      restartAfterTx: k,
    };
  });
  return Object.freeze([
    ...wrapped,
    buildNonTailPeelingScenario(rng.int(0x7fff_ffff), {
      idPrefix: "restart-non-tail-peeling",
      family: "restart",
      direction: "restart",
      restartAfterTx: 2 + rng.int(2),
    }),
  ]);
};

export const generateRandomizedMultiBlockScenario = (
  seed: number,
  index: number,
): AdversarialScenario => {
  const rng = makeExtendedRng(seed);
  const chosen = rng.pick(buildMultiBlockChainScenarios(rng.int(0x7fff_ffff)));
  return { ...chosen, id: `fuzz-mb-${index.toString()}-${chosen.id}` };
};

export const generateRandomizedRestartScenario = (
  seed: number,
  index: number,
): AdversarialScenario => {
  const rng = makeExtendedRng(seed);
  const chosen = rng.pick(buildCrashRestartScenarios(rng.int(0x7fff_ffff)));
  return { ...chosen, id: `fuzz-restart-${index.toString()}-${chosen.id}` };
};
