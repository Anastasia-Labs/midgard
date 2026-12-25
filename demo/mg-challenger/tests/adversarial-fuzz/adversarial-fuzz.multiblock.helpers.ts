import * as CoreCodec from "@al-ft/midgard-core/codec";
import * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKDa from "@al-ft/midgard-sdk/da";
import { createCanonicalMidgardLedgerDescriptorResolver } from "@al-ft/midgard-validation/ledger-output-descriptor";
import { makeOutput } from "@al-ft/midgard-validation/tests/validation-fixtures";
import { replayValidationVerdictEvent } from "@al-ft/midgard-validation/validation-machine";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import type { ExtendedRng } from "./adversarial-fuzz.config.js";
import {
  corruptFirstAddressWitnessSignature,
  distinctHash28,
} from "./adversarial-fuzz.mutations-late-helpers.js";
import type {
  AdversarialBuildContext,
  BuiltHeaderBlock,
  CanonicalLedgerEntry,
  SinglePartyFaultCategory,
} from "./adversarial-fuzz.types.js";
import { applyTxLedgerChanges } from "./adversarial-fuzz.world-builder.helpers.js";
import {
  alignToSlotEnd,
  assembleAdversarialBlocks,
  type BlockAssemblyEvent,
  countedHexRoot,
  type FuzzKeypair,
  type FuzzWorld,
  makeSignedNativeTx,
} from "./adversarial-fuzz.world-builder.js";

const PHASE_RANK: Readonly<Record<BlockAssemblyEvent["kind"], number>> = {
  withdrawal: 0,
  forced: 1,
  l2: 2,
  deposit: 3,
};

export type OwnedOutRef = Readonly<{
  readonly outRef: Buffer;
  readonly lovelace: bigint;
  readonly owner: FuzzKeypair;
}>;

export const CROSS_FAULTS = [
  "valueNotPreserved",
  "minAda",
  "missingSignature",
  "invalidSignature",
] as const;
export type CrossFaultKind = (typeof CROSS_FAULTS)[number];

export type L1Timing = Readonly<{
  readonly blockIndex: number;
  readonly inclusionTimesMs: readonly number[];
}>;

type AssembledPair = Readonly<{ view: SDKDa.DaBlockView; header: SDK.Header }>;
export type AssembledMutator = (a: AssembledPair) => Promise<AssembledPair>;

export const FORCED_DIR_B_CHOICES: readonly Readonly<{
  readonly reason: SDK.RejectionReason;
  readonly category: SinglePartyFaultCategory;
  readonly label: string;
}>[] = [
  {
    reason: { InputNotFound: { source_kind: 0n, input_index: 0n } },
    category: "nonExistentInput",
    label: "InputNotFound(0,0)",
  },
  {
    reason: "ValueNotPreserved",
    category: "valueNotPreserved",
    label: "ValueNotPreserved",
  },
  {
    reason: { OutputBelowMinAda: { output_index: 0n } },
    category: "minAda",
    label: "OutputBelowMinAda(0)",
  },
  {
    reason: { SpendInputSignerMissing: { input_index: 0n } },
    category: "spendInputSignerMissing",
    label: "SpendInputSignerMissing(0)",
  },
];

export const entryLov = (output: Buffer): bigint =>
  CoreCodec.decodeMidgardTxOutput(output).value.lovelace;

export const outRefOf = (txId: Buffer, outputIndex: number): Buffer =>
  CoreCodec.encodeMidgardSpendInputItem({ txId, outputIndex });

export const l2Ev = (tx: {
  txId: Buffer;
  txCbor: Buffer;
}): BlockAssemblyEvent => ({ kind: "l2", txId: tx.txId, txCbor: tx.txCbor });

const sortByPhase = (events: readonly BlockAssemblyEvent[]) =>
  [...events].sort((a, b) => PHASE_RANK[a.kind] - PHASE_RANK[b.kind]);

export const computeLedgerAfter = (
  parentLedger: readonly CanonicalLedgerEntry[],
  events: readonly BlockAssemblyEvent[],
): readonly CanonicalLedgerEntry[] => {
  const resolver = createCanonicalMidgardLedgerDescriptorResolver();
  const ledger = new Map(
    parentLedger.map((e) => [e.outRef.toString("hex"), e.output]),
  );
  for (const e of sortByPhase(events)) {
    if (
      e.kind === "forced" &&
      e.verdict === "ForcedTxValid" &&
      !e.forceNoLedgerChange
    ) {
      const m = CoreCodec.deriveMidgardForcedTxFaultEvidenceMaterial(
        e.forcedCbor,
      );
      applyTxLedgerChanges(
        ledger,
        m.transactionId,
        m.canonical.body.spendInputsPreimageCbor,
        m.canonical.body.outputsPreimageCbor,
        resolver,
      );
    } else if (e.kind === "l2" && !e.skipReplay) {
      const c = CoreCodec.decodeMidgardNativeTxCanonical(e.txCbor);
      applyTxLedgerChanges(
        ledger,
        e.txId,
        c.body.spendInputsPreimageCbor,
        c.body.outputsPreimageCbor,
        resolver,
      );
    } else if (
      e.kind === "deposit" &&
      !e.omitFromLedgerUpdate &&
      (e.applyToLedger ?? true)
    ) {
      ledger.set(e.outRef.toString("hex"), e.output);
    }
  }
  return [...ledger.entries()]
    .map(([hex, output]) => ({ outRef: Buffer.from(hex, "hex"), output }))
    .sort((a, b) => Buffer.compare(a.outRef, b.outRef));
};

export const verifyHonestEvents = async (
  ctx: AdversarialBuildContext,
  world: FuzzWorld,
  ledgerBefore: readonly CanonicalLedgerEntry[],
  events: readonly BlockAssemblyEvent[],
  endTime: bigint,
  label: string,
): Promise<void> => {
  const sim = new Map(
    ledgerBefore.map((e) => [e.outRef.toString("hex"), e.output]),
  );
  for (const e of sortByPhase(events)) {
    if (
      e.kind !== "l2" &&
      (e.kind !== "forced" || e.verdict !== "ForcedTxValid")
    ) {
      continue;
    }
    const replay = await Effect.runPromise(
      replayValidationVerdictEvent({
        l1SlotConfig: ctx.l1SlotConfig,
        canonicalTransactionCbor: e.kind === "forced" ? e.forcedCbor : e.txCbor,
        ledgerWitnessEntries: [...sim.entries()].map(([h, output]) => ({
          outRef: Buffer.from(h, "hex"),
          output,
        })),
        blockTimeMs: Number(endTime),
        expectedNetworkId: world.expectedNetworkId,
        minFeeA: world.minFeeA,
        minFeeB: world.minFeeB,
        blockSlot: ctx.blockSlotFor(endTime),
        sourceKind: e.kind === "forced" ? "forced" : "normal",
      }),
    );
    if (replay.verdict !== "accepted") {
      throw new Error(
        `${label}: honest ${e.kind} tx rejected (${replay.rejection?.code ?? "unknown"})`,
      );
    }
    for (const del of replay.statePatch.deletedOutRefs) sim.delete(del);
    for (const [k, out] of replay.statePatch.upsertedOutRefs) sim.set(k, out);
  }
};

export const planChainEndTimes = async (
  ctx: AdversarialBuildContext,
  count: number,
  l1?: L1Timing,
): Promise<readonly bigint[]> => {
  const hasL1 = l1 !== undefined && l1.inclusionTimesMs.length > 0;
  const minInc = hasL1 ? BigInt(Math.min(...l1.inclusionTimesMs)) : undefined;
  const maxInc = hasL1 ? BigInt(Math.max(...l1.inclusionTimesMs)) : undefined;
  if (
    hasL1 &&
    maxInc !== undefined &&
    minInc !== undefined &&
    maxInc + 10_000n - BigInt(ctx.nowMs()) > 400_000n
  ) {
    const target = Number(maxInc - 350_000n);
    const headroom = BigInt(l1.blockIndex) * 35_000n + 30_000n;
    if (target > ctx.nowMs() && BigInt(target) < minInc - headroom) {
      await ctx.advanceToMs(target);
    }
  }
  const now = BigInt(ctx.nowMs());
  const minPre =
    ctx.genesisEndTime + 2_000n > now + 30_000n
      ? ctx.genesisEndTime + 2_000n
      : now + 30_000n;
  const times: bigint[] = [alignToSlotEnd(ctx.l1SlotConfig, minPre)];
  for (let i = 1; i < count; i += 1) {
    if (
      hasL1 &&
      i === l1.blockIndex &&
      maxInc !== undefined &&
      minInc !== undefined
    ) {
      if (times[i - 1]! >= minInc) {
        throw new Error(
          `Block ${(i - 1).toString()} endTime >= min inclusionTime`,
        );
      }
      times.push(alignToSlotEnd(ctx.l1SlotConfig, maxInc + 5_000n));
    } else {
      times.push(alignToSlotEnd(ctx.l1SlotConfig, times[i - 1]! + 30_000n));
    }
  }
  return times;
};

export const assembleChildBlock = async (
  ctx: AdversarialBuildContext,
  world: FuzzWorld,
  parent: BuiltHeaderBlock,
  parentLedger: readonly CanonicalLedgerEntry[],
  events: readonly BlockAssemblyEvent[],
  endTime: bigint,
  extraMutate?: AssembledMutator,
) => {
  const res = await assembleAdversarialBlocks({
    ctx,
    world: { ...world, predecessorLedger: parentLedger },
    events,
    startTimeOverride: parent.header.endTime,
    endTimeOverride: endTime,
    mutationSummary: "child-block",
    mutateAssembled: async ({ view, header }) => {
      const linked: SDK.Header = {
        ...header,
        prevHeaderHash: parent.headerHash,
      };
      return extraMutate === undefined
        ? { view, header: linked }
        : await extraMutate({ view, header: linked });
    },
  });
  if (res.candidate.header.prevUtxosRoot !== parent.header.utxosRoot) {
    throw new Error("Child prevUtxosRoot diverges from parent utxosRoot");
  }
  return {
    block: res.candidate,
    ledgerAfter: computeLedgerAfter(parentLedger, events),
  };
};

export type HonestB1Data = Readonly<{
  readonly events: readonly BlockAssemblyEvent[];
  readonly createdPrimary: OwnedOutRef;
  readonly createdSecondary: OwnedOutRef;
  readonly spentInB1: CanonicalLedgerEntry;
}>;

export const buildHonestB1Data = (
  world: FuzzWorld,
  rng: ExtendedRng,
): HonestB1Data => {
  const [pk0, pk1] = [world.pubkeyEntries[0]!, world.pubkeyEntries[1]!];
  const fee0 = rng.bigintBetween(0n, 150_000n);
  const fee1 = rng.bigintBetween(0n, 150_000n);
  const splitSec = 2_000_000n;
  const primaryLov = entryLov(pk0.output) - fee0 - splitSec;
  const tx0 = makeSignedNativeTx({
    spendInputs: [pk0.outRef],
    outputs: [
      makeOutput(primaryLov, world.primaryKey.addressBytes),
      makeOutput(splitSec, world.secondaryKey.addressBytes),
    ],
    fee: fee0,
    signers: [world.primaryKey.privateKey],
  });
  const tx1 = makeSignedNativeTx({
    spendInputs: [pk1.outRef],
    outputs: [
      makeOutput(entryLov(pk1.output) - fee1, world.primaryKey.addressBytes),
    ],
    fee: fee1,
    signers: [world.primaryKey.privateKey],
  });
  const tx2 =
    rng.int(2) === 0
      ? makeSignedNativeTx({
          spendInputs: [world.nativeScriptEntry.outRef],
          outputs: [
            makeOutput(
              entryLov(world.nativeScriptEntry.output),
              world.primaryKey.addressBytes,
            ),
          ],
          scriptWitnesses: [world.nativeScriptWitness],
          signers: [world.primaryKey.privateKey],
        })
      : undefined;
  return {
    events:
      tx2 === undefined
        ? [l2Ev(tx0), l2Ev(tx1)]
        : [l2Ev(tx0), l2Ev(tx1), l2Ev(tx2)],
    createdPrimary: {
      outRef: outRefOf(tx0.txId, 0),
      lovelace: primaryLov,
      owner: world.primaryKey,
    },
    createdSecondary: {
      outRef: outRefOf(tx0.txId, 1),
      lovelace: splitSec,
      owner: world.secondaryKey,
    },
    spentInB1: pk0,
  };
};

export const assembleBaseB0B1 = async (
  ctx: AdversarialBuildContext,
  world: FuzzWorld,
  b1Events: readonly BlockAssemblyEvent[],
  t0: bigint,
  t1: bigint,
  label: string,
) => {
  await verifyHonestEvents(
    ctx,
    world,
    world.predecessorLedger,
    b1Events,
    t1,
    label,
  );
  const first = await assembleAdversarialBlocks({
    ctx,
    world,
    events: b1Events,
    startTimeOverride: t0,
    endTimeOverride: t1,
    mutationSummary: label,
  });
  return {
    b0: first.predecessor,
    b1: first.candidate,
    b1Ledger: computeLedgerAfter(world.predecessorLedger, b1Events),
  };
};

export const buildCrossFaultTx = (
  world: FuzzWorld,
  rng: ExtendedRng,
  target: OwnedOutRef,
  fault: CrossFaultKind,
) => {
  const fee = 25_000n;
  const base = {
    spendInputs: [target.outRef],
    fee,
    signers: [target.owner.privateKey],
  };
  switch (fault) {
    case "valueNotPreserved":
      return makeSignedNativeTx({
        ...base,
        outputs: [
          makeOutput(
            target.lovelace - fee + rng.bigintBetween(1n, 250_000n),
            world.secondaryKey.addressBytes,
          ),
        ],
      });
    case "minAda": {
      const dust = rng.bigintBetween(50_000n, 200_000n);
      return makeSignedNativeTx({
        ...base,
        outputs: [
          makeOutput(dust, world.secondaryKey.addressBytes),
          makeOutput(target.lovelace - fee - dust, target.owner.addressBytes),
        ],
      });
    }
    case "missingSignature":
      return makeSignedNativeTx({
        ...base,
        outputs: [
          makeOutput(target.lovelace - fee, world.secondaryKey.addressBytes),
        ],
        requiredSignerItems: [distinctHash28(rng, target.owner.keyHash)],
      });
    case "invalidSignature":
      return corruptFirstAddressWitnessSignature(
        makeSignedNativeTx({
          ...base,
          outputs: [
            makeOutput(target.lovelace - fee, world.secondaryKey.addressBytes),
          ],
        }).txCbor,
      );
  }
};

export const staleTransitionMutator: AssembledMutator = async ({
  view,
  header,
}) => {
  const [stepKeyHex, stepValHex] = view.transition_trace[0]!;
  const updated: readonly [string, string][] = [
    [
      stepKeyHex,
      Data.to(
        {
          ...Data.from(stepValHex, SDK.TransitionStep),
          post_utxos_root: header.prevUtxosRoot,
        },
        SDK.TransitionStep,
      ),
    ],
  ];
  return {
    view: { ...view, transition_trace: updated },
    header: {
      ...header,
      utxosRoot: header.prevUtxosRoot,
      transitionTraceRoot: await countedHexRoot(
        SDK.ROOT_DOMAINS.transitionTrace,
        updated,
      ),
    },
  };
};
