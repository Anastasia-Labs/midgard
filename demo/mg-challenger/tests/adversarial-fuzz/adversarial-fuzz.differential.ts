import { SELECTED_DEPLOYMENT_PROFILE } from "@al-ft/midgard-core/deployment-profile";
import { makeOutput } from "@al-ft/midgard-validation/tests/validation-fixtures";
import { CML } from "@lucid-evolution/lucid";

import {
  type ExtendedRng,
  makeExtendedRng,
} from "./adversarial-fuzz.config.js";
import {
  type DifferentialBlockState,
  type DifferentialMutator,
  makePlutusTxOn,
  makePubkeyTxOn,
  safeFeeFor,
  takeEntry,
} from "./adversarial-fuzz.differential.mutators.js";
import {
  applyBenignFeeShift,
  BLOCK_AND_FORCED_MUTATORS,
  ensureForcedTx,
  mintDueDeposit,
  mintDueWithdrawal,
} from "./adversarial-fuzz.differential.mutators-block.js";
import { CBOR_MUTATORS } from "./adversarial-fuzz.differential.mutators-cbor.js";
import { SEMANTIC_MUTATORS } from "./adversarial-fuzz.differential.mutators-semantic.js";
import {
  entryValue,
  makeBalancedOutput,
  makeSyntheticOutRef,
  withExtraPredecessorEntries,
} from "./adversarial-fuzz.mutations-early-tx.js";
import { verifyBlockWithIndependentOracle } from "./adversarial-fuzz.oracle.js";
import type {
  AdversarialBuildContext,
  AdversarialBuiltBlocks,
  AdversarialScenario,
  CanonicalLedgerEntry,
} from "./adversarial-fuzz.types.js";
import {
  assembleAdversarialBlocks,
  type BlockAssemblyEvent,
  computeBlockWindow,
  createFuzzWorld,
  makeMultiAssetOutputCbor,
  makeSignedNativeTx,
} from "./adversarial-fuzz.world-builder.js";

const ALL_MUTATORS: readonly DifferentialMutator[] = Object.freeze([
  ...CBOR_MUTATORS,
  ...SEMANTIC_MUTATORS,
  ...BLOCK_AND_FORCED_MUTATORS,
]);

const scriptAddr = (hash: Buffer): Buffer =>
  Buffer.from(
    CML.EnterpriseAddress.new(
      0,
      CML.Credential.new_script(CML.ScriptHash.from_raw_bytes(hash)),
    )
      .to_address()
      .to_raw_bytes(),
  );

const initDifferentialState = async (
  ctx: AdversarialBuildContext,
  rng: ExtendedRng,
): Promise<DifferentialBlockState> => {
  const base = createFuzzWorld(rng, {
    minFeeA: rng.bigintBetween(0n, 20n),
    minFeeB: rng.bigintBetween(150_000n, 300_000n),
    expectedNetworkId: 0n,
  });
  const ada = (): bigint => rng.bigintBetween(8_000_000n, 25_000_000n);
  const extraPk: CanonicalLedgerEntry[] = Array.from(
    { length: 10 },
    (_, i) => ({
      outRef: makeSyntheticOutRef(rng, i),
      output: makeOutput(ada(), base.primaryKey.addressBytes),
    }),
  );
  const extraPv: CanonicalLedgerEntry[] = Array.from({ length: 5 }, (_, i) => ({
    outRef: makeSyntheticOutRef(rng, i),
    output: makeOutput(ada(), scriptAddr(base.plutusV3Hash)),
  }));
  const extraNs: CanonicalLedgerEntry = {
    outRef: makeSyntheticOutRef(rng, 0),
    output: makeOutput(ada(), scriptAddr(base.nativeScriptHash)),
  };
  const world = withExtraPredecessorEntries(base, [
    ...extraPk,
    ...extraPv,
    extraNs,
  ]);
  const state: DifferentialBlockState = {
    world,
    freePubkey: [...base.pubkeyEntries, ...extraPk],
    freeMultiAsset: [base.multiAssetEntry],
    freeNative: [base.nativeScriptEntry, extraNs],
    freePlutus: [base.plutusV3Entry, ...extraPv],
    l2Txs: [],
    forcedTxs: [],
    withdrawals: [],
    deposits: [],
    dueDeposits: [],
    dueWithdrawals: [],
    dueForcedTxOrders: [],
    inclusionTimesMs: [],
    postAssembleHooks: [],
    deferredSlotBuilds: [],
  };
  const l2Count = 1 + rng.int(4);
  const pk0 = takeEntry(state.freePubkey, "base-pk0");
  state.l2Txs.push({
    ...makePubkeyTxOn(world, pk0),
    entry: pk0,
    kind: "pubkey",
    mutated: false,
  });
  if (l2Count >= 2) {
    const ma = takeEntry(state.freeMultiAsset, "base-ma");
    const fee = safeFeeFor(world);
    const val = entryValue(ma);
    const tx = makeSignedNativeTx({
      spendInputs: [ma.outRef],
      outputs: [
        makeMultiAssetOutputCbor({
          addressBytes: world.keys[2]!.addressBytes,
          lovelace: val.lovelace - fee,
          assets: val.assets,
        }),
      ],
      fee,
      signers: [world.primaryKey.privateKey],
    });
    state.l2Txs.push({
      txId: tx.txId,
      txCbor: tx.txCbor,
      entry: ma,
      kind: "multiAsset",
      mutated: false,
    });
  }
  if (l2Count >= 3) {
    if (rng.int(2) === 0) {
      const pv = takeEntry(state.freePlutus, "base-pv3");
      state.l2Txs.push({
        ...makePlutusTxOn(world, pv),
        entry: pv,
        kind: "plutusV3",
        mutated: false,
      });
    } else {
      const ns = takeEntry(state.freeNative, "base-ns");
      const fee = safeFeeFor(world);
      const tx = makeSignedNativeTx({
        spendInputs: [ns.outRef],
        outputs: [makeBalancedOutput(ns, world.primaryKey.addressBytes, fee)],
        fee,
        signers: [world.primaryKey.privateKey],
        scriptWitnesses: [world.nativeScriptWitness],
      });
      state.l2Txs.push({
        txId: tx.txId,
        txCbor: tx.txCbor,
        entry: ns,
        kind: "native",
        mutated: false,
      });
    }
  }
  if (l2Count >= 4) {
    const pv = takeEntry(state.freePlutus, "base-pv3-2");
    state.l2Txs.push({
      ...makePlutusTxOn(world, pv),
      entry: pv,
      kind: "plutusV3",
      mutated: false,
    });
  }
  if (rng.int(2) === 0) await ensureForcedTx(state, ctx);
  if (rng.int(2) === 0) {
    await mintDueDeposit(state, ctx, rng.bigintBetween(2_000_000n, 6_000_000n));
  }
  if (rng.int(2) === 0) {
    await mintDueWithdrawal(state, ctx, takeEntry(state.freePubkey, "base-w"));
  }
  return state;
};

const assembleState = async (
  ctx: AdversarialBuildContext,
  state: DifferentialBlockState,
  mutationSummary: string,
  runHooks: boolean,
): Promise<AdversarialBuiltBlocks> => {
  const { startTime, endTime } = await computeBlockWindow(
    ctx,
    state.inclusionTimesMs,
  );
  if (runHooks) {
    const slot = ctx.blockSlotFor(endTime);
    for (const build of state.deferredSlotBuilds) build(slot);
  }
  const events: BlockAssemblyEvent[] = [
    ...state.withdrawals.map(
      (w): BlockAssemblyEvent => ({ kind: "withdrawal", ...w }),
    ),
    ...state.forcedTxs.map(
      (f): BlockAssemblyEvent => ({ kind: "forced", ...f }),
    ),
    ...state.l2Txs.map(
      (t): BlockAssemblyEvent => ({
        kind: "l2",
        txId: t.txId,
        txCbor: t.txCbor,
        ...(t.skipReplay === undefined ? {} : { skipReplay: t.skipReplay }),
        ...(t.feeOverride === undefined ? {} : { feeOverride: t.feeOverride }),
      }),
    ),
    ...state.deposits.map(
      (d): BlockAssemblyEvent => ({ kind: "deposit", ...d }),
    ),
  ];
  return await assembleAdversarialBlocks({
    ctx,
    world: state.world,
    events,
    startTimeOverride: startTime,
    endTimeOverride: endTime,
    mutationSummary,
    ...(runHooks && state.postAssembleHooks.length > 0
      ? {
          mutateAssembled: async (initial) => {
            let cur = initial;
            for (const hook of state.postAssembleHooks) cur = await hook(cur);
            return cur;
          },
        }
      : {}),
  });
};

const oracleCheck = (
  ctx: AdversarialBuildContext,
  state: DifferentialBlockState,
  built: AdversarialBuiltBlocks,
) =>
  verifyBlockWithIndependentOracle({
    predecessorHeader: built.predecessor.header,
    predecessorHeaderHash: built.predecessor.headerHash,
    predecessorLedger: built.predecessorLedger,
    candidate: built.candidate,
    l1SlotConfig: ctx.l1SlotConfig,
    network: SELECTED_DEPLOYMENT_PROFILE.network,
    expectedNetworkId: state.world.expectedNetworkId,
    minFeeA: state.world.minFeeA,
    minFeeB: state.world.minFeeB,
    dueDeposits: state.dueDeposits,
    dueWithdrawals: state.dueWithdrawals,
    dueForcedTxOrders: state.dueForcedTxOrders,
  });

export const generateOneDifferentialScenario = (
  seed: number,
  index: number,
): AdversarialScenario => {
  const planRng = makeExtendedRng(seed);
  const mutationCount = 1 + planRng.int(4);
  const isBenign = mutationCount === 1 && planRng.int(10) === 0;
  return {
    id: `differential-${index.toString()}-${seed.toString()}-${isBenign ? "benign" : `m${mutationCount.toString()}`}`,
    label: isBenign
      ? "Differential fuzzer: validity-preserving benign mutation"
      : `Differential fuzzer: ${mutationCount.toString()} unconstrained random mutations`,
    seed,
    family: "differential",
    direction: "differential",
    expectedCategories: [],
    expectHealthy: isBenign,
    mode: "watcher_e2e",
    build: async (ctx) => {
      const rng = makeExtendedRng(seed).fork(0x51a7);
      const state = await initDifferentialState(ctx, rng);
      const baseVerdict = await oracleCheck(
        ctx,
        state,
        await assembleState(ctx, state, "differential-base", false),
      );
      if (!baseVerdict.valid) {
        throw new Error(
          `Differential base block failed oracle (seed=${seed.toString()}): ${baseVerdict.reason}`,
        );
      }
      const applied: string[] = [];
      if (isBenign) {
        applied.push(applyBenignFeeShift(state, rng));
      } else {
        for (const mutator of rng
          .shuffle(ALL_MUTATORS)
          .slice(0, mutationCount)) {
          applied.push(
            `${mutator.name}(${await mutator.apply(state, ctx, rng)})`,
          );
        }
      }
      const mutatedBuilt = await assembleState(
        ctx,
        state,
        applied.join(" + "),
        true,
      );
      const oracleVerdict = await oracleCheck(ctx, state, mutatedBuilt);
      if (isBenign && !oracleVerdict.valid) {
        throw new Error(
          `Benign mutation failed oracle (seed=${seed.toString()}): ${oracleVerdict.reason}`,
        );
      }
      if (
        !isBenign &&
        (oracleVerdict.valid ||
          oracleVerdict.unansweredByDesign === true ||
          oracleVerdict.expectedPhase === "cek")
      ) {
        throw new Error(
          `Differential mutation invalid oracle outcome (${oracleVerdict.reason}, seed=${seed.toString()})`,
        );
      }
      return {
        ...mutatedBuilt,
        oracleVerdict,
        mutationSummary: `${applied.join(" + ")} [oracle=${oracleVerdict.valid ? "valid" : oracleVerdict.reason}]`,
      };
    },
  };
};

export const buildDifferentialScenarios = (
  seed: number,
  count: number,
): readonly AdversarialScenario[] => {
  const rng = makeExtendedRng(seed);
  return Object.freeze(
    Array.from({ length: count }, (_, index) =>
      generateOneDifferentialScenario(rng.int(0x7fff_ffff), index),
    ),
  );
};
