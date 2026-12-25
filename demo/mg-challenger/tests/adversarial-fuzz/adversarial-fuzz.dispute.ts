import * as CoreCodec from "@al-ft/midgard-core/codec";
import { MidgardRedeemerTag } from "@al-ft/midgard-validation/midgard-redeemers";
import {
  makeOutput,
  makeRedeemersCbor,
  plutusV3ScriptWitness,
} from "@al-ft/midgard-validation/tests/validation-fixtures";
import { replayValidationVerdictEvent } from "@al-ft/midgard-validation/validation-machine";
import { CML, Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { makeExtendedRng } from "./adversarial-fuzz.config.js";
import { withExtraPredecessorEntries } from "./adversarial-fuzz.mutations-late-helpers.js";
import type {
  AdversarialBuildContext,
  AdversarialBuiltBlocks,
  AdversarialScenario,
  CanonicalLedgerEntry,
  DisputeDefenseMode,
} from "./adversarial-fuzz.types.js";
import {
  assembleAdversarialBlocks,
  computeBlockWindow,
  createFuzzWorld,
  makeSignedNativeTx,
} from "./adversarial-fuzz.world-builder.js";

/** `(program 1.1.0 (lam ctx (con unit ())))` in Flat. */
const PASSING_SCRIPT_FLAT_HEX = "0101002499";

/** `(program 1.1.0 (lam ctx (error)))` in Flat. */
const FAILING_SCRIPT_FLAT_HEX = "0101002601";

/**
 * Passing Plutus V3 countdown loop `(program 1.1.0 (lam ctx [(lam _ (con unit ())) (countdown 5148 0)]))`.
 * Runs genuine CEK compute & machine steps before exceeding tiny declared ex-units.
 */
const COUNTDOWN_PASSING_FLAT_HEX =
  "010100232498ccc8c8c0088cc0080080048c0088cc0080080048894ccd5cd19b870024800040044cc00ccdc080124004002905c2824001";

/**
 * Failing Plutus V3 `decodeUtf8` over a 16,384-byte non-UTF8 bytestring built at
 * run time (byte 20 is `0x86`), terminating in a staged builtin failure.
 */
const DECODE_UTF8_FAILURE_FLAT_HEX =
  "010100232637326466e28004004c8cdc50008009919b8a00100132337140020026466e28004004c8cdc50008009919b8a001001323371400200291014001080f161d242b323940474e555c636a71787f868d949ba2a9b0b7bec5ccd3dae1e8eff6fd040b121920272e353c434a51585f666d747b828990979ea5acb3ba0001";

/**
 * Failing Plutus V3 `writeBits` over 8 bytes and 200 indices whose final index
 * (`64`) lies past the 64-bit input, terminating in a writeBits failure.
 */
const WRITE_BITS_FAILURE_FLAT_HEX =
  "01010023263337a09101085a5a5a5a5a5a5a5a004bd608052a295e945ca7906a846ac92ebc50a1956905aa697ea444ab926b84ea094e8c58a5976a042aa91eb44caf9468856a496e9c40a9916b04aae93e8454a3966985ea890eac48ad9368052a295e945ca7906a846ac92ebc50a1956905aa697ea444ab926b84ea094e8c58a5976a042aa91eb44caf9468856a496e9c40a9916b04aae93e8454a3966985ea890eac48ad9368052a295e945ca7906a846ac92ebc50a1956905aa697ea444ab926b84ea094e8c58a5976a042aa91eb44caf9468856a496e9c40a9916b04aae93e8454a3966985ea890eac48ad9368052a295e945ca79800125101";

const scriptEnterpriseAddress = (scriptHash: Buffer): Buffer =>
  Buffer.from(
    CML.EnterpriseAddress.new(
      0,
      CML.Credential.new_script(CML.ScriptHash.from_raw_bytes(scriptHash)),
    )
      .to_address()
      .to_raw_bytes(),
  );

type PlutusV3BlockSpec = Readonly<{
  readonly seed: number;
  readonly flatHex: string;
  readonly expectAccepted: boolean;
  readonly exUnits?: readonly [bigint, bigint];
  readonly mutationSummary: string;
}>;

const buildPlutusV3Block = async (
  ctx: AdversarialBuildContext,
  spec: PlutusV3BlockSpec,
): Promise<AdversarialBuiltBlocks> => {
  const rng = makeExtendedRng(spec.seed);
  const baseWorld = createFuzzWorld(rng);
  const versioned = plutusV3ScriptWitness(
    CoreCodec.encodeCbor(Buffer.from(spec.flatHex, "hex")),
  );
  const scriptWitnessCbor = CoreCodec.encodeMidgardVersionedScript(versioned);
  const scriptHash = Buffer.from(
    CoreCodec.hashMidgardVersionedScript(versioned),
    "hex",
  );
  const lockedLovelace = rng.bigintBetween(8_000_000n, 20_000_000n);
  const lockedEntry: CanonicalLedgerEntry = {
    outRef: CoreCodec.encodeMidgardSpendInputItem({
      txId: rng.bytes(32),
      outputIndex: 0,
    }),
    output: makeOutput(lockedLovelace, scriptEnterpriseAddress(scriptHash)),
  };
  const world = withExtraPredecessorEntries(baseWorld, [lockedEntry]);
  const fee = rng.bigintBetween(0n, 150_000n);
  const redeemerData = Buffer.from(
    Data.to(rng.bigintBetween(0n, 1_000n)),
    "hex",
  );
  const tx = makeSignedNativeTx({
    spendInputs: [lockedEntry.outRef],
    outputs: [makeOutput(lockedLovelace - fee, world.primaryKey.addressBytes)],
    fee,
    scriptWitnesses: [scriptWitnessCbor],
    redeemerTxWitsPreimageCbor: makeRedeemersCbor([
      {
        tag: Number(MidgardRedeemerTag.Spend),
        index: 0n,
        data: redeemerData,
        ...(spec.exUnits === undefined ? {} : { exUnits: spec.exUnits }),
      },
    ]),
    scriptLanguages: ["PlutusV3"],
    signers: [world.primaryKey.privateKey],
  });

  const { startTime, endTime } = await computeBlockWindow(ctx, []);
  const replay = await Effect.runPromise(
    replayValidationVerdictEvent({
      l1SlotConfig: ctx.l1SlotConfig,
      canonicalTransactionCbor: tx.txCbor,
      ledgerWitnessEntries: world.predecessorLedger,
      blockTimeMs: Number(endTime),
      expectedNetworkId: world.expectedNetworkId,
      minFeeA: world.minFeeA,
      minFeeB: world.minFeeB,
      blockSlot: ctx.blockSlotFor(endTime),
      sourceKind: "normal",
    }),
  );
  if (spec.expectAccepted) {
    if (replay.verdict !== "accepted") {
      throw new Error(
        `Honest Plutus V3 tx rejected in pre-check (${replay.rejection?.code ?? "unknown"}: ${replay.rejection?.detail ?? ""})`,
      );
    }
  } else if (
    replay.verdict !== "rejected" ||
    replay.rejection?.subject?.arm !== "PlutusExecutionFailed"
  ) {
    throw new Error(
      `Expected Phase-11 PlutusExecutionFailed pre-check verdict, got verdict=${replay.verdict} arm=${replay.rejection?.subject?.arm ?? "none"} detail=${replay.rejection?.detail ?? ""}`,
    );
  }

  return assembleAdversarialBlocks({
    ctx,
    world,
    events: [{ kind: "l2", txId: tx.txId, txCbor: tx.txCbor }],
    startTimeOverride: startTime,
    endTimeOverride: endTime,
    mutationSummary: spec.mutationSummary,
  });
};

const makeDisputeScenario = (input: {
  readonly id: string;
  readonly label: string;
  readonly seed: number;
  readonly flatHex: string;
  readonly disputeDefense: DisputeDefenseMode;
  readonly exUnits?: readonly [bigint, bigint];
  readonly restartAfterTx?: number;
  readonly mutationSummary: string;
}): AdversarialScenario => ({
  id: input.id,
  label: input.label,
  seed: input.seed,
  family: "validationTraceDispute",
  direction: input.restartAfterTx === undefined ? "dispute" : "restart",
  expectedCategories: ["validationTraceDispute"],
  mode: "validation_trace_dispute",
  disputeDefense: input.disputeDefense,
  ...(input.restartAfterTx === undefined
    ? {}
    : { restartAfterTx: input.restartAfterTx }),
  build: (ctx) =>
    buildPlutusV3Block(ctx, {
      seed: input.seed,
      flatHex: input.flatHex,
      expectAccepted: false,
      ...(input.exUnits === undefined ? {} : { exUnits: input.exUnits }),
      mutationSummary: input.mutationSummary,
    }),
});

export const buildValidationTraceDisputeScenarios = (
  seed: number,
): readonly AdversarialScenario[] => {
  const rng = makeExtendedRng(seed);
  const sHonest = rng.int(0x7fff_ffff);
  const sUndefended = rng.int(0x7fff_ffff);
  const sCompute = rng.int(0x7fff_ffff);
  const sMachine = rng.int(0x7fff_ffff);
  const sBudget = rng.int(0x7fff_ffff);
  const sBuiltin = rng.int(0x7fff_ffff);
  const sRestart = rng.int(0x7fff_ffff);

  const budgetRng = makeExtendedRng(sBudget);
  const budgetExUnits = [
    budgetRng.bigintBetween(2_500n, 6_000n),
    budgetRng.bigintBetween(250_000n, 600_000n),
  ] as const;

  const useDecodeUtf8 = makeExtendedRng(sBuiltin).int(2) === 0;
  const builtinName = useDecodeUtf8 ? "decodeUtf8" : "writeBits";
  const builtinFlatHex = useDecodeUtf8
    ? DECODE_UTF8_FAILURE_FLAT_HEX
    : WRITE_BITS_FAILURE_FLAT_HEX;

  const honestPassing: AdversarialScenario = {
    id: `dispute-honest-plutus-v3-${sHonest.toString()}`,
    label:
      "Honest Plutus V3 spend (PASSING_SCRIPT): zero false positives under dispute profile",
    seed: sHonest,
    family: "honest",
    direction: "honest",
    expectedCategories: [],
    expectHealthy: true,
    mode: "watcher_e2e",
    build: (ctx) =>
      buildPlutusV3Block(ctx, {
        seed: sHonest,
        flatHex: PASSING_SCRIPT_FLAT_HEX,
        expectAccepted: true,
        mutationSummary:
          "honest Plutus V3 spend running PASSING_SCRIPT (0101002499)",
      }),
  };

  return Object.freeze([
    honestPassing,
    makeDisputeScenario({
      id: `dispute-undefended-failing-${sUndefended.toString()}`,
      label:
        "Undefended failing Plutus V3 script (FAILING_SCRIPT): open -> timeout -> close -> remove",
      seed: sUndefended,
      flatHex: FAILING_SCRIPT_FLAT_HEX,
      disputeDefense: "undefended",
      mutationSummary:
        "accepted L2 tx spending FAILING_SCRIPT (0101002601), undefended dispute conviction",
    }),
    makeDisputeScenario({
      id: `dispute-defended-cek-compute-${sCompute.toString()}`,
      label:
        "Defended Plutus V3 bisection + Plutarch CEK Compute one-step resolution",
      seed: sCompute,
      flatHex: FAILING_SCRIPT_FLAT_HEX,
      disputeDefense: "defended_cek_compute",
      mutationSummary:
        "accepted L2 tx spending FAILING_SCRIPT (0101002601), operator defends losing trace -> CEK Compute one-step award",
    }),
    makeDisputeScenario({
      id: `dispute-defended-cek-machine-${sMachine.toString()}`,
      label:
        "Defended Plutus V3 bisection + Plutarch CEK Machine one-step resolution",
      seed: sMachine,
      flatHex: FAILING_SCRIPT_FLAT_HEX,
      disputeDefense: "defended_cek_machine",
      mutationSummary:
        "accepted L2 tx spending FAILING_SCRIPT (0101002601), operator defends losing trace -> CEK Machine one-step award",
    }),
    makeDisputeScenario({
      id: `dispute-budget-exceeded-${sBudget.toString()}`,
      label:
        "Budget-exceeded Plutus V3 countdown script (declared ex-units below actual cost)",
      seed: sBudget,
      flatHex: COUNTDOWN_PASSING_FLAT_HEX,
      disputeDefense: "undefended",
      exUnits: budgetExUnits,
      mutationSummary: `passing countdown script declared underfunded exUnits=[${budgetExUnits[0].toString()}, ${budgetExUnits[1].toString()}]`,
    }),
    makeDisputeScenario({
      id: `dispute-builtin-${builtinName}-failure-${sBuiltin.toString()}`,
      label: `Failing Plutus V3 builtin (${builtinName}) convicted via validationTraceDispute`,
      seed: sBuiltin,
      flatHex: builtinFlatHex,
      disputeDefense: "undefended",
      mutationSummary: `accepted L2 tx running failing Plutus V3 ${builtinName} builtin script`,
    }),
    makeDisputeScenario({
      id: `dispute-restart-after-verify-source-${sRestart.toString()}`,
      label:
        "Mid-dispute challenger crash/restart after verify_source opens Case UTxO",
      seed: sRestart,
      flatHex: FAILING_SCRIPT_FLAT_HEX,
      disputeDefense: "undefended",
      restartAfterTx: 3,
      mutationSummary:
        "accepted L2 tx spending FAILING_SCRIPT, challenger crashes after tx 3 (verify_source) and resumes to conviction",
    }),
  ]);
};
