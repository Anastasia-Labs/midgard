/**
 * Shared differential-test harness comparing native Rust V1 validation
 * (`checkBatchStateless`, `validateBatchStateful`) against TypeScript
 * `ValidationMachineV1` (`validatePhaseASingle`, `runPhaseBValidationWithPatch`).
 */
import {
  computeHash32,
  computeMidgardNativeTxId,
  decodeMidgardNativeTxFullFromCanonicalCbor,
  encodeCbor,
} from "@al-ft/midgard-core/codec";
import {
  decodeMidgardForcedTxFullFromCanonicalCbor,
  encodeMidgardForcedTxCanonical,
} from "@al-ft/midgard-core/codec/forced";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import { Effect } from "effect";
import { expect } from "vitest";

import { encodeMidgardCekCardanoFlatProgram } from "../src/cek-program.cardano-flat.js";
import {
  checkBatchStateless,
  type LocalScriptEvaluation,
  type NativeStatelessItemResult,
  type NativeTxInput,
  type NativeUtxoEntry,
  type PhaseAConfig,
  type PhaseBConfig,
  type RejectedTx,
  runPhaseAValidation,
  runPhaseBValidationWithPatch,
  validateBatchStateful,
  validateBatchStatefulAsync,
  validatePhaseASingle,
} from "../src/index.js";
import { UPLCConst } from "../src/uplc-constant.js";
import {
  Application,
  Builtin,
  Delay,
  ErrorUPLC,
  Force,
  Lambda,
  UPLCProgram,
  UPLCVar,
} from "../src/uplc-term.js";
import {
  honestVkeyWitness,
  TEST_SIGNER_SEED,
} from "./ed25519-ledger-vectors.js";
import {
  encodeByteList,
  ledgerEntry,
  type makeNativeTx,
  makeOutput,
  makeQueued,
  plutusV3ScriptWitness,
} from "./validation-fixtures.js";

export const DIFF_L1_SLOT_CONFIG = NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod;
export const DIFF_NOW_SLOT = 100n;
export const DIFF_PHASE_A_CFG: PhaseAConfig = {
  expectedNetworkId: 0n,
  minFeeA: 0n,
  minFeeB: 0n,
};

export const compareCodeUnits = (a: string, b: string): number =>
  a < b ? -1 : a > b ? 1 : 0;

export const normRej = (r: RejectedTx) => ({
  txId: r.txId.toString("hex"),
  code: r.code,
  consensusPhase: r.consensusPhase,
  subject: r.subject ?? null,
});

export const flatProgramCbor = (program: UPLCProgram): Buffer =>
  encodeCbor(Buffer.from(encodeMidgardCekCardanoFlatProgram(program)));

/** Runs `blake2b_256(serialiseData(ctx))` so any ScriptContext byte drift changes ExUnits. */
export const ctxHashingProgram = (): Buffer =>
  flatProgramCbor(
    new UPLCProgram(
      [1, 1, 0],
      new Lambda(
        new Application(
          new Lambda(UPLCConst.unit),
          new Application(
            new Builtin(20), // blake2b_256
            new Application(new Builtin(51), new UPLCVar(0)), // serialiseData
          ),
        ),
      ),
    ),
  );

/** Asserts `serialiseData(ctx) === expectedCbor` (exact byte-for-byte ScriptContext check). */
export const ctxAssertExactCborProgram = (expectedCbor: Buffer): Buffer =>
  flatProgramCbor(
    new UPLCProgram(
      [1, 1, 0],
      new Lambda(
        new Force(
          new Application(
            new Application(
              new Application(
                new Force(new Builtin(26)), // ifThenElse
                new Application(
                  new Application(
                    new Builtin(15), // equalsByteString
                    new Application(new Builtin(51), new UPLCVar(0)),
                  ),
                  UPLCConst.byteString(expectedCbor),
                ),
              ),
              new Delay(UPLCConst.unit),
            ),
            new Delay(new ErrorUPLC()),
          ),
        ),
      ),
    ),
  );

export const ctxV3Script = () => plutusV3ScriptWitness(ctxHashingProgram());
export const ctxMidgardV1Script = () => ({
  language: "MidgardV1" as const,
  scriptBytes: ctxHashingProgram(),
});
export const failingV3Script = () =>
  plutusV3ScriptWitness(
    flatProgramCbor(new UPLCProgram([1, 1, 0], new Lambda(new ErrorUPLC()))),
  );
export const nonUnitV3Script = () =>
  plutusV3ScriptWitness(
    flatProgramCbor(
      new UPLCProgram([1, 1, 0], new Lambda(UPLCConst.bool(true))),
    ),
  );
export const unitV3Script = () =>
  plutusV3ScriptWitness(
    flatProgramCbor(new UPLCProgram([1, 1, 0], new Lambda(UPLCConst.unit))),
  );

export const makeForcedFromNormal = (
  normalFixture: ReturnType<typeof makeNativeTx>,
): { readonly txId: Buffer; readonly txCbor: Buffer } => {
  const full = decodeMidgardNativeTxFullFromCanonicalCbor(normalFixture.txCbor);
  const forcedCbor = encodeMidgardForcedTxCanonical({
    version: full.version,
    body: full.body,
    witnessSet: full.witnessSet,
  });
  const forced = decodeMidgardForcedTxFullFromCanonicalCbor(forcedCbor);
  return { txId: computeMidgardNativeTxId(forced), txCbor: forcedCbor };
};

export const makeForcedWithBadSecondOutput = (
  normalFixture: ReturnType<typeof makeNativeTx>,
  firstOutputLovelace: bigint,
): { readonly txId: Buffer; readonly txCbor: Buffer } => {
  const full = decodeMidgardNativeTxFullFromCanonicalCbor(normalFixture.txCbor);
  const badOutBody = {
    ...full.body,
    outputsPreimageCbor: encodeByteList([
      makeOutput(firstOutputLovelace),
      Buffer.from([0xa0]),
    ]),
  };
  const txId = computeMidgardNativeTxId(
    decodeMidgardForcedTxFullFromCanonicalCbor(
      encodeMidgardForcedTxCanonical({
        version: full.version,
        body: badOutBody,
        witnessSet: full.witnessSet,
      }),
    ),
  );
  const txCbor = encodeMidgardForcedTxCanonical({
    version: full.version,
    body: badOutBody,
    witnessSet: {
      ...full.witnessSet,
      addrTxWitsPreimageCbor: encodeByteList([
        honestVkeyWitness(TEST_SIGNER_SEED)(txId),
      ]),
    },
  });
  return { txId, txCbor };
};

export type DifferentialPhaseACase = {
  readonly name: string;
  readonly sourceKind?: "normal" | "forced";
  readonly expectedTxId?: Buffer;
  readonly txCbor: Buffer;
};

export const assertPhaseAParity = (
  cases: readonly DifferentialPhaseACase[],
  config: PhaseAConfig = DIFF_PHASE_A_CFG,
): {
  readonly acceptedCount: number;
  readonly rejectedCount: number;
  readonly nativeResults: readonly NativeStatelessItemResult[];
} => {
  const inputs: NativeTxInput[] = cases.map((c) => ({
    sourceKind: c.sourceKind ?? "normal",
    expectedTxId: c.expectedTxId,
    txCbor: c.txCbor,
  }));
  const nativeResults = checkBatchStateless(inputs, {
    expectedNetworkId: config.expectedNetworkId,
    minFeeA: config.minFeeA,
    minFeeB: config.minFeeB,
    includeOutrefs: true,
  });
  expect(nativeResults).toHaveLength(cases.length);

  let acceptedCount = 0;
  let rejectedCount = 0;
  for (let i = 0; i < cases.length; i += 1) {
    const c = cases[i]!;
    const nat = nativeResults[i]!;
    const queued = {
      ...makeQueued(c.expectedTxId ?? computeHash32(c.txCbor), c.txCbor),
      sourceKind: c.sourceKind ?? ("normal" as const),
    };
    const tsOutcome = validatePhaseASingle(
      c.expectedTxId !== undefined
        ? queued
        : { ...queued, txId: nat.ok ? nat.txId : queued.txId },
      config,
    );
    const tsOk = "ledgerTx" in tsOutcome;
    if (nat.ok !== tsOk) {
      const ser = (x: unknown): string =>
        JSON.stringify(x, (_k, v: unknown) =>
          typeof v === "bigint" ? v.toString() : v,
        );
      throw new Error(
        `Case "${c.name}" verdict mismatch: native=${String(nat.ok)} (${
          nat.ok ? "ok" : ser(normRej(nat.rejection))
        }) vs ts=${String(tsOk)} (${tsOk ? "ok" : ser(normRej(tsOutcome))})`,
      );
    }
    if (nat.ok && tsOk) {
      acceptedCount += 1;
      expect(nat.txId.toString("hex"), `${c.name}: txId`).toBe(
        tsOutcome.ledgerTx.txId.toString("hex"),
      );
      expect(nat.fee, `${c.name}: fee`).toBe(tsOutcome.ledgerTx.fee);
      expect(nat.validityIntervalEnd, `${c.name}: validityIntervalEnd`).toBe(
        tsOutcome.ledgerTx.validityIntervalEnd,
      );
      expect(nat.requiresLocalScriptDiscovery, `${c.name}: discovery`).toBe(
        tsOutcome.derived.requiresLocalScriptDiscovery,
      );
      expect(nat.hasHeldOutputFault, `${c.name}: heldOutputFault`).toBe(
        tsOutcome.heldOutputFault !== undefined,
      );
      expect(
        nat.spendOutRefs?.map((b) => b.toString("hex")),
        `${c.name}: spendOutRefs`,
      ).toEqual(tsOutcome.graph.spentOutRefHexes);
      expect(
        nat.referenceOutRefs?.map((b) => b.toString("hex")),
        `${c.name}: referenceOutRefs`,
      ).toEqual(tsOutcome.graph.referenceOutRefHexes);
    } else if (!nat.ok && !tsOk) {
      rejectedCount += 1;
      const actual = normRej(nat.rejection);
      const expected = normRej(tsOutcome);
      expect(
        {
          code: actual.code,
          consensusPhase: actual.consensusPhase,
          subject: actual.subject,
        },
        `${c.name}: rejection`,
      ).toStrictEqual({
        code: expected.code,
        consensusPhase: expected.consensusPhase,
        subject: expected.subject,
      });
      if (c.expectedTxId !== undefined) {
        expect(actual.txId, `${c.name}: rejected txId`).toBe(expected.txId);
      }
    }
  }
  return { acceptedCount, rejectedCount, nativeResults };
};

export const runDiffStateful = async (args: {
  readonly label: string;
  readonly txs: readonly {
    readonly txId: Buffer;
    readonly txCbor: Buffer;
    readonly sourceKind?: "normal" | "forced";
  }[];
  readonly utxos: readonly [Buffer, Buffer][];
  readonly nowSlot?: bigint;
  readonly enforceScriptBudget?: boolean;
}) => {
  const nowSlot = args.nowSlot ?? DIFF_NOW_SLOT;
  const enforceScriptBudget = args.enforceScriptBudget ?? true;
  const queued = args.txs.map((t, i) => ({
    ...makeQueued(t.txId, t.txCbor, BigInt(i)),
    sourceKind: t.sourceKind ?? ("normal" as const),
  }));
  const tsA = await Effect.runPromise(
    runPhaseAValidation(queued, DIFF_PHASE_A_CFG),
  );
  const tsEvals = new Map<string, LocalScriptEvaluation[]>();
  const tsBCfg: PhaseBConfig = {
    nowCardanoSlotNo: nowSlot,
    l1SlotConfig: DIFF_L1_SLOT_CONFIG,
    bucketConcurrency: 4,
    enforceScriptBudget,
    onScriptEvaluated: (txId, ev) => {
      const hex = txId.toString("hex");
      const list = tsEvals.get(hex) ?? [];
      list.push(ev);
      tsEvals.set(hex, list);
    },
  };
  const preState = args.utxos.map(([k, v]) => ledgerEntry(k, v));
  const tsB = await Effect.runPromise(
    runPhaseBValidationWithPatch(tsA.accepted, preState, tsBCfg),
  );
  const tsRejected = [...tsA.rejected, ...tsB.rejected];

  const natInputs: NativeTxInput[] = args.txs.map((t) => ({
    sourceKind: t.sourceKind ?? "normal",
    expectedTxId: t.txId,
    txCbor: t.txCbor,
  }));
  const natUtxos: readonly NativeUtxoEntry[] = args.utxos;
  const natParams = {
    expectedNetworkId: DIFF_PHASE_A_CFG.expectedNetworkId,
    minFeeA: DIFF_PHASE_A_CFG.minFeeA,
    minFeeB: DIFF_PHASE_A_CFG.minFeeB,
    nowCardanoSlotNo: nowSlot,
    l1SlotConfig: DIFF_L1_SLOT_CONFIG,
    enforceScriptBudget,
    includeDeltas: true,
  };
  const natSync = validateBatchStateful(natInputs, natUtxos, natParams);
  const natAsync = await validateBatchStatefulAsync(
    natInputs,
    natUtxos,
    natParams,
  );
  expect(natAsync, `${args.label}: async == sync`).toStrictEqual(natSync);

  expect(
    natSync.accepted.map((a) => a.txId.toString("hex")),
    `${args.label}: accepted`,
  ).toEqual(tsB.accepted.map((a) => a.ledgerTx.txId.toString("hex")));

  for (let i = 0; i < natSync.accepted.length; i += 1) {
    const nat = natSync.accepted[i]!;
    expect(nat.fee, `${args.label}: fee[${i}]`).toBe(
      tsB.accepted[i]!.ledgerTx.fee,
    );
    const tsRuns = (tsEvals.get(nat.txId.toString("hex")) ?? []).filter(
      (e) => e.result.kind === "accepted",
    );
    expect(nat.scriptExUnits.length, `${args.label}: scripts[${i}]`).toBe(
      tsRuns.length,
    );
    for (let j = 0; j < nat.scriptExUnits.length; j += 1) {
      const r = tsRuns[j]!.result;
      if (r.kind !== "accepted") throw new Error("expected accepted");
      expect(nat.scriptExUnits[j]!.cpu, `${args.label}: cpu[${i}][${j}]`).toBe(
        r.budget.cpu,
      );
      expect(nat.scriptExUnits[j]!.mem, `${args.label}: mem[${i}][${j}]`).toBe(
        r.budget.memory,
      );
    }
  }

  const sortRej = (l: readonly RejectedTx[]) =>
    l.map(normRej).sort((a, b) => compareCodeUnits(a.txId, b.txId));
  expect(
    sortRej(natSync.rejected.map((r) => r.rejection)),
    `${args.label}: rejected`,
  ).toStrictEqual(sortRej(tsRejected));

  expect(
    (natSync.deletedOutRefs ?? []).map((b) => b.toString("hex")).sort(),
    `${args.label}: deleted`,
  ).toEqual([...tsB.statePatch.deletedOutRefs].sort());

  const natUp = (natSync.upsertedUtxos ?? [])
    .map(
      ([k, v]) =>
        [
          Buffer.from(k).toString("hex"),
          Buffer.from(v).toString("hex"),
        ] as const,
    )
    .sort((a, b) => compareCodeUnits(a[0], b[0]));
  const tsUp = [...tsB.statePatch.upsertedOutRefs]
    .map(([k, v]) => [k, v.toString("hex")] as const)
    .sort((a, b) => compareCodeUnits(a[0], b[0]));
  expect(natUp, `${args.label}: upserted`).toEqual(tsUp);

  return { natSync, tsEvals };
};
