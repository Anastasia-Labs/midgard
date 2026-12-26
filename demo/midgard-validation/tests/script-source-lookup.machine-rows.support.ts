/**
 * The trace harness of `script-source-lookup.machine-rows.test.ts`: one
 * transaction runs through Phase B and through the trace builder, and the
 * machine steps it produces are checked as one-step vectors.
 */

import { encodeCbor } from "@al-ft/midgard-core/codec";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import { CML, Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  buildDeterministicValidationMachineTrace,
  buildValidationMachineLedgerInsertOp,
  type DeterministicValidationMachineTrace,
  RejectCodes,
  runPhaseBValidationWithPatch,
} from "../src/index.js";
import {
  buildValidationOneStepArgument,
  validationMachineStateData,
} from "../src/validation-machine-data.js";
import {
  makeNativeTx,
  makePhaseBCandidate,
  nativeScriptWitness,
  outRefFromTxId,
} from "./validation-fixtures.js";
import { ledgerRootOver, mutationStepsOver } from "./validation-ledger-trie.js";

// A fixed key: the shared fixtures' key is fresh on every run, and these rows
// are exported as checked-in vectors.
export const KEY = CML.PrivateKey.from_normal_bytes(Buffer.alloc(32, 0x5a));

/** The block an event's trace is built in. */
const context = {
  eventKeyCbor: encodeCbor([2n, Buffer.alloc(32, 0x41)]),
  sourceKind: "normal" as const,
  blockTimeMs: 1_750_000_000_000,
  expectedNetworkId: 0n,
  minFeeA: 0n,
  minFeeB: 0n,
  blockSlot: 100n,
};

/** One transaction, its spent inputs and the ledger it is validated against. */
export type TraceCase = {
  readonly spent: readonly Buffer[];
  readonly state: readonly (readonly [Buffer, Buffer])[];
  readonly options: {
    readonly outputs: readonly [Buffer];
    readonly mintPreimageCbor?: Buffer;
    readonly referenceInputs?: readonly Buffer[];
    readonly scriptWitnesses?: readonly ReturnType<
      typeof nativeScriptWitness
    >[];
  };
  readonly rejectionCode: (typeof RejectCodes)[keyof typeof RejectCodes] | null;
};

const txOptions = (traceCase: TraceCase) => ({
  privateKey: KEY,
  ...traceCase.options,
  outputs: [...traceCase.options.outputs],
  referenceInputs: [...(traceCase.options.referenceInputs ?? [])],
  ...(traceCase.options.scriptWitnesses === undefined
    ? {}
    : { scriptWitnesses: [...traceCase.options.scriptWitnesses] }),
});

export const phaseB = async (traceCase: TraceCase) => {
  const result = await Effect.runPromise(
    runPhaseBValidationWithPatch(
      [
        makePhaseBCandidate({
          spent: [...traceCase.spent],
          ...txOptions(traceCase),
        }),
      ],
      new Map(
        traceCase.state.map(([key, output]) => [key.toString("hex"), output]),
      ),
      {
        nowCardanoSlotNo: 100n,
        bucketConcurrency: 1,
        l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
      },
    ),
  );
  return result.rejected.length === 0
    ? { accepted: result.accepted.length, rejected: null }
    : { accepted: result.accepted.length, rejected: result.rejected[0]! };
};

export const machineTrace = async (traceCase: TraceCase) => {
  const transaction = makeNativeTx({
    spendInputs: [...traceCase.spent],
    ...txOptions(traceCase),
  });
  const entries = traceCase.state.map(([outRef, output]) => ({
    outRef,
    output,
  }));
  const accepted = traceCase.rejectionCode === null;
  const expectedLedgerOps = accepted
    ? [
        ...traceCase.spent.map((key) => ({ type: "delete" as const, key })),
        buildValidationMachineLedgerInsertOp({
          key: outRefFromTxId(transaction.txId),
          outputCbor: traceCase.options.outputs[0],
        }),
      ]
    : [];
  const ledgerMutationSteps = accepted
    ? await mutationStepsOver({
        initialEntries: entries,
        operations: expectedLedgerOps,
      })
    : [];
  // A rejected trace leaves the ledger unchanged; its stage-3 replays still
  // open each resolved input against this root.
  const unchangedRoot = (await ledgerRootOver(entries)).toString("hex");
  return await Effect.runPromise(
    buildDeterministicValidationMachineTrace({
      l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
      ...context,
      transactionId: transaction.txId,
      canonicalTransactionCbor: transaction.txCbor,
      priorUtxosRoot: accepted
        ? ledgerMutationSteps[0]!.preRoot.toString("hex")
        : unchangedRoot,
      postUtxosRoot: accepted
        ? ledgerMutationSteps.at(-1)!.postRoot.toString("hex")
        : unchangedRoot,
      ledgerWitnessEntries: entries,
      expectedLedgerOps,
      ledgerMutationSteps,
      expectedVerdict: accepted ? "accepted" : "rejected",
      expectedRejectionCode: traceCase.rejectionCode,
    }),
  );
};

/** A step of the trace, as the input of the on-chain one-step verifier. */
export type OneStepVector = {
  readonly stage: number;
  readonly pre: string;
  readonly transition: string;
  readonly auxiliary: string;
};

export const oneStepVector = (
  trace: DeterministicValidationMachineTrace,
  stateIndex: number,
  stage: number,
): OneStepVector => {
  const argument = buildValidationOneStepArgument({ trace, stateIndex });
  return {
    stage,
    pre: Data.to(
      validationMachineStateData(trace.states[stateIndex]!) as never,
    ),
    transition: argument.transitionCbor.toString("hex"),
    auxiliary: argument.auxiliaryCbor.toString("hex"),
  };
};

/**
 * A native-scripts scan control's stage, NativeScripts continuation and
 * purpose kind (control items 5, 17 and 18). The control chunks long byte
 * strings, so it is read as Plutus data.
 */
const nativeScanControl = (cbor: Buffer) => {
  const items = Data.from(
    cbor.toString("hex"),
  ) as unknown as readonly unknown[];
  const [, continuation] = items[17] as readonly [unknown, string];
  return {
    stage: Number(items[5] as bigint),
    continuation,
    purposeKind: items[18] as bigint,
  };
};

/**
 * Every execution scan step of the trace: a native-scripts scan step that
 * carries the NativeScripts continuation it returns to.
 */
export const executionScanVectors = (
  trace: DeterministicValidationMachineTrace,
) =>
  trace.witnesses.flatMap((witness, stateIndex) => {
    if (witness.phase !== "phaseANativeScripts") return [];
    const control = nativeScanControl(witness.cbor);
    if (control.continuation.length === 0) return [];
    return [
      {
        ...oneStepVector(trace, stateIndex, control.stage),
        purposeKind: control.purposeKind,
      },
    ];
  });
