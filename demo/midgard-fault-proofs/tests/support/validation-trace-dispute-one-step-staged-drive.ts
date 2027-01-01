/** The validation-trace dispute runner at a staged builtin step (arm 31,
 * semantics groups 7–12) or builtin failure past group 7's roots (arm 36) on
 * the emulator (`validation-trace-dispute-one-step-resolution-drive.ts`):
 * stages operands/results at our staging address before PrepareSelected, plays
 * the binder, arm chain (loop arm per hop), and settle to the award, and
 * spends the staging outputs back once no thread needs them. */
import { hashMidgardValidationMachineState } from "@al-ft/midgard-core";
import { outRefLabel } from "@al-ft/midgard-core/out-ref";
import {
  midgardCekStagingAddress,
  type MidgardCekStagingRun,
  midgardCekStagingRunChunks,
  planMidgardCekStaging,
} from "@al-ft/midgard-sdk/fraud-proof";
import type { MidgardCekCoreStepWitness } from "@al-ft/midgard-validation/cek-machine";
import { midgardCekSemanticGroup } from "@al-ft/midgard-validation/cek-semantic-group";
import {
  CML,
  coreToTxOutput,
  type Emulator,
  type UTxO,
} from "@lucid-evolution/lucid";

import type { ValidationTraceClaimMaterial } from "../../src/validation-trace-dispute/claim-material.js";
import {
  type ValidationTraceArmHolder,
  type ValidationTraceOneStepHolder,
  validationTraceOneStepHolder,
} from "../../src/validation-trace-dispute/one-step-holders.js";
import {
  planValidationTraceOneStep,
  type ValidationTraceCoreStepPlan,
} from "../../src/validation-trace-dispute/one-step-plan.js";
import type { FraudProofWorkflowRunResult } from "../../src/workflow/orchestrator.fraud-proof-workflow-run-result.js";
import { outRefsOf } from "./validation-trace-dispute-observe-copies.js";
import {
  playThreads,
  threadPlace,
} from "./validation-trace-dispute-one-step-play.js";
import { resolutionDrive } from "./validation-trace-dispute-one-step-resolution-drive.js";
import {
  STAGED_SHA2_SCRIPT,
  stagedScript,
  type StagedWitness,
} from "./validation-trace-dispute-staged-scripts.js";
import type { SentTransaction } from "./workflow-process.js";

/** The arm chain of a staged bytes step. */
export const STAGED_BYTES_ARMS = [
  "semanticRoots",
  "semanticResult",
  "semanticBudget",
  "stagedBytes",
] as const;

/** The arm chain of a staged integer step. */
export const STAGED_INTEGER_ARMS = [
  "semanticRoots",
  "semanticResult",
  "semanticBudget",
  "stagedInteger",
] as const;

/** A step of a staged semantics group: a staged builtin step, or a
 * serialiseData or writeBits step its loop proves; or a builtin failure
 * past group 7's roots: a staged failure, or a writeBits failure the
 * writeBits loop proves. */
export type CoreStagedWitness = Extract<
  MidgardCekCoreStepWitness,
  {
    readonly kind:
      | "executeBuiltinStaged"
      | "executeBuiltinSerialise"
      | "executeBuiltinWriteBits"
      | "executeBuiltinStagedFailure"
      | "executeBuiltinWriteBitsFailure";
  }
>;

const isCoreStaged = (
  witness: MidgardCekCoreStepWitness | undefined,
): witness is CoreStagedWitness =>
  witness?.kind === "executeBuiltinStaged" ||
  witness?.kind === "executeBuiltinSerialise" ||
  witness?.kind === "executeBuiltinWriteBits" ||
  witness?.kind === "executeBuiltinStagedFailure" ||
  witness?.kind === "executeBuiltinWriteBitsFailure";

const isFailure = (witness: CoreStagedWitness) =>
  witness.kind === "executeBuiltinStagedFailure" ||
  witness.kind === "executeBuiltinWriteBitsFailure";

/** The witness of the step from `index` of our trace, if it is one of
 * those. */
const coreStagedWitnessAt = async (
  material: ValidationTraceClaimMaterial,
  index: number,
): Promise<CoreStagedWitness | undefined> => {
  const auxiliary = (await material.steps(index)).witnesses[index]?.auxiliary;
  const witness =
    auxiliary?.kind === "cekCoreStep" ? auxiliary.step.witness : undefined;
  return isCoreStaged(witness) ? witness : undefined;
};

/** The semantics group of a staged semantics group's step; none for a
 * builtin failure. */
const groupOf = (witness: CoreStagedWitness): number | null =>
  isFailure(witness)
    ? null
    : midgardCekSemanticGroup(
        witness.kind === "executeBuiltinSerialise"
          ? 51n
          : witness.kind === "executeBuiltinWriteBits"
            ? 80n
            : witness.tag,
      );

/** The last step of our trace that `matches`, scanned in growing tail batches. */
const lastStepWhere =
  (what: string, matches: (witness: CoreStagedWitness) => boolean) =>
  async (material: ValidationTraceClaimMaterial): Promise<number> => {
    for (
      let end = Number(material.stepCount) - 1, size = 32;
      end >= 0;
      size = Math.min(size * 2, 256)
    ) {
      const start = Math.max(0, end - size + 1);
      const indices = Array.from(
        { length: end - start + 1 },
        (_, i) => end - i,
      );
      const windows = await material.stepsAt(indices);
      for (let i = 0; i < indices.length; i += 1) {
        const aux = windows[i]!.witnesses[indices[i]!]?.auxiliary;
        const w = aux?.kind === "cekCoreStep" ? aux.step.witness : undefined;
        if (isCoreStaged(w) && matches(w)) return indices[i]!;
      }
      end = start - 1;
    }
    throw new Error(`our trace has no ${what}`);
  };

/** The last step of our trace in semantics group `group`. */
export const lastStepOfGroup = (group: number) =>
  lastStepWhere(
    `step of semantics group ${group.toString()}`,
    (witness) => groupOf(witness) === group,
  );

/** The last step of our trace that is a builtin failure past group 7's
 * roots. */
export const lastFailureStep = lastStepWhere(
  "builtin failure past group 7's roots",
  isFailure,
);

/** The bytes the driver stages for a step: a staged step's or a staged
 * failure's operands, a serialiseData step's result, and none for a
 * writeBits step or failure. */
export const stagedBytesOf = (
  witness: CoreStagedWitness,
): readonly Uint8Array[] =>
  witness.kind === "executeBuiltinStaged" ||
  witness.kind === "executeBuiltinStagedFailure"
    ? witness.stagedOperands
    : witness.kind === "executeBuiltinSerialise"
      ? [witness.serialised]
      : [];

/** The fit label of each arm of `arms`: a loop arm's by its hop. */
export const armLabels = (arms: readonly ValidationTraceArmHolder[]) =>
  arms.map((holder, index) =>
    arms.indexOf(holder) === arms.lastIndexOf(holder)
      ? `VerifyArm ${holder}`
      : `VerifyArm ${holder} hop ${(index - arms.indexOf(holder) + 1).toString()}`,
  );

/** The staged witness of the step from `index` of our trace, if it is one. */
const stagedWitnessAt = async (
  material: ValidationTraceClaimMaterial,
  index: number,
): Promise<StagedWitness | undefined> => {
  const auxiliary = (await material.steps(index)).witnesses[index]?.auxiliary;
  return auxiliary?.kind === "cekCoreStep" &&
    auxiliary.step.witness.kind === "executeBuiltinStaged"
    ? auxiliary.step.witness
    : undefined;
};

/** The last step of our trace that is a staged builtin step. */
export const lastStagedStep = lastStepWhere(
  "staged builtin step",
  (witness) => witness.kind === "executeBuiltinStaged",
);

/** Whether `actionId` names a staging of ours. */
export const isStagingAction = (actionId: string) =>
  actionId.startsWith("validation-trace-stage:");

/** The action ids of the staging actions among `sent`, each once, in the
 * order they were first sent. */
export const stagingSends = (
  sent: readonly SentTransaction[],
): readonly string[] => [
  ...new Set(
    sent.flatMap(({ actionId }) =>
      isStagingAction(actionId) ? [actionId] : [],
    ),
  ),
];

/** The transactions of `signedCbors` the ledger of `emulator` holds, in
 * the order they landed. */
const landed = async (
  signedCbors: ReadonlyMap<string, string>,
  emulator: Emulator,
) => {
  const found: { hash: string; body: CML.TransactionBody; block: number }[] =
    [];
  for (const [hash, cbor] of signedCbors) {
    const status = await emulator.getTransactionStatus(hash);
    if (status.status === "confirmed")
      found.push({
        hash,
        body: CML.Transaction.from_cbor_hex(cbor).body(),
        block: status.confirmation.blockHeight ?? 0,
      });
  }
  return found.sort((x, y) => x.block - y.block);
};

/** The landed transaction of `signedCbors` that spent `outRef`, by the
 * ledger of `emulator`; undefined while none has. */
export const landedSpenderOf = async (
  signedCbors: ReadonlyMap<string, string>,
  emulator: Emulator,
  outRef: string,
): Promise<string | undefined> =>
  (await landed(signedCbors, emulator)).find(({ body }) =>
    outRefsOf(body.inputs()).includes(outRef),
  )?.hash;

/**
 * The drive of the successor's thread through the staged step of the
 * failing script `hex` after our trace's state `from` (by default the last
 * staged builtin step), run under `exUnits` when given, whose arm chain is
 * `arms`, a loop arm once per hop, set up with the thread standing at the PrepareSelected move's
 * holder; a move is final at release depth `releaseDepth` blocks under the
 * tip when given, else at the tip; with `withRemoval`, a case the challenger
 * won removes the block and completes.
 */
export const stagedDrive = ({
  hex = STAGED_SHA2_SCRIPT,
  exUnits,
  from = lastStagedStep,
  arms = STAGED_BYTES_ARMS,
  releaseDepth,
  withRemoval = false,
  operatorResolves = true,
}: {
  readonly hex?: string;
  readonly exUnits?: readonly [bigint, bigint];
  readonly from?: (material: ValidationTraceClaimMaterial) => Promise<number>;
  readonly arms?: readonly ValidationTraceArmHolder[];
  readonly releaseDepth?: number;
  readonly withRemoval?: boolean;
  /** Whether the operator's thread disputes the same step and resolves it too
   * (needed when both threads share staging; off for unstaged loops). */
  readonly operatorResolves?: boolean;
} = {}) => {
  const drive = resolutionDrive({
    withRemoval,
    from,
    operatorResolves,
    at: "prepare",
    path: ["prepare", "core", ...arms, "settle"],
    labels: [
      "PrepareSelected core",
      "VerifyCoreStep",
      ...armLabels(arms),
      "Settle core",
    ],
    installs: {
      builtins: true,
      failingScript: stagedScript(hex),
      ...(exUnits === undefined ? {} : { failingExUnits: exUnits }),
      ...(releaseDepth === undefined ? {} : { releaseDepth }),
      ...(operatorResolves ? { operatorFrom: from } : {}),
    },
    planAt: async (dispute): Promise<ValidationTraceCoreStepPlan> => {
      const { material } = dispute;
      const stateIndex = await from(material);
      const planning = await planValidationTraceOneStep({
        material,
        stateIndex,
        challengerHighHash: hashMidgardValidationMachineState(
          (await material.steps(stateIndex)).states[stateIndex + 1]!,
        ).toString("hex"),
        builtins: true,
      });
      if (planning.kind !== "plan" || planning.plan.kind !== "core")
        throw new Error("the thread's step is not a CEK core step");
      return planning.plan;
    },
  });

  const placeOfB = async () => {
    const { scene, deployment, b } = drive.dispute();
    return await threadPlace(scene, deployment, b.unit);
  };

  const witness = async (): Promise<StagedWitness> => {
    const { material } = drive.dispute();
    return (await stagedWitnessAt(material, await from(material)))!;
  };

  const stepWitness = async (): Promise<CoreStagedWitness> => {
    const { material } = drive.dispute();
    return (await coreStagedWitnessAt(material, await from(material)))!;
  };

  const stagingAddress = () => {
    const { proverLucid, proverSigner } = drive.dispute().scene.h;
    return midgardCekStagingAddress(
      proverLucid.config().network!,
      proverSigner.paymentKeyHash,
    );
  };

  return {
    ...drive,
    placeOfB,

    /** Where both threads stand. */
    places: async () => {
      const { scene, deployment, a, b } = drive.dispute();
      return await Promise.all(
        [a.unit, b.unit].map(
          async (unit) => (await threadPlace(scene, deployment, unit))?.holder,
        ),
      );
    },

    /** The moves the runner landed whose thread output pays to `holder`. */
    movesTo: (holder: ValidationTraceOneStepHolder) => {
      const { scene, deployment, prepared } = drive.dispute();
      const address = validationTraceOneStepHolder(deployment, holder).address;
      return prepared.filter(({ stage, hash, cbor }) => {
        if (stage !== "resolve" || !scene.l1.signedCbors.has(hash))
          return false;
        const outputs = CML.Transaction.from_cbor_hex(cbor).body().outputs();
        return Array.from(
          { length: outputs.len() },
          (_, index) => coreToTxOutput(outputs.get(index)).address,
        ).includes(address);
      });
    },

    /** The witness of the staged step. */
    witness,

    /** The witness of the step, of whichever staged semantics group. */
    stepWitness,

    /** The runs our staging of the step stages, in order. */
    runs: async (): Promise<readonly MidgardCekStagingRun[]> =>
      planMidgardCekStaging(stagedBytesOf(await stepWitness())),

    /** Our staging address. */
    stagingAddress,

    /** Plays the runner one block at a time until `until` holds over the
     * run; the history of its runs. */
    play: async (
      until: (result: FraudProofWorkflowRunResult) => Promise<boolean>,
      limit = 40,
    ): Promise<readonly string[]> => {
      const { scene, runner, a, b } = drive.dispute();
      const { history } = await playThreads({
        scene,
        runner,
        sides: [a, b],
        until,
        limit,
      });
      return history;
    },

    /** The action ids of the staging actions the dispute's processes sent,
     * each once. */
    stagingSends: () => stagingSends(drive.sent()),

    /** The staging outputs the confirmed stagings of the dispute's processes
     * left, in the order they were sent: each with the action that staged
     * it and its transaction's signed bytes. */
    stagings: async () => {
      const { scene } = drive.dispute();
      const address = stagingAddress();
      const found: {
        actionId: string;
        txHash: string;
        signed: string;
        outRef: string;
        datumCbor: string;
      }[] = [];
      const seen = new Set<string>();
      for (const sent of drive.sent()) {
        if (!isStagingAction(sent.actionId) || seen.has(sent.txHash)) continue;
        seen.add(sent.txHash);
        const status = await scene.h.emulator.getTransactionStatus(sent.txHash);
        if (status.status !== "confirmed") continue;
        const outputs = CML.Transaction.from_cbor_hex(
          sent.signedTransactionCborHex,
        )
          .body()
          .outputs();
        for (let index = 0; index < outputs.len(); index += 1) {
          const { address: at, datum } = coreToTxOutput(outputs.get(index));
          if (at === address && typeof datum === "string")
            found.push({
              actionId: sent.actionId,
              txHash: sent.txHash,
              signed: sent.signedTransactionCborHex,
              outRef: `${sent.txHash}#${index.toString()}`,
              datumCbor: datum,
            });
        }
      }
      return found;
    },

    /** The staging outputs the landed transactions left at our staging
     * address, in the order they landed: what the ledger shows staged. The
     * address is our proof-materials address, so only staging datums count. */
    stagedOnL1: async (): Promise<
      readonly Readonly<{ outRef: string; datumCbor: string | undefined }>[]
    > => {
      const { scene } = drive.dispute();
      const address = stagingAddress();
      return (await landed(scene.l1.signedCbors, scene.h.emulator)).flatMap(
        ({ hash, body }) => {
          const outputs = body.outputs();
          return Array.from({ length: outputs.len() }, (_, index) => ({
            output: outputs.get(index),
            index,
          }))
            .filter(({ output }) => {
              const { address: at, datum } = coreToTxOutput(output);
              return (
                at === address &&
                typeof datum === "string" &&
                midgardCekStagingRunChunks(datum) !== null
              );
            })
            .map(({ output, index }) => ({
              outRef: `${hash}#${index.toString()}`,
              datumCbor: output.datum()?.as_datum()?.to_cbor_hex(),
            }));
        },
      );
    },

    /** The landed transaction that spent `outRef`, if any. */
    spenderOf: async (outRef: string): Promise<string | undefined> => {
      const { scene } = drive.dispute();
      return await landedSpenderOf(
        scene.l1.signedCbors,
        scene.h.emulator,
        outRef,
      );
    },

    /** The block the transaction `hash` landed in. */
    blockOf: async (hash: string): Promise<number> => {
      const status = await drive
        .dispute()
        .scene.h.emulator.getTransactionStatus(hash);
      if (
        status.status !== "confirmed" ||
        status.confirmation.blockHeight === undefined
      )
        throw new Error(`transaction ${hash} has not landed`);
      return status.confirmation.blockHeight;
    },

    /** The out-refs the landed transaction `hash` reads, in ledger order. */
    readsOf: (hash: string): readonly string[] =>
      outRefsOf(
        CML.Transaction.from_cbor_hex(
          drive.dispute().scene.l1.signedCbors.get(hash)!,
        )
          .body()
          .reference_inputs(),
      ),

    /** The live output at `outRef`, if any. */
    live: async (outRef: string): Promise<UTxO | undefined> => {
      const [txHash, index] = outRef.split("#");
      const [utxo] = await drive
        .dispute()
        .scene.h.proverLucid.utxosByOutRef([
          { txHash: txHash!, outputIndex: Number(index) },
        ]);
      return utxo !== undefined && outRefLabel(utxo) === outRef
        ? utxo
        : undefined;
    },
  };
};
