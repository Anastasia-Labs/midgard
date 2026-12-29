import { MIDGARD_VALIDATION_MACHINE_VERSION } from "@al-ft/midgard-core/consensus-profile";
import { EXPECTED_NETWORK_ID } from "@al-ft/midgard-core/deployment-profile";
import { blockSlotFromTime } from "@al-ft/midgard-core/l1-slot-config";
import { parseOutRefLabel } from "@al-ft/midgard-core/out-ref";
import {
  buildMidgardValidationTraceTree,
  hashMidgardValidationMachineState,
  MIDGARD_VALIDATION_NO_REJECTION_CODE_HASH,
  type MidgardValidationMachineState,
  type MidgardValidationTraceProof,
} from "@al-ft/midgard-core/validation-trace";
import { isPlainFundingOutput } from "@al-ft/midgard-fault-proofs/funding/plain-funding-output";
import { ledgerEntryLeaf } from "@al-ft/midgard-fault-proofs/ledger-at";
import {
  createLedgerStore,
  createMemoryLedgerStorage,
  EMPTY_LEDGER_ROOT,
} from "@al-ft/midgard-fault-proofs/ledger-store";
import {
  buildValidationTraceDefend,
  buildValidationTraceOperatorReveal,
  completeValidationTraceDefend,
  completeValidationTraceMove,
  validationTraceDefendersProof,
  validationTraceMoveWindow,
} from "@al-ft/midgard-fault-proofs/validation-trace-dispute/defender";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { RejectCodes } from "@al-ft/midgard-validation/types";
import {
  openValidationTraceV1,
  replayValidationVerdictEvent,
  requiresRealValidationDescriptorV1,
  type ValidationMachineWorkWitness,
} from "@al-ft/midgard-validation/validation-machine";
import { Data, toUnit } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { buildEmulatorBlockReplayMaterial } from "./adversarial-fuzz.emulator-host.observations.js";
import {
  type PublishedEmulatorDeployment,
  requireReference,
  signSubmitAndAwait,
} from "./adversarial-fuzz.l1-events.js";
import type {
  AdversarialBuiltBlocks,
  DisputeDefenseMode,
} from "./adversarial-fuzz.types.js";

const PENDING_STATE: MidgardValidationMachineState = {
  machineVersion: MIDGARD_VALIDATION_MACHINE_VERSION,
  eventKeyHash: Buffer.alloc(32, 0x11),
  transactionId: Buffer.alloc(32, 0x12),
  transactionCommitment: Buffer.alloc(32, 0x13),
  validationContextHash: Buffer.alloc(32, 0x14),
  sourceKind: "normal",
  priorLedgerRoot: Buffer.alloc(32, 0x15),
  phase: "cek",
  programCounter: 0,
  workRoot: Buffer.alloc(32, 0x16),
  executionCpu: 0n,
  executionMemory: 0n,
  verdict: "pending",
  rejectionCodeHash: MIDGARD_VALIDATION_NO_REJECTION_CODE_HASH,
};

export type DefendedMode = Exclude<DisputeDefenseMode, "undefended">;

type ScriptedTrace = Readonly<{
  root: string;
  lastState: MidgardValidationMachineState;
  lastStateProof: MidgardValidationTraceProof;
  proofAt: (i: number) => MidgardValidationTraceProof;
}>;

export type ActiveDefender = Readonly<{
  trace: ScriptedTrace;
  threadUnit: string;
}>;

const matchesCekTarget = (
  w: ValidationMachineWorkWitness,
  mode: DefendedMode,
): boolean => {
  if (w.auxiliary?.kind !== "cekCoreStep") return false;
  const { pre, witness: core } = w.auxiliary.step;
  if (mode === "defended_cek_compute") return pre.mode === "compute";
  return (
    pre.mode === "lookup" ||
    (pre.mode === "return" && core.kind !== "returnCaseConstant") ||
    pre.mode === "caseSelect" ||
    pre.mode === "caseApply"
  );
};

const corruptTraceAfter = (
  stateHashes: Buffer,
  stepCount: number,
  agreedUpTo: number,
): ScriptedTrace => {
  if (agreedUpTo < 0 || agreedUpTo >= stepCount) {
    throw new Error(`Invalid defender agreedUpTo=${agreedUpTo.toString()}`);
  }
  const pendingHash = hashMidgardValidationMachineState(PENDING_STATE);
  const hashes = Array.from({ length: stepCount + 1 }, (_, i) =>
    i <= agreedUpTo ? stateHashes.subarray(i * 32, i * 32 + 32) : pendingHash,
  );
  const tree = buildMidgardValidationTraceTree(hashes, "accepted");
  return Object.freeze({
    root: tree.descriptor.traceRoot.toString("hex"),
    lastState: PENDING_STATE,
    lastStateProof: tree.proofs[stepCount]!,
    proofAt: (i) => {
      const p = tree.proofs[i];
      if (!p) throw new Error(`Missing defender proof at ${i.toString()}`);
      return p;
    },
  });
};

const buildScriptedDefenderTrace = async (
  deployment: PublishedEmulatorDeployment,
  built: AdversarialBuiltBlocks,
  caseDatum: SDKDa.Case,
  mode: DefendedMode,
): Promise<ScriptedTrace> => {
  const { header, headerHash, view } = built.candidate;
  const base = built.honestBlocks?.length
    ? built.honestBlocks.at(-1)!.ledgerAfter
    : built.predecessorLedger;
  const ledgerMap = new Map(
    base.map((e) => [e.outRef.toString("hex"), e.output]),
  );
  const depositMap = new Map(view.deposits);
  const txMap = new Map(view.transaction_preimages);
  const forcedMap = new Map(view.forced_transaction_preimages);
  const withdrawalMap = new Map(view.withdrawals);
  const store = createLedgerStore(createMemoryLedgerStorage());
  const emptyLedger = (await store.at(EMPTY_LEDGER_ROOT))!;
  const material =
    view.deposits.length > 0
      ? await buildEmulatorBlockReplayMaterial(deployment, {
          headerHash,
          header,
          view,
        })
      : undefined;
  const steps = view.transition_trace
    .map(([, v]) => Data.from(v, SDK.TransitionStep))
    .sort((a, b) => Number(a.step_index - b.step_index));
  const commonReplay = {
    blockTimeMs: Number(header.endTime),
    expectedNetworkId: EXPECTED_NETWORK_ID,
    ...(await SDK.readProtocolParams(
      deployment.operatorLucid,
      deployment.contracts.protocolParams.policyId,
    )),
    blockSlot: blockSlotFromTime(
      deployment.manifest.l1SlotConfig,
      header.endTime,
    ),
    l1SlotConfig: deployment.manifest.l1SlotConfig,
  };
  const replay = async (cbor: Buffer, sourceKind: "normal" | "forced") => {
    const r = await Effect.runPromise(
      replayValidationVerdictEvent({
        ...commonReplay,
        canonicalTransactionCbor: cbor,
        ledgerWitnessEntries: [...ledgerMap].map(([k, output]) => ({
          outRef: Buffer.from(k, "hex"),
          output,
        })),
        sourceKind,
      }),
    );
    if (r.verdict === "accepted") {
      for (const del of r.statePatch.deletedOutRefs) ledgerMap.delete(del);
      for (const [k, out] of r.statePatch.upsertedOutRefs)
        ledgerMap.set(k, out);
    }
    return r;
  };
  for (const step of steps) {
    if ("DepositEventKey" in step.event_key) {
      const id = Data.to(
        step.event_key.DepositEventKey.deposit_id,
        SDK.OutputReference,
      );
      const info = depositMap.get(id);
      if (info && material) {
        for (const ch of await Effect.runPromise(
          material.replayUserEvent({
            step,
            source: [id, info],
            ledger: emptyLedger,
          }),
        )) {
          if (ch.output === null) ledgerMap.delete(ch.key);
          else ledgerMap.set(ch.key, ch.output);
        }
      }
      continue;
    }
    if ("WithdrawalEventKey" in step.event_key) {
      const id = Data.to(
        step.event_key.WithdrawalEventKey.withdrawal_id,
        SDK.OutputReference,
      );
      const hex = withdrawalMap.get(id);
      if (
        hex &&
        Data.from(hex, SDK.WithdrawalInfo).validity === "WithdrawalIsValid"
      ) {
        ledgerMap.delete(
          SDK.withdrawalOrderOfEventInfo(hex).ledgerOutRef.toString("hex"),
        );
      }
      continue;
    }
    if ("ForcedTransactionEventKey" in step.event_key) {
      const id = Data.to(
        step.event_key.ForcedTransactionEventKey.tx_order_id,
        SDK.OutputReference,
      );
      const hex = forcedMap.get(id);
      if (hex) await replay(Buffer.from(hex, "hex"), "forced");
      continue;
    }
    if (!("L2TransactionEventKey" in step.event_key)) continue;
    const txIdHex = step.event_key.L2TransactionEventKey.tx_id;
    const txCborHex = txMap.get(txIdHex);
    if (!txCborHex) continue;
    const txCbor = Buffer.from(txCborHex, "hex");
    if (!requiresRealValidationDescriptorV1(txCbor, "normal")) {
      await replay(txCbor, "normal");
      continue;
    }
    const preEntries = [...ledgerMap].map(([k, output]) => ({
      outRef: Buffer.from(k, "hex"),
      output,
    }));
    const ledger =
      step.pre_utxos_root === EMPTY_LEDGER_ROOT
        ? emptyLedger
        : await store.admit(preEntries, step.pre_utxos_root);
    const verdict = await replay(txCbor, "normal");
    if (
      verdict.verdict !== "rejected" ||
      verdict.rejection?.subject?.arm !== "PlutusExecutionFailed"
    ) {
      continue;
    }
    const leaves = await Effect.runPromise(
      openValidationTraceV1(
        {
          ...commonReplay,
          eventKeyCbor: Buffer.from(
            Data.to(step.event_key, SDK.EventKey),
            "hex",
          ),
          transactionId: Buffer.from(txIdHex, "hex"),
          canonicalTransactionCbor: txCbor,
          sourceKind: "normal",
          priorUtxosRoot: ledger.root,
          postUtxosRoot: ledger.root,
          ledgerWitnessEntries: preEntries.map(
            (e) => ledgerEntryLeaf(e, "defender").entry,
          ),
          preStateLedger: {
            proveResolution: async (keys) => {
              const read = await ledger.read(keys);
              return await Promise.all(
                keys.map((k) => read.get(k.toString("hex"))!.proof()),
              );
            },
          },
          expectedLedgerOps: [],
          ledgerMutationSteps: [],
          expectedVerdict: "rejected",
          expectedRejectionCode: RejectCodes.PlutusScriptInvalid,
        },
        { keepWitnesses: (_, w) => w.auxiliary?.kind === "cekCoreStep" },
      ),
    );
    if (
      leaves.descriptor.traceRoot.toString("hex") !==
        caseDatum.challenger_root ||
      BigInt(leaves.stepCount) !== caseDatum.step_count
    ) {
      continue;
    }
    const matched = [...leaves.witnesses.entries()]
      .sort(([a], [b]) => a - b)
      .find(([, w]) => matchesCekTarget(w, mode));
    if (!matched)
      throw new Error(`Disputed trace has no ${mode} CEK core step`);
    return corruptTraceAfter(leaves.stateHashes, leaves.stepCount, matched[0]);
  }
  throw new Error(
    `No failing Plutus tx matching challenger_root=${caseDatum.challenger_root}`,
  );
};

export const submitDefenderDefend = async (
  deployment: PublishedEmulatorDeployment,
  built: AdversarialBuiltBlocks,
  operatorVkey: string,
  caseOutRef: string | undefined,
  mode: DefendedMode,
): Promise<ActiveDefender> => {
  const { contracts, manifest, operatorLucid, references } = deployment;
  const chain = contracts.fraudProofContracts.validationTraceDispute;
  const caseUtxo =
    (caseOutRef
      ? (await operatorLucid.utxosByOutRef([parseOutRefLabel(caseOutRef)]))[0]
      : undefined) ??
    (await operatorLucid.utxosAt(chain.case.spendingScriptAddress))[0];
  if (!caseUtxo || typeof caseUtxo.datum !== "string") {
    throw new Error("Live validation_trace Case UTxO missing for Defend");
  }
  const caseDatum = Data.from(caseUtxo.datum, SDKDa.Case);
  const trace = await buildScriptedDefenderTrace(
    deployment,
    built,
    caseDatum,
    mode,
  );
  const [[caseConfig], [hubOracle], [activeNode]] = await Promise.all([
    operatorLucid.utxosAtWithUnit(
      SDKDa.validationCaseConfigAddress(manifest.network, chain.caseConfig),
      toUnit(
        chain.caseConfig.policyId,
        SDKDa.VALIDATION_CASE_CONFIG_ASSET_NAME,
      ),
    ),
    operatorLucid.utxosAtWithUnit(
      contracts.hubOracle.spendingScriptAddress,
      toUnit(contracts.hubOracle.policyId, SDK.HUB_ORACLE_ASSET_NAME),
    ),
    operatorLucid.utxosAtWithUnit(
      contracts.activeOperators.spendingScriptAddress,
      toUnit(
        contracts.activeOperators.policyId,
        SDK.ACTIVE_OPERATOR_NODE_ASSET_NAME_PREFIX + operatorVkey,
      ),
    ),
  ]);
  if (!caseConfig || !hubOracle || !activeNode) {
    throw new Error("Missing caseConfig, hubOracle, or activeNode for Defend");
  }
  const builtDefend = buildValidationTraceDefend({
    lucid: operatorLucid,
    deployment: {
      network: manifest.network,
      chain,
      references: {
        case: requireReference(references, "validationTraceDisputeCase"),
      },
    },
    caseUtxo,
    caseConfig,
    hubOracle,
    activeNode,
    defenderVkh: operatorVkey,
    defenders: await validationTraceDefendersProof({
      caseDatum,
      priorDefenders: [],
      defenderVkh: operatorVkey,
    }),
    defense: {
      root: trace.root,
      state: trace.lastState,
      stateProof: trace.lastStateProof,
    },
    ...validationTraceMoveWindow(operatorLucid),
  });
  const funding = (await operatorLucid.wallet().getUtxos())
    .filter(isPlainFundingOutput)
    .sort((a, b) => (a.assets.lovelace > b.assets.lovelace ? -1 : 1));
  const unsigned = await completeValidationTraceDefend({
    tx: builtDefend.tx,
    funding: funding.slice(0, 2),
    pocket: await operatorLucid.wallet().address(),
  });
  await signSubmitAndAwait(operatorLucid, unsigned);
  return { trace, threadUnit: builtDefend.threadUnit };
};

export const submitDefenderRevealIfTurn = async (
  deployment: PublishedEmulatorDeployment,
  defender: ActiveDefender,
): Promise<boolean> => {
  const { contracts, operatorLucid, references } = deployment;
  const [threadUtxo] = await operatorLucid.utxosAtWithUnit(
    contracts.fraudProofContracts.validationTraceDispute.game
      .spendingScriptAddress,
    defender.threadUnit,
  );
  if (!threadUtxo || typeof threadUtxo.datum !== "string") return false;
  const thread = Data.from(threadUtxo.datum, SDKDa.CaseThreadDatum).data;
  if (
    !thread ||
    typeof thread.turn === "string" ||
    !("AwaitingOperator" in thread.turn)
  ) {
    return false;
  }
  const gameRef = requireReference(references, "validationTraceDisputeGame");
  const proof = SDKDa.validationTraceProofDataFromCore(
    defender.trace.proofAt(Number(thread.turn.AwaitingOperator.midpoint)),
  );
  const unsigned = await completeValidationTraceMove({
    lucid: operatorLucid,
    stage: "RevealOperator",
    referenced: [gameRef],
    build: (fee) =>
      buildValidationTraceOperatorReveal({
        lucid: operatorLucid,
        deployment: { references: { game: gameRef } },
        thread: threadUtxo,
        proof,
        fee,
        ...validationTraceMoveWindow(operatorLucid),
      }),
  });
  await signSubmitAndAwait(operatorLucid, unsigned);
  return true;
};
