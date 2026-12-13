/**
 * A positive result requires all ordinary-event predicates. Any missing
 * authority, unsupported domain or disagreement leaves the ordered catalogue
 * in charge. Only its validation-trace member may create a retry hold.
 */
import { setImmediate } from "node:timers/promises";

import type { L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import {
  hasNativeBatchValidator,
  type NativeBlockReplayResult,
  replayBlockNativeAsync,
} from "@al-ft/midgard-validation/native-validator";
import { RejectCodes } from "@al-ft/midgard-validation/types";
import { MIDGARD_COINS_PER_UTXO_BYTE } from "@al-ft/midgard-validation/value-accounting";

import type { CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import type { TakeTransactionFields } from "../evidence/fraud-proof-evidence.js";
import { LedgerValue } from "../ledger-store/ledger.js";
import { LedgerScratch } from "../ledger-store/scratch.js";
import type { ValidationTraceReplayHolds } from "../validation-trace-dispute/replay-hold.js";
import { completeCanonicalReplayPredecessorStoreLedger } from "./complete-replay.admit-complete-canonical-replay-predecessor.js";
import type { CompleteCanonicalReplayContext } from "./complete-replay.replay-context-identity.js";
import { ordinaryInspection } from "./ordinary-checks.js";
import { verifyOrdinaryOutputs } from "./ordinary-output-proofs.js";
import { type OrdinaryPlan, planOrdinaryReplay } from "./ordinary-plan.js";

export type OrdinaryVerdictInput = Readonly<{
  evidence: CanonicalBlockEvidence;
  context: CompleteCanonicalReplayContext;
  l1SlotConfig: L1SlotConfig;
  parent: LedgerValue;
  takeTransactionFields: TakeTransactionFields;
  holds: ValidationTraceReplayHolds;
  unavailable: Map<string, Error>;
}>;

type CheckedReplay = Readonly<{
  ledger: LedgerValue;
  holdsCurrent: () => boolean;
}>;

/** The original member still proves prerequisites and grants retries. It can
 * reuse an actual failed CEK invocation, never a transport failure, decode
 * failure, context error or a rejection from some other event. */
const rememberUnavailable = (
  { verdicts, blockOk, firstNormalFaultIndex }: NativeBlockReplayResult,
  { steps }: OrdinaryPlan,
  unavailable: Map<string, Error>,
) => {
  if (
    blockOk !== false ||
    verdicts.length !== steps.length ||
    firstNormalFaultIndex === null ||
    firstNormalFaultIndex < 0 ||
    firstNormalFaultIndex !== verdicts.findIndex((v) => !v.ok)
  )
    return;
  const failed = new Map<string, Error>();
  for (const [i, v] of verdicts.entries()) {
    const { entry, holdKey } = steps[i]!;
    const id = v.ok ? v.txId : v.rejection.txId;
    if (v.eventIndex !== i || !id.equals(entry.keyBytes)) return;
    if (v.ok || v.cekUnavailable === undefined) continue;
    if (
      !holdKey ||
      v.rejection.code !== RejectCodes.PlutusEvaluationUnavailable ||
      v.rejection.consensusPhase !== "cek"
    )
      return;
    failed.set(holdKey, v.cekUnavailable);
  }
  for (const [key, error] of failed) unavailable.set(key, error);
};

const inspectTransactions = async ({ steps, outputs }: OrdinaryPlan) => {
  const inspect = ordinaryInspection(outputs);
  const budgets = [];
  let lastYield = performance.now();
  for (const { fields } of steps) {
    if (performance.now() - lastYield >= 8) {
      await setImmediate();
      lastYield = performance.now();
    }
    budgets.push(inspect(fields));
  }
  return budgets;
};

/** The MPF edits were planned from exact source fields. Compare them in
 * order to every raw native step, before coalescing or publication. */
const agreesWithReplay = async (
  { steps, operations }: OrdinaryPlan,
  full: NativeBlockReplayResult,
  roots: readonly string[],
  budgets: Awaited<ReturnType<typeof inspectTransactions>>,
  fees: bigint,
): Promise<boolean> => {
  const n = steps.length;
  if (
    full.blockOk !== true ||
    full.firstNormalFaultIndex !== null ||
    full.verdicts.length !== n ||
    full.stepDeltas.length !== n ||
    roots.length !== n ||
    full.totalFees !== fees ||
    full.netDeletedOutRefs.length ||
    full.netUpsertedUtxos.length
  )
    return false;
  let cpu = 0n,
    mem = 0n;
  let lastYield = performance.now();
  for (const [i, { entry, postRoot, fields }] of steps.entries()) {
    if (performance.now() - lastYield >= 8) {
      await setImmediate();
      lastYield = performance.now();
    }
    const actual = full.verdicts[i]!;
    const delta = full.stepDeltas[i]!;
    if (
      actual.ok !== true ||
      actual.eventIndex !== i ||
      !actual.txId.equals(entry.keyBytes) ||
      actual.fee !== entry.fee ||
      postRoot !== roots[i] ||
      delta.eventIndex !== i ||
      delta.deletedOutRefs.length !== fields.spends.length ||
      delta.insertedUtxos.length !== fields.created.length
    )
      return false;
    for (const [j, ref] of fields.spends.entries()) {
      if (!ref.equals(delta.deletedOutRefs[j]!)) return false;
    }
    for (const [j, [key, output]] of delta.insertedUtxos.entries()) {
      const op = operations[i]![j + fields.spends.length]!;
      if (
        op.type !== "insert" ||
        !op.outRef.equals(key) ||
        !op.output.equals(output)
      )
        return false;
    }
    const budget = budgets[i];
    if (actual.scriptExUnits.length !== (budget ? 1 : 0)) return false;
    if (budget) {
      const units = actual.scriptExUnits[0]!;
      if (
        units.cpu <= 0n ||
        units.mem <= 0n ||
        units.cpu > budget.steps ||
        units.mem > budget.memory
      )
        return false;
      cpu += units.cpu;
      mem += units.mem;
    }
  }
  return cpu === full.totalCpu && mem === full.totalMem;
};

const checkHolds =
  (holds: ValidationTraceReplayHolds, keys: readonly string[]) => () =>
    !keys.some(holds.remembers);

const tryOrdinaryReplay = async (
  input: OrdinaryVerdictInput,
): Promise<CheckedReplay | undefined> => {
  const { evidence, context, parent, l1SlotConfig, holds, unavailable } = input;
  const { header } = evidence;
  const owner = parent.owner;
  const admitted = completeCanonicalReplayPredecessorStoreLedger({
    evidence,
    context,
  });
  if (
    !(owner instanceof LedgerScratch) ||
    !owner.managesOutputs ||
    !(admitted instanceof LedgerValue) ||
    admitted.owner !== owner ||
    parent.root !== header.prevUtxosRoot ||
    !hasNativeBatchValidator()
  )
    return undefined;
  await parent.beforeAccess();
  if (parent.overlay || admitted.overlay) return undefined;
  const revision = owner.revision;
  const plan = await planOrdinaryReplay(input);
  if (!plan) return undefined;
  const holdsCurrent = checkHolds(holds, plan.holdKeys);
  if (owner.revision !== revision || !holdsCurrent()) return undefined;

  // One keeper reservation owns the staged generation. Settle every task,
  // including late native failures, before deciding or releasing the branch.
  const [applied, strict, proofs, inspected] = await Promise.allSettled([
    parent.applySteps(plan.operations),
    replayBlockNativeAsync(plan.inputs, plan.preState, {
      expectedNetworkId: header.expectedNetworkId,
      minFeeA: header.minFeeA,
      minFeeB: header.minFeeB,
      coinsPerUtxoByte: MIDGARD_COINS_PER_UTXO_BYTE,
      nowCardanoSlotNo: header.blockSlot,
      l1SlotConfig,
      enforceScriptBudget: true,
      skipConsensusCheck: false,
      includeStepDeltas: true,
      includeNetDeltas: false,
      failFastOnNormalReject: false,
    }),
    verifyOrdinaryOutputs(plan.spent, plan.outputs),
    inspectTransactions(plan),
  ]);
  const ledger =
    applied.status === "fulfilled" ? applied.value.ledger : undefined;
  let checked = false;
  try {
    if (strict.status !== "fulfilled") return undefined;
    if (!strict.value.blockOk) {
      rememberUnavailable(strict.value, plan, unavailable);
      return undefined;
    }
    if (
      applied.status !== "fulfilled" ||
      !(ledger instanceof LedgerValue) ||
      ledger.owner !== owner ||
      ledger.root !== header.utxosRoot ||
      proofs.status !== "fulfilled" ||
      !proofs.value ||
      inspected.status !== "fulfilled"
    )
      return undefined;
    if (
      !(await agreesWithReplay(
        plan,
        strict.value,
        applied.value.roots,
        inspected.value,
        header.totalFees,
      )) ||
      owner.revision !== revision ||
      !holdsCurrent()
    )
      return undefined;
    checked = true;
    return { ledger, holdsCurrent };
  } finally {
    // A declined native generation must leave the existing parent readable
    // for the ordered proof paths. Only the keeper can persist a checked one.
    if (!checked && ledger instanceof LedgerValue) await ledger.beforeAccess();
  }
};

export const ordinaryVerdict = async (
  input: OrdinaryVerdictInput,
): Promise<CheckedReplay | undefined> => {
  try {
    return await tryOrdinaryReplay(input);
  } catch {
    // An unavailable specialization supplies no verdict. The full classifier
    // owns fault selection and reporting of any underlying read failure.
    return undefined;
  }
};
