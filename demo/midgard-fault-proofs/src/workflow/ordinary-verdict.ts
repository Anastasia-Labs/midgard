/**
 * A positive result requires all ordinary-event predicates. Any missing
 * authority, unsupported domain or disagreement leaves the ordered catalogue
 * in charge. Only its validation-trace member may create a retry hold.
 */
import { setImmediate } from "node:timers/promises";

import { encodeMidgardSpendInputItem } from "@al-ft/midgard-core";
import type { L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import {
  hasNativeBatchValidator,
  type NativeBlockReplayResult,
  replayBlockNativeAsync,
} from "@al-ft/midgard-validation/native-validator";
import { MIDGARD_COINS_PER_UTXO_BYTE } from "@al-ft/midgard-validation/value-accounting";

import type { CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import type { TakeTransactionFields } from "../evidence/fraud-proof-evidence.js";
import { type LedgerMutation, LedgerValue } from "../ledger-store/ledger.js";
import { LedgerScratch } from "../ledger-store/scratch.js";
import type { ValidationTraceReplayHolds } from "../validation-trace-dispute/replay-hold.js";
import { completeCanonicalReplayPredecessorStoreLedger } from "./complete-replay.admit-complete-canonical-replay-predecessor.js";
import type { CompleteCanonicalReplayContext } from "./complete-replay.replay-context-identity.js";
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
  { verdicts, firstNormalFaultIndex }: NativeBlockReplayResult,
  { steps }: OrdinaryPlan,
  unavailable: Map<string, Error>,
) => {
  if (
    verdicts.length !== steps.length ||
    firstNormalFaultIndex !== verdicts.findIndex((v) => !v.ok)
  )
    return;
  const failed = new Map<string, Error>();
  for (const [i, v] of verdicts.entries()) {
    const { entry, holdKey } = steps[i]!;
    const id = v.ok ? v.txId : v.rejection.txId;
    if (!id.equals(entry.keyBytes)) return;
    if (v.ok || v.cekUnavailable === undefined) continue;
    if (!holdKey) return;
    failed.set(holdKey, v.cekUnavailable);
  }
  for (const [key, error] of failed) unavailable.set(key, error);
};

/** Bind the native reply to the authenticated source rows in trace order.
 * Apply exactly these deltas. No second transaction validator or speculative
 * ledger is needed to construct the MPF commitments. */
const verifiedMutations = async (
  { steps }: OrdinaryPlan,
  full: NativeBlockReplayResult,
  fees: bigint,
) => {
  if (
    !full.ordinaryPaymentsVerified ||
    full.verdicts.length !== steps.length ||
    full.stepDeltas.length !== steps.length ||
    full.totalFees !== fees ||
    full.netDeletedOutRefs.length ||
    full.netUpsertedUtxos.length
  )
    return undefined;
  const mutations: LedgerMutation[][] = [];
  let lastYield = performance.now();
  for (const [i, { entry, spends, created, holdKey }] of steps.entries()) {
    if (performance.now() - lastYield >= 8) {
      await setImmediate();
      lastYield = performance.now();
    }
    const actual = full.verdicts[i]!;
    const delta = full.stepDeltas[i]!;
    if (
      !actual.ok ||
      !actual.txId.equals(entry.keyBytes) ||
      actual.fee !== entry.fee ||
      actual.scriptExUnits.length !== Number(holdKey !== undefined) ||
      delta.eventIndex !== i ||
      delta.deletedOutRefs.length !== spends.length ||
      delta.insertedUtxos.length !== created.length
    )
      return undefined;
    const ops: LedgerMutation[] = [];
    for (const [j, outRef] of delta.deletedOutRefs.entries()) {
      if (!outRef.equals(spends[j]!)) return undefined;
      ops.push({ type: "delete", outRef });
    }
    for (const [
      outputIndex,
      [outRef, output],
    ] of delta.insertedUtxos.entries()) {
      if (
        !created[outputIndex]!.equals(output) ||
        !outRef.equals(
          encodeMidgardSpendInputItem({ txId: entry.keyBytes, outputIndex }),
        )
      )
        return undefined;
      ops.push({ type: "insert", outRef, output });
    }
    mutations.push(ops);
  }
  return mutations;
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

  const strict = await replayBlockNativeAsync(plan.inputs, plan.preState, {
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
  });
  if (!strict.blockOk) {
    rememberUnavailable(strict, plan, unavailable);
    return undefined;
  }
  const mutations = await verifiedMutations(plan, strict, header.totalFees);
  if (!mutations) return undefined;

  const { ledger, roots } = await parent.applySteps(mutations);
  if (!(ledger instanceof LedgerValue)) return undefined;
  if (
    ledger.owner !== owner ||
    ledger.root !== header.utxosRoot ||
    roots.length !== plan.steps.length ||
    roots.some((root, i) => root !== plan.steps[i]!.postRoot) ||
    owner.revision !== revision ||
    !holdsCurrent()
  ) {
    // Settle the staged generation before the ordered replay reads its parent.
    await ledger.beforeAccess();
    return undefined;
  }
  return { ledger, holdsCurrent };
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
