import * as CoreCodec from "@al-ft/midgard-core/codec";
import { findLedgerSignatureVerifierUnavailable } from "@al-ft/midgard-core/ed25519-ledger-signature";
import type { L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import { blockSlotFromTime } from "@al-ft/midgard-core/l1-slot-config";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import { resolveRejectionReason } from "@al-ft/midgard-validation/rejection-reason";
import { replayValidationVerdictEvent } from "@al-ft/midgard-validation/validation-machine";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  applyStatePatch,
  createLiveLedger,
  errorMsg,
  eventKeyPhase,
  forcedTxHasNonEmptyRedeemers,
  isOracleVerdict,
  type LiveLedgerState,
  oracleFail,
  PHASE_RANK,
  type VerifiedDaViewMaps,
  verifyDueEventCompleteness,
  verifyHeaderStage,
  verifyViewCountsRootsAndLeaves,
} from "./adversarial-fuzz.oracle.helpers.js";
import type {
  BuiltHeaderBlock,
  CanonicalLedgerEntry,
  OracleBlockVerdict,
} from "./adversarial-fuzz.types.js";

const rethrowIfVerifierUnavailable = (error: unknown): void => {
  const unavailable = findLedgerSignatureVerifierUnavailable(error);
  if (unavailable !== undefined) throw unavailable;
};

const operatorVerdictsEqual = (
  committed: SDK.OperatorVerdict,
  expected: SDK.OperatorVerdict,
): boolean =>
  Data.to(committed, SDK.OperatorVerdict) ===
  Data.to(expected, SDK.OperatorVerdict);

const isForcedPlutusExecutionFailedVerdict = (
  verdict: SDK.OperatorVerdict,
): boolean =>
  verdict !== "ForcedTxValid" &&
  typeof verdict.ForcedTxInvalid.reason === "object" &&
  "PlutusExecutionFailed" in verdict.ForcedTxInvalid.reason;

const rejectionExpectedPhase = (rejection: {
  readonly code: string;
  readonly phase?: string;
  readonly subject?: { readonly arm: string };
}): string =>
  rejection.subject?.arm === "PlutusExecutionFailed"
    ? "cek"
    : (rejection.phase ?? rejection.code);

type DueDepositItem = Readonly<{
  readonly depositId: SDK.OutputReference;
  readonly depositEvent: SDK.DepositEvent;
  readonly inclusionTimeMs: number;
  readonly outRef: Buffer;
  readonly output: Buffer;
}>;

type DueWithdrawalItem = Readonly<{
  readonly withdrawalId: SDK.OutputReference;
  readonly withdrawalEvent: SDK.WithdrawalEvent;
  readonly inclusionTimeMs: number;
  readonly outRef: Buffer;
}>;

type DueForcedTxItem = Readonly<{
  readonly txOrderId: SDK.OutputReference;
  readonly submittedTxCbor: Buffer;
  readonly inclusionTimeMs: number;
}>;

export type IndependentOracleInput = Readonly<{
  readonly predecessorHeader: SDK.Header;
  readonly predecessorHeaderHash: string;
  readonly predecessorLedger: readonly CanonicalLedgerEntry[];
  readonly candidate: BuiltHeaderBlock;
  readonly l1SlotConfig: L1SlotConfig;
  readonly expectedNetworkId: bigint;
  readonly minFeeA: bigint;
  readonly minFeeB: bigint;
  readonly dueDeposits?: readonly DueDepositItem[];
  readonly dueWithdrawals?: readonly DueWithdrawalItem[];
  readonly dueForcedTxOrders?: readonly DueForcedTxItem[];
}>;

type StepReplayCtx = Readonly<{
  readonly expectedNetworkId: bigint;
  readonly minFeeA: bigint;
  readonly minFeeB: bigint;
  readonly header: SDK.Header;
  readonly l1SlotConfig: L1SlotConfig;
  readonly maps: VerifiedDaViewMaps;
  readonly dueW: ReadonlyMap<string, DueWithdrawalItem>;
  readonly dueF: ReadonlyMap<string, DueForcedTxItem>;
  readonly dueD: ReadonlyMap<string, DueDepositItem>;
  readonly ledger: LiveLedgerState;
}>;

type StepResult =
  | OracleBlockVerdict
  | Readonly<{
      readonly ok: true;
      readonly feeDelta: bigint;
      readonly unanswered?: OracleBlockVerdict;
    }>;

type ValidationReplayResult = Effect.Effect.Success<
  ReturnType<typeof replayValidationVerdictEvent>
>;

const replayWithdrawalStep = async (
  wId: SDK.OutputReference,
  rc: StepReplayCtx,
): Promise<StepResult> => {
  const wKeyHex = SDKFraudProof.committedWithdrawalKeyBytes(wId).toLowerCase();
  const committedHex = rc.maps.withdrawals.get(wKeyHex);
  const dueW = rc.dueW.get(wKeyHex);
  if (committedHex === undefined || dueW === undefined) {
    return oracleFail("withdrawal_source_missing", "transitionTrace");
  }
  let committedInfo: SDK.WithdrawalInfo;
  try {
    committedInfo = Data.from(committedHex, SDK.WithdrawalInfo);
  } catch (error) {
    return oracleFail(
      `withdrawal_info_decode_failed:${errorMsg(error)}`,
      "withdrawalMistag",
    );
  }
  let order: ReturnType<typeof SDK.withdrawalOrderOfEventInfo>;
  let classified: SDK.WithdrawalLedgerClassification;
  try {
    if (
      SDKFraudProof.withdrawalContentBytesCbor(committedHex) !==
      SDKFraudProof.withdrawalContentBytes(dueW.withdrawalEvent.info)
    ) {
      return oracleFail("withdrawal_content_mismatch", "fabricatedWithdrawal");
    }
    order = SDK.withdrawalOrderOfEventInfo(
      SDKFraudProof.committedWithdrawalValueBytes(dueW.withdrawalEvent.info),
    );
    const outRefHex = order.ledgerOutRef.toString("hex");
    classified = await Effect.runPromise(
      SDK.classifyWithdrawalFromLedger({
        ...order,
        ledgerOutput: rc.ledger.outputs.get(outRefHex) ?? null,
      }),
    );
  } catch (error) {
    rethrowIfVerifierUnavailable(error);
    return oracleFail(
      `withdrawal_replay_failed:${errorMsg(error)}`,
      "withdrawalMistag",
    );
  }
  if (
    (committedInfo.validity === "WithdrawalIsValid") !==
    (classified.validity === "WithdrawalIsValid")
  ) {
    return oracleFail(
      `withdrawal_verdict_mismatch:expected=${classified.validity}`,
      "withdrawalMistag",
    );
  }
  if (classified.shouldDeleteLedgerUtxo) {
    await rc.ledger.deleteKey(order.ledgerOutRef.toString("hex"));
  }
  return { ok: true, feeDelta: 0n };
};

const replayTxVerdict = async (
  txCbor: Buffer,
  sourceKind: "forced" | "normal",
  rc: StepReplayCtx,
): Promise<ValidationReplayResult | OracleBlockVerdict> => {
  try {
    return await Effect.runPromise(
      replayValidationVerdictEvent({
        canonicalTransactionCbor: txCbor,
        ledgerWitnessEntries: [],
        resolvedLedgerOutputs: rc.ledger.outputs,
        blockTimeMs: Number(rc.header.endTime),
        expectedNetworkId: rc.expectedNetworkId,
        minFeeA: rc.minFeeA,
        minFeeB: rc.minFeeB,
        blockSlot: blockSlotFromTime(rc.l1SlotConfig, rc.header.endTime),
        l1SlotConfig: rc.l1SlotConfig,
        sourceKind,
      }),
    );
  } catch (error) {
    rethrowIfVerifierUnavailable(error);
    const prefix = sourceKind === "forced" ? "forced_tx" : "l2_tx";
    return oracleFail(
      `${prefix}_replay_error:${errorMsg(error)}`,
      "canonicalDecode",
    );
  }
};

const replayForcedStep = async (
  orderId: SDK.OutputReference,
  rc: StepReplayCtx,
): Promise<StepResult> => {
  const fKeyHex = Data.to(orderId, SDK.OutputReference).toLowerCase();
  const committedLeafHex = rc.maps.forced.get(fKeyHex);
  const preimageHex = rc.maps.forcedPreimages.get(fKeyHex);
  const dueF = rc.dueF.get(fKeyHex);
  if (
    committedLeafHex === undefined ||
    preimageHex === undefined ||
    dueF === undefined
  ) {
    return oracleFail("forced_tx_source_missing", "transitionTrace");
  }
  const txCbor = Buffer.from(preimageHex, "hex");
  if (!txCbor.equals(dueF.submittedTxCbor)) {
    return oracleFail("forced_tx_preimage_mismatch_l1", "l1_events");
  }
  const leaf = Data.from(committedLeafHex, SDK.ForcedInclusionTxV1);
  const result = await replayTxVerdict(txCbor, "forced", rc);
  if (isOracleVerdict(result)) return result;
  let expectedVerdict: SDK.OperatorVerdict;
  if (result.verdict === "accepted") {
    expectedVerdict = "ForcedTxValid";
  } else {
    const rej = result.rejection!;
    const resolved = resolveRejectionReason(rej, "subject");
    if (resolved.kind !== "reason") {
      return oracleFail(
        `forced_tx_unresolvable_rejection:${rej.code}`,
        rejectionExpectedPhase(rej),
      );
    }
    expectedVerdict = { ForcedTxInvalid: { reason: resolved.reason } };
  }
  let unanswered: OracleBlockVerdict | undefined;
  if (!operatorVerdictsEqual(leaf.verdict, expectedVerdict)) {
    if (
      isForcedPlutusExecutionFailedVerdict(leaf.verdict) &&
      forcedTxHasNonEmptyRedeemers(txCbor)
    ) {
      unanswered = oracleFail(
        "forced_tx_plutus_execution_failed_unanswered",
        "cek",
        true,
      );
    } else {
      const phase =
        result.rejection !== undefined
          ? rejectionExpectedPhase(result.rejection)
          : "forced_verdict";
      const tag =
        expectedVerdict === "ForcedTxValid"
          ? "expected_valid"
          : `expected_invalid_${result.rejection?.subject?.arm ?? result.rejection?.code ?? "unknown"}`;
      return oracleFail(`forced_tx_verdict_mismatch:${tag}`, phase);
    }
  }
  if (leaf.verdict === "ForcedTxValid") {
    await applyStatePatch(rc.ledger, result.statePatch);
    const mat = CoreCodec.deriveMidgardForcedTxFaultEvidenceMaterial(txCbor);
    return { ok: true, feeDelta: mat.canonical.body.fee };
  }
  return {
    ok: true,
    feeDelta: 0n,
    ...(unanswered === undefined ? {} : { unanswered }),
  };
};

const replayL2Step = async (
  txIdHex: string,
  rc: StepReplayCtx,
): Promise<StepResult> => {
  const preimageHex = rc.maps.txPreimages.get(txIdHex.toLowerCase());
  if (preimageHex === undefined) {
    return oracleFail("l2_tx_source_missing", "transitionTrace");
  }
  const txCbor = Buffer.from(preimageHex, "hex");
  const result = await replayTxVerdict(txCbor, "normal", rc);
  if (isOracleVerdict(result)) return result;
  if (result.verdict !== "accepted") {
    const rej = result.rejection!;
    return oracleFail(
      `l2_tx_rejected:${rej.subject?.arm ?? rej.code}`,
      rejectionExpectedPhase(rej),
    );
  }
  await applyStatePatch(rc.ledger, result.statePatch);
  return {
    ok: true,
    feeDelta: CoreCodec.decodeMidgardNativeTxCanonical(txCbor).body.fee,
  };
};

const replayDepositStep = async (
  dId: SDK.OutputReference,
  rc: StepReplayCtx,
): Promise<StepResult> => {
  const dKeyHex = SDKFraudProof.committedDepositKeyBytes(dId).toLowerCase();
  const committedHex = rc.maps.deposits.get(dKeyHex);
  const dueD = rc.dueD.get(dKeyHex);
  if (committedHex === undefined || dueD === undefined) {
    return oracleFail("deposit_source_missing", "transitionTrace");
  }
  const expectedHex = SDKFraudProof.committedDepositValueBytes(
    dueD.depositEvent.info,
  ).toLowerCase();
  if (committedHex !== expectedHex) {
    return oracleFail("deposit_content_mismatch", "fabricatedDeposit");
  }
  const outRefHex = dueD.outRef.toString("hex");
  if (rc.ledger.outputs.has(outRefHex)) {
    return oracleFail("deposit_duplicate_outref", "transitionTrace");
  }
  try {
    await rc.ledger.insertCanonical(outRefHex, dueD.output);
    return { ok: true, feeDelta: 0n };
  } catch (error) {
    return oracleFail(
      `deposit_non_canonical_output:${errorMsg(error)}`,
      "transitionTrace",
    );
  }
};

export const verifyBlockWithIndependentOracle = async (
  input: IndependentOracleInput,
): Promise<OracleBlockVerdict> => {
  const headerFault = await verifyHeaderStage(input);
  if (headerFault !== null) return headerFault;

  const { header } = input.candidate;
  let view: SDKDa.DaBlockView;
  try {
    view = await SDKDa.decodeDaBlockView(input.candidate.payloadEnvelopeCbor);
  } catch (error) {
    return oracleFail(`da_decode_failed:${errorMsg(error)}`, "da");
  }

  const maps = await verifyViewCountsRootsAndLeaves(header, view);
  if (isOracleVerdict(maps)) return maps;

  const dueW = verifyDueEventCompleteness({
    startTime: header.startTime,
    endTime: header.endTime,
    committedMap: maps.withdrawals,
    allItems: (input.dueWithdrawals ?? []).map((item) => ({
      keyHex: SDKFraudProof.committedWithdrawalKeyBytes(item.withdrawalId),
      inclusionTimeMs: item.inclusionTimeMs,
      item,
    })),
    label: "withdrawal",
  });
  if (isOracleVerdict(dueW)) return dueW;
  const dueF = verifyDueEventCompleteness({
    startTime: header.startTime,
    endTime: header.endTime,
    committedMap: maps.forced,
    allItems: (input.dueForcedTxOrders ?? []).map((item) => ({
      keyHex: Data.to(item.txOrderId, SDK.OutputReference),
      inclusionTimeMs: item.inclusionTimeMs,
      item,
    })),
    label: "forced_tx",
  });
  if (isOracleVerdict(dueF)) return dueF;
  const dueD = verifyDueEventCompleteness({
    startTime: header.startTime,
    endTime: header.endTime,
    committedMap: maps.deposits,
    allItems: (input.dueDeposits ?? []).map((item) => ({
      keyHex: SDKFraudProof.committedDepositKeyBytes(item.depositId),
      inclusionTimeMs: item.inclusionTimeMs,
      item,
    })),
    label: "deposit",
  });
  if (isOracleVerdict(dueD)) return dueD;

  const ledger = await createLiveLedger(input.predecessorLedger);
  if (isOracleVerdict(ledger)) return ledger;
  if (ledger.root() !== header.prevUtxosRoot.toLowerCase()) {
    return oracleFail("predecessor_ledger_root_mismatch", "ledger");
  }
  const rc: StepReplayCtx = {
    expectedNetworkId: input.expectedNetworkId,
    minFeeA: input.minFeeA,
    minFeeB: input.minFeeB,
    header,
    l1SlotConfig: input.l1SlotConfig,
    maps,
    dueW,
    dueF,
    dueD,
    ledger,
  };
  const totalSteps = Number(SDK.headerEventCount(header));
  const seenEventKeys = new Set<string>();
  let lastPhaseRank = -1;
  let runningFees = 0n;
  let deferredUnanswered: OracleBlockVerdict | undefined;

  for (let stepNum = 0; stepNum < totalSteps; stepNum += 1) {
    const stepIndex = BigInt(stepNum);
    const stepValueHex = maps.trace.get(Data.to(stepIndex).toLowerCase());
    const traceFail = (reason: string) => oracleFail(reason, "transitionTrace");
    if (stepValueHex === undefined) {
      return traceFail(`transition_trace_missing_step:${stepIndex.toString()}`);
    }
    let step: SDK.TransitionStep;
    try {
      step = Data.from(stepValueHex, SDK.TransitionStep);
    } catch {
      return traceFail("transition_trace_step_decode_failed");
    }
    if (step.schema_version !== SDK.TRANSITION_STEP_SCHEMA_VERSION)
      return traceFail("transition_trace_schema_version");
    if (step.step_index !== stepIndex)
      return traceFail("transition_trace_step_index_mismatch");
    const phaseRank = PHASE_RANK[step.phase];
    if (phaseRank < lastPhaseRank)
      return traceFail("transition_trace_phase_order_invalid");
    lastPhaseRank = phaseRank;
    if (eventKeyPhase(step.event_key) !== step.phase)
      return traceFail("transition_trace_event_key_phase_mismatch");
    const eventKeyHex = Data.to(step.event_key, SDK.EventKey).toLowerCase();
    if (seenEventKeys.has(eventKeyHex))
      return traceFail("transition_trace_duplicate_event_key");
    seenEventKeys.add(eventKeyHex);
    const expectedEtsHex = Data.to(
      { step_index: stepIndex, phase: step.phase },
      SDK.EventToStepValue,
    ).toLowerCase();
    if (maps.eventToStep.get(eventKeyHex) !== expectedEtsHex)
      return traceFail("event_to_step_mismatch");
    if (step.pre_utxos_root.toLowerCase() !== ledger.root())
      return traceFail(
        `transition_trace_pre_utxos_root_mismatch:${stepIndex.toString()}`,
      );
    if (step.pre_fees_collected !== runningFees)
      return traceFail(
        `transition_trace_pre_fees_mismatch:${stepIndex.toString()}`,
      );
    const res =
      "WithdrawalEventKey" in step.event_key
        ? await replayWithdrawalStep(
            step.event_key.WithdrawalEventKey.withdrawal_id,
            rc,
          )
        : "ForcedTransactionEventKey" in step.event_key
          ? await replayForcedStep(
              step.event_key.ForcedTransactionEventKey.tx_order_id,
              rc,
            )
          : "L2TransactionEventKey" in step.event_key
            ? await replayL2Step(step.event_key.L2TransactionEventKey.tx_id, rc)
            : await replayDepositStep(
                step.event_key.DepositEventKey.deposit_id,
                rc,
              );
    if (isOracleVerdict(res)) return res;
    if (res.unanswered !== undefined) deferredUnanswered ??= res.unanswered;
    runningFees += res.feeDelta;
    if (step.post_utxos_root.toLowerCase() !== ledger.root())
      return traceFail(
        `transition_trace_post_utxos_root_mismatch:${stepIndex.toString()}`,
      );
    if (step.post_fees_collected !== runningFees)
      return traceFail(
        `transition_trace_post_fees_mismatch:${stepIndex.toString()}`,
      );
  }

  if (seenEventKeys.size !== totalSteps || maps.eventToStep.size !== totalSteps)
    return oracleFail("event_to_step_bijection_incomplete", "transitionTrace");
  if (header.utxosRoot.toLowerCase() !== ledger.root())
    return oracleFail("header_utxos_root_mismatch", "transitionTrace");
  if (header.totalFees !== runningFees)
    return oracleFail("header_total_fees_mismatch", "transitionTrace");
  return deferredUnanswered ?? { valid: true, reason: "honest" };
};
