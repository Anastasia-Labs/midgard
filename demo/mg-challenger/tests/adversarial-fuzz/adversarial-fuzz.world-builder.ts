import * as CoreCodec from "@al-ft/midgard-core/codec";
import { ledgerEntryLeaf } from "@al-ft/midgard-fault-proofs/ledger-at";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import {
  type DaBlockEntry,
  daBlockEnvelope,
  type DaBlockForcedTransaction,
} from "@al-ft/midgard-sdk/test-support/da-block-bytes";
import { createCanonicalMidgardLedgerDescriptorResolver } from "@al-ft/midgard-validation/ledger-output-descriptor";
import { Data } from "@lucid-evolution/lucid";

import type {
  AdversarialBuildContext,
  AdversarialBuiltBlocks,
  BuiltHeaderBlock,
  CanonicalLedgerEntry,
} from "./adversarial-fuzz.types.js";
import {
  applyTxLedgerChanges,
  buildPredecessorBlock,
  countedHexRoot,
  createIncrementalLedger,
  daBlockFromView,
  freezeDaEntries,
  headerHashHex,
} from "./adversarial-fuzz.world-builder.helpers.js";
import {
  alignToSlotEnd,
  type FuzzWorld,
} from "./adversarial-fuzz.world-builder.primitives.js";

export { countedHexRoot } from "./adversarial-fuzz.world-builder.helpers.js";
export {
  alignToSlotEnd,
  computeBlockWindow,
  createFuzzWorld,
  type FuzzKeypair,
  type FuzzWorld,
  makeEnterpriseAddressBytes,
  makeMultiAssetOutputCbor,
  makeSeededKeypair,
  makeSignedNativeTx,
  nativeToForcedCbor,
  scriptEnterpriseAddress,
} from "./adversarial-fuzz.world-builder.primitives.js";

export type BlockAssemblyEvent =
  | Readonly<{
      readonly kind: "deposit";
      readonly depositId: SDK.OutputReference;
      readonly depositEvent: SDK.DepositEvent;
      readonly outRef: Buffer;
      readonly output: Buffer;
      readonly applyToLedger?: boolean;
    }>
  | Readonly<{
      readonly kind: "withdrawal";
      readonly withdrawalId: SDK.OutputReference;
      readonly withdrawalEvent: SDK.WithdrawalEvent;
      readonly outRef: Buffer;
      readonly applyToLedger?: boolean;
      readonly validityOverride?: SDK.WithdrawalValidity;
    }>
  | Readonly<{
      readonly kind: "forced";
      readonly txOrderId: SDK.OutputReference;
      readonly txId: Buffer;
      readonly forcedCbor: Buffer;
      readonly verdict: SDK.OperatorVerdict;
      readonly feeOverride?: bigint;
      readonly forceNoLedgerChange?: boolean;
    }>
  | Readonly<{
      readonly kind: "l2";
      readonly txId: Buffer;
      readonly txCbor: Buffer;
      readonly leafValueHexOverride?: string;
      readonly leafKeyHexOverride?: string;
      readonly feeOverride?: bigint;
      readonly skipReplay?: boolean;
    }>;

export type AssembleBlockOptions = Readonly<{
  readonly ctx: AdversarialBuildContext;
  readonly world: FuzzWorld;
  readonly events: readonly BlockAssemblyEvent[];
  readonly mutationSummary: string;
  readonly predecessorOverride?: BuiltHeaderBlock;
  readonly startTimeOverride?: bigint;
  readonly endTimeOverride?: bigint;
  readonly blockSlotOverride?: bigint;
  readonly minFeeAOverride?: bigint;
  readonly minFeeBOverride?: bigint;
  readonly expectedNetworkIdOverride?: bigint;
  readonly mutateAssembled?: (assembled: {
    readonly view: SDKDa.DaBlockView;
    readonly header: SDK.Header;
  }) =>
    | Promise<{
        readonly view: SDKDa.DaBlockView;
        readonly header: SDK.Header;
      }>
    | { readonly view: SDKDa.DaBlockView; readonly header: SDK.Header };
}>;

export type AssembledAdversarialBlocks = AdversarialBuiltBlocks &
  Readonly<{
    readonly candidateLedger: readonly CanonicalLedgerEntry[];
  }>;

const PHASE_RANK: Readonly<Record<BlockAssemblyEvent["kind"], number>> = {
  withdrawal: 0,
  forced: 1,
  l2: 2,
  deposit: 3,
};

export const assembleAdversarialBlocks = async (
  options: AssembleBlockOptions,
): Promise<AssembledAdversarialBlocks> => {
  const { ctx, world } = options;
  const resolveDescriptor = createCanonicalMidgardLedgerDescriptorResolver();
  const ledger = await createIncrementalLedger(
    world.predecessorLedger,
    resolveDescriptor,
  );
  const predecessorRoot = ledger.root();
  const now = BigInt(ctx.nowMs());
  const defaultPreEnd = alignToSlotEnd(
    ctx.l1SlotConfig,
    ctx.genesisEndTime + 2_000n > now + 30_000n
      ? ctx.genesisEndTime + 2_000n
      : now + 30_000n,
  );
  const predecessorEndTime =
    options.startTimeOverride ??
    options.predecessorOverride?.header.endTime ??
    defaultPreEnd;
  const predecessor =
    options.predecessorOverride ??
    (await buildPredecessorBlock({
      ctx,
      expectedNetworkId: world.expectedNetworkId,
      predecessorRoot,
      endTime: predecessorEndTime,
    }));

  const orderedEvents = [...options.events].sort(
    (left, right) => PHASE_RANK[left.kind] - PHASE_RANK[right.kind],
  );
  const withdrawals: DaBlockEntry[] = [];
  const deposits: DaBlockEntry[] = [];
  const forcedTransactions: DaBlockForcedTransaction[] = [];
  const derivedTxLeaves: DaBlockEntry[] = [];
  const txPreimages: DaBlockEntry[] = [];
  const txLeaves: DaBlockEntry[] = [];
  const transitionTrace: DaBlockEntry[] = [];
  const eventToStep: DaBlockEntry[] = [];
  let hasRawTxOverride = false;
  let currentRoot = predecessorRoot;
  let runningFees = 0n;

  for (const [stepIndexNumber, event] of orderedEvents.entries()) {
    const stepIndex = BigInt(stepIndexNumber);
    const preRoot = currentRoot;
    const preFees = runningFees;
    let eventKey: SDK.EventKey;
    let phase: SDK.TransitionPhase;
    let stepFee = 0n;

    switch (event.kind) {
      case "withdrawal": {
        const info: SDK.WithdrawalInfo =
          event.validityOverride === undefined
            ? event.withdrawalEvent.info
            : {
                ...event.withdrawalEvent.info,
                validity: event.validityOverride,
              };
        withdrawals.push([
          SDKFraudProof.committedWithdrawalKeyBytes(event.withdrawalId),
          SDKFraudProof.committedWithdrawalValueBytes(info),
        ]);
        if (event.applyToLedger ?? info.validity === "WithdrawalIsValid") {
          await ledger.deleteKey(event.outRef.toString("hex"));
        }
        eventKey = {
          WithdrawalEventKey: { withdrawal_id: event.withdrawalId },
        };
        phase = "Withdrawal";
        break;
      }
      case "forced": {
        const material = CoreCodec.deriveMidgardForcedTxFaultEvidenceMaterial(
          event.forcedCbor,
        );
        const leaf: SDK.ForcedInclusionTxV1 = {
          tx_id: material.transactionId.toString("hex"),
          submitted_source: {
            compact_cbor: material.proofSource.compactCbor.toString("hex"),
            witness_set_compact_cbor:
              material.proofSource.witnessSetCompactCbor.toString("hex"),
            field_preimage_lengths_cbor:
              material.proofSource.fieldPreimageLengthsCbor.toString("hex"),
          },
          verdict: event.verdict,
        };
        forcedTransactions.push({
          key: Data.to(event.txOrderId, SDK.OutputReference),
          value: Data.to(leaf, SDK.ForcedInclusionTxV1),
          tx: event.forcedCbor.toString("hex"),
        });
        if (
          event.verdict === "ForcedTxValid" &&
          event.forceNoLedgerChange !== true
        ) {
          stepFee = event.feeOverride ?? material.canonical.body.fee;
          await applyTxLedgerChanges(
            ledger,
            material.transactionId,
            material.canonical.body.spendInputsPreimageCbor,
            material.canonical.body.outputsPreimageCbor,
            resolveDescriptor,
          );
        } else {
          stepFee = event.feeOverride ?? 0n;
        }
        eventKey = {
          ForcedTransactionEventKey: { tx_order_id: event.txOrderId },
        };
        phase = "ForcedTransaction";
        break;
      }
      case "l2": {
        const [derivedKey, derivedValue] = SDK.transactionLeafForEvidence(
          event.txCbor,
        );
        const committedKey = (
          event.leafKeyHexOverride ?? derivedKey
        ).toLowerCase();
        const committedValue = (
          event.leafValueHexOverride ?? derivedValue
        ).toLowerCase();
        if (
          event.leafKeyHexOverride !== undefined ||
          event.leafValueHexOverride !== undefined
        ) {
          hasRawTxOverride = true;
        }
        derivedTxLeaves.push([derivedKey, derivedValue]);
        txPreimages.push([derivedKey, event.txCbor.toString("hex")]);
        txLeaves.push([committedKey, committedValue]);
        if (event.skipReplay === true) {
          stepFee = event.feeOverride ?? 0n;
        } else {
          const canonical = CoreCodec.decodeMidgardNativeTxCanonical(
            event.txCbor,
          );
          stepFee = event.feeOverride ?? canonical.body.fee;
          await applyTxLedgerChanges(
            ledger,
            event.txId,
            canonical.body.spendInputsPreimageCbor,
            canonical.body.outputsPreimageCbor,
            resolveDescriptor,
          );
        }
        eventKey = { L2TransactionEventKey: { tx_id: committedKey } };
        phase = "L2Transaction";
        break;
      }
      case "deposit": {
        deposits.push([
          SDKFraudProof.committedDepositKeyBytes(event.depositId),
          SDKFraudProof.committedDepositValueBytes(event.depositEvent.info),
        ]);
        if (event.applyToLedger ?? true) {
          const leaf = ledgerEntryLeaf(
            { outRef: event.outRef, output: event.output },
            "adversarial-fuzz",
            resolveDescriptor,
          ).leaf;
          await ledger.setEntry(event.outRef, event.output, leaf);
        }
        eventKey = { DepositEventKey: { deposit_id: event.depositId } };
        phase = "Deposit";
        break;
      }
    }

    currentRoot = ledger.root();
    runningFees += stepFee;
    transitionTrace.push([
      Data.to(stepIndex),
      Data.to(
        {
          schema_version: 1n,
          step_index: stepIndex,
          event_key: eventKey,
          phase,
          pre_utxos_root: preRoot,
          post_utxos_root: currentRoot,
          pre_fees_collected: preFees,
          post_fees_collected: runningFees,
        },
        SDK.TransitionStep,
      ),
    ]);
    eventToStep.push([
      Data.to(eventKey, SDK.EventKey),
      Data.to({ step_index: stepIndex, phase }, SDK.EventToStepValue),
    ]);
  }

  const sortedWithdrawals = freezeDaEntries(withdrawals);
  const sortedDeposits = freezeDaEntries(deposits);
  const sortedForcedLeaves = freezeDaEntries(
    forcedTransactions.map(({ key, value }) => [key, value] as const),
  );
  const sortedForcedPreimages = freezeDaEntries(
    forcedTransactions.map(({ key, tx }) => [key, tx] as const),
  );
  const sortedDerivedTxLeaves = freezeDaEntries(derivedTxLeaves);
  const sortedTxPreimages = freezeDaEntries(txPreimages);
  const sortedTxLeaves = freezeDaEntries(txLeaves);
  const sortedTrace = freezeDaEntries(transitionTrace);
  const sortedEventToStep = freezeDaEntries(eventToStep);
  const candidateEndTime =
    options.endTimeOverride ??
    alignToSlotEnd(ctx.l1SlotConfig, predecessorEndTime + 30_000n);
  let header: SDK.Header = {
    prevUtxosRoot: predecessorRoot,
    utxosRoot: currentRoot,
    withdrawalsRoot: await countedHexRoot(
      SDK.ROOT_DOMAINS.withdrawals,
      sortedWithdrawals,
    ),
    forcedTransactionsRoot: await countedHexRoot(
      SDK.ROOT_DOMAINS.forcedTransactionsV1,
      sortedForcedLeaves,
    ),
    transactionsRoot: await countedHexRoot(
      SDK.ROOT_DOMAINS.transactionsV1,
      sortedTxLeaves,
    ),
    depositsRoot: await countedHexRoot(
      SDK.ROOT_DOMAINS.deposits,
      sortedDeposits,
    ),
    transitionTraceRoot: await countedHexRoot(
      SDK.ROOT_DOMAINS.transitionTrace,
      sortedTrace,
    ),
    eventToStepRoot: await countedHexRoot(
      SDK.ROOT_DOMAINS.eventToStep,
      sortedEventToStep,
    ),
    validationTracesRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    withdrawalCount: BigInt(sortedWithdrawals.length),
    forcedTransactionCount: BigInt(sortedForcedLeaves.length),
    l2TransactionCount: BigInt(sortedTxLeaves.length),
    depositCount: BigInt(sortedDeposits.length),
    totalEventCount: BigInt(orderedEvents.length),
    transitionStepCount: BigInt(sortedTrace.length),
    validationTraceCount: 0n,
    startTime: predecessorEndTime,
    endTime: candidateEndTime,
    blockSlot: options.blockSlotOverride ?? ctx.blockSlotFor(candidateEndTime),
    expectedNetworkId:
      options.expectedNetworkIdOverride ?? world.expectedNetworkId,
    minFeeA: options.minFeeAOverride ?? world.minFeeA,
    minFeeB: options.minFeeBOverride ?? world.minFeeB,
    totalFees: runningFees,
    prevHeaderHash: predecessor.headerHash,
    operatorVkey: ctx.operatorVkey,
    protocolVersion: 1n,
  };
  const initialView: SDKDa.DaBlockView = Object.freeze({
    withdrawals: sortedWithdrawals,
    forced_transactions: sortedForcedLeaves,
    transactions: sortedDerivedTxLeaves,
    transaction_preimages: sortedTxPreimages,
    forced_transaction_preimages: sortedForcedPreimages,
    deposits: sortedDeposits,
    transition_trace: sortedTrace,
    event_to_step: sortedEventToStep,
  });
  let view: SDKDa.DaBlockView = initialView;
  let viewMutated = false;
  if (options.mutateAssembled !== undefined) {
    const mutated = await options.mutateAssembled({ view, header });
    header = mutated.header;
    viewMutated = mutated.view !== initialView;
    view = mutated.view;
  }
  const payloadEnvelopeCbor = await daBlockEnvelope(
    daBlockFromView(view, header),
  );
  if (viewMutated) {
    view = await SDKDa.decodeDaBlockView(payloadEnvelopeCbor);
  }
  return {
    predecessor,
    predecessorLedger: world.predecessorLedger,
    candidateLedger: ledger.entries(),
    candidate: {
      header,
      headerHash: headerHashHex(header),
      payloadEnvelopeCbor,
      view,
    },
    ...(hasRawTxOverride ? { rawTransactionsLeaves: sortedTxLeaves } : {}),
    mutationSummary: options.mutationSummary,
  };
};
