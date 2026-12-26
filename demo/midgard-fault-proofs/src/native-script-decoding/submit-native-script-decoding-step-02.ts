/**
 * `native-script-decoding` step-02 submitter.
 *
 * Binds the thread to the committed claim. The disputed header rides the
 * redeemer (there are no reference inputs at all in this transaction), the
 * event's transition step and event→step leaf are opened from the
 * transition-trace reconstruction, and — for forced threads — the forced
 * verdict leaf is opened as the disputed authority. Every check the
 * validator makes that this process can make locally is made locally first,
 * so a doomed transaction is refused before it costs anything:
 *
 * - the reconstruction's header must hash to the thread NFT's asset-name
 *   tail (blake2b-224 of the serialised header Data);
 * - a normal-source thread must be direction A; a forced thread's leaf
 *   verdict must match the disputed direction (`ForcedTxValid` for A,
 *   `ForcedTxInvalid` with one of the three decoding arms for B);
 * - direction B's accused pair and refusal class are copied verbatim from
 *   the leaf's accusation via the `scan_accusation_of_v1` twin — the
 *   caller's chosen pair is refused there, because the validator ignores it;
 * - direction A's prover-chosen pair must be in `{spend, reference} × ℕ`.
 */
import type { EventKey, OutputReference } from "@al-ft/midgard-sdk/core";
import {
  forcedLeafMembershipV1,
  hashHexWithBlake2b,
  Header,
  OutputReference as OutputReferenceSchema,
  requireInputIndex,
  requireOwnSpendPurpose,
  requireUniqueOutputIndex,
} from "@al-ft/midgard-sdk/core";
import type {
  NativeScriptDecodingAnyScanThreadState,
  NativeScriptDecodingStagedBindState,
  VerdictSubject,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  encodeNativeScriptDecodingScanStepDatum,
  forcedVerdictSubject,
  NATIVE_SCRIPT_DECODING_CLASS_PENDING,
  NATIVE_SCRIPT_DECODING_DIRECTION_WRONGFUL_ACCEPTANCE,
  NATIVE_SCRIPT_DECODING_DIRECTION_WRONGFUL_REJECTION,
  NATIVE_SCRIPT_DECODING_OUTPOINT_SOURCE_REFERENCE,
  NATIVE_SCRIPT_DECODING_OUTPOINT_SOURCE_SPEND,
  NATIVE_SCRIPT_DECODING_SOURCE_KIND_FORCED,
  NATIVE_SCRIPT_DECODING_SOURCE_KIND_NORMAL,
  nativeScriptDecodingCompoundPreBindScanState,
  nativeScriptDecodingPreBindScanState,
  NativeScriptDecodingStep02SpendRedeemer,
  NativeScriptDecodingStep02StagedDatum,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  type BuildTxWithRedeemer,
  Data,
  type LucidEvolution,
  type Network,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import type { PublishedProofChunk } from "../proof-chunk-carriage.js";
import { type ResolvedProverSigner } from "../runtime.js";
import { completeStep, fundStep } from "../step-completion.js";
import { finishStep } from "../step-completion.js";
import type { TransitionTraceReconstruction } from "../transition-trace/reconstruct.js";
import { computationThreadOutputPredicate } from "../tx-layout.js";
import type { FaultProofWitnessReferenceScripts } from "../witness-reference-scripts.js";
import { type LocallyEvaluatedTransaction } from "../workflow/transaction-boundary.js";
import type { NativeScriptDecodingContracts } from "./contracts.js";
import {
  buildNativeScriptDecodingStep02Evidence,
  nativeScriptDecodingBodyNetworkMismatch,
  nativeScriptDecodingCompoundFaultAdmitted,
  nativeScriptDecodingScanAccusationOrNull,
} from "./evidence.js";
import {
  nativeScriptDecodingStepLabel,
  nativeScriptDecodingSubmitError,
  requireNativeScriptDecodingReferenceScript,
  requireNativeScriptDecodingStepState,
  requireNativeScriptDecodingThreadUtxo,
} from "./submit-common.js";
import { buildNativeScriptDecodingStep02Staged } from "./submit-native-script-decoding-step-02.staged.js";

export { buildNativeScriptDecodingStep02Staged } from "./submit-native-script-decoding-step-02.staged.js";

const STEP_LABEL = nativeScriptDecodingStepLabel(1);

/** Direction A's prover-chosen accused pair. */
export type NativeScriptDecodingChosenOutpoint = {
  readonly sourceKind: bigint;
  readonly cursor: bigint;
};

export type NativeScriptDecodingStep02Build = {
  readonly transaction: LocallyEvaluatedTransaction;
  readonly walletSource: string;
  readonly proverAddress: string;
  readonly fraudProver: string;
  readonly threadOutRef: string;
  readonly nextThreadOutRef: string;
  readonly fraudulentHeaderHash: string;
  readonly computationThreadUnit: string;
  readonly thirdStepAddress: string;
  /** Whether the thread stayed on step 02 (Arms 1–2) or entered step 03 (Arms 0, 3). */
  readonly nextStage: "step02" | "openSubject";
  /** Populated when Arms 1–2 self-loop on step 02. */
  readonly stagedBindState?: NativeScriptDecodingStagedBindState;
  /** The pre-bind `ScanThreadStateV1` (15-field or 17-field compound). */
  readonly scanState: NativeScriptDecodingAnyScanThreadState;
  readonly inputIndex: number;
  readonly outputIndex: number;
};

export const buildNativeScriptDecodingStep02 = async ({
  lucid,
  blueprint,
  network,
  contracts,
  categoryId,
  signer,
  threadOutRef,
  reconstruction,
  forcedOrderKey,
  chosenOutpoint,
  publishedProofChunks = [],
  staged = false,
  referenceScriptUtxo,
  witnessReferenceScripts,
}: {
  readonly lucid: LucidEvolution;
  readonly blueprint?: unknown;
  readonly network?: Network;
  readonly contracts: NativeScriptDecodingContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  /** The disputed block's transition-trace reconstruction. */
  readonly reconstruction: TransitionTraceReconstruction;
  /** Forced threads: the disputed forced transaction's order key. */
  readonly forcedOrderKey?: OutputReference;
  /**
   * Direction A or Phase-7 compound direction B: the prover-chosen accused
   * `(source_kind, ordinal)` pair. Must be absent for direct direction B.
   */
  readonly chosenOutpoint?: NativeScriptDecodingChosenOutpoint;
  readonly publishedProofChunks?: readonly PublishedProofChunk[];
  /** Force the resumable self-loop (Arm 1 / Arm 2) instead of Arm 0. */
  readonly staged?: boolean;
  /** The mandatory published step-02 reference script. */
  readonly referenceScriptUtxo: UTxO;
  readonly witnessReferenceScripts?: FaultProofWitnessReferenceScripts;
}): Promise<NativeScriptDecodingStep02Build> => {
  const { threadUtxo, threadToken } =
    await requireNativeScriptDecodingThreadUtxo({
      lucid,
      contracts,
      categoryId,
      stepIndex: 1,
      threadOutRef,
    });
  const bindState: NativeScriptDecodingStagedBindState =
    requireNativeScriptDecodingStepState({
      threadUtxo,
      signer,
      schema: NativeScriptDecodingStep02StagedDatum,
      stepIndex: 1,
    });
  const carriedSubject: VerdictSubject | undefined =
    bindState === "PendingForced"
      ? undefined
      : "BoundAccepted" in bindState
        ? bindState.BoundAccepted.subject
        : "OpenedForced" in bindState
          ? bindState.OpenedForced.subject
          : bindState.StagedEvent.subject;
  const sourceKind =
    carriedSubject === undefined
      ? NATIVE_SCRIPT_DECODING_SOURCE_KIND_FORCED
      : carriedSubject.source_kind;

  // The header must be the thread NFT's: category id ‖ blake2b-224(header).
  const headerHash = await Effect.runPromise(
    hashHexWithBlake2b(Data.to(reconstruction.header, Header), 28),
  );
  if (headerHash !== threadToken.fraudulentHeaderHash) {
    throw nativeScriptDecodingSubmitError(
      `the reconstruction's header hashes to ${headerHash}, not the thread NFT's disputed header ${threadToken.fraudulentHeaderHash}.`,
    );
  }

  const requireChosenPair = (): NativeScriptDecodingChosenOutpoint => {
    if (chosenOutpoint === undefined) {
      throw nativeScriptDecodingSubmitError(
        "direction A needs the prover-chosen accused pair (--chosen-outpoint).",
      );
    }
    if (
      (chosenOutpoint.sourceKind !==
        NATIVE_SCRIPT_DECODING_OUTPOINT_SOURCE_SPEND &&
        chosenOutpoint.sourceKind !==
          NATIVE_SCRIPT_DECODING_OUTPOINT_SOURCE_REFERENCE) ||
      chosenOutpoint.cursor < 0n
    ) {
      throw nativeScriptDecodingSubmitError(
        `chosen pair (${chosenOutpoint.sourceKind.toString()}, ${chosenOutpoint.cursor.toString()}) is outside {spend, reference} × non-negative ordinals.`,
      );
    }
    return chosenOutpoint;
  };

  let eventKey: EventKey;
  if (sourceKind === NATIVE_SCRIPT_DECODING_SOURCE_KIND_NORMAL) {
    if (
      carriedSubject?.direction !==
      NATIVE_SCRIPT_DECODING_DIRECTION_WRONGFUL_ACCEPTANCE
    ) {
      throw nativeScriptDecodingSubmitError(
        "a normal-source thread is structurally direction A; the thread state disagrees.",
      );
    }
    if (forcedOrderKey !== undefined) {
      throw nativeScriptDecodingSubmitError(
        "a normal-source thread binds no forced leaf; drop --forced-order-key.",
      );
    }
    eventKey = {
      L2TransactionEventKey: { tx_id: carriedSubject.transaction_id },
    };
  } else {
    if (sourceKind !== NATIVE_SCRIPT_DECODING_SOURCE_KIND_FORCED) {
      throw nativeScriptDecodingSubmitError(
        `thread state carries source kind ${sourceKind.toString()}, outside {normal, forced}.`,
      );
    }
    const resolvedForcedKey =
      forcedOrderKey ??
      (carriedSubject !== undefined
        ? Data.from(carriedSubject.source_key, OutputReferenceSchema)
        : undefined);
    if (resolvedForcedKey === undefined) {
      throw nativeScriptDecodingSubmitError(
        "a forced thread needs the disputed forced transaction's order key (--forced-order-key).",
      );
    }
    if (
      carriedSubject !== undefined &&
      Data.to(resolvedForcedKey, OutputReferenceSchema) !==
        carriedSubject.source_key
    ) {
      throw nativeScriptDecodingSubmitError(
        "supplied forced order key differs from the staged step-02 subject.",
      );
    }
    eventKey = {
      ForcedTransactionEventKey: { tx_order_id: resolvedForcedKey },
    };
  }

  const evidence = await buildNativeScriptDecodingStep02Evidence({
    reconstruction,
    eventKey,
  });
  const priorLedgerRoot =
    evidence.transitionStepMembership.value.pre_utxos_root;

  const direction =
    evidence.forcedMembership === null
      ? NATIVE_SCRIPT_DECODING_DIRECTION_WRONGFUL_ACCEPTANCE
      : evidence.forcedMembership.value.verdict === "ForcedTxValid"
        ? NATIVE_SCRIPT_DECODING_DIRECTION_WRONGFUL_ACCEPTANCE
        : NATIVE_SCRIPT_DECODING_DIRECTION_WRONGFUL_REJECTION;
  let scanState: NativeScriptDecodingAnyScanThreadState;
  if (evidence.forcedMembership === null) {
    if (carriedSubject === undefined) {
      throw nativeScriptDecodingSubmitError(
        "normal event evidence requires the authenticated accepted subject",
      );
    }
    const pair = requireChosenPair();
    scanState = nativeScriptDecodingPreBindScanState({
      direction,
      sourceKind,
      verifiedTxId: carriedSubject.transaction_id,
      txOrderId: "",
      scanReasonClass: NATIVE_SCRIPT_DECODING_CLASS_PENDING,
      priorLedgerRoot,
      outpointSourceKind: pair.sourceKind,
      outpointCursor: pair.cursor,
    });
  } else {
    const leaf = evidence.forcedMembership.value;
    const txOrderId = Data.to(
      evidence.forcedMembership.key,
      OutputReferenceSchema,
    );
    if (direction === NATIVE_SCRIPT_DECODING_DIRECTION_WRONGFUL_ACCEPTANCE) {
      if (leaf.verdict !== "ForcedTxValid") {
        throw nativeScriptDecodingSubmitError(
          "direction A disputes an explicit acceptance, but the forced leaf's verdict is a rejection.",
        );
      }
      const pair = requireChosenPair();
      scanState = nativeScriptDecodingPreBindScanState({
        direction,
        sourceKind,
        verifiedTxId: leaf.tx_id,
        txOrderId,
        scanReasonClass: NATIVE_SCRIPT_DECODING_CLASS_PENDING,
        priorLedgerRoot,
        outpointSourceKind: pair.sourceKind,
        outpointCursor: pair.cursor,
      });
    } else {
      if (leaf.verdict === "ForcedTxValid") {
        throw nativeScriptDecodingSubmitError(
          "direction B disputes an explicit rejection, but the forced leaf's verdict is an acceptance.",
        );
      }
      const reason = leaf.verdict.ForcedTxInvalid.reason;
      const accusation = nativeScriptDecodingScanAccusationOrNull(reason);
      if (accusation !== null) {
        if (chosenOutpoint !== undefined) {
          throw nativeScriptDecodingSubmitError(
            "direction B copies the accused pair verbatim from the leaf's accusation; drop --chosen-outpoint.",
          );
        }
        scanState = nativeScriptDecodingPreBindScanState({
          direction,
          sourceKind,
          verifiedTxId: leaf.tx_id,
          txOrderId,
          scanReasonClass: accusation.scanReasonClass,
          priorLedgerRoot,
          outpointSourceKind: accusation.outpointSourceKind,
          outpointCursor: accusation.outpointCursor,
        });
      } else {
        const bodyNetworkMismatch = nativeScriptDecodingBodyNetworkMismatch(
          Buffer.from(leaf.submitted_source.compact_cbor, "hex"),
          reconstruction.header,
        );
        if (
          !nativeScriptDecodingCompoundFaultAdmitted(
            reason,
            bodyNetworkMismatch,
          )
        ) {
          throw nativeScriptDecodingSubmitError(
            "the disputed rejection is neither one of the family's three decoding arms nor a Phase 8..12 compound fault.",
          );
        }
        const pair = requireChosenPair();
        const subject = forcedVerdictSubject({
          transactionId: leaf.tx_id,
          sourceKey: evidence.forcedMembership.key,
          rejectionReason: reason,
        });
        scanState = nativeScriptDecodingCompoundPreBindScanState({
          verifiedTxId: leaf.tx_id,
          txOrderId,
          priorLedgerRoot,
          outpointSourceKind: pair.sourceKind,
          outpointCursor: pair.cursor,
          subject,
          bodyNetworkMismatch,
        });
      }
    }
  }

  const isStagedInput =
    bindState !== "PendingForced" && !("BoundAccepted" in bindState);
  if (isStagedInput || staged || publishedProofChunks.length > 0) {
    return await buildNativeScriptDecodingStep02Staged({
      lucid,
      blueprint,
      network,
      contracts,
      signer,
      threadOutRef,
      threadUtxo,
      threadToken,
      bindState,
      header: reconstruction.header,
      evidence,
      scanState,
      publishedProofChunks,
      referenceScriptUtxo,
      witnessReferenceScripts,
    });
  }

  const funding = await fundStep(lucid, { signer });
  const step03Datum = encodeNativeScriptDecodingScanStepDatum({
    fraud_prover: signer.paymentKeyHash,
    data: scanState,
  });
  const step03OutputMatches = computationThreadOutputPredicate({
    address: contracts.steps[2].spendingScriptAddress,
    datum: step03Datum,
    unit: threadToken.unit,
  });
  let resolvedLayout:
    | { readonly inputIndex: bigint; readonly outputIndex: bigint }
    | undefined;
  const redeemer = ((ctx) => {
    requireOwnSpendPurpose(ctx, threadUtxo, STEP_LABEL);
    const layout = {
      inputIndex: requireInputIndex(ctx, threadUtxo, STEP_LABEL),
      outputIndex: requireUniqueOutputIndex(
        ctx.outputs,
        step03OutputMatches,
        `${STEP_LABEL} output`,
      ),
    };
    resolvedLayout = layout;
    return Data.to(
      {
        Continue: [
          {
            input_index: layout.inputIndex,
            output_index: layout.outputIndex,
            header: reconstruction.header,
            event_to_step_membership: evidence.eventToStepMembership,
            transition_step_membership: evidence.transitionStepMembership,
            forced_membership:
              evidence.forcedMembership === null
                ? null
                : forcedLeafMembershipV1(evidence.forcedMembership),
            chosen_outpoint_source_kind: scanState.outpoint_source_kind,
            chosen_outpoint_cursor: scanState.outpoint_cursor,
          },
        ],
      },
      NativeScriptDecodingStep02SpendRedeemer,
    );
  }) satisfies BuildTxWithRedeemer;
  const threadAssets = {
    lovelace: threadUtxo.assets.lovelace ?? 0n,
    [threadToken.unit]: 1n,
  };

  const base = funding.tx
    .collectFrom([threadUtxo], redeemer)
    .pay.ToContract(
      contracts.steps[2].spendingScriptAddress,
      { kind: "inline", value: step03Datum },
      threadAssets,
    );
  const tx = base.readFrom([
    requireNativeScriptDecodingReferenceScript({
      utxo: referenceScriptUtxo,
      expectedScriptHash: contracts.steps[1].spendingScriptHash,
      stepIndex: 1,
    }),
  ]);

  const signed = await completeStep(tx, funding);
  if (resolvedLayout === undefined) {
    throw nativeScriptDecodingSubmitError(
      "BuildTxWithRedeemer did not resolve the step-02 layout.",
    );
  }
  const transaction = finishStep(signed, {
    referenceScriptCandidates: [
      {
        role: "V1 fraud-proof native-script-decoding step-02",
        utxo: referenceScriptUtxo,
        expectedScript: contracts.steps[1].spendingScript,
      },
    ],
  });

  return {
    transaction,
    walletSource: signer.source,
    proverAddress: signer.address,
    fraudProver: signer.paymentKeyHash,
    threadOutRef,
    nextThreadOutRef: `${transaction.txHash}#${resolvedLayout.outputIndex.toString()}`,
    fraudulentHeaderHash: threadToken.fraudulentHeaderHash,
    computationThreadUnit: threadToken.unit,
    thirdStepAddress: contracts.steps[2].spendingScriptAddress,
    nextStage: "openSubject",
    scanState,
    inputIndex: Number(resolvedLayout.inputIndex),
    outputIndex: Number(resolvedLayout.outputIndex),
  };
};
