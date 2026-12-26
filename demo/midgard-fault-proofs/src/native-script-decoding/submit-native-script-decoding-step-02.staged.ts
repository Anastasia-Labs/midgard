import {
  EventKey,
  EventToStepValue,
  forcedLeafMembershipV1,
  type Header,
  requireInputIndex,
  requireOwnSpendPurpose,
  requireUniqueOutputIndex,
  TransitionStep,
} from "@al-ft/midgard-sdk/core";
import {
  encodeNativeScriptDecodingScanStepDatum,
  forcedVerdictSubject,
  type NativeScriptDecodingAnyScanThreadState,
  type NativeScriptDecodingStagedBindState,
  type NativeScriptDecodingStep02StagedArgs,
  NativeScriptDecodingStep02StagedDatum,
  NativeScriptDecodingStep02StagedSpendRedeemer,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  type BuildTxWithRedeemer,
  Data,
  type LucidEvolution,
  type Network,
  type UTxO,
} from "@lucid-evolution/lucid";

import { prepareCountedMembershipCarriage } from "../input-existence/count-carriage.js";
import type { PublishedProofChunk } from "../proof-chunk-carriage.js";
import type { ResolvedProverSigner } from "../runtime.js";
import { completeStep, finishStep, fundStep } from "../step-completion.js";
import { computationThreadOutputPredicate } from "../tx-layout.js";
import type { FaultProofWitnessReferenceScripts } from "../witness-reference-scripts.js";
import type { NativeScriptDecodingContracts } from "./contracts.js";
import {
  type buildNativeScriptDecodingStep02Evidence,
  nativeScriptDecodingBodyNetworkMismatch,
} from "./evidence.js";
import {
  nativeScriptDecodingStepLabel,
  nativeScriptDecodingSubmitError,
  requireNativeScriptDecodingReferenceScript,
} from "./submit-common.js";
import type { NativeScriptDecodingStep02Build } from "./submit-native-script-decoding-step-02.js";

const STEP_LABEL = nativeScriptDecodingStepLabel(1);

type Step02Evidence = Awaited<
  ReturnType<typeof buildNativeScriptDecodingStep02Evidence>
>;

/**
 * Arms 1–3 of `native_script_decoding/step_02`:
 * - Arm 1 (`OpenForced`): `PendingForced -> OpenedForced` (self-loop on step 02)
 * - Arm 2 (`StageEvent`): `BoundAccepted | OpenedForced -> StagedEvent` via
 *   carried counted membership (`phas` or `mpf_chunked_verify`, self-loop)
 * - Arm 3 (`FinishStep`): `StagedEvent -> step_03_open_subject` via carried
 *   counted membership (`phas` or `mpf_chunked_verify`), emitting either the
 *   15-field or 17-field `Constr 0` scan state.
 */
export const buildNativeScriptDecodingStep02Staged = async ({
  lucid,
  blueprint,
  network,
  contracts,
  signer,
  threadOutRef,
  threadUtxo,
  threadToken,
  bindState,
  header,
  evidence,
  scanState,
  publishedProofChunks = [],
  referenceScriptUtxo,
  witnessReferenceScripts,
}: {
  readonly lucid: LucidEvolution;
  readonly blueprint?: unknown;
  readonly network?: Network;
  readonly contracts: NativeScriptDecodingContracts;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly threadUtxo: UTxO;
  readonly threadToken: Readonly<{
    unit: string;
    fraudulentHeaderHash: string;
  }>;
  readonly bindState: NativeScriptDecodingStagedBindState;
  readonly header: Header;
  readonly evidence: Step02Evidence;
  readonly scanState: NativeScriptDecodingAnyScanThreadState;
  readonly publishedProofChunks?: readonly PublishedProofChunk[];
  readonly referenceScriptUtxo: UTxO;
  readonly witnessReferenceScripts?: FaultProofWitnessReferenceScripts;
}): Promise<NativeScriptDecodingStep02Build> => {
  const stepReference = requireNativeScriptDecodingReferenceScript({
    utxo: referenceScriptUtxo,
    expectedScriptHash: contracts.steps[1].spendingScriptHash,
    stepIndex: 1,
  });
  const threadAssets = {
    lovelace: threadUtxo.assets.lovelace ?? 0n,
    [threadToken.unit]: 1n,
  };

  if (bindState === "PendingForced") {
    if (publishedProofChunks.length > 0) {
      throw nativeScriptDecodingSubmitError(
        "step-02 OpenForced (Arm 1) carries forced_membership inline; published proof chunks apply to StageEvent or FinishStep.",
      );
    }
    if (evidence.forcedMembership === null) {
      throw nativeScriptDecodingSubmitError(
        "step-02 OpenForced requires the forced-transaction membership proof.",
      );
    }
    const leaf = evidence.forcedMembership.value;
    const subject = forcedVerdictSubject({
      transactionId: leaf.tx_id,
      sourceKey: evidence.forcedMembership.key,
      rejectionReason:
        leaf.verdict === "ForcedTxValid"
          ? null
          : leaf.verdict.ForcedTxInvalid.reason,
    });
    const bodyNetworkMismatch = nativeScriptDecodingBodyNetworkMismatch(
      Buffer.from(leaf.submitted_source.compact_cbor, "hex"),
      header,
    );
    const stagedBindState: NativeScriptDecodingStagedBindState = {
      OpenedForced: {
        subject,
        body_network_mismatch: bodyNetworkMismatch,
      },
    };
    const nextAddress = contracts.steps[1].spendingScriptAddress;
    const nextDatum = Data.to(
      { fraud_prover: signer.paymentKeyHash, data: stagedBindState },
      NativeScriptDecodingStep02StagedDatum,
    );
    const outputMatches = computationThreadOutputPredicate({
      address: nextAddress,
      datum: nextDatum,
      unit: threadToken.unit,
    });
    let resolvedLayout:
      | { readonly inputIndex: bigint; readonly outputIndex: bigint }
      | undefined;
    const redeemer = ((ctx) => {
      requireOwnSpendPurpose(ctx, threadUtxo, `${STEP_LABEL} open-forced`);
      const layout = {
        inputIndex: requireInputIndex(ctx, threadUtxo, STEP_LABEL),
        outputIndex: requireUniqueOutputIndex(
          ctx.outputs,
          outputMatches,
          `${STEP_LABEL} open-forced output`,
        ),
      };
      resolvedLayout = layout;
      return Data.to(
        {
          Continue: [
            {
              OpenForced: {
                input_index: layout.inputIndex,
                output_index: layout.outputIndex,
                header,
                forced_membership: forcedLeafMembershipV1(
                  evidence.forcedMembership!,
                ),
              },
            },
          ],
        },
        NativeScriptDecodingStep02StagedSpendRedeemer,
      );
    }) satisfies BuildTxWithRedeemer;
    const funding = await fundStep(lucid, { signer });
    const signed = await completeStep(
      funding.tx
        .collectFrom([threadUtxo], redeemer)
        .readFrom([stepReference])
        .pay.ToContract(
          nextAddress,
          { kind: "inline", value: nextDatum },
          threadAssets,
        ),
      funding,
    );
    if (resolvedLayout === undefined) {
      throw nativeScriptDecodingSubmitError(
        "BuildTxWithRedeemer did not resolve the step-02 OpenForced layout.",
      );
    }
    const transaction = finishStep(signed, {
      referenceScriptCandidates: [
        {
          role: "V1 fraud-proof native-script-decoding step-02",
          utxo: stepReference,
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
      thirdStepAddress: nextAddress,
      nextStage: "step02",
      stagedBindState,
      scanState,
      inputIndex: Number(resolvedLayout.inputIndex),
      outputIndex: Number(resolvedLayout.outputIndex),
    };
  }

  if (blueprint === undefined || network === undefined) {
    throw nativeScriptDecodingSubmitError(
      "step-02 StageEvent / FinishStep require blueprint and network for carried counted membership.",
    );
  }

  const isStageEvent =
    "BoundAccepted" in bindState || "OpenedForced" in bindState;
  if (!isStageEvent) {
    if (
      bindState.StagedEvent.step_index !==
      evidence.transitionStepMembership.value.step_index
    ) {
      throw nativeScriptDecodingSubmitError(
        "step-02 StagedEvent step_index differs from transition_step_membership.",
      );
    }
  }

  const eventCarriage = isStageEvent
    ? prepareCountedMembershipCarriage({
        witness: evidence.eventToStepMembership,
        keyBytes: Data.to(evidence.eventToStepMembership.key, EventKey),
        valueBytes: Data.to(
          evidence.eventToStepMembership.value,
          EventToStepValue,
        ),
        blueprint,
        network,
        baseReferenceInputs: [stepReference],
        publishedProofChunks,
        witnessReferenceScripts,
        label: `${STEP_LABEL} event membership`,
      })
    : undefined;
  const stepCarriage = isStageEvent
    ? undefined
    : prepareCountedMembershipCarriage({
        witness: evidence.transitionStepMembership,
        keyBytes: Data.to(evidence.transitionStepMembership.key),
        valueBytes: Data.to(
          evidence.transitionStepMembership.value,
          TransitionStep,
        ),
        blueprint,
        network,
        baseReferenceInputs: [stepReference],
        publishedProofChunks,
        witnessReferenceScripts,
        label: `${STEP_LABEL} transition membership`,
      });
  const carriage = eventCarriage ?? stepCarriage!;

  const stagedBindState: NativeScriptDecodingStagedBindState | undefined =
    isStageEvent
      ? {
          StagedEvent: {
            subject:
              "BoundAccepted" in bindState
                ? bindState.BoundAccepted.subject
                : bindState.OpenedForced.subject,
            step_index: evidence.eventToStepMembership.value.step_index,
            body_network_mismatch:
              "BoundAccepted" in bindState
                ? false
                : bindState.OpenedForced.body_network_mismatch,
          },
        }
      : undefined;

  const nextAddress = isStageEvent
    ? contracts.steps[1].spendingScriptAddress
    : contracts.steps[2].spendingScriptAddress;
  const nextDatum = isStageEvent
    ? Data.to(
        { fraud_prover: signer.paymentKeyHash, data: stagedBindState! },
        NativeScriptDecodingStep02StagedDatum,
      )
    : encodeNativeScriptDecodingScanStepDatum({
        fraud_prover: signer.paymentKeyHash,
        data: scanState,
      });
  const outputMatches = computationThreadOutputPredicate({
    address: nextAddress,
    datum: nextDatum,
    unit: threadToken.unit,
  });
  let resolvedLayout:
    | { readonly inputIndex: bigint; readonly outputIndex: bigint }
    | undefined;
  const redeemer = ((ctx) => {
    requireOwnSpendPurpose(ctx, threadUtxo, `${STEP_LABEL} staged`);
    const layout = {
      inputIndex: requireInputIndex(ctx, threadUtxo, STEP_LABEL),
      outputIndex: requireUniqueOutputIndex(
        ctx.outputs,
        outputMatches,
        `${STEP_LABEL} staged output`,
      ),
    };
    resolvedLayout = layout;
    const arm: NativeScriptDecodingStep02StagedArgs =
      eventCarriage !== undefined
        ? {
            StageEvent: {
              input_index: layout.inputIndex,
              output_index: layout.outputIndex,
              header,
              event_to_step_membership: eventCarriage.redeemer(ctx),
            },
          }
        : {
            FinishStep: {
              input_index: layout.inputIndex,
              output_index: layout.outputIndex,
              header,
              transition_step_membership: stepCarriage!.redeemer(ctx),
              chosen_outpoint_source_kind: scanState.outpoint_source_kind,
              chosen_outpoint_cursor: scanState.outpoint_cursor,
            },
          };
    return Data.to(
      { Continue: [arm] },
      NativeScriptDecodingStep02StagedSpendRedeemer,
    );
  }) satisfies BuildTxWithRedeemer;

  const funding = await fundStep(lucid, {
    signer,
    excluding: publishedProofChunks.map(({ utxo }) => utxo),
  });
  const base = funding.tx
    .collectFrom([threadUtxo], redeemer)
    .readFrom(carriage.referenceInputs)
    .pay.ToContract(
      nextAddress,
      { kind: "inline", value: nextDatum },
      threadAssets,
    );
  const signed = await completeStep(carriage.attachWithdrawal(base), funding);
  if (resolvedLayout === undefined) {
    throw nativeScriptDecodingSubmitError(
      "BuildTxWithRedeemer did not resolve the staged step-02 layout.",
    );
  }
  const transaction = finishStep(signed, {
    referenceScriptCandidates: [
      {
        role: "V1 fraud-proof native-script-decoding step-02",
        utxo: stepReference,
        expectedScript: contracts.steps[1].spendingScript,
      },
      ...carriage.referenceScriptCandidates,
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
    thirdStepAddress: nextAddress,
    nextStage: isStageEvent ? "step02" : "openSubject",
    ...(stagedBindState === undefined ? {} : { stagedBindState }),
    scanState,
    inputIndex: Number(resolvedLayout.inputIndex),
    outputIndex: Number(resolvedLayout.outputIndex),
  };
};
