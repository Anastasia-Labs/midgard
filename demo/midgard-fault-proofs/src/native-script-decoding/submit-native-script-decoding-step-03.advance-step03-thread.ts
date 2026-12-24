import {
  buildMidgardBoundedItem,
  MIDGARD_LEDGER_OUTPUT_FIELD_INDEX,
} from "@al-ft/midgard-core";
import {
  requireInputIndex,
  requireOwnSpendPurpose,
  requireUniqueOutputIndex,
} from "@al-ft/midgard-sdk/core";
import type { NativeScriptDecodingAnyScanThreadState } from "@al-ft/midgard-sdk/fraud-proof";
import {
  decodeNativeScriptDecodingScanStepDatum,
  encodeNativeScriptDecodingScanStepDatum,
  NATIVE_SCRIPT_DECODING_CLASS_PENDING,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  type BuildTxWithRedeemer,
  type LucidEvolution,
  type RedeemerContext,
  type UTxO,
} from "@lucid-evolution/lucid";

import { outRefLabel, type ResolvedProverSigner } from "../runtime.js";
import { completeStep, finishStep, fundStep } from "../step-completion.js";
import { computationThreadOutputPredicate } from "../tx-layout.js";
import { type LocallyEvaluatedTransaction } from "../workflow/transaction-boundary.js";
import type { NativeScriptDecodingContracts } from "./contracts.js";
import {
  nativeScriptDecodingStepLabel,
  nativeScriptDecodingSubmitError,
  requireNativeScriptDecodingReferenceScript,
} from "./submit-common.js";

export const OPEN_SUBJECT_INDEX = 2 as const;

export const BIND_DESCRIPTOR_INDEX = 3 as const;

export const ADVANCE_OR_CLOSE_INDEX = 4 as const;

export const STEP_04_INDEX = 5 as const;

export const OPEN_SUBJECT_LABEL =
  nativeScriptDecodingStepLabel(OPEN_SUBJECT_INDEX);

export type NativeScriptDecodingStep03Build = {
  readonly transaction: LocallyEvaluatedTransaction;
  readonly walletSource: string;
  readonly proverAddress: string;
  readonly fraudProver: string;
  readonly threadOutRef: string;
  readonly nextThreadOutRef: string;
  readonly fraudulentHeaderHash: string;
  readonly computationThreadUnit: string;
  /** Where the thread now sits: step-03's own address, or step-04's. */
  readonly destinationAddress: string;
  /** The `ScanThreadStateV1` (15-field or 17-field compound) the thread now carries. */
  readonly scanState: NativeScriptDecodingAnyScanThreadState;
  readonly inputIndex: number;
  readonly outputIndex: number;
};

// ## Shared plumbing

type Step03Layout = {
  readonly inputIndex: bigint;
  readonly outputIndex: bigint;
};

export const requireStep03State = ({
  threadUtxo,
  signer,
  stepIndex,
}: {
  readonly threadUtxo: UTxO;
  readonly signer: ResolvedProverSigner;
  readonly stepIndex: 2 | 3 | 4;
}): NativeScriptDecodingAnyScanThreadState => {
  const label = nativeScriptDecodingStepLabel(stepIndex);
  if (threadUtxo.datum == null) {
    throw nativeScriptDecodingSubmitError(
      `thread UTxO ${outRefLabel(threadUtxo)} at ${label} has no inline datum.`,
    );
  }
  const datum = decodeNativeScriptDecodingScanStepDatum(threadUtxo.datum);
  if (datum.fraud_prover !== signer.paymentKeyHash) {
    throw nativeScriptDecodingSubmitError(
      `${label} thread names fraud prover ${datum.fraud_prover}, not the signing wallet ${signer.paymentKeyHash}.`,
    );
  }
  if (datum.data === null) {
    throw nativeScriptDecodingSubmitError(
      `${label} thread datum carries no step state.`,
    );
  }
  return datum.data;
};

export const requirePreOpenState = (
  state: NativeScriptDecodingAnyScanThreadState,
): void => {
  if (
    state.machine_state_hash !== "" ||
    state.refusal_class !== NATIVE_SCRIPT_DECODING_CLASS_PENDING ||
    state.outpoint_key_hash !== ""
  ) {
    throw nativeScriptDecodingSubmitError(
      "OpenSubject runs exactly once on step-02's sentinel state.",
    );
  }
};

export const requireOpenedState = (
  state: NativeScriptDecodingAnyScanThreadState,
): void => {
  if (
    state.outpoint_key_hash === "" ||
    state.output_index < 0n ||
    state.machine_state_hash !== "" ||
    state.refusal_class !== NATIVE_SCRIPT_DECODING_CLASS_PENDING
  ) {
    throw nativeScriptDecodingSubmitError(
      "BindDescriptor requires an opened, unbound subject state.",
    );
  }
};

export const requireBoundPendingState = (
  state: NativeScriptDecodingAnyScanThreadState,
): void => {
  if (
    state.machine_state_hash === "" ||
    state.refusal_class !== NATIVE_SCRIPT_DECODING_CLASS_PENDING
  ) {
    throw nativeScriptDecodingSubmitError(
      "only a bound, unclassed machine scans; the thread state disagrees.",
    );
  }
};

/**
 * Rebuilds the reference-script item's bounded-item commitment and refuses
 * bytes that are not the frozen anchor's — a substituted item would make
 * every chunk proof fail on-chain.
 */
export const requireAnchoredItemBytes = ({
  itemBytes,
  itemIndex,
  totalLength,
  itemCommitmentHex,
}: {
  readonly itemBytes: Uint8Array;
  readonly itemIndex: number;
  readonly totalLength: bigint;
  readonly itemCommitmentHex: string;
}): void => {
  if (BigInt(itemBytes.length) !== totalLength) {
    throw nativeScriptDecodingSubmitError(
      `the supplied reference-script item is ${itemBytes.length.toString()} bytes, but the frozen anchor commits ${totalLength.toString()}.`,
    );
  }
  const rebuilt = buildMidgardBoundedItem({
    fieldIndex: MIDGARD_LEDGER_OUTPUT_FIELD_INDEX,
    itemIndex,
    bytes: itemBytes,
  });
  if (rebuilt.commitment.toString("hex") !== itemCommitmentHex) {
    throw nativeScriptDecodingSubmitError(
      "the supplied reference-script item bytes do not rebuild the frozen item commitment.",
    );
  }
};

/**
 * The common thread-advancement transaction: fee input, thread spend with a
 * layout-resolving redeemer, the advanced state paid to `destinationAddress`,
 * carriage (if any) read as reference inputs, and the step-script
 * sourcing.
 */
export const advanceStep03Thread = async ({
  lucid,
  contracts,
  signer,
  threadUtxo,
  threadUnit,
  destinationAddress,
  nextState,
  spendingStepIndex,
  buildRedeemer,
  carriageUtxos,
  referenceScriptUtxo,
}: {
  readonly lucid: LucidEvolution;
  readonly contracts: NativeScriptDecodingContracts;
  readonly signer: ResolvedProverSigner;
  readonly threadUtxo: UTxO;
  readonly threadUnit: string;
  readonly destinationAddress: string;
  readonly nextState: NativeScriptDecodingAnyScanThreadState;
  readonly spendingStepIndex: 2 | 3 | 4;
  /** The redeemer, given the resolved layout and the builder context. */
  readonly buildRedeemer: (
    layout: Step03Layout,
    ctx: RedeemerContext,
  ) => string;
  readonly carriageUtxos: readonly UTxO[];
  readonly referenceScriptUtxo: UTxO;
}): Promise<{
  readonly transaction: LocallyEvaluatedTransaction;
  readonly layout: Step03Layout;
}> => {
  const stepLabel = nativeScriptDecodingStepLabel(spendingStepIndex);
  const funding = await fundStep(lucid, {
    signer,
    excluding: carriageUtxos,
  });
  const nextDatum = encodeNativeScriptDecodingScanStepDatum({
    fraud_prover: signer.paymentKeyHash,
    data: nextState,
  });
  const outputMatches = computationThreadOutputPredicate({
    address: destinationAddress,
    datum: nextDatum,
    unit: threadUnit,
  });
  let resolvedLayout: Step03Layout | undefined;
  const redeemer = ((ctx) => {
    requireOwnSpendPurpose(ctx, threadUtxo, stepLabel);
    const layout: Step03Layout = {
      inputIndex: requireInputIndex(ctx, threadUtxo, stepLabel),
      outputIndex: requireUniqueOutputIndex(
        ctx.outputs,
        outputMatches,
        `${stepLabel} output`,
      ),
    };
    resolvedLayout = layout;
    return buildRedeemer(layout, ctx);
  }) satisfies BuildTxWithRedeemer;
  const threadAssets = {
    lovelace: threadUtxo.assets.lovelace ?? 0n,
    [threadUnit]: 1n,
  };

  const referenceInputs = [
    ...carriageUtxos,
    requireNativeScriptDecodingReferenceScript({
      utxo: referenceScriptUtxo,
      expectedScriptHash: contracts.steps[spendingStepIndex].spendingScriptHash,
      stepIndex: spendingStepIndex,
    }),
  ];
  const withInputs = funding.tx.collectFrom([threadUtxo], redeemer);
  const withReferences =
    referenceInputs.length === 0
      ? withInputs
      : withInputs.readFrom(referenceInputs);
  const paid = withReferences.pay.ToContract(
    destinationAddress,
    { kind: "inline", value: nextDatum },
    threadAssets,
  );
  const tx = paid;

  const signed = await completeStep(tx, funding);
  if (resolvedLayout === undefined) {
    throw nativeScriptDecodingSubmitError(
      "BuildTxWithRedeemer did not resolve the step-03 layout.",
    );
  }
  const referenceRole =
    spendingStepIndex === OPEN_SUBJECT_INDEX
      ? "V1 fraud-proof native-script-decoding step-03 open-subject"
      : spendingStepIndex === BIND_DESCRIPTOR_INDEX
        ? "V1 fraud-proof native-script-decoding step-03 bind-descriptor"
        : "V1 fraud-proof native-script-decoding step-03 advance-or-close";
  const transaction = finishStep(signed, {
    referenceScriptCandidates: [
      {
        role: referenceRole,
        utxo: referenceScriptUtxo,
        expectedScript: contracts.steps[spendingStepIndex].spendingScript,
      },
    ],
  });
  return { transaction, layout: resolvedLayout };
};

export const step03Result = ({
  transaction,
  layout,
  signer,
  threadOutRef,
  threadToken,
  destinationAddress,
  scanState,
}: {
  readonly transaction: LocallyEvaluatedTransaction;
  readonly layout: Step03Layout;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly threadToken: {
    readonly unit: string;
    readonly fraudulentHeaderHash: string;
  };
  readonly destinationAddress: string;
  readonly scanState: NativeScriptDecodingAnyScanThreadState;
}): NativeScriptDecodingStep03Build => ({
  transaction,
  walletSource: signer.source,
  proverAddress: signer.address,
  fraudProver: signer.paymentKeyHash,
  threadOutRef,
  nextThreadOutRef: `${transaction.txHash}#${layout.outputIndex.toString()}`,
  fraudulentHeaderHash: threadToken.fraudulentHeaderHash,
  computationThreadUnit: threadToken.unit,
  destinationAddress,
  scanState,
  inputIndex: Number(layout.inputIndex),
  outputIndex: Number(layout.outputIndex),
});
