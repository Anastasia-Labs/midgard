import { type MidgardTxInput } from "@al-ft/midgard-sdk/core";
import {
  encodeMidgardTxInputCanonical,
  type FieldOpening,
  NATIVE_SCRIPT_DECODING_CLASS_PENDING,
  NATIVE_SCRIPT_DECODING_DIRECTION_WRONGFUL_REJECTION,
  NATIVE_SCRIPT_DECODING_REFUSAL_CLASS_MALFORMED,
  type NativeScriptDecodingAnyScanThreadState,
  nativeScriptDecodingOpenedSubjectState,
  NativeScriptDecodingStep03OpenSubjectSpendRedeemer,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  Data,
  type LucidEvolution,
  type RedeemerContext,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  type FaultProofTurn,
  isPrerequisiteTurn,
} from "../fault-proof-turn.js";
import { planFaultProofFieldOpening } from "../field-opening.plan-fault-proof-field-opening.js";
import {
  faultProofFieldOpening,
  publishFaultProofFieldCarriage,
} from "../field-opening.publish-fault-proof-field-carriage.js";
import { type ResolvedProverSigner } from "../runtime.js";
import type { ProofMaterialsAccess } from "../workflow/proof-materials-view.js";
import type { NativeScriptDecodingContracts } from "./contracts.js";
import {
  classifyNativeScriptDecodingOutOfDomainFace,
  NativeScriptDecodingOutOfDomainFaces,
  nativeScriptDecodingSubjectFieldIndex,
} from "./evidence.js";
import {
  nativeScriptDecodingSubmitError,
  requireNativeScriptDecodingThreadUtxo,
} from "./submit-common.js";
import {
  advanceStep03Thread,
  BIND_DESCRIPTOR_INDEX,
  type NativeScriptDecodingStep03Build,
  OPEN_SUBJECT_INDEX,
  OPEN_SUBJECT_LABEL,
  requirePreOpenState,
  requireStep03State,
  STEP_04_INDEX,
  step03Result,
} from "./submit-native-script-decoding-step-03.advance-step03-thread.js";

// ## OpenSubject

export const buildNativeScriptDecodingStep03OpenSubject = async ({
  lucid,
  contracts,
  categoryId,
  signer,
  threadOutRef,
  nativeTxCompactCbor,
  subjectFieldInputs,
  publishCarriage = false,
  publishedCarriageUtxos,
  certificateUtxo,
  referenceScriptUtxo,
  materials,
}: {
  readonly lucid: LucidEvolution;
  readonly contracts: NativeScriptDecodingContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  /** Required whenever the accusation names a real field and non-negative ordinal. */
  readonly nativeTxCompactCbor?: string;
  readonly subjectFieldInputs?: readonly MidgardTxInput[];
  readonly publishCarriage?: boolean;
  readonly publishedCarriageUtxos?: readonly UTxO[];
  readonly certificateUtxo?: UTxO;
  readonly referenceScriptUtxo: UTxO;
  /** The workflow's view of its proof-materials address, on a workflow. */
  readonly materials?: ProofMaterialsAccess;
}): Promise<FaultProofTurn<NativeScriptDecodingStep03Build>> => {
  const { threadUtxo, threadToken } =
    await requireNativeScriptDecodingThreadUtxo({
      lucid,
      contracts,
      categoryId,
      stepIndex: OPEN_SUBJECT_INDEX,
      threadOutRef,
    });
  const state = requireStep03State({
    threadUtxo,
    signer,
    stepIndex: OPEN_SUBJECT_INDEX,
  });
  requirePreOpenState(state);

  const face = classifyNativeScriptDecodingOutOfDomainFace({
    outpointSourceKind: state.outpoint_source_kind,
    outpointCursor: state.outpoint_cursor,
    itemCount:
      subjectFieldInputs === undefined
        ? null
        : BigInt(subjectFieldInputs.length),
  });
  if (
    face !== null &&
    (state.direction !== NATIVE_SCRIPT_DECODING_DIRECTION_WRONGFUL_REJECTION ||
      state.scan_reason_class === NATIVE_SCRIPT_DECODING_CLASS_PENDING)
  ) {
    throw nativeScriptDecodingSubmitError(
      "an out-of-domain accusation can close only for direct direction B.",
    );
  }

  const needsOpening =
    face === null || face === NativeScriptDecodingOutOfDomainFaces.CountFace;
  let subjectFieldOpeningFor: ((ctx: RedeemerContext) => FieldOpening) | null =
    null;
  let carriageUtxos: readonly UTxO[] = [];
  if (needsOpening) {
    if (nativeTxCompactCbor === undefined || subjectFieldInputs === undefined) {
      throw nativeScriptDecodingSubmitError(
        "the accused pair names a field and non-negative ordinal; supply its compact transaction and complete field items.",
      );
    }
    const fieldIndex = nativeScriptDecodingSubjectFieldIndex(
      state.outpoint_source_kind,
    );
    const planned = planFaultProofFieldOpening({
      anchorSourceKind: state.source_kind === 1n ? 1n : 0n,
      fieldIndex,
      anchorTxId: state.verified_tx_id,
      nativeTxCompactCbor,
      itemCbors: subjectFieldInputs.map(encodeMidgardTxInputCanonical),
      owner: signer.paymentKeyHash,
      publish: publishCarriage,
      label: `${OPEN_SUBJECT_LABEL} subject field`,
    });
    signer.selectWallet(lucid);
    const published =
      publishedCarriageUtxos ??
      (await publishFaultProofFieldCarriage({
        materials,
        lucid,
        signer,
        planned,
        publisherAddress: signer.proofMaterialsAddress,
        label: `${OPEN_SUBJECT_LABEL} subject field`,
      }));
    if (isPrerequisiteTurn(published)) return published;
    subjectFieldOpeningFor = (ctx) =>
      faultProofFieldOpening({
        planned,
        referenceInputs: ctx.referenceInputs,
        certificatePolicyId: contracts.fieldPreimageCertificatePolicyId,
        label: `${OPEN_SUBJECT_LABEL} subject field`,
      });
    carriageUtxos = [
      ...published,
      ...(certificateUtxo === undefined ? [] : [certificateUtxo]),
    ];
  }

  let nextState: NativeScriptDecodingAnyScanThreadState;
  let destinationAddress: string;
  if (face === null) {
    if (subjectFieldInputs === undefined) {
      throw nativeScriptDecodingSubmitError(
        "an in-domain subject requires the complete field item list.",
      );
    }
    const subjectOutpoint = subjectFieldInputs[Number(state.outpoint_cursor)];
    if (subjectOutpoint === undefined) {
      throw nativeScriptDecodingSubmitError(
        "the accused ordinal is not present in the supplied field.",
      );
    }
    const outpointKeyCbor = Buffer.from(
      encodeMidgardTxInputCanonical(subjectOutpoint),
    ).toString("hex");
    nextState = await Effect.runPromise(
      nativeScriptDecodingOpenedSubjectState({
        state,
        outpointKeyBytes: outpointKeyCbor,
        outputIndex: subjectOutpoint.output_index,
      }),
    );
    destinationAddress =
      contracts.steps[BIND_DESCRIPTOR_INDEX].spendingScriptAddress;
  } else {
    nextState = {
      ...state,
      refusal_class: NATIVE_SCRIPT_DECODING_REFUSAL_CLASS_MALFORMED,
    };
    destinationAddress = contracts.steps[STEP_04_INDEX].spendingScriptAddress;
  }

  const openingFor = subjectFieldOpeningFor;
  const { transaction, layout } = await advanceStep03Thread({
    lucid,
    contracts,
    signer,
    threadUtxo,
    threadUnit: threadToken.unit,
    destinationAddress,
    nextState,
    spendingStepIndex: OPEN_SUBJECT_INDEX,
    buildRedeemer: (resolved, ctx) =>
      Data.to(
        {
          Continue: [
            {
              input_index: resolved.inputIndex,
              output_index: resolved.outputIndex,
              subject_field_opening: openingFor?.(ctx) ?? null,
            },
          ],
        },
        NativeScriptDecodingStep03OpenSubjectSpendRedeemer,
      ),
    carriageUtxos,
    referenceScriptUtxo,
  });
  return step03Result({
    transaction,
    layout,
    signer,
    threadOutRef,
    threadToken,
    destinationAddress,
    scanState: nextState,
  });
};
