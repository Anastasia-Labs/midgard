import { type FaultProofFieldOpeningPlan } from "../field-opening.js";
import { type parseSubmitStep01TxInclusion } from "../step-support.js";
import {
  parseSubmitInputNoIdxInputsPreimage,
  type SubmitInputNoIdxInputsPreimage,
} from "../submit-input-no-idx-step-02.parse-submit-input-no-idx-inputs-preimage.js";
import {
  parseSubmitInputNoIdxOutputsPreimage,
  type SubmitInputNoIdxOutputsPreimage,
} from "../submit-input-no-idx-step-04.make-input-no-idx-step04-spend-redeemer.js";
import { type WorkflowJsonObject } from "./identity.js";
import {
  canonicalHex,
  canonicalNaturalString,
  EVEN_HEX,
  exactArtifactRecord,
  HEX_32,
  type NativeInclusionArtifact,
} from "./native-index-artifact.js";

export const INPUT_NO_IDX_ARTIFACT =
  "midgard-production-input-no-idx-artifact-v1" as const;

export type InputNoIdxArtifact = WorkflowJsonObject &
  Readonly<{
    schemaVersion: typeof INPUT_NO_IDX_ARTIFACT;
    headerHash: string;
    detectionId: string;
    position: number;
    badTx: NativeInclusionArtifact;
    producingTx: NativeInclusionArtifact;
    inputs: readonly Readonly<{ tx_id: string; output_index: string }>[];
    badInputsIndex: number;
    outputsPreimageCbor: readonly string[];
    badInputOutputIndex: string;
  }>;

export type AdmittedArtifact = Readonly<{
  artifact: InputNoIdxArtifact;
  badInclusion: ReturnType<typeof parseSubmitStep01TxInclusion>;
  producingInclusion: ReturnType<typeof parseSubmitStep01TxInclusion>;
  inputs: SubmitInputNoIdxInputsPreimage;
  outputs: SubmitInputNoIdxOutputsPreimage;
  inputFieldPlan: FaultProofFieldOpeningPlan;
  outputFieldPlan: FaultProofFieldOpeningPlan;
}>;

export const parseInputs = (
  value: unknown,
  badInputsIndex: number,
): Readonly<{
  json: readonly Readonly<{ tx_id: string; output_index: string }>[];
  parsed: SubmitInputNoIdxInputsPreimage;
}> => {
  if (!Array.isArray(value)) {
    throw new Error("input-no-idx artifact inputs must be an array");
  }
  const json = Object.freeze(
    value.map((entry, index) => {
      const parsed = exactArtifactRecord(
        entry,
        ["tx_id", "output_index"],
        `input-no-idx artifact input ${index.toString()}`,
      );
      return Object.freeze({
        tx_id: canonicalHex(parsed.tx_id, HEX_32, "input transaction id"),
        output_index: canonicalNaturalString(
          parsed.output_index,
          "input output index",
        ),
      });
    }),
  );
  return Object.freeze({
    json,
    parsed: parseSubmitInputNoIdxInputsPreimage({
      inputsPreimage: json,
      badInputsIndex,
    }),
  });
};

export const parseOutputCbors = (
  value: unknown,
): Readonly<{
  json: readonly string[];
  parsed: SubmitInputNoIdxOutputsPreimage;
}> => {
  if (!Array.isArray(value)) {
    throw new Error("input-no-idx artifact outputs must be an array");
  }
  const json = Object.freeze(
    value.map((item, index) =>
      canonicalHex(item, EVEN_HEX, `input-no-idx output ${index.toString()}`),
    ),
  );
  return Object.freeze({
    json,
    parsed: parseSubmitInputNoIdxOutputsPreimage({
      outputsPreimageCbor: json,
    }),
  });
};
