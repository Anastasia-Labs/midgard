/** Complete `executionSourceScriptDecoding` replay of one block: every forced
 * rejection recorded with a native script decoding arm is planned through the
 * prover's verdict. The on-chain terminal checks only the bound forced leaf's
 * recorded reason (tags 35/36/37), so replay inspects the forced leaf directly
 * without opening field preimages or the predecessor ledger. */
import { computeMidgardNativeTxId } from "@al-ft/midgard-core";
import { decodeMidgardForcedTxCompact } from "@al-ft/midgard-core/codec/forced";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import { Data } from "@lucid-evolution/lucid";

import { directPurposeArtifactFamily } from "../direct-purpose-family/artifact-family.js";
import {
  directPurposeEventKey,
  type DirectPurposeSourceCoordinate,
  unlessUnopened,
} from "../direct-purpose-family/replay-support.js";
import type { DirectScriptMaterial } from "../direct-script-derivation/material.js";
import type { CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import type { Ledger } from "../ledger-store/index.js";
import { forcedTxFromCoreCompact } from "../step-support.js";
import type { TransitionTraceReconstruction } from "../transition-trace/reconstruct.js";
import { eventKeyFingerprint } from "../transition-trace/reconstruct.transition-trace-reconstruction.js";
import {
  buildEventToStepMembershipProof,
  buildIndexedTraceProof,
  requireEventToStepEntry,
  requireTraceEntry,
} from "../transition-trace/witnesses.build-source-membership-proof.js";
import { eventSubject } from "../workflow/detection-subject.js";
import { collectReplayFindings } from "../workflow/replay-prerequisite.js";
import {
  executionSourceScriptDecodingDetection,
  requireConvictingExecutionSourceScriptDecodingProof,
} from "./prover.js";

/** Violation id of each recorded arm. */
const VIOLATION_IDS: Readonly<Record<string, string>> = {
  ExecutionNativeScriptMalformed: "execution-native-script-malformed",
  ExecutionNativeScriptNodeLimit: "execution-native-script-node-limit",
  ExecutionNativeScriptDepthLimit: "execution-native-script-depth-limit",
};

export type ExecutionSourceScriptDecodingCoordinate =
  DirectPurposeSourceCoordinate;

const recordedArm = (verdict: SDK.OperatorVerdict | undefined) => {
  if (verdict === undefined || verdict === "ForcedTxValid") return null;
  const arm = SDK.rejectionReasonArmOf(verdict.ForcedTxInvalid.reason);
  return SDKFraudProof.EXECUTION_SOURCE_SCRIPT_DECODING_ARMS.includes(arm)
    ? arm
    : null;
};

/** `<violation id>:<source kind>:<source index>`. */
export const executionSourceScriptDecodingDetectionId = (
  violationId: string,
  coordinate: ExecutionSourceScriptDecodingCoordinate,
): string =>
  `${violationId}:${coordinate.sourceKind.toString()}:${coordinate.sourceIndex.toString()}`;

/** The planned finding at one coordinate, or `null` when it does not
 * convict. */
export const prepareExecutionSourceScriptDecodingReplay = async ({
  current,
  coordinate,
}: {
  readonly current: TransitionTraceReconstruction;
  readonly predecessor?: Ledger;
  readonly coordinate: ExecutionSourceScriptDecodingCoordinate;
}) => {
  if (coordinate.sourceKind !== 1) return null;
  const entry = current.forcedTransactions[coordinate.sourceIndex];
  const arm = recordedArm(entry?.value.verdict);
  const eventKey = directPurposeEventKey(current, coordinate);
  if (entry === undefined || arm === null || eventKey === null) return null;
  const violationId = VIOLATION_IDS[arm]!;
  return await unlessUnopened(async () => {
    const fingerprint = eventKeyFingerprint(eventKey);
    const event = requireEventToStepEntry(current, eventKey);
    const step = requireTraceEntry(current, event.value.step_index).value;
    if (
      step.schema_version !== 1n ||
      step.step_index !== event.value.step_index ||
      eventKeyFingerprint(step.event_key) !== fingerprint ||
      step.phase !== "ForcedTransaction"
    )
      throw new Error(
        "executionSourceScriptDecoding: selected event/transition differs",
      );
    const compactCbor = entry.value.submitted_source.compact_cbor;
    const compactBytes = Buffer.from(compactCbor, "hex");
    const compact = decodeMidgardForcedTxCompact(compactBytes);
    const transactionId = computeMidgardNativeTxId(compact).toString("hex");
    if (entry.value.tx_id !== transactionId)
      throw new Error(
        "executionSourceScriptDecoding: forced source custody differs",
      );
    const verdict = entry.value.verdict;
    const subject = SDKFraudProof.forcedVerdictSubject({
      transactionId,
      sourceKey: entry.key,
      rejectionReason:
        verdict === "ForcedTxValid" ? null : verdict.ForcedTxInvalid.reason,
    });
    const bound: SDKFraudProof.DirectScriptBound = {
      subject,
      compact_cbor: compactCbor,
      network_order_context: SDKFraudProof.networkOrderContext(
        forcedTxFromCoreCompact(compact),
        current.header,
      ),
      event_pre_root: step.pre_utxos_root,
    };
    const sourceBound: SDKFraudProof.DirectScriptSourceBound = {
      subject,
      header: current.header,
      compact_cbor: compactCbor,
    };
    const material: DirectScriptMaterial = {
      sourceBound,
      bound,
      material: undefined as unknown as DirectScriptMaterial["material"],
      resolvedInputs: {
        byKey: new Map(),
        proof: async () => {
          throw new Error(
            "executionSourceScriptDecoding opens no ledger inputs",
          );
        },
      },
      eventKey,
      stepIndex: step.step_index,
      bindings: async () => ({
        eventMembership: await buildEventToStepMembershipProof({
          reconstruction: current,
          eventKey,
        }),
        transitionMembership: await buildIndexedTraceProof({
          reconstruction: current,
          stepIndex: step.step_index,
        }),
      }),
      fields: [],
      eventKeyCbor: Data.to(eventKey, SDK.EventKey),
    };
    return executionSourceScriptDecodingDetection(material) === null
      ? null
      : {
          coordinate,
          eventKey,
          material,
          violationId,
          detectionId: executionSourceScriptDecodingDetectionId(
            violationId,
            coordinate,
          ),
        };
  });
};

export const detectExecutionSourceScriptDecodingReplay = async ({
  block,
  predecessor,
}: {
  readonly block: CanonicalBlockEvidence;
  readonly predecessor?: Ledger;
}) => {
  const current = block.reconstruction;
  const candidates: ExecutionSourceScriptDecodingCoordinate[] = [];
  for (const [sourceIndex, entry] of current.forcedTransactions.entries())
    if (recordedArm(entry.value.verdict) !== null)
      candidates.push({ sourceKind: 1, sourceIndex });
  return collectReplayFindings(candidates, async (coordinate) => {
    const prepared = await prepareExecutionSourceScriptDecodingReplay({
      current,
      coordinate,
      ...(predecessor === undefined ? {} : { predecessor }),
    });
    return prepared === null
      ? null
      : {
          ...eventSubject(prepared.eventKey),
          detectionId: prepared.detectionId,
          headerHash: block.headerHash,
          violationId: prepared.violationId,
          position: BigInt(coordinate.sourceIndex),
          diagnostic:
            "the forced rejection records a native script decoding reason the protocol limits cannot produce",
          prepared,
        };
  });
};

/** The `executionSourceScriptDecoding` workflow artifact: the retained
 * payload, the predecessor ledger and the coordinate, re-planned on every
 * admission. */
export const EXECUTION_SOURCE_SCRIPT_DECODING_ARTIFACT_FAMILY =
  directPurposeArtifactFamily({
    label: "executionSourceScriptDecoding",
    artifactVersion:
      "midgard-execution-source-script-decoding-workflow-artifact-v2",
    prepare: prepareExecutionSourceScriptDecodingReplay,
    detect: detectExecutionSourceScriptDecodingReplay,
    prove: (admitted, _contracts, prover) =>
      requireConvictingExecutionSourceScriptDecodingProof({
        material: admitted.material,
        prover,
      }),
  });
