import {
  computeHash32,
  MIDGARD_MAX_TRANSACTION_AGGREGATE_FIELD_BYTES,
} from "@al-ft/midgard-core";
import {
  type ForcedInclusionTxV1,
  forcedLeafMembershipV1,
  type Header,
  type OutputReference,
  requireInputIndex,
  requireOwnSpendPurpose,
  requireUniqueOutputIndex,
  type RootMembershipProof,
} from "@al-ft/midgard-sdk/core";
import {
  FieldPreimageLengthStep02Datum,
  FieldPreimageLengthStep02DatumSchema,
  FieldPreimageLengthStep02ForcedOversizedStartRedeemerSchema,
  FieldPreimageLengthStep02ForcedOversizedStepRedeemerSchema,
  type FieldPreimageLengthStep02OversizedBlake2bState,
  FieldPreimageLengthStep03DatumSchema,
  forcedVerdictSubject,
  initialBlake2b256ChainingValue,
} from "@al-ft/midgard-sdk/fraud-proof";
import { type BuildTxWithRedeemer, Data } from "@lucid-evolution/lucid";

import { claimedReasonReachesPhase } from "../evidence/claimed-coordinate.js";
import { completeStep, finishStep, fundStep } from "../step-completion.js";
import { computationThreadOutputPredicate } from "../tx-layout.js";
import type { ManifestBoundFieldPreimageLengthConfig } from "./config.js";
import { planFieldPreimageLengthOversizedBlake2bBatch } from "./submit-lucid.prove-oversized-accepted.js";
import {
  type FieldPreimageLengthForcedDispatchBuild,
  LABEL,
  requireReference,
  requireThread,
} from "./submit-lucid.submit-field-preimage-length-cancel.js";
import type { PreparedFieldPreimageLengthWorkflow } from "./workflow.js";

type ForcedMembership = RootMembershipProof<
  OutputReference,
  ForcedInclusionTxV1
>;

export type FieldPreimageLengthOversizedForcedBuild =
  FieldPreimageLengthForcedDispatchBuild &
    Readonly<{
      completedStep02: boolean;
      oversizedBlake2bState?: FieldPreimageLengthStep02OversizedBlake2bState;
    }>;

const allowsForcedOversizedReason = (
  reason: NonNullable<
    ReturnType<typeof forcedVerdictSubject>["rejection_reason"]
  >,
  fieldIndex: number,
): boolean => {
  if (typeof reason !== "string" && "FieldPreimageLengthMismatch" in reason) {
    return BigInt(fieldIndex) < reason.FieldPreimageLengthMismatch.field_index;
  }
  return claimedReasonReachesPhase(reason, { body_network_mismatch: true }, 1);
};

/**
 * Builds one hop of `field_preimage_length_mismatch/step_02_forced` Arm 3
 * (`ProveOversizedForced`): Start from `PendingForced` (7-field `Constr 3`
 * redeemer), Step/Finish from `OversizedBlake2bState` (3-field `Constr 3`
 * redeemer).
 */
export const buildFieldPreimageLengthOversizedForced = async ({
  config,
  threadOutRef,
  header,
  membership,
  prepared,
  blake2bBatchBytes,
}: {
  readonly config: ManifestBoundFieldPreimageLengthConfig;
  readonly threadOutRef: string;
  readonly header: Header;
  readonly membership: ForcedMembership;
  readonly prepared: PreparedFieldPreimageLengthWorkflow;
  readonly blake2bBatchBytes?: number;
}): Promise<FieldPreimageLengthOversizedForcedBuild> => {
  const preimage = Buffer.from(prepared.preimageHex, "hex");
  if (preimage.length <= MIDGARD_MAX_TRANSACTION_AGGREGATE_FIELD_BYTES) {
    throw new Error(
      `${LABEL}: ProveOversizedForced requires actualLength > ${String(MIDGARD_MAX_TRANSACTION_AGGREGATE_FIELD_BYTES)}`,
    );
  }
  if (prepared.transactionId !== membership.value.tx_id) {
    throw new Error(`${LABEL}: forced leaf differs from admitted evidence`);
  }
  const verdict = membership.value.verdict;
  const rejectionReason =
    verdict === "ForcedTxValid" ? null : verdict.ForcedTxInvalid.reason;
  if (
    rejectionReason !== null &&
    !allowsForcedOversizedReason(rejectionReason, prepared.fieldIndex)
  ) {
    throw new Error(
      `${LABEL}: ProveOversizedForced requires ForcedTxValid or a strictly later forced rejection reason`,
    );
  }
  const expectedCommitment = computeHash32(preimage).toString("hex");
  const { threadUtxo, threadToken, step } = await requireThread({
    config,
    threadOutRef,
    stepIndex: 2,
  });
  if (threadUtxo.datum == null) {
    throw new Error(`${LABEL}: forced step-02 thread is missing datum`);
  }
  const currentDatum = Data.from(
    threadUtxo.datum,
    FieldPreimageLengthStep02Datum,
  );
  if (currentDatum.fraud_prover !== config.signer.paymentKeyHash) {
    throw new Error(`${LABEL}: forced step-02 fraud_prover mismatch`);
  }
  const currentState = currentDatum.data;
  const isStart = currentState === "PendingForced";
  const existing =
    currentState !== null &&
    typeof currentState === "object" &&
    "OversizedBlake2bState" in currentState
      ? currentState.OversizedBlake2bState
      : null;
  if (!isStart && existing === null) {
    throw new Error(
      `${LABEL}: forced step-02 datum must be PendingForced or OversizedBlake2bState`,
    );
  }
  if (existing !== null) {
    if (
      existing.field_index !== BigInt(prepared.fieldIndex) ||
      existing.declared_length !== BigInt(prepared.declaredLength) ||
      existing.total_length !== BigInt(preimage.length) ||
      existing.expected_commitment !== expectedCommitment
    ) {
      throw new Error(
        `${LABEL}: OversizedBlake2bState does not match prepared forced field evidence`,
      );
    }
  }
  const subject =
    existing?.subject ??
    forcedVerdictSubject({
      transactionId: membership.value.tx_id,
      sourceKey: membership.key,
      rejectionReason,
    });
  const hop = planFieldPreimageLengthOversizedBlake2bBatch({
    preimage,
    chainingValue: isStart
      ? initialBlake2b256ChainingValue()
      : Buffer.from(existing!.chaining_value, "hex"),
    cursor: isStart ? 0 : Number(existing!.cursor),
    batchBytes: blake2bBatchBytes,
  });
  if (hop.isFinal && hop.digest?.toString("hex") !== expectedCommitment) {
    throw new Error(
      `${LABEL}: ProveOversizedForced final Blake2b-256 digest mismatch`,
    );
  }
  const terminal = config.contracts.fieldPreimageLengthMismatch.steps[3];
  const nextOversizedState:
    | FieldPreimageLengthStep02OversizedBlake2bState
    | undefined = hop.isFinal
    ? undefined
    : {
        subject,
        field_index: BigInt(prepared.fieldIndex),
        declared_length: BigInt(prepared.declaredLength),
        expected_commitment: expectedCommitment,
        chaining_value: hop.nextChainingValue.toString("hex"),
        cursor: BigInt(hop.nextCursor),
        total_length: BigInt(preimage.length),
      };
  const nextAddress = hop.isFinal
    ? terminal.spendingScriptAddress
    : step.spendingScriptAddress;
  const nextDatum = hop.isFinal
    ? Data.to(
        {
          fraud_prover: config.signer.paymentKeyHash,
          data: {
            subject,
            field_index: BigInt(prepared.fieldIndex),
            declared_length: BigInt(prepared.declaredLength),
            actual_length: BigInt(preimage.length),
          },
        } as never,
        FieldPreimageLengthStep03DatumSchema as never,
      )
    : Data.to(
        {
          fraud_prover: config.signer.paymentKeyHash,
          data: { OversizedBlake2bState: nextOversizedState! },
        } as never,
        FieldPreimageLengthStep02DatumSchema as never,
      );
  const outputMatches = computationThreadOutputPredicate({
    address: nextAddress,
    datum: nextDatum,
    unit: threadToken.unit,
  });
  let layout:
    | { readonly inputIndex: bigint; readonly outputIndex: bigint }
    | undefined;
  const redeemer = ((ctx) => {
    requireOwnSpendPurpose(ctx, threadUtxo, `${LABEL} oversized forced`);
    layout = {
      inputIndex: requireInputIndex(ctx, threadUtxo, LABEL),
      outputIndex: requireUniqueOutputIndex(
        ctx.outputs,
        outputMatches,
        `${LABEL} oversized forced output`,
      ),
    };
    if (isStart) {
      return Data.to(
        {
          Continue: [
            {
              input_index: layout.inputIndex,
              output_index: layout.outputIndex,
              header,
              membership: forcedLeafMembershipV1(membership),
              field_index: BigInt(prepared.fieldIndex),
              total_length: BigInt(preimage.length),
              batch_bytes: hop.batch.toString("hex"),
            },
          ],
        } as never,
        FieldPreimageLengthStep02ForcedOversizedStartRedeemerSchema as never,
      );
    }
    return Data.to(
      {
        Continue: [
          {
            input_index: layout.inputIndex,
            output_index: layout.outputIndex,
            batch_bytes: hop.batch.toString("hex"),
          },
        ],
      } as never,
      FieldPreimageLengthStep02ForcedOversizedStepRedeemerSchema as never,
    );
  }) satisfies BuildTxWithRedeemer;
  const reference = requireReference({
    utxo: config.referenceScripts.step02Forced,
    expectedHash: step.spendingScriptHash,
    role: "forced step-02",
  });
  const funding = await fundStep(config.lucid, { signer: config.signer });
  const signed = await completeStep(
    funding.tx
      .collectFrom([threadUtxo], redeemer)
      .pay.ToContract(
        nextAddress,
        { kind: "inline", value: nextDatum },
        {
          lovelace: threadUtxo.assets.lovelace ?? 0n,
          [threadToken.unit]: 1n,
        },
      )
      .readFrom([reference]),
    funding,
  );
  if (layout === undefined) throw new Error(`${LABEL}: layout did not resolve`);
  const resolved = layout;
  const transaction = finishStep(signed, {
    referenceScriptCandidates: [
      {
        role: "V1 field-preimage-length forced step-02",
        utxo: reference,
        expectedScript: step.spendingScript,
      },
    ],
  });
  return {
    transaction,
    nextThreadOutRef: `${transaction.txHash}#${resolved.outputIndex.toString()}`,
    computationThreadUnit: threadToken.unit,
    inputIndex: Number(resolved.inputIndex),
    outputIndex: Number(resolved.outputIndex),
    completedStep02: hop.isFinal,
    ...(nextOversizedState === undefined
      ? {}
      : { oversizedBlake2bState: nextOversizedState }),
  };
};
