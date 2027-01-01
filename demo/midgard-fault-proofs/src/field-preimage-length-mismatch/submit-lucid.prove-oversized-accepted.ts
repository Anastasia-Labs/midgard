import {
  computeHash32,
  MIDGARD_BLAKE2B_256_BLOCK_BYTES,
  MIDGARD_MAX_TRANSACTION_AGGREGATE_FIELD_BYTES,
} from "@al-ft/midgard-core";
import {
  requireInputIndex,
  requireOwnSpendPurpose,
  requireUniqueOutputIndex,
} from "@al-ft/midgard-sdk/core";
import {
  acceptedVerdictSubject,
  compressBlake2b256Blocks,
  FieldPreimageLengthStep02AcceptedOversizedStepRedeemerSchema,
  FieldPreimageLengthStep02AcceptedRedeemerSchema,
  FieldPreimageLengthStep02Datum,
  FieldPreimageLengthStep02DatumSchema,
  type FieldPreimageLengthStep02OversizedBlake2bState,
  FieldPreimageLengthStep03DatumSchema,
  initialBlake2b256ChainingValue,
} from "@al-ft/midgard-sdk/fraud-proof";
import { type BuildTxWithRedeemer, Data } from "@lucid-evolution/lucid";

import { completeStep, finishStep, fundStep } from "../step-completion.js";
import { computationThreadOutputPredicate } from "../tx-layout.js";
import type { ManifestBoundFieldPreimageLengthConfig } from "./config.js";
import {
  type FieldPreimageLengthForcedDispatchBuild,
  LABEL,
  requireReference,
  requireThread,
} from "./submit-lucid.submit-field-preimage-length-cancel.js";
import type { PreparedFieldPreimageLengthWorkflow } from "./workflow.js";

/** Safe default per-hop byte batch for Arm 1 (`ProveOversizedAccepted`) Blake2b-256 loop. */
export const FIELD_PREIMAGE_LENGTH_OVERSIZED_BLAKE2B_DEFAULT_BATCH_BYTES = 256;

/** Plans one Arm 1 (`ProveOversizedAccepted`) Blake2b-256 hop over an oversized `> 32,768 B` preimage. */
export const planFieldPreimageLengthOversizedBlake2bBatch = ({
  preimage,
  chainingValue,
  cursor,
  batchBytes = FIELD_PREIMAGE_LENGTH_OVERSIZED_BLAKE2B_DEFAULT_BATCH_BYTES,
}: {
  readonly preimage: Uint8Array;
  readonly chainingValue: Uint8Array;
  readonly cursor: number;
  readonly batchBytes?: number;
}): Readonly<{
  batch: Buffer;
  nextChainingValue: Buffer;
  nextCursor: number;
  isFinal: boolean;
  digest: Buffer | null;
}> => {
  if (
    !Number.isSafeInteger(batchBytes) ||
    batchBytes <= 0 ||
    batchBytes % MIDGARD_BLAKE2B_256_BLOCK_BYTES !== 0
  ) {
    throw new Error(
      `${LABEL}: batchBytes must be a positive multiple of ${String(MIDGARD_BLAKE2B_256_BLOCK_BYTES)}`,
    );
  }
  if (preimage.length <= MIDGARD_MAX_TRANSACTION_AGGREGATE_FIELD_BYTES) {
    throw new Error(
      `${LABEL}: Arm 1 ProveOversizedAccepted requires preimage > ${String(MIDGARD_MAX_TRANSACTION_AGGREGATE_FIELD_BYTES)} bytes`,
    );
  }
  const remaining = preimage.length - cursor;
  const take = Math.min(remaining, batchBytes);
  const batch = Buffer.from(preimage.subarray(cursor, cursor + take));
  const compressed = compressBlake2b256Blocks({
    chainingValue,
    cursor,
    totalLength: preimage.length,
    batchBytes: batch,
  });
  return Object.freeze({
    batch,
    nextChainingValue: compressed.chainingValue,
    nextCursor: compressed.cursor,
    isFinal: compressed.cursor === preimage.length,
    digest: compressed.digest,
  });
};

/** Output of one oversized hop: the next step-02 state, or step-03 once final. */
export const nextFieldPreimageLengthOversizedOutput = ({
  config,
  step,
  prepared,
  subject,
  expectedCommitment,
  totalLength,
  hop,
}: {
  readonly config: ManifestBoundFieldPreimageLengthConfig;
  readonly step: Awaited<ReturnType<typeof requireThread>>["step"];
  readonly prepared: PreparedFieldPreimageLengthWorkflow;
  readonly subject: FieldPreimageLengthStep02OversizedBlake2bState["subject"];
  readonly expectedCommitment: string;
  readonly totalLength: number;
  readonly hop: ReturnType<typeof planFieldPreimageLengthOversizedBlake2bBatch>;
}) => {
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
        total_length: BigInt(totalLength),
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
            actual_length: BigInt(totalLength),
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
  return { nextAddress, nextDatum };
};

/**
 * Builds one hop of `field_preimage_length_mismatch/step_02_accepted` Arm 1
 * (`ProveOversizedAccepted`): Start from `BoundSource` (5-field redeemer),
 * Step/Finish from `OversizedBlake2bState` (3-field redeemer).
 */
export const buildFieldPreimageLengthOversizedAccepted = async ({
  config,
  threadOutRef,
  prepared,
}: {
  readonly config: ManifestBoundFieldPreimageLengthConfig;
  readonly threadOutRef: string;
  readonly prepared: PreparedFieldPreimageLengthWorkflow;
}): Promise<FieldPreimageLengthForcedDispatchBuild> => {
  if (prepared.direction !== "wrongfulAcceptance") {
    throw new Error(
      `${LABEL}: ProveOversizedAccepted requires wrongfulAcceptance evidence`,
    );
  }
  const preimage = Buffer.from(prepared.preimageHex, "hex");
  if (preimage.length <= MIDGARD_MAX_TRANSACTION_AGGREGATE_FIELD_BYTES) {
    throw new Error(
      `${LABEL}: ProveOversizedAccepted requires actualLength > ${String(MIDGARD_MAX_TRANSACTION_AGGREGATE_FIELD_BYTES)}`,
    );
  }
  const expectedCommitment = computeHash32(preimage).toString("hex");
  const { threadUtxo, threadToken, step } = await requireThread({
    config,
    threadOutRef,
    stepIndex: 1,
  });
  if (threadUtxo.datum == null) {
    throw new Error(`${LABEL}: accepted step-02 thread is missing datum`);
  }
  const currentDatum = Data.from(
    threadUtxo.datum,
    FieldPreimageLengthStep02Datum,
  );
  if (currentDatum.fraud_prover !== config.signer.paymentKeyHash) {
    throw new Error(`${LABEL}: accepted step-02 fraud_prover mismatch`);
  }
  const currentState = currentDatum.data;
  if (
    currentState === null ||
    currentState === "PendingForced" ||
    typeof currentState !== "object"
  ) {
    throw new Error(
      `${LABEL}: accepted step-02 datum must be BoundSource or OversizedBlake2bState`,
    );
  }
  const isStart = "BoundSource" in currentState;
  const existing =
    "OversizedBlake2bState" in currentState
      ? currentState.OversizedBlake2bState
      : null;
  if (existing !== null) {
    if (
      existing.field_index !== BigInt(prepared.fieldIndex) ||
      existing.declared_length !== BigInt(prepared.declaredLength) ||
      existing.total_length !== BigInt(preimage.length) ||
      existing.expected_commitment !== expectedCommitment
    ) {
      throw new Error(
        `${LABEL}: OversizedBlake2bState does not match prepared field evidence`,
      );
    }
  }
  const subject = isStart
    ? currentState.BoundSource.subject
    : (existing?.subject ?? acceptedVerdictSubject(prepared.transactionId));
  const hop = planFieldPreimageLengthOversizedBlake2bBatch({
    preimage,
    chainingValue: isStart
      ? initialBlake2b256ChainingValue()
      : Buffer.from(existing!.chaining_value, "hex"),
    cursor: isStart ? 0 : Number(existing!.cursor),
  });
  if (hop.isFinal && hop.digest?.toString("hex") !== expectedCommitment) {
    throw new Error(
      `${LABEL}: ProveOversizedAccepted final Blake2b-256 digest mismatch`,
    );
  }
  const { nextAddress, nextDatum } = nextFieldPreimageLengthOversizedOutput({
    config,
    step,
    prepared,
    subject,
    expectedCommitment,
    totalLength: preimage.length,
    hop,
  });
  const outputMatches = computationThreadOutputPredicate({
    address: nextAddress,
    datum: nextDatum,
    unit: threadToken.unit,
  });
  let layout:
    | { readonly inputIndex: bigint; readonly outputIndex: bigint }
    | undefined;
  const redeemer = ((ctx) => {
    requireOwnSpendPurpose(ctx, threadUtxo, `${LABEL} oversized accepted`);
    layout = {
      inputIndex: requireInputIndex(ctx, threadUtxo, LABEL),
      outputIndex: requireUniqueOutputIndex(
        ctx.outputs,
        outputMatches,
        `${LABEL} oversized output`,
      ),
    };
    if (isStart) {
      return Data.to(
        {
          Continue: [
            {
              ProveOversizedAccepted: {
                input_index: layout.inputIndex,
                output_index: layout.outputIndex,
                field_index: BigInt(prepared.fieldIndex),
                total_length: BigInt(preimage.length),
                batch_bytes: hop.batch.toString("hex"),
              },
            },
          ],
        } as never,
        FieldPreimageLengthStep02AcceptedRedeemerSchema as never,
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
      FieldPreimageLengthStep02AcceptedOversizedStepRedeemerSchema as never,
    );
  }) satisfies BuildTxWithRedeemer;
  const reference = requireReference({
    utxo: config.referenceScripts.step02Accepted,
    expectedHash: step.spendingScriptHash,
    role: "accepted step-02",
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
        role: "V1 field-preimage-length accepted step-02",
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
  };
};
