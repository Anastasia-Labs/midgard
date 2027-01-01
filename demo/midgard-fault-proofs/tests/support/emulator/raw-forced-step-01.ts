import {
  forcedLeafMembershipV1,
  type ForcedTransactionSourceMembershipProof,
  requireInputIndex,
  requireOwnSpendPurpose,
  requireUniqueOutputIndex,
} from "@al-ft/midgard-sdk/core";
import {
  type BuildTxWithRedeemer,
  Data,
  type LucidEvolution,
  type UTxO,
} from "@lucid-evolution/lucid";

import {
  type LinearFaultContracts,
  requireLinearFaultReferenceScript,
  requireLinearFaultThreadUtxo,
} from "../../../src/linear-fault-family.js";
import { buildLinearFaultContinue } from "../../../src/linear-fault-submit.js";
import type { ResolvedProverSigner } from "../../../src/runtime.js";
import { computationThreadOutputPredicate } from "../../../src/tx-layout.js";
import { buildAndSubmitTransaction } from "../submit-steps.js";

/** A linear-fault thread at one step, the prover that drives it and its
 * family's deployed step scripts. */
type RawStepCommon = Readonly<{
  lucid: LucidEvolution;
  contracts: LinearFaultContracts;
  categoryId: string;
  signer: ResolvedProverSigner;
  threadOutRef: string;
  referenceScriptUtxo: UTxO;
}>;

/**
 * A raw continuation: the exact datum, redeemer and successor the test asks
 * for reach the validator, so every substitution is refused on chain rather
 * than by an off-chain builder guard.
 */
export const continueRaw = async ({
  common,
  family,
  stepIndex,
  nextAddress,
  nextDatum,
  redeemerSchema,
  args,
  carriageUtxos = [],
  extraReferenceInputs = [],
}: {
  readonly common: RawStepCommon;
  readonly family: string;
  readonly stepIndex: number;
  readonly nextAddress: string;
  readonly nextDatum: string;
  readonly redeemerSchema: unknown;
  readonly args: (
    inputIndex: bigint,
    outputIndex: bigint,
  ) => Record<string, unknown>;
  readonly carriageUtxos?: readonly UTxO[];
  readonly extraReferenceInputs?: readonly UTxO[];
}) => {
  const { lucid, contracts, categoryId, signer, threadOutRef } = common;
  const { threadUtxo, threadToken } = await requireLinearFaultThreadUtxo({
    lucid,
    contracts,
    categoryId,
    family,
    stepIndex,
    threadOutRef,
  });
  const role = `raw step ${(stepIndex + 1).toString().padStart(2, "0")}`;
  const stepReference = requireLinearFaultReferenceScript({
    utxo: common.referenceScriptUtxo,
    expectedScriptHash: contracts.steps[stepIndex]!.spendingScriptHash,
    family,
    stepIndex,
  });
  const outputMatches = computationThreadOutputPredicate({
    address: nextAddress,
    datum: nextDatum,
    unit: threadToken.unit,
  });
  let outputIndex: bigint | undefined;
  const redeemer = ((ctx) => {
    requireOwnSpendPurpose(ctx, threadUtxo, role);
    const inputIndex = requireInputIndex(ctx, threadUtxo, role);
    outputIndex = requireUniqueOutputIndex(ctx.outputs, outputMatches, role);
    return Data.to(
      { Continue: [args(inputIndex, outputIndex)] } as never,
      redeemerSchema as never,
    );
  }) satisfies BuildTxWithRedeemer;
  const txHash = await buildAndSubmitTransaction(buildLinearFaultContinue, {
    lucid,
    signer,
    threadUtxo,
    threadUnit: threadToken.unit,
    stepReference,
    stepScript: contracts.steps[stepIndex]!.spendingScript,
    stepRole: role,
    nextAddress,
    nextDatum,
    redeemer,
    carriageUtxos,
    extraReferenceInputs,
    awaitConfirmation: true,
  });
  if (outputIndex === undefined) throw new Error(`${role}: no layout`);
  return { txHash, nextThreadOutRef: `${txHash}#${outputIndex.toString()}` };
};

export const datumOf = (
  common: RawStepCommon,
  data: unknown,
  schema: unknown,
) =>
  Data.to(
    { fraud_prover: common.signer.paymentKeyHash, data } as never,
    schema as never,
  );

/**
 * A forced-source step 01 carrying exactly the caller's next datum and
 * family coordinate, with none of the production builder's off-chain
 * classification, so a refusal comes from the step 01 validator.
 */
export const submitRawForcedStep01 = async ({
  lucid,
  family,
  contracts,
  categoryId,
  signer,
  threadOutRef,
  nextDatum,
  forcedSource,
  coordinate,
  redeemerSchema,
  referenceScriptUtxo,
}: {
  readonly lucid: LucidEvolution;
  readonly family: string;
  readonly contracts: LinearFaultContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly nextDatum: string;
  readonly forcedSource: Readonly<Record<string, unknown>>;
  /** The family's coordinate field, e.g. `{ input_index: 1n }`. */
  readonly coordinate: Readonly<Record<string, bigint>>;
  readonly redeemerSchema: unknown;
  readonly referenceScriptUtxo: UTxO;
}) =>
  await continueRaw({
    common: {
      lucid,
      contracts,
      categoryId,
      signer,
      threadOutRef,
      referenceScriptUtxo,
    },
    family,
    stepIndex: 0,
    nextAddress: contracts.steps[1]!.spendingScriptAddress,
    nextDatum,
    redeemerSchema,
    args: (inputIndex, outputIndex) => ({
      source: {
        ForcedSource: {
          ...forcedSource,
          membership: forcedLeafMembershipV1(
            forcedSource.membership as ForcedTransactionSourceMembershipProof,
          ),
          input_index: inputIndex,
          output_index: outputIndex,
        },
      },
      ...coordinate,
    }),
  });
