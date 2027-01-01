import { asDataType } from "@al-ft/midgard-core/lucid-data";
import {
  forcedLeafMembershipV1,
  type ForcedTransactionSourceMembershipProof,
  requireInputIndex,
  requireOwnSpendPurpose,
  requireUniqueOutputIndex,
} from "@al-ft/midgard-sdk/core";
import {
  NativeScriptInvalidStep01SpendRedeemerSchema,
  NativeScriptInvalidStep02DatumSchema,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  type BuildTxWithRedeemer,
  Data,
  type LucidEvolution,
  type UTxO,
} from "@lucid-evolution/lucid";

import {
  requireLinearFaultReferenceScript,
  requireLinearFaultThreadUtxo,
} from "../linear-fault-family.js";
import { buildLinearFaultContinue } from "../linear-fault-submit.js";
import type { ResolvedProverSigner } from "../runtime.js";
import { requireInitialStepDatum } from "../step-support.js";
import { computationThreadOutputPredicate } from "../tx-layout.js";
import type { NativeScriptInvalidContracts } from "./contracts.js";

type NativeScriptInvalidStep01SpendRedeemer = Data.Static<
  typeof NativeScriptInvalidStep01SpendRedeemerSchema
>;
const NativeScriptInvalidStep01SpendRedeemer =
  asDataType<NativeScriptInvalidStep01SpendRedeemer>(
    NativeScriptInvalidStep01SpendRedeemerSchema,
  );
type NativeScriptInvalidStep02Datum = Data.Static<
  typeof NativeScriptInvalidStep02DatumSchema
>;
const NativeScriptInvalidStep02Datum =
  asDataType<NativeScriptInvalidStep02Datum>(
    NativeScriptInvalidStep02DatumSchema,
  );
type NativeScriptInvalidStep02State = NonNullable<
  NativeScriptInvalidStep02Datum["data"]
>;
type ForcedSource = Extract<
  NativeScriptInvalidStep01SpendRedeemer,
  { Continue: unknown }
>["Continue"][0]["source"];
type ForcedPayload = Omit<
  Extract<ForcedSource, { ForcedSource: unknown }>["ForcedSource"],
  "input_index" | "output_index" | "membership"
> & {
  readonly membership: ForcedTransactionSourceMembershipProof;
};

export const buildNativeScriptInvalidStep01Forced = async ({
  lucid,
  contracts,
  categoryId,
  signer,
  threadOutRef,
  state,
  forcedSource,
  referenceScriptUtxo,
}: {
  readonly lucid: LucidEvolution;
  readonly contracts: NativeScriptInvalidContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly state: NativeScriptInvalidStep02State;
  readonly forcedSource: ForcedPayload;
  readonly referenceScriptUtxo: UTxO;
}) => {
  if (
    state.subject.source_kind !== 1n ||
    (state.subject.direction !== 0n && state.subject.direction !== 1n)
  )
    throw new Error("nativeScriptInvalid: expected forced verdict subject");
  const { threadUtxo, threadToken } = await requireLinearFaultThreadUtxo({
    lucid,
    contracts,
    categoryId,
    stepIndex: 0,
    family: "nativeScriptInvalid",
    threadOutRef,
  });
  requireInitialStepDatum({ threadUtxo, signer });
  signer.selectWallet(lucid);
  const stepReference = requireLinearFaultReferenceScript({
    utxo: referenceScriptUtxo,
    expectedScriptHash: contracts.steps[0].spendingScriptHash,
    stepIndex: 0,
    family: "nativeScriptInvalid",
  });
  const datum = Data.to(
    { fraud_prover: signer.paymentKeyHash, data: state },
    NativeScriptInvalidStep02Datum,
  );
  const outputMatches = computationThreadOutputPredicate({
    address: contracts.steps[1].spendingScriptAddress,
    datum,
    unit: threadToken.unit,
  });
  let outputIndex: bigint | undefined;
  const redeemer = ((ctx) => {
    requireOwnSpendPurpose(
      ctx,
      threadUtxo,
      "native-script-invalid forced step-01",
    );
    outputIndex = requireUniqueOutputIndex(
      ctx.outputs,
      outputMatches,
      "native-script-invalid forced output",
    );
    return Data.to(
      {
        Continue: [
          {
            source: {
              ForcedSource: {
                ...forcedSource,
                membership: forcedLeafMembershipV1(forcedSource.membership),
                input_index: requireInputIndex(
                  ctx,
                  threadUtxo,
                  "native-script-invalid",
                ),
                output_index: outputIndex,
              },
            },
          },
        ],
      },
      NativeScriptInvalidStep01SpendRedeemer,
    );
  }) satisfies BuildTxWithRedeemer;
  const transaction = await buildLinearFaultContinue({
    lucid,
    signer,
    threadUtxo,
    threadUnit: threadToken.unit,
    stepReference,
    stepScript: contracts.steps[0].spendingScript,
    stepRole: "native-script-invalid forced step-01",
    nextAddress: contracts.steps[1].spendingScriptAddress,
    nextDatum: datum,
    redeemer,
  });
  if (outputIndex === undefined)
    throw new Error("nativeScriptInvalid: layout unresolved");
  return {
    transaction,
    nextThreadOutRef: `${transaction.txHash}#${outputIndex.toString()}`,
  };
};
