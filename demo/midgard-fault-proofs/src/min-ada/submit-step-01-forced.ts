import { asDataType } from "@al-ft/midgard-core/lucid-data";
import {
  forcedLeafMembershipV1,
  type ForcedTransactionSourceMembershipProof,
} from "@al-ft/midgard-sdk/core";
import {
  requireInputIndex,
  requireOwnSpendPurpose,
  requireUniqueOutputIndex,
} from "@al-ft/midgard-sdk/core";
import { proofThreadDirectionOfForcedLeaf } from "@al-ft/midgard-sdk/fraud-proof";
import {
  MinAdaStep01SpendRedeemerSchema,
  MinAdaStep02DatumSchema,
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
import type { MinAdaContracts } from "./contracts.js";

type MinAdaStep01SpendRedeemer = Data.Static<
  typeof MinAdaStep01SpendRedeemerSchema
>;
const MinAdaStep01SpendRedeemer = asDataType<MinAdaStep01SpendRedeemer>(
  MinAdaStep01SpendRedeemerSchema,
);
type MinAdaStep02Datum = Data.Static<typeof MinAdaStep02DatumSchema>;
const MinAdaStep02Datum = asDataType<MinAdaStep02Datum>(
  MinAdaStep02DatumSchema,
);
type MinAdaStep02State = NonNullable<MinAdaStep02Datum["data"]>;
type ForcedPayload = Omit<
  NonNullable<
    Extract<
      MinAdaStep01SpendRedeemer,
      { Continue: unknown }
    >["Continue"][0]["forced_source"]
  >,
  "input_index" | "output_index" | "membership"
> & {
  readonly membership: ForcedTransactionSourceMembershipProof;
};

export const buildMinAdaStep01Forced = async ({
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
  readonly contracts: MinAdaContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly state: MinAdaStep02State;
  readonly forcedSource: ForcedPayload;
  readonly referenceScriptUtxo: UTxO;
}) => {
  const leaf = forcedSource.membership.value;
  const leafDirection = proofThreadDirectionOfForcedLeaf(leaf);
  const compoundDirBAllowed = (() => {
    if (state.direction !== 0n || leaf.verdict === "ForcedTxValid") {
      return false;
    }
    const claimedIndex = state.fault.output_index;
    if (claimedIndex < 0n) return false;
    const reason = leaf.verdict.ForcedTxInvalid.reason;
    if (reason === "ValueNotPreserved") return true;
    if (typeof reason === "string") return false;
    if ("OutputBelowMinAda" in reason) {
      return claimedIndex < reason.OutputBelowMinAda.output_index;
    }
    if ("OutputAssetAccumulationLimit" in reason) {
      return (
        claimedIndex <= reason.OutputAssetAccumulationLimit.output_index &&
        reason.OutputAssetAccumulationLimit.asset_index >= 0n
      );
    }
    if ("MintAssetAccumulationLimit" in reason) {
      return reason.MintAssetAccumulationLimit.mint_index >= 0n;
    }
    return false;
  })();
  if (
    state.source_kind !== 1n ||
    (state.direction !== 0n && state.direction !== 1n) ||
    (state.direction !== leafDirection && !compoundDirBAllowed)
  )
    throw new Error("minAda: expected an exact forced verdict subject");
  const { threadUtxo, threadToken } = await requireLinearFaultThreadUtxo({
    lucid,
    contracts,
    categoryId,
    stepIndex: 0,
    family: "minAda",
    threadOutRef,
  });
  requireInitialStepDatum({ threadUtxo, signer });
  signer.selectWallet(lucid);
  const stepReference = requireLinearFaultReferenceScript({
    utxo: referenceScriptUtxo,
    expectedScriptHash: contracts.steps[0].spendingScriptHash,
    stepIndex: 0,
    family: "minAda",
  });
  const datum = Data.to(
    { fraud_prover: signer.paymentKeyHash, data: state },
    MinAdaStep02Datum,
  );
  const outputMatches = computationThreadOutputPredicate({
    address: contracts.steps[1].spendingScriptAddress,
    datum,
    unit: threadToken.unit,
  });
  let outputIndex: bigint | undefined;
  const redeemer = ((ctx) => {
    requireOwnSpendPurpose(ctx, threadUtxo, "min-ada forced step-01");
    outputIndex = requireUniqueOutputIndex(
      ctx.outputs,
      outputMatches,
      "min-ada forced output",
    );
    return Data.to(
      {
        Continue: [
          {
            fault: state.fault,
            tx_inclusion: null,
            forced_source: {
              ...forcedSource,
              membership: forcedLeafMembershipV1(forcedSource.membership),
              input_index: requireInputIndex(ctx, threadUtxo, "min-ada"),
              output_index: outputIndex,
            },
          },
        ],
      },
      MinAdaStep01SpendRedeemer,
    );
  }) satisfies BuildTxWithRedeemer;
  const transaction = await buildLinearFaultContinue({
    lucid,
    signer,
    threadUtxo,
    threadUnit: threadToken.unit,
    stepReference,
    stepScript: contracts.steps[0].spendingScript,
    stepRole: "min-ada forced step-01",
    nextAddress: contracts.steps[1].spendingScriptAddress,
    nextDatum: datum,
    redeemer,
  });
  if (outputIndex === undefined) throw new Error("minAda: layout unresolved");
  return {
    transaction,
    nextThreadOutRef: `${transaction.txHash}#${outputIndex.toString()}`,
  };
};
