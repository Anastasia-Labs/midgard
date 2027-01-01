import {
  requireInputIndex,
  requireOwnSpendPurpose,
  requireUniqueOutputIndex,
} from "@al-ft/midgard-sdk/core";
import { proofThreadDirectionOfForcedLeaf } from "@al-ft/midgard-sdk/fraud-proof";
import {
  NetworkIdForcedStepDatum,
  NetworkIdStep01SpendRedeemerSchema,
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
import type { PreparedNetworkIdAcceptedForced } from "./accepted-forced.js";
import {
  NETWORK_ID_CATEGORY_LABEL,
  type NetworkIdContracts,
} from "./contracts.js";
import type { PreparedNetworkIdWrongfulRejection } from "./wrongful-rejection.js";

export const buildNetworkIdForcedStep01 = async ({
  lucid,
  contracts,
  categoryId,
  signer,
  threadOutRef,
  prepared,
  referenceScriptUtxo,
}: {
  readonly lucid: LucidEvolution;
  readonly contracts: NetworkIdContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly prepared:
    | PreparedNetworkIdWrongfulRejection
    | PreparedNetworkIdAcceptedForced;
  readonly referenceScriptUtxo: UTxO;
}) => {
  if (prepared.expectedNetworkId !== contracts.expectedNetworkId)
    throw new Error("networkId: forced evidence targets another deployment");
  // A rejected leaf travels as the `ForcedNetworkIdMismatch` marker; an
  // accepted one carries its own body or output claim to the forced door.
  const fault = prepared.fault;
  if (
    (proofThreadDirectionOfForcedLeaf(
      prepared.forcedSource.membership.value,
    ) ===
      1n) !==
      (fault === "ForcedNetworkIdMismatch") ||
    (typeof fault === "object" &&
      (!("OutputNetwork" in fault) || fault.OutputNetwork.output_index < 0n))
  )
    throw new Error("networkId: forced claim does not match its verdict");
  const { threadUtxo, threadToken } = await requireLinearFaultThreadUtxo({
    family: NETWORK_ID_CATEGORY_LABEL,
    lucid,
    contracts,
    categoryId,
    stepIndex: 0,
    threadOutRef,
  });
  requireInitialStepDatum({ threadUtxo, signer });
  signer.selectWallet(lucid);
  const stepReference = requireLinearFaultReferenceScript({
    family: NETWORK_ID_CATEGORY_LABEL,
    utxo: referenceScriptUtxo,
    expectedScriptHash: contracts.steps[0].spendingScriptHash,
    stepIndex: 0,
  });
  const forcedStep = contracts.forcedStep;
  if (forcedStep === undefined)
    throw new Error("networkId: forced binding step is not deployed");
  // The forced door authenticates this claim as its input state; step 01
  // refuses any other successor state (see `pass_forced_claim` on chain).
  const datum = Data.to(
    { fraud_prover: signer.paymentKeyHash, data: fault },
    NetworkIdForcedStepDatum,
  );
  const outputMatches = computationThreadOutputPredicate({
    address: forcedStep.spendingScriptAddress,
    datum,
    unit: threadToken.unit,
  });
  let outputIndex: bigint | undefined;
  const redeemer = ((ctx) => {
    requireOwnSpendPurpose(ctx, threadUtxo, "network-id forced step-01");
    outputIndex = requireUniqueOutputIndex(
      ctx.outputs,
      outputMatches,
      "network-id forced step-01 output",
    );
    return Data.to(
      {
        Continue: [
          {
            tx_inclusion: null,
            forced_source: {
              input_index: requireInputIndex(
                ctx,
                threadUtxo,
                "network-id forced step-01",
              ),
              output_index: outputIndex,
            },
            fault,
          },
        ],
      } as never,
      NetworkIdStep01SpendRedeemerSchema as never,
    );
  }) satisfies BuildTxWithRedeemer;
  const transaction = await buildLinearFaultContinue({
    lucid,
    signer,
    threadUtxo,
    threadUnit: threadToken.unit,
    stepReference,
    stepScript: contracts.steps[0].spendingScript,
    stepRole: "network-id step-01 forced",
    nextAddress: forcedStep.spendingScriptAddress,
    nextDatum: datum,
    redeemer,
  });
  if (outputIndex === undefined)
    throw new Error("networkId: forced step-01 layout unresolved");
  return {
    transaction,
    nextThreadOutRef: `${transaction.txHash}#${outputIndex.toString()}`,
  };
};
