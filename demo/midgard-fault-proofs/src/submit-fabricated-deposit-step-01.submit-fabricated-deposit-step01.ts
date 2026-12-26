import { replacePlutusConstrFieldCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import {
  getLinkedListNodeViewFromUTxO,
  getStateQueueNodeFromStateQueueDatum,
  HUB_ORACLE_ASSET_NAME,
  requireInputIndex,
  requireOwnSpendPurpose,
  requireReferenceInputIndex,
  requireUniqueOutputIndex,
} from "@al-ft/midgard-sdk/core";
import {
  FabricatedDepositStep01CarriedSpendRedeemer,
  FabricatedDepositStep01SpendRedeemer,
  FabricatedDepositStep02Datum,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  type BuildTxWithRedeemer,
  credentialToAddress,
  Data,
  type LucidEvolution,
  type Network,
  scriptHashToCredential,
  toUnit,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  type FabricatedEventLeafCarriage,
  prepareFabricatedEventArm1Carriage,
} from "./fabricated-event-arm1-carriage.js";
import { fabricatedProofValidity } from "./fabricated-proof-validity.js";
import { requireFabricatedReferenceScript } from "./fabricated-reference-script.js";
import type { PublishedProofChunk } from "./proof-chunk-carriage.js";
import {
  fetchUtxoByOutRef,
  outRefLabel,
  parseOutRef,
  requireSingletonUtxo,
  type ResolvedProverSigner,
  resolveFraudulentHeaderHash,
} from "./runtime.js";
import { completeStep, fundStep } from "./step-completion.js";
import { finishStep } from "./step-completion.js";
import {
  requireComputationThreadToken,
  requireInitialStepDatum,
} from "./step-support.js";
import type { FabricatedDepositStep01Build } from "./submit-fabricated-deposit-step-01.derive-fabricated-deposit-step01-handoff.js";
import {
  canUseFabricatedDepositStep01InlineArm,
  deriveFabricatedDepositStep01CarriedHandoff,
  deriveFabricatedDepositStep01Handoff,
  FABRICATED_DEPOSIT_CATEGORY_LABEL,
  type FabricatedDepositContracts,
  type FabricatedDepositStep01Layout,
  type SubmitFabricatedDepositInclusion,
} from "./submit-fabricated-deposit-step-01.derive-fabricated-deposit-step01-handoff.js";
import { computationThreadOutputPredicate } from "./tx-layout.js";
import type { FaultProofWitnessReferenceScripts } from "./witness-reference-scripts.js";
import { workflowReferenceScript } from "./workflow/transaction-boundary.js";

export const buildFabricatedDepositStep01 = async ({
  lucid,
  contracts,
  network,
  signer,
  threadOutRef,
  stateQueueBlockOutRef,
  depositInclusion,
  referenceScriptUtxo,
  valueCarriage,
  publishedProofChunks = [],
  blueprint,
  witnessReferenceScripts,
  now = Date.now,
}: {
  readonly now?: () => number;
  readonly lucid: LucidEvolution;
  readonly contracts: FabricatedDepositContracts;
  readonly network: Network;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly stateQueueBlockOutRef: string;
  readonly depositInclusion: SubmitFabricatedDepositInclusion;
  readonly referenceScriptUtxo: UTxO;
  /** Optional Arm 1 leaf value carriage (`InlineValueBytes` | `RefChunkValueBytes` | `RefInlineData`). */
  readonly valueCarriage?: FabricatedEventLeafCarriage;
  /** Optional published MPF proof chunks verified via `mpf_chunked_verify` on Arm 1. */
  readonly publishedProofChunks?: readonly PublishedProofChunk[];
  /** Blueprint containing `mpf_chunked_verify.verify.withdraw` when `publishedProofChunks` is non-empty. */
  readonly blueprint?: unknown;
  /** Witness reference scripts (required for `mpf_chunked_verify` when `publishedProofChunks` is non-empty). */
  readonly witnessReferenceScripts?: FaultProofWitnessReferenceScripts;
}): Promise<FabricatedDepositStep01Build> => {
  const parsedThreadOutRef = parseOutRef(threadOutRef, "--thread-out-ref");
  const parsedStateQueueBlockOutRef = parseOutRef(
    stateQueueBlockOutRef,
    "--state-queue-block-out-ref",
  );
  const [threadUtxo, hubOracleUtxo, stateQueueBlockUtxo] = await Promise.all([
    fetchUtxoByOutRef({
      lucid,
      outRef: parsedThreadOutRef,
      label: "fabricated-deposit step-01 computation-thread UTxO",
    }),
    requireSingletonUtxo({
      lucid,
      address: credentialToAddress(
        network,
        scriptHashToCredential(contracts.hubOraclePolicyId),
      ),
      unit: toUnit(contracts.hubOraclePolicyId, HUB_ORACLE_ASSET_NAME),
      label: "hub oracle",
    }),
    fetchUtxoByOutRef({
      lucid,
      outRef: parsedStateQueueBlockOutRef,
      label: "state-queue block UTxO",
    }),
  ]);
  if (threadUtxo.address !== contracts.steps[0].spendingScriptAddress) {
    throw new Error(
      `Thread UTxO ${outRefLabel(threadUtxo)} is not locked at fabricated-deposit step 01.`,
    );
  }
  const threadToken = requireComputationThreadToken({
    utxo: threadUtxo,
    computationThreadPolicyId: contracts.computationThread.policyId,
    categoryId: contracts.categoryId,
    categoryLabel: FABRICATED_DEPOSIT_CATEGORY_LABEL,
  });
  requireInitialStepDatum({ threadUtxo, signer });
  const stateQueueHeaderHash = resolveFraudulentHeaderHash({
    stateQueuePolicyId: contracts.stateQueuePolicyId,
    fraudulentBlockUtxo: stateQueueBlockUtxo,
  });
  if (stateQueueHeaderHash !== threadToken.fraudulentHeaderHash) {
    throw new Error(
      `State-queue block header hash ${stateQueueHeaderHash} does not match computation-thread header hash ${threadToken.fraudulentHeaderHash}.`,
    );
  }

  const stateQueueNodeView = await Effect.runPromise(
    getLinkedListNodeViewFromUTxO(stateQueueBlockUtxo),
  );
  const stateQueueNode = await Effect.runPromise(
    getStateQueueNodeFromStateQueueDatum(stateQueueNodeView),
  );
  const header = stateQueueNode.header;
  const useArm1 =
    valueCarriage !== undefined ||
    publishedProofChunks.length > 0 ||
    !canUseFabricatedDepositStep01InlineArm(
      depositInclusion.committedDepositInfoCbor,
    );
  const resolvedValueCarriage: FabricatedEventLeafCarriage = valueCarriage ?? {
    mode: "inline_bytes",
  };
  const stepReference = requireFabricatedReferenceScript({
    utxo: referenceScriptUtxo,
    expectedScriptHash: contracts.steps[0].spendingScriptHash,
    categoryLabel: FABRICATED_DEPOSIT_CATEGORY_LABEL,
    stepIndex: 0,
  });
  const baseReferenceInputs = [
    hubOracleUtxo,
    stateQueueBlockUtxo,
    stepReference,
  ];
  const arm0Handoff = useArm1
    ? undefined
    : await deriveFabricatedDepositStep01Handoff({
        stateQueuePolicyId: contracts.stateQueuePolicyId,
        header,
        blockTime: stateQueueNode.block_time,
        headerHash: stateQueueHeaderHash,
        inclusion: depositInclusion,
      });
  const arm1Handoff = useArm1
    ? await deriveFabricatedDepositStep01CarriedHandoff({
        stateQueuePolicyId: contracts.stateQueuePolicyId,
        header,
        blockTime: stateQueueNode.block_time,
        headerHash: stateQueueHeaderHash,
        inclusion: depositInclusion,
        valueCarriageMode: resolvedValueCarriage.mode,
      })
    : undefined;
  const step02State = (arm1Handoff ?? arm0Handoff!).step02State;
  const arm1Carriage = useArm1
    ? prepareFabricatedEventArm1Carriage({
        rawLeafHex: depositInclusion.committedDepositInfoCbor,
        keyCbor: depositInclusion.committedDepositIdCbor,
        phasRoot: depositInclusion.depositsPhasRoot,
        membershipProof: depositInclusion.depositMembershipProof,
        valueCarriage: resolvedValueCarriage,
        publishedProofChunks,
        blueprint,
        network,
        baseReferenceInputs,
        witnessReferenceScripts,
        label: "fabricated-deposit step 01",
      })
    : undefined;

  const validity = fabricatedProofValidity({
    nodeBlockTime: stateQueueNode.block_time,
    now: now(),
  });
  const funding = await fundStep(lucid, {
    signer,
    ...(arm1Carriage === undefined || arm1Carriage.excludedUtxos.length === 0
      ? {}
      : { excluding: arm1Carriage.excludedUtxos }),
  });
  const step02Datum = Data.to(
    { fraud_prover: signer.paymentKeyHash, data: step02State },
    FabricatedDepositStep02Datum,
  );
  const step02OutputMatches = computationThreadOutputPredicate({
    address: contracts.steps[1].spendingScriptAddress,
    datum: step02Datum,
    unit: threadToken.unit,
  });
  let resolvedLayout: FabricatedDepositStep01Layout | undefined;
  const redeemer = ((ctx) => {
    requireOwnSpendPurpose(ctx, threadUtxo, "fabricated-deposit step 01");
    const layout: FabricatedDepositStep01Layout = {
      inputIndex: requireInputIndex(
        ctx,
        threadUtxo,
        "fabricated-deposit step 01",
      ),
      outputIndex: requireUniqueOutputIndex(
        ctx.outputs,
        step02OutputMatches,
        "fabricated-deposit step 01 output",
      ),
      hubOracleRefInputIndex: requireReferenceInputIndex(
        ctx,
        hubOracleUtxo,
        "fabricated-deposit step 01 hub oracle",
      ),
      stateQueueNodeRefInputIndex: requireReferenceInputIndex(
        ctx,
        stateQueueBlockUtxo,
        "fabricated-deposit step 01 state-queue node",
      ),
    };
    resolvedLayout = layout;
    if (arm1Carriage !== undefined && arm1Handoff !== undefined) {
      return Data.to(
        {
          Continue: [
            {
              CarriedDepositLeaf: {
                input_index: layout.inputIndex,
                output_index: layout.outputIndex,
                hub_ref_input_index: layout.hubOracleRefInputIndex,
                state_queue_node_ref_input_index:
                  layout.stateQueueNodeRefInputIndex,
                committed_deposit_id: arm1Handoff.committedDepositId,
                value_carriage: arm1Carriage.valueCarriageData(ctx),
                membership_carriage: arm1Carriage.membershipCarriageData(ctx),
              },
            },
          ],
        },
        FabricatedDepositStep01CarriedSpendRedeemer,
      );
    }
    return replacePlutusConstrFieldCbor(
      Data.to(
        {
          Continue: [
            {
              input_index: layout.inputIndex,
              output_index: layout.outputIndex,
              hub_ref_input_index: layout.hubOracleRefInputIndex,
              state_queue_node_ref_input_index:
                layout.stateQueueNodeRefInputIndex,
              committed_deposit: arm0Handoff!.committedDeposit,
            },
          ],
        },
        FabricatedDepositStep01SpendRedeemer,
      ),
      [0, 4, 5],
      depositInclusion.committedDepositInfoCbor,
    );
  }) satisfies BuildTxWithRedeemer;
  const threadAssets = {
    lovelace: threadUtxo.assets.lovelace ?? 0n,
    [threadToken.unit]: 1n,
  };

  const baseTx = funding.tx
    .collectFrom([threadUtxo], redeemer)
    .readFrom(
      arm1Carriage === undefined
        ? baseReferenceInputs
        : arm1Carriage.referenceInputs,
    )
    .pay.ToContract(
      contracts.steps[1].spendingScriptAddress,
      { kind: "inline", value: step02Datum },
      threadAssets,
    )
    .validFrom(validity.validFrom)
    .validTo(validity.validTo);
  const tx =
    arm1Carriage === undefined ? baseTx : arm1Carriage.attachWithdrawal(baseTx);

  const signed = await completeStep(tx, funding);
  if (resolvedLayout === undefined) {
    throw new Error(
      "BuildTxWithRedeemer did not resolve fabricated-deposit step 01 layout.",
    );
  }
  const transaction =
    arm1Carriage !== undefined &&
    arm1Carriage.referenceScriptCandidates.length > 0
      ? finishStep(signed, {
          referenceScriptCandidates: [
            {
              role: "V1 fraud-proof fabricated-deposit step-01",
              utxo: referenceScriptUtxo,
              expectedScript: contracts.steps[0].spendingScript,
            },
            ...arm1Carriage.referenceScriptCandidates,
          ],
        })
      : finishStep(signed, {
          referenceScripts: [
            workflowReferenceScript({
              role: "V1 fraud-proof fabricated-deposit step-01",
              utxo: referenceScriptUtxo,
              expectedScript: contracts.steps[0].spendingScript,
            }),
          ],
        });

  return {
    transaction,
    walletSource: signer.source,
    proverAddress: signer.address,
    fraudProver: signer.paymentKeyHash,
    threadOutRef,
    nextThreadOutRef: `${transaction.txHash}#${resolvedLayout.outputIndex.toString()}`,
    stateQueueBlockOutRef,
    fraudulentHeaderHash: threadToken.fraudulentHeaderHash,
    computationThreadPolicyId: contracts.computationThread.policyId,
    computationThreadAssetName: threadToken.assetName,
    computationThreadUnit: threadToken.unit,
    firstStepAddress: contracts.steps[0].spendingScriptAddress,
    secondStepAddress: contracts.steps[1].spendingScriptAddress,
    committedDepositIdCbor: depositInclusion.committedDepositIdCbor,
    committedDepositInfoHash: step02State.committed_deposit_info_hash,
    depositsPhasRoot: depositInclusion.depositsPhasRoot,
    committedDepositsRoot: header.depositsRoot,
    inputIndex: Number(resolvedLayout.inputIndex),
    outputIndex: Number(resolvedLayout.outputIndex),
    hubOracleRefInputIndex: Number(resolvedLayout.hubOracleRefInputIndex),
    stateQueueNodeRefInputIndex: Number(
      resolvedLayout.stateQueueNodeRefInputIndex,
    ),
  };
};
