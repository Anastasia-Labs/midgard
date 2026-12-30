import {
  hashBlockHeader,
  HUB_ORACLE_ASSET_NAME,
  HubOracleDatum,
} from "@al-ft/midgard-sdk/core";
import { FraudProofTokenDatum } from "@al-ft/midgard-sdk/fraud-proof";
import {
  credentialToAddress,
  Data,
  scriptHashToCredential,
  toUnit,
  type UTxO,
  validatorToRewardAddress,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  type ContinuationTurn,
  type FaultProofTurn,
  isContinuationTurn,
  isPrerequisiteTurn,
} from "../fault-proof-turn.js";
import {
  fetchUtxoByOutRef,
  outRefLabel,
  parseOutRef,
  requireDeploymentReferenceScript,
  requireSingletonUtxo,
} from "../runtime.js";
import { completeStep, fundStep } from "../step-completion.js";
import { finishStep } from "../step-completion.js";
import {
  makeComputationThreadSuccessRedeemer,
  makeFraudProofMintRedeemer,
  requireComputationThreadToken,
  requireInitialStepDatum,
} from "../step-support.js";
import { witnessMintingPolicyCarriage } from "../witness-reference-scripts.js";
import { transitionTraceError } from "./errors.js";
import type { TransitionDepositOpening } from "./history-opening.js";
import { readTransitionProof } from "./proof-material.js";
import {
  isStructuredTransitionThreadDatum,
  resolveTransitionProofStepCarriage,
  transitionTraceProofNeedsStructuredCarriage,
} from "./structured-carriage.js";
import {
  makeTransitionTraceFinalSpendRedeemer,
  transitionTraceFinalIndex,
} from "./submit.make-transition-trace-final-spend-redeemer.js";
import type { TransitionTraceProofBuild } from "./submit.make-transition-trace-route-spend-redeemer.js";
import {
  makeTransitionTraceRouteSpendRedeemer,
  type SubmitTransitionTraceProofConfig,
  TRANSITION_TRACE_FINAL_REFERENCE_SCRIPT_ENTRIES,
  type TransitionTraceFinalResolvedLayout,
  type TransitionTraceFinalSpendLayout,
  type TransitionTraceRouteSpendLayout,
} from "./submit.make-transition-trace-route-spend-redeemer.js";
import {
  type DeploymentInput,
  prepareTransitionStep,
  type TransitionDeployment,
  type TransitionStep,
} from "./submit.prepare-transition-step.js";
import { buildDeployedTransitionTraceFinal } from "./submit.submit-transition-trace-final.js";
import { transitionTraceRouteDatum } from "./submit.transition-trace-route-datum.js";
import { transitionTraceYieldData } from "./yield-data.js";
import { TRANSITION_TRACE_YIELD_REFERENCES } from "./yield-references.js";

/**
 * What a transition proof continues with once its route or a checkpoint is
 * confirmed: the router output, or the latest checkpoint and the deposit
 * opening it carries forward.
 */
export type TransitionTraceProofContinuation = Readonly<{
  routeOutRef?: string;
  checkpointOutRef?: string;
  depositOpening?: TransitionDepositOpening;
}>;

export const buildTransitionTraceProof = async (
  args: SubmitTransitionTraceProofConfig & TransitionTraceProofContinuation,
) => (await prepareTransitionTraceProof(args))(args);

export const prepareTransitionTraceProof = (input: DeploymentInput) =>
  prepareTransitionStep(input, buildDeployedTransitionTraceProof);

const buildDeployedTransitionTraceProof = async (
  deployment: TransitionDeployment,
  {
    lucid,
    signer,
    threadOutRef,
    proof: proofInput,
    additionalReferenceInputs = [],
    depositOpening,
    witnessReferenceScripts,
    fieldCertificateReferenceScript,
    publishCarriage = false,
    materials,
    useStructuredCarriage,
    routeOutRef,
    checkpointOutRef,
  }: TransitionStep & TransitionTraceProofContinuation,
): Promise<
  FaultProofTurn<
    | ContinuationTurn<TransitionTraceProofContinuation>
    | TransitionTraceProofBuild
  >
> => {
  const proof = readTransitionProof(proofInput);
  const {
    deploymentInfo: parsedDeploymentInfo,
    transitionTraceCategory,
    hubOraclePolicyId,
    contracts,
    network,
  } = deployment;
  const computedHeaderHash = await Effect.runPromise(
    hashBlockHeader(proof.header),
  );
  if (computedHeaderHash !== proof.challenged_header_hash) {
    throw transitionTraceError(
      "submissionRejected",
      `Transition fault proof header hashes to ${computedHeaderHash}, but proof.challenged_header_hash is ${proof.challenged_header_hash}.`,
    );
  }

  const finalIndex = transitionTraceFinalIndex(proof);
  const finalValidator = contracts.transitionTrace.finals[finalIndex]!;
  const requireThreadToken = (utxo: UTxO) => {
    const threadToken = requireComputationThreadToken({
      utxo,
      computationThreadPolicyId: contracts.computationThread.policyId,
      categoryId: transitionTraceCategory.categoryId,
      categoryLabel: "transition-trace",
    });
    if (threadToken.fraudulentHeaderHash !== proof.challenged_header_hash) {
      throw transitionTraceError(
        "submissionRejected",
        `Transition proof challenges header ${proof.challenged_header_hash}, but thread token challenges ${threadToken.fraudulentHeaderHash}.`,
      );
    }
    return threadToken;
  };
  const structured =
    useStructuredCarriage ??
    transitionTraceProofNeedsStructuredCarriage(proofInput);
  if (routeOutRef === undefined) {
    const [threadUtxo, routeReferenceScript] = await Promise.all([
      fetchUtxoByOutRef({
        lucid,
        outRef: parseOutRef(threadOutRef, "--thread-out-ref"),
        label: "transition-trace computation-thread UTxO",
      }),
      requireDeploymentReferenceScript({
        lucid,
        deploymentInfo: parsedDeploymentInfo,
        name: "fraudProofTransitionTrace",
      }),
    ]);
    if (
      threadUtxo.address !==
      contracts.transitionTrace.firstStep.spendingScriptAddress
    ) {
      throw transitionTraceError(
        "submissionRejected",
        `Thread UTxO ${outRefLabel(
          threadUtxo,
        )} is not locked at the transition-trace proof validator.`,
      );
    }
    const threadToken = requireThreadToken(threadUtxo);
    requireInitialStepDatum({ threadUtxo, signer });
    signer.selectWallet(lucid);
    const stepCarriage = await resolveTransitionProofStepCarriage({
      lucid,
      address: signer.proofMaterialsAddress,
      proof: proofInput,
      finalIndex,
      structured,
      isRoute: true,
      materials,
      publish: publishCarriage,
    });
    if (isPrerequisiteTurn(stepCarriage)) return stepCarriage;
    const { proofReferences, structuredCarriage } = stepCarriage;
    const routeDatum = transitionTraceRouteDatum(
      proofInput,
      signer.paymentKeyHash,
      structured,
    );
    const routeAssets = {
      lovelace: threadUtxo.assets.lovelace ?? 0n,
      [threadToken.unit]: 1n,
    };
    let routeLayout: TransitionTraceRouteSpendLayout | undefined;
    const routeFunding = await fundStep(lucid, {
      signer,
      ...(proofReferences.length > 0 ? { excluding: proofReferences } : {}),
    });
    const routeTx = routeFunding.tx
      .collectFrom(
        [threadUtxo],
        makeTransitionTraceRouteSpendRedeemer({
          threadUtxo,
          routeAddress: finalValidator.spendingScriptAddress,
          routeDatum,
          computationThreadUnit: threadToken.unit,
          proofReferences,
          ...(structuredCarriage === undefined ? {} : { structuredCarriage }),
          proof: proofInput,
          onLayout: (layout) => {
            routeLayout = layout;
          },
        }),
      )
      .readFrom([routeReferenceScript, ...proofReferences])
      .pay.ToContract(
        finalValidator.spendingScriptAddress,
        { kind: "inline", value: routeDatum },
        routeAssets,
      );
    const signedRoute = await completeStep(routeTx, routeFunding);
    if (routeLayout === undefined) {
      throw transitionTraceError(
        "submissionRejected",
        "BuildTxWithRedeemer did not resolve transition-trace route layout.",
      );
    }
    // The final transaction must consume the exact authenticated router
    // output, so the route is confirmed before the final is built against it.
    const routeTransaction = finishStep(signedRoute, { referenceScripts: [] });
    return {
      kind: "continuation",
      transaction: routeTransaction,
      label: "transition-trace route",
      next: {
        routeOutRef: `${routeTransaction.txHash}#${routeLayout.outputIndex.toString()}`,
      },
    };
  }
  const routeTxHash = parseOutRef(
    routeOutRef,
    "transition-trace route out-ref",
  ).txHash;
  const routedOutRef = checkpointOutRef ?? routeOutRef;
  const [routedThreadUtxo, hubOracleUtxo, finalReferenceScript] =
    await Promise.all([
      fetchUtxoByOutRef({
        lucid,
        outRef: parseOutRef(routedOutRef, "transition-trace route out-ref"),
        label: "routed transition-trace computation-thread UTxO",
      }),
      requireSingletonUtxo({
        lucid,
        address: credentialToAddress(
          network,
          scriptHashToCredential(hubOraclePolicyId),
        ),
        unit: toUnit(hubOraclePolicyId, HUB_ORACLE_ASSET_NAME),
        label: "hub oracle",
      }),
      requireDeploymentReferenceScript({
        lucid,
        deploymentInfo: parsedDeploymentInfo,
        name: TRANSITION_TRACE_FINAL_REFERENCE_SCRIPT_ENTRIES[finalIndex]!,
      }),
    ]);
  if (routedThreadUtxo.address !== finalValidator.spendingScriptAddress) {
    throw transitionTraceError(
      "submissionRejected",
      `Router output ${routedOutRef} is not locked at the selected transition-trace final validator.`,
    );
  }
  const threadToken = requireThreadToken(routedThreadUtxo);
  signer.selectWallet(lucid);

  if (
    finalIndex === 4 ||
    finalIndex === 5 ||
    finalIndex === 6 ||
    (routedThreadUtxo.datum != null &&
      isStructuredTransitionThreadDatum(routedThreadUtxo.datum, finalIndex))
  ) {
    const result = await buildDeployedTransitionTraceFinal(deployment, {
      lucid,
      signer,
      threadOutRef: routedOutRef,
      proof: proofInput,
      depositOpening,
      additionalReferenceInputs,
      witnessReferenceScripts,
      fieldCertificateReferenceScript,
      publishCarriage,
      materials,
    });
    if (isPrerequisiteTurn(result)) return result;
    if (isContinuationTurn(result))
      return {
        ...result,
        next: {
          checkpointOutRef: result.next.threadOutRef,
          depositOpening: result.next.depositOpening,
        },
      };
    return {
      ...result,
      routeTxHash,
      routeOutRef,
      walletSource: signer.source,
      proverAddress: signer.address,
      fraudProver: signer.paymentKeyHash,
      threadOutRef,
      computationThreadPolicyId: contracts.computationThread.policyId,
      computationThreadAssetName: threadToken.assetName,
      fraudProofPolicyId: contracts.fraudProof.policyId,
      fraudProofAssetName: threadToken.assetName,
      fraudProofAddress: contracts.fraudProof.spendingScriptAddress,
      transitionTraceProofAddress: finalValidator.spendingScriptAddress,
    };
  }
  const fraudProofUnit = toUnit(
    contracts.fraudProof.policyId,
    threadToken.assetName,
  );
  const fraudProofDatum = Data.to(
    { fraud_prover: signer.paymentKeyHash },
    FraudProofTokenDatum,
  );
  const fraudProofAssets = {
    lovelace: routedThreadUtxo.assets.lovelace ?? 0n,
    [fraudProofUnit]: 1n,
  };
  if (hubOracleUtxo.datum == null)
    throw new Error("transition-trace hub oracle omitted datum");
  const semanticYields = await Promise.all(
    transitionTraceYieldData({
      proof: proofInput,
      network,
      depositOpening,
      depositPolicyId: Data.from(hubOracleUtxo.datum, HubOracleDatum).deposit,
    }).map(async (item) => ({
      ...item,
      reference: await requireDeploymentReferenceScript({
        lucid,
        deploymentInfo: parsedDeploymentInfo,
        name: TRANSITION_TRACE_YIELD_REFERENCES[item.key].entry,
      }),
      validator: contracts.transitionTrace.yields[item.key],
    })),
  );
  let spendLayout: TransitionTraceFinalSpendLayout | undefined;
  let computationThreadMintRedeemerIndex: bigint | undefined;
  const computationThreadMintCarriage = witnessMintingPolicyCarriage({
    script: contracts.computationThread.mintingScript,
    referenceUtxo: witnessReferenceScripts?.computationThreadMint,
    label: "transition-trace computation-thread mint",
  });
  const fraudProofMintCarriage = witnessMintingPolicyCarriage({
    script: contracts.fraudProof.mintingScript,
    referenceUtxo: witnessReferenceScripts?.fraudProofMint,
    label: "transition-trace fraud-proof mint",
  });
  const referenceInputs = [
    hubOracleUtxo,
    finalReferenceScript,
    ...additionalReferenceInputs,
    ...semanticYields.map((item) => item.reference),
    ...computationThreadMintCarriage.referenceInputs,
    ...fraudProofMintCarriage.referenceInputs,
  ];

  const funding = await fundStep(lucid, { signer });
  const base = funding.tx
    .collectFrom(
      [routedThreadUtxo],
      makeTransitionTraceFinalSpendRedeemer({
        threadUtxo: routedThreadUtxo,
        hubOracleUtxo,
        fraudProofAddress: contracts.fraudProof.spendingScriptAddress,
        fraudProofPolicyId: contracts.fraudProof.policyId,
        fraudProofUnit,
        fraudProofDatum,
        yieldReferences: semanticYields.map((item) => item.reference),
        proofReferences: [],
        onLayout: (layout) => {
          spendLayout = layout;
        },
      }),
    )
    .readFrom(referenceInputs)
    .mintAssets(
      { [threadToken.unit]: -1n },
      makeComputationThreadSuccessRedeemer({
        label: "transition-trace",
        computationThreadPolicyId: contracts.computationThread.policyId,
        computationThreadAssetName: threadToken.assetName,
      }),
    )
    .mintAssets(
      { [fraudProofUnit]: 1n },
      makeFraudProofMintRedeemer({
        label: "transition-trace",
        fraudProofPolicyId: contracts.fraudProof.policyId,
        computationThreadPolicyId: contracts.computationThread.policyId,
        computationThreadAssetName: threadToken.assetName,
        onComputationThreadMintRedeemerIndex: (index) => {
          computationThreadMintRedeemerIndex = index;
        },
      }),
    )
    .pay.ToContract(
      contracts.fraudProof.spendingScriptAddress,
      { kind: "inline", value: fraudProofDatum },
      fraudProofAssets,
    );
  for (const item of semanticYields)
    base.withdraw(
      validatorToRewardAddress(network, item.validator.withdrawalScript),
      0n,
      item.redeemer,
    );
  const tx = fraudProofMintCarriage.attach(
    computationThreadMintCarriage.attach(base),
  );

  const signed = await completeStep(tx, funding);
  if (
    spendLayout === undefined ||
    computationThreadMintRedeemerIndex === undefined
  ) {
    throw transitionTraceError(
      "submissionRejected",
      "BuildTxWithRedeemer did not resolve transition-trace proof layout.",
    );
  }
  const resolvedLayout: TransitionTraceFinalResolvedLayout = {
    ...spendLayout,
    computationThreadMintRedeemerIndex,
  };
  const transaction = finishStep(signed, { referenceScripts: [] });
  return {
    transaction,
    routeTxHash,
    routeOutRef,
    walletSource: signer.source,
    proverAddress: signer.address,
    fraudProver: signer.paymentKeyHash,
    threadOutRef,
    fraudProofOutRef: `${transaction.txHash}#${resolvedLayout.outputIndex.toString()}`,
    fraudulentHeaderHash: proof.challenged_header_hash,
    computationThreadPolicyId: contracts.computationThread.policyId,
    computationThreadAssetName: threadToken.assetName,
    computationThreadUnit: threadToken.unit,
    fraudProofPolicyId: contracts.fraudProof.policyId,
    fraudProofAssetName: threadToken.assetName,
    fraudProofUnit,
    fraudProofAddress: contracts.fraudProof.spendingScriptAddress,
    transitionTraceProofAddress: finalValidator.spendingScriptAddress,
    inputIndex: Number(resolvedLayout.inputIndex),
    outputIndex: Number(resolvedLayout.outputIndex),
    hubOracleRefInputIndex: Number(resolvedLayout.hubOracleRefInputIndex),
    computationThreadMintRedeemerIndex: Number(
      resolvedLayout.computationThreadMintRedeemerIndex,
    ),
    fraudProofMintRedeemerIndex: Number(
      resolvedLayout.fraudProofMintRedeemerIndex,
    ),
  };
};
