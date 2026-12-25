/**
 * The field-opening half of an accepted-transaction checkpoint: the carriage
 * of the field a phase walks (spend inputs or outputs), published and, at
 * tier 3, certified before the step is built; and, for an output replayed
 * whole, the two output-step verifiers the step must also withdraw from.
 */
import type * as SDK from "@al-ft/midgard-sdk/core";
import type { TransitionTraceFaultProofContracts } from "@al-ft/midgard-sdk/fraud-proof";
import type * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import {
  type LucidEvolution,
  type Network,
  type Script,
  type TxBuilder,
  type UTxO,
  validatorToRewardAddress,
} from "@lucid-evolution/lucid";

import {
  type FaultProofTurn,
  isPrerequisiteTurn,
} from "../fault-proof-turn.js";
import {
  certifyFaultProofFieldCarriage,
  resolveFaultProofFieldPreimageCertificate,
} from "../field-opening.certify-fault-proof-field-carriage.js";
import {
  type FaultProofFieldOpeningPlan,
  planFaultProofFieldOpening,
} from "../field-opening.plan-fault-proof-field-opening.js";
import {
  faultProofFieldCarriage,
  faultProofFieldOpening,
  publishFaultProofFieldCarriage,
  resolveFaultProofFieldCarriagePublications,
} from "../field-opening.publish-fault-proof-field-carriage.js";
import { type ContractDeploymentInfo } from "../inspect-contracts.js";
import {
  requireDeploymentReferenceScript,
  type ResolvedProverSigner,
} from "../runtime.js";
import { uniqueUtxos } from "../tx-layout.js";
import type { ProofMaterialsAccess } from "../workflow/proof-materials-view.js";
import {
  nextTransitionTracePhase,
  type TransitionTraceField,
  transitionTraceOutputStepIsWhole,
  transitionTracePhaseField,
  type TransitionTracePhaseStep,
} from "./phases.js";
import {
  readTransitionProof,
  transitionL2Replay,
  type TransitionProofInput,
  transitionReplayedTransaction,
} from "./proof-material.js";
import { type transitionTraceYieldData } from "./yield-data.js";
import { TRANSITION_TRACE_YIELD_REFERENCES } from "./yield-references.js";

/** One field's planned opening and the reference inputs that carry it. */
export type TransitionFieldCarriage = {
  readonly planned: FaultProofFieldOpeningPlan;
  readonly references: readonly UTxO[];
};

/** Plan field carriage for one accepted-transaction field of a transition proof. */
export const planTransitionFieldCarriage = ({
  proof: proofInput,
  field,
  owner,
}: {
  readonly proof: TransitionProofInput;
  readonly field: TransitionTraceField;
  readonly owner: string;
}): Readonly<{
  planned: FaultProofFieldOpeningPlan;
  compactCbor: string;
  witnessSetCompactCbor: string;
  label: string;
}> => {
  const proof = readTransitionProof(proofInput);
  const replay = transitionL2Replay(proofInput);
  const replayed =
    "InvalidOneStepTransition" in proof.fault
      ? transitionReplayedTransaction(
          proof.fault.InvalidOneStepTransition.witness,
        )
      : null;
  if (replayed === null)
    throw new Error(
      "transition field carriage requires an accepted transaction",
    );
  if (replay === undefined)
    throw new Error(
      "Transition L2 replay requires its field items and ledger witnesses",
    );
  const { compactCbor, witnessSetCompactCbor } = replayed;
  const label = `transition-trace field ${field.toString()}`;
  const planned = planFaultProofFieldOpening({
    anchorSourceKind: replayed.sourceKind,
    fieldIndex: field,
    anchorTxId: replayed.txId,
    nativeTxCompactCbor: compactCbor,
    itemCbors: (field === 0 ? replay.spendInputCbors : replay.outputCbors).map(
      (item) => Buffer.from(item, "hex"),
    ),
    owner,
    publish: true,
    label,
  });
  return { planned, compactCbor, witnessSetCompactCbor, label };
};

/**
 * Resolve the carriage of `field` of the accepted transaction `proof`
 * disputes: its live publications and (at tier 3) certificate, which are
 * reused, or else the next publication or certification turn. With `publish`
 * false no turn is built and a missing publication or certificate is an
 * error.
 */
export const prepareTransitionFieldCarriage = async ({
  lucid,
  network,
  signer,
  proof: proofInput,
  field,
  certificatePolicyId,
  certificateMintingScript,
  certificateReferenceScript,
  publish,
  materials,
}: {
  readonly lucid: LucidEvolution;
  readonly network: Network;
  readonly signer: ResolvedProverSigner;
  readonly proof: TransitionProofInput;
  readonly field: TransitionTraceField;
  readonly certificatePolicyId: string;
  readonly certificateMintingScript: Script;
  readonly certificateReferenceScript: () => Promise<UTxO>;
  readonly publish: boolean;
  /** The workflow's view of its proof-materials address, on a workflow. */
  readonly materials?: ProofMaterialsAccess;
}): Promise<FaultProofTurn<TransitionFieldCarriage>> => {
  const { planned, compactCbor, witnessSetCompactCbor, label } =
    planTransitionFieldCarriage({
      proof: proofInput,
      field,
      owner: signer.paymentKeyHash,
    });
  const chunks = publish
    ? await publishFaultProofFieldCarriage({
        materials,
        lucid,
        signer,
        planned,
        publisherAddress: signer.proofMaterialsAddress,
        label,
      })
    : await resolveFaultProofFieldCarriagePublications({
        materials,
        lucid,
        publisherAddress: signer.proofMaterialsAddress,
        planned,
      });
  if (isPrerequisiteTurn(chunks)) return chunks;
  if (chunks === undefined)
    throw new Error(`${label} carriage is not published`);
  signer.selectWallet(lucid);
  if (planned.plan.tier !== "Certified") return { planned, references: chunks };
  const certificate = await resolveFaultProofFieldPreimageCertificate({
    lucid,
    network,
    planned,
    certificatePolicyId,
  });
  if (certificate === undefined) {
    if (!publish) throw new Error(`${label} carriage is not certified`);
    return await certifyFaultProofFieldCarriage({
      lucid,
      network,
      signer,
      planned,
      certificatePolicyId,
      certificateMintingScript,
      certificateReferenceScriptUtxo: await certificateReferenceScript(),
      chunkUtxos: chunks,
      compactCbor,
      witnessSetCompactCbor,
    });
  }
  return { planned, references: [...chunks, certificate] };
};

/** One output-step verifier: its published script and its validator. */
type TransitionOutputVerifier = {
  readonly key: "l2OutputDescriptor" | "l2OutputSummary";
  readonly reference: UTxO;
  readonly validator: SDK.WithdrawalValidator;
};

export type TransitionFieldStep = {
  /** The step's complete reference inputs: the base, field carriage and verifiers. */
  readonly referenceInputs: readonly UTxO[];
  /**
   * The checkpoint's next step, its field openings resolved against
   * `referenceInputs`. The openings are positions in the final transaction's
   * sorted reference inputs and only the step redeemer carries them, so a
   * redeemer is planned against the builder's `ctx.referenceInputs`.
   */
  readonly plan: (referenceInputs: readonly UTxO[]) => TransitionTracePhaseStep;
  /** Add the verifier withdrawals a whole output replay names. */
  readonly withdraw: (
    builder: TxBuilder,
    planned: TransitionTracePhaseStep,
  ) => TxBuilder;
  readonly referenceScripts: readonly {
    readonly role: string;
    readonly utxo: UTxO;
    readonly expectedScript: Script;
  }[];
};

/**
 * The field carriage and verifiers the checkpoint at `state` needs, or the
 * next turn that publishes or certifies that carriage.
 */
export const prepareTransitionFieldStep = async ({
  lucid,
  network,
  signer,
  deploymentInfo,
  contracts,
  proof,
  state,
  yields,
  outputCbors,
  publish,
  fieldCertificateReferenceScript,
  baseReferences,
  materials,
}: {
  readonly lucid: LucidEvolution;
  readonly network: Network;
  readonly signer: ResolvedProverSigner;
  readonly deploymentInfo: ContractDeploymentInfo;
  readonly contracts: TransitionTraceFaultProofContracts;
  readonly proof: TransitionProofInput;
  readonly state: SDKFraudProof.TransitionTraceFinalState;
  readonly yields: ReturnType<typeof transitionTraceYieldData>;
  readonly outputCbors: readonly string[] | undefined;
  readonly publish: boolean;
  readonly fieldCertificateReferenceScript?: UTxO;
  /** The reference inputs the step reads besides its carriage and verifiers. */
  readonly baseReferences: readonly UTxO[];
  /** The workflow's view of its proof-materials address, on a workflow. */
  readonly materials?: ProofMaterialsAccess;
}): Promise<FaultProofTurn<TransitionFieldStep>> => {
  const field = transitionTracePhaseField(state);
  const certificatePolicyId = contracts.fieldPreimageCertificate.policyId;
  const carriage =
    field === null
      ? undefined
      : await prepareTransitionFieldCarriage({
          lucid,
          network,
          signer,
          proof,
          field,
          certificatePolicyId,
          certificateMintingScript:
            contracts.fieldPreimageCertificate.mintingScript,
          certificateReferenceScript: async () =>
            fieldCertificateReferenceScript ??
            (await requireDeploymentReferenceScript({
              lucid,
              deploymentInfo,
              name: "fieldPreimageCertificateMint",
            })),
          publish,
          materials,
        });
  if (isPrerequisiteTurn(carriage)) return carriage;
  const verifiers: readonly TransitionOutputVerifier[] =
    transitionTraceOutputStepIsWhole(state, outputCbors)
      ? await Promise.all(
          (["l2OutputDescriptor", "l2OutputSummary"] as const).map(
            async (key) => ({
              key,
              reference: await requireDeploymentReferenceScript({
                lucid,
                deploymentInfo,
                name: TRANSITION_TRACE_YIELD_REFERENCES[key].entry,
              }),
              validator: contracts.transitionTrace.yields[key],
            }),
          ),
        )
      : [];
  const requireCarriage = (requested: TransitionTraceField) => {
    if (carriage === undefined || requested !== field)
      throw new Error("transition checkpoint opens another field");
    return carriage.planned;
  };
  return {
    referenceInputs: uniqueUtxos([
      ...baseReferences,
      ...(carriage?.references ?? []),
      ...verifiers.map((verifier) => verifier.reference),
    ]),
    plan: (referenceInputs) =>
      nextTransitionTracePhase({
        state,
        proof,
        yields,
        fieldOpening: (requested) =>
          faultProofFieldOpening({
            planned: requireCarriage(requested),
            referenceInputs,
            certificatePolicyId,
            label: "transition-trace field opening",
          }),
        fieldCarriage: (requested) =>
          faultProofFieldCarriage({
            planned: requireCarriage(requested),
            referenceInputs,
            certificatePolicyId,
            label: "transition-trace field carriage",
          }),
      }),
    withdraw: (builder, planned) => {
      if ((planned.verifiers === undefined) !== (verifiers.length === 0))
        throw new Error("transition output step disagrees on its verifiers");
      return verifiers.reduce(
        (next, verifier) =>
          next.withdraw(
            validatorToRewardAddress(
              network,
              verifier.validator.withdrawalScript,
            ),
            0n,
            verifier.key === "l2OutputDescriptor"
              ? planned.verifiers!.descriptor
              : planned.verifiers!.summary,
          ),
        builder,
      );
    },
    referenceScripts: verifiers.map((verifier) => ({
      role: TRANSITION_TRACE_YIELD_REFERENCES[verifier.key].role,
      utxo: verifier.reference,
      expectedScript: verifier.validator.withdrawalScript,
    })),
  };
};
