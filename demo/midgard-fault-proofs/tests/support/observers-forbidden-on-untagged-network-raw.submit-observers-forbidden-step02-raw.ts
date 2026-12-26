import { decodeMidgardFieldPreimage } from "@al-ft/midgard-core";
import { type FieldOpening } from "@al-ft/midgard-sdk/fraud-proof";
import { type LucidEvolution, type UTxO } from "@lucid-evolution/lucid";

import { resolveFaultProofFieldPreimageCertificate } from "../../src/field-opening.certify-fault-proof-field-carriage.js";
import { planFaultProofFieldOpening } from "../../src/field-opening.plan-fault-proof-field-opening.js";
import {
  faultProofFieldOpening,
  resolveFaultProofFieldCarriagePublications,
} from "../../src/field-opening.publish-fault-proof-field-carriage.js";
import {
  requireLinearFaultReferenceScript,
  requireLinearFaultStepState,
  requireLinearFaultThreadUtxo,
} from "../../src/linear-fault-family.js";
import { buildLinearFaultFinalize } from "../../src/linear-fault-finalize.js";
import type { ObserversForbiddenContracts } from "../../src/observers-forbidden-on-untagged-network/contracts.js";
import { type ObserversForbiddenEvidence } from "../../src/observers-forbidden-on-untagged-network/family.js";
import {
  ObserversForbiddenStep02DatumSchema,
  ObserversForbiddenStep02RedeemerSchema,
} from "../../src/observers-forbidden-on-untagged-network/schemas.js";
import type { ResolvedProverSigner } from "../../src/runtime.js";
import type { FaultProofWitnessReferenceScripts } from "../../src/witness-reference-scripts.js";
import { FAMILY } from "./observers-forbidden-on-untagged-network-raw.submit-observers-forbidden-step01-forced-raw.js";
import { buildAndSubmit } from "./submit-steps.js";

/**
 * Step 02 without the off-chain `observersForbiddenEvidenceCloses` and bound
 * network-scalar guards, and with the opening exposed: an honest verdict
 * reaches `terminal_contradiction_v1`, and `mutateOpening` rewrites the
 * redeemer's opening after every off-chain check has passed. Carriage must
 * already be published (and certified when the tier requires it) exactly as
 * the production builder expects.
 */
export const submitObserversForbiddenStep02Raw = async ({
  lucid,
  contracts,
  categoryId,
  signer,
  threadOutRef,
  evidence,
  nativeTxCompactCbor,
  referenceScriptUtxo,
  witnessReferenceScripts,
  mutateOpening = (opening) => opening,
}: {
  readonly lucid: LucidEvolution;
  readonly contracts: ObserversForbiddenContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly evidence: ObserversForbiddenEvidence;
  readonly nativeTxCompactCbor: string;
  readonly referenceScriptUtxo: UTxO;
  readonly witnessReferenceScripts: FaultProofWitnessReferenceScripts;
  readonly mutateOpening?: (
    opening: FieldOpening,
    referenceInputs: readonly UTxO[],
  ) => FieldOpening;
}) => {
  const stepIndex = 1;
  const { threadUtxo, threadToken } = await requireLinearFaultThreadUtxo({
    lucid,
    contracts,
    categoryId,
    family: FAMILY,
    stepIndex,
    threadOutRef,
  });
  requireLinearFaultStepState<{ subject: unknown; network_id: bigint }>({
    threadUtxo,
    signer,
    schema: ObserversForbiddenStep02DatumSchema as never,
    family: FAMILY,
    stepIndex,
  });
  const planned = planFaultProofFieldOpening({
    anchorSourceKind: evidence.subject.source_kind === 1n ? 1n : 0n,
    fieldIndex: 3,
    anchorTxId: evidence.subject.transaction_id,
    nativeTxCompactCbor,
    itemCbors: decodeMidgardFieldPreimage(
      Buffer.from(evidence.observerFieldPreimageCbor, "hex"),
    ),
    owner: signer.paymentKeyHash,
    publish: true,
    label: `${FAMILY} raw field 3`,
  });
  const carriageUtxos = await resolveFaultProofFieldCarriagePublications({
    lucid,
    publisherAddress: signer.proofMaterialsAddress,
    planned,
  });
  if (carriageUtxos === undefined)
    throw new Error(`${FAMILY} raw: field carriage is not published`);
  const certificateUtxo =
    planned.plan.tier === "Certified"
      ? await resolveFaultProofFieldPreimageCertificate({
          lucid,
          network: lucid.config().network!,
          planned,
          certificatePolicyId: contracts.fieldPreimageCertificatePolicyId,
        })
      : undefined;
  if (planned.plan.tier === "Certified" && certificateUtxo === undefined)
    throw new Error(`${FAMILY} raw: field certificate is not published`);
  const stepReference = requireLinearFaultReferenceScript({
    utxo: referenceScriptUtxo,
    expectedScriptHash: contracts.steps[1].spendingScriptHash,
    family: FAMILY,
    stepIndex,
  });
  const referenceInputs = [
    ...carriageUtxos,
    stepReference,
    ...(certificateUtxo === undefined ? [] : [certificateUtxo]),
    ...(witnessReferenceScripts.computationThreadMint === undefined
      ? []
      : [witnessReferenceScripts.computationThreadMint]),
    ...(witnessReferenceScripts.fraudProofMint === undefined
      ? []
      : [witnessReferenceScripts.fraudProofMint]),
  ];
  const opening = mutateOpening(
    faultProofFieldOpening({
      planned,
      referenceInputs,
      certificatePolicyId: contracts.fieldPreimageCertificatePolicyId,
      label: `${FAMILY} raw field 3`,
    }),
    referenceInputs,
  );
  return await buildAndSubmit(buildLinearFaultFinalize, {
    lucid,
    family: FAMILY,
    stepIndex,
    step: contracts.steps[1],
    computationThread: contracts.computationThread,
    fraudProof: contracts.fraudProof,
    signer,
    threadUtxo,
    threadToken,
    spendRedeemerSchema: ObserversForbiddenStep02RedeemerSchema,
    buildFamilyArgs: ({
      inputIndex,
      outputIndex,
      fraudProofMintRedeemerIndex,
    }) => ({
      Full: {
        input_index: inputIndex,
        output_index: outputIndex,
        fraud_proof_mint_redeemer_index: fraudProofMintRedeemerIndex,
        observer_opening: opening,
      },
    }),
    referenceScriptUtxo,
    carriageUtxos,
    extraReferenceInputs:
      certificateUtxo === undefined ? [] : [certificateUtxo],
    witnessReferenceScripts,
    awaitConfirmation: true,
  });
};
