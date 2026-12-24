import { decodeMidgardFieldPreimage } from "@al-ft/midgard-core";
import {
  requireInputIndex,
  requireOwnSpendPurpose,
  requireReferenceInputIndex,
  requireUniqueOutputIndex,
} from "@al-ft/midgard-sdk/core";
import { type FieldOpening } from "@al-ft/midgard-sdk/fraud-proof";
import {
  type BuildTxWithRedeemer,
  Data,
  type LucidEvolution,
  type UTxO,
} from "@lucid-evolution/lucid";

import { isPrerequisiteTurn } from "../fault-proof-turn.js";
import {
  type FaultProofFieldGrammarDeployment,
  routeFaultProofFieldGrammar,
} from "../field-grammar-certificate.route-fault-proof-field-grammar.js";
import { reuseOrCertifyFaultProofFieldCarriage } from "../field-opening.certify-fault-proof-field-carriage.js";
import { planFaultProofFieldOpening } from "../field-opening.plan-fault-proof-field-opening.js";
import {
  faultProofFieldOpening,
  publishFaultProofFieldCarriage,
} from "../field-opening.publish-fault-proof-field-carriage.js";
import {
  requireLinearFaultReferenceScript,
  requireLinearFaultStepState,
  requireLinearFaultThreadUtxo,
} from "../linear-fault-family.js";
import { buildLinearFaultContinue } from "../linear-fault-submit.js";
import type { ResolvedProverSigner } from "../runtime.js";
import { computationThreadOutputPredicate } from "../tx-layout.js";
import type { ProofMaterialsAccess } from "../workflow/proof-materials-view.js";
import {
  OUTPUT_REFERENCE_SCRIPT_DECODING_CATEGORY_LABEL as FAMILY,
  type OutputReferenceScriptDecodingContracts,
} from "./contracts.js";
import {
  outputReferenceScriptCheckpoint,
  type OutputReferenceScriptDecodingEvidence,
  OutputReferenceScriptResultClasses,
} from "./output-reference-script-decoding.js";
import {
  OutputReferenceStep04DatumSchema,
  OutputReferenceStep04RedeemerSchema,
  OutputReferenceStep05DatumSchema,
} from "./schemas.js";

export const buildOutputReferenceScriptDecodingStep04 = async ({
  lucid,
  contracts,
  categoryId,
  signer,
  threadOutRef,
  evidence,
  nativeTxCompactCbor,
  witnessSetCompactCbor = "",
  publishCarriage = false,
  publishedCarriageUtxos = [],
  certificateUtxo,
  certificateReferenceScriptUtxo,
  referenceScriptUtxo,
  scriptDecodeRecordUtxo,
  fieldGrammar,
  materials,
}: {
  readonly lucid: LucidEvolution;
  readonly contracts: OutputReferenceScriptDecodingContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly evidence: OutputReferenceScriptDecodingEvidence;
  readonly nativeTxCompactCbor: string;
  readonly witnessSetCompactCbor?: string;
  readonly publishCarriage?: boolean;
  readonly publishedCarriageUtxos?: readonly UTxO[];
  readonly certificateUtxo?: UTxO;
  readonly certificateReferenceScriptUtxo?: UTxO;
  readonly referenceScriptUtxo: UTxO;
  /**
   * The decode record of the item's script when it is a Plutus script
   * (`recordScriptDecode`); a native or malformed item takes none.
   */
  readonly scriptDecodeRecordUtxo?: UTxO;
  /** The field grammar certificate, for a field past the walked limit. */
  readonly fieldGrammar?: FaultProofFieldGrammarDeployment;
  /** The workflow's view of its proof-materials address, on a workflow. */
  readonly materials?: ProofMaterialsAccess;
}) => {
  const stepIndex = 3;
  const { threadUtxo, threadToken } = await requireLinearFaultThreadUtxo({
    lucid,
    contracts,
    categoryId,
    family: FAMILY,
    stepIndex,
    threadOutRef,
  });
  const state = requireLinearFaultStepState<{
    bound: {
      subject: typeof evidence.subject;
      output_index: bigint;
      accused_class: bigint;
    };
    item_length: bigint;
    item_hash: string;
    outcome: bigint;
  }>({
    threadUtxo,
    signer,
    schema: OutputReferenceStep04DatumSchema as never,
    family: FAMILY,
    stepIndex,
  });
  const nonCanonical = evidence.outputNonCanonical === true;
  if (
    state.outcome !== (nonCanonical ? 2n : 1n) ||
    state.item_hash !== evidence.outputHashHex ||
    state.bound.output_index !== evidence.outputIndex
  )
    throw new Error(`${FAMILY}: canonical output binding changed`);
  const stepReference = requireLinearFaultReferenceScript({
    utxo: referenceScriptUtxo,
    expectedScriptHash: contracts.steps[3].spendingScriptHash,
    family: FAMILY,
    stepIndex,
  });
  signer.selectWallet(lucid);
  const nextHash = contracts.steps[4].spendingScriptHash;
  if (nonCanonical) {
    const nextState = {
      bound: state.bound,
      total_length: 0n,
      item_commitment: evidence.referenceScriptItemCommitmentHex,
      control_cbor: "",
      next_expected_script_hash: nextHash,
      checkpoint_hash: outputReferenceScriptCheckpoint({
        evidence,
        controlCbor: "",
        nextExpectedScriptHash: nextHash,
      }),
      result_class: BigInt(OutputReferenceScriptResultClasses.NoFault),
    };
    const nextDatum = Data.to(
      { fraud_prover: signer.paymentKeyHash, data: nextState } as never,
      OutputReferenceStep05DatumSchema as never,
    );
    const outputMatches = computationThreadOutputPredicate({
      address: contracts.steps[4].spendingScriptAddress,
      datum: nextDatum,
      unit: threadToken.unit,
    });
    let outputIndex: bigint | undefined;
    const dummyOpening: FieldOpening = {
      BodyFieldOpening: {
        native_tx_compact_cbor: "",
        carriage: { Inline: { preimage: "" } },
      },
    };
    const redeemer = ((ctx) => {
      requireOwnSpendPurpose(ctx, threadUtxo, `${FAMILY} step04`);
      const inputIndex = requireInputIndex(ctx, threadUtxo, `${FAMILY} step04`);
      outputIndex = requireUniqueOutputIndex(
        ctx.outputs,
        outputMatches,
        `${FAMILY} step04 output`,
      );
      return Data.to(
        {
          Continue: [
            {
              input_index: inputIndex,
              output_index: outputIndex,
              opening: dummyOpening,
              record_reference_input_index: -1n,
              grammar_ref_input_index: -1n,
            },
          ],
        } as never,
        OutputReferenceStep04RedeemerSchema as never,
      );
    }) satisfies BuildTxWithRedeemer;
    const transaction = await buildLinearFaultContinue({
      lucid,
      signer,
      threadUtxo,
      threadUnit: threadToken.unit,
      stepReference,
      stepScript: contracts.steps[3].spendingScript,
      stepRole: `${FAMILY} step04`,
      nextAddress: contracts.steps[4].spendingScriptAddress,
      nextDatum,
      redeemer,
      carriageUtxos: [],
      extraReferenceInputs: [],
    });
    if (outputIndex === undefined)
      throw new Error(`${FAMILY}: step04 layout unresolved`);
    return {
      transaction,
      nextThreadOutRef: `${transaction.txHash}#${outputIndex.toString()}`,
    };
  }
  const items = decodeMidgardFieldPreimage(
    Buffer.from(evidence.outputFieldPreimageHex, "hex"),
  );
  const planned = planFaultProofFieldOpening({
    anchorSourceKind: evidence.subject.source_kind === 1n ? 1n : 0n,
    fieldIndex: 2,
    anchorTxId: evidence.subject.transaction_id,
    nativeTxCompactCbor,
    itemCbors: items,
    owner: signer.paymentKeyHash,
    publish: publishCarriage || publishedCarriageUtxos.length > 0,
    label: `${FAMILY} reference bind`,
  });
  const carriageUtxos =
    publishedCarriageUtxos.length > 0
      ? publishedCarriageUtxos
      : await publishFaultProofFieldCarriage({
          materials,
          lucid,
          signer,
          planned,
          publisherAddress: signer.proofMaterialsAddress,
          label: `${FAMILY} reference bind`,
        });
  if (isPrerequisiteTurn(carriageUtxos)) return carriageUtxos;
  // A certificate already on chain (the workflow's certify action ran) is
  // reused; only an absent one is minted here.
  const resolvedCertificate =
    certificateUtxo ??
    (planned.plan.tier === "Certified"
      ? await reuseOrCertifyFaultProofFieldCarriage({
          lucid,
          network: lucid.config().network!,
          signer,
          planned,
          certificatePolicyId: contracts.fieldPreimageCertificatePolicyId,
          certificateMintingScript:
            contracts.fieldPreimageCertificateMintingScript,
          certificateReferenceScriptUtxo,
          missingReferenceScript: `${FAMILY}: certified opening requires certificate reference`,
          chunkUtxos: carriageUtxos,
          compactCbor: nativeTxCompactCbor,
          witnessSetCompactCbor,
        })
      : undefined);
  if (isPrerequisiteTurn(resolvedCertificate)) return resolvedCertificate;
  const grammar = await routeFaultProofFieldGrammar({
    lucid,
    signer,
    plan: planned.plan,
    read: "item",
    itemCount: items.length,
    source: {
      sourceKind: evidence.subject.source_kind === 1n ? 1n : 0n,
      compactCbor: nativeTxCompactCbor,
      witnessSetCompactCbor,
    },
    carriageUtxos: [
      ...carriageUtxos,
      ...(resolvedCertificate === undefined ? [] : [resolvedCertificate]),
    ],
    fieldPreimageCertificatePolicyId:
      contracts.fieldPreimageCertificatePolicyId,
    fieldGrammar,
    label: `${FAMILY} reference bind`,
  });
  const extraReferenceInputs = [
    ...(resolvedCertificate === undefined ? [] : [resolvedCertificate]),
    ...(scriptDecodeRecordUtxo === undefined ? [] : [scriptDecodeRecordUtxo]),
    ...grammar.referenceInputs,
  ];
  const initialResult =
    evidence.initialControlCbor.length > 0
      ? OutputReferenceScriptResultClasses.Pending
      : evidence.resultClass;
  const nextState = {
    bound: state.bound,
    total_length: BigInt(
      Buffer.from(evidence.referenceScriptItemHex, "hex").length,
    ),
    item_commitment: evidence.referenceScriptItemCommitmentHex,
    control_cbor: evidence.initialControlCbor,
    next_expected_script_hash: nextHash,
    checkpoint_hash: outputReferenceScriptCheckpoint({
      evidence,
      controlCbor: evidence.initialControlCbor,
      nextExpectedScriptHash: nextHash,
    }),
    result_class: BigInt(initialResult),
  };
  const nextDatum = Data.to(
    { fraud_prover: signer.paymentKeyHash, data: nextState } as never,
    OutputReferenceStep05DatumSchema as never,
  );
  const outputMatches = computationThreadOutputPredicate({
    address: contracts.steps[4].spendingScriptAddress,
    datum: nextDatum,
    unit: threadToken.unit,
  });
  let outputIndex: bigint | undefined;
  const redeemer = ((ctx) => {
    const opening: FieldOpening = faultProofFieldOpening({
      planned,
      referenceInputs: ctx.referenceInputs,
      certificatePolicyId: contracts.fieldPreimageCertificatePolicyId,
      label: `${FAMILY} reference bind`,
    });
    requireOwnSpendPurpose(ctx, threadUtxo, `${FAMILY} step04`);
    const inputIndex = requireInputIndex(ctx, threadUtxo, `${FAMILY} step04`);
    outputIndex = requireUniqueOutputIndex(
      ctx.outputs,
      outputMatches,
      `${FAMILY} step04 output`,
    );
    return Data.to(
      {
        Continue: [
          {
            input_index: inputIndex,
            output_index: outputIndex,
            opening,
            record_reference_input_index:
              scriptDecodeRecordUtxo === undefined
                ? -1n
                : requireReferenceInputIndex(
                    ctx,
                    scriptDecodeRecordUtxo,
                    `${FAMILY} step04 decode record`,
                  ),
            grammar_ref_input_index: grammar.grammarRefInputIndex(
              ctx.referenceInputs,
            ),
          },
        ],
      } as never,
      OutputReferenceStep04RedeemerSchema as never,
    );
  }) satisfies BuildTxWithRedeemer;
  const transaction = await buildLinearFaultContinue({
    lucid,
    signer,
    threadUtxo,
    threadUnit: threadToken.unit,
    stepReference,
    stepScript: contracts.steps[3].spendingScript,
    stepRole: `${FAMILY} step04`,
    nextAddress: contracts.steps[4].spendingScriptAddress,
    nextDatum,
    redeemer,
    carriageUtxos,
    extraReferenceInputs,
  });
  if (outputIndex === undefined)
    throw new Error(`${FAMILY}: step04 layout unresolved`);
  return {
    transaction,
    nextThreadOutRef: `${transaction.txHash}#${outputIndex.toString()}`,
  };
};
