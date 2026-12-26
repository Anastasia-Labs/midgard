import {
  type FieldCarriage,
  type ForcedInclusionTxV1,
  forcedLeafMembershipV1,
  type Header,
  type NativeTxWitnessSetCompact,
  type OutputReference,
  type RootMembershipProof,
} from "@al-ft/midgard-sdk/core";
import {
  acceptedVerdictSubject,
  forcedVerdictSubject,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  Data,
  type LucidEvolution,
  type Network,
  type UTxO,
} from "@lucid-evolution/lucid";

import { requireLinearFaultThreadUtxo } from "../linear-fault-family.js";
import { buildNativeTxBinding } from "../native-tx-binding.js";
import type { ResolvedProverSigner } from "../runtime.js";
import type { SubmitStep01TxInclusion } from "../step-support.js";
import type { FaultProofWitnessReferenceScripts } from "../witness-reference-scripts.js";
import type { ScriptIntegrityHashMissingContracts } from "./contracts.js";
import {
  prepareScriptIntegrityHashMissingEvidence,
  type ScriptIntegrityHashMissingEvidence,
  scriptIntegrityHashMissingUsesDirectNonEmptyHash,
} from "./family.js";
import {
  ScriptIntegritySpendRedeemers,
  ScriptIntegrityStep02DatumSchema,
  ScriptIntegrityStep03DatumSchema,
  ScriptIntegrityStep04DatumSchema,
} from "./schemas.js";
import {
  buildScriptIntegrityHashMissingStep01,
  buildScriptIntegrityHashMissingStep02,
  buildScriptIntegrityHashMissingStep03,
} from "./submitters.js";

type Common = {
  readonly lucid: LucidEvolution;
  readonly contracts: ScriptIntegrityHashMissingContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly referenceScriptUtxo: UTxO;
};

export const buildScriptIntegrityHashMissingStep01Accepted = async ({
  blueprint,
  network,
  stateQueueBlockOutRef,
  txInclusion,
  witnessReferenceScripts,
  ...common
}: Common & {
  readonly blueprint: unknown;
  readonly network: Network;
  readonly stateQueueBlockOutRef: string;
  readonly txInclusion: SubmitStep01TxInclusion;
  readonly witnessReferenceScripts?: FaultProofWitnessReferenceScripts;
}) => {
  const { threadUtxo, threadToken } = await requireLinearFaultThreadUtxo({
    lucid: common.lucid,
    contracts: common.contracts,
    categoryId: common.categoryId,
    family: "script-integrity-hash-missing",
    stepIndex: 0,
    threadOutRef: common.threadOutRef,
  });
  const nextDatum = Data.to(
    {
      fraud_prover: common.signer.paymentKeyHash,
      data: {
        BoundAccepted: {
          subject: acceptedVerdictSubject(txInclusion.nativeTxId),
          witness_set_hash: txInclusion.nativeTx.witness_set_hash,
        },
      },
    } as never,
    ScriptIntegrityStep02DatumSchema as never,
  );
  return await buildNativeTxBinding({
    lucid: common.lucid,
    blueprint,
    network,
    contracts: common.contracts,
    signer: common.signer,
    stepIndex: 0,
    threadUtxo,
    threadToken,
    stateQueueBlockOutRef,
    txInclusion,
    nextDatum,
    spendRedeemerSchema: ScriptIntegritySpendRedeemers[0],
    wrapInclusionArgs: (inclusion) => ({
      BindAccepted: { carriage: { RedeemerCarriedInclusion: [inclusion] } },
    }),
    referenceScriptUtxo: common.referenceScriptUtxo,
    witnessReferenceScripts,
  });
};

export const buildScriptIntegrityHashMissingStep01Forced = async (
  args: Common & { readonly direction: 0n | 1n },
) => {
  const nextDatum = Data.to(
    {
      fraud_prover: args.signer.paymentKeyHash,
      data: "PendingForced",
    } as never,
    ScriptIntegrityStep02DatumSchema as never,
  );
  return await buildScriptIntegrityHashMissingStep01({
    ...args,
    nextDatum,
    buildArgs: ({ input_index, output_index }) => ({
      RecordForced: {
        input_index,
        output_index,
      },
    }),
  });
};

export const buildScriptIntegrityHashMissingStep02Binding = async ({
  header,
  forcedMembership,
  witnessSetHash,
  ...args
}: Common & {
  readonly header: Header;
  readonly forcedMembership: RootMembershipProof<
    OutputReference,
    ForcedInclusionTxV1
  > | null;
  readonly witnessSetHash: string;
}) => {
  const subject =
    forcedMembership === null
      ? (() => {
          throw new Error(
            "accepted step-02 requires subject supplied by use of accepted helper",
          );
        })()
      : forcedVerdictSubject({
          transactionId: forcedMembership.value.tx_id,
          sourceKey: forcedMembership.key,
          rejectionReason:
            forcedMembership.value.verdict === "ForcedTxValid"
              ? null
              : forcedMembership.value.verdict.ForcedTxInvalid.reason,
        });
  const nextDatum = Data.to(
    {
      fraud_prover: args.signer.paymentKeyHash,
      data: { subject, witness_set_hash: witnessSetHash },
    } as never,
    ScriptIntegrityStep03DatumSchema as never,
  );
  return await buildScriptIntegrityHashMissingStep02({
    ...args,
    nextDatum,
    buildArgs: ({ input_index, output_index }) => ({
      input_index,
      output_index,
      header,
      forced_membership:
        forcedMembership === null
          ? null
          : forcedLeafMembershipV1(forcedMembership),
    }),
  });
};

export const buildScriptIntegrityHashMissingStep02Accepted = async ({
  header,
  subject,
  witnessSetHash,
  ...args
}: Common & {
  readonly header: Header;
  readonly subject: ReturnType<typeof acceptedVerdictSubject>;
  readonly witnessSetHash: string;
}) => {
  const nextDatum = Data.to(
    {
      fraud_prover: args.signer.paymentKeyHash,
      data: { subject, witness_set_hash: witnessSetHash },
    } as never,
    ScriptIntegrityStep03DatumSchema as never,
  );
  return await buildScriptIntegrityHashMissingStep02({
    ...args,
    nextDatum,
    buildArgs: ({ input_index, output_index }) => ({
      input_index,
      output_index,
      header,
      forced_membership: null,
    }),
  });
};

export const buildScriptIntegrityHashMissingStep03Direct = async ({
  evidence: rawEvidence,
  nativeTxCompactCbor,
  witnessSet,
  ...args
}: Common & {
  readonly evidence: ScriptIntegrityHashMissingEvidence;
  readonly nativeTxCompactCbor: string;
  readonly witnessSet: NativeTxWitnessSetCompact;
}) => {
  const evidence = prepareScriptIntegrityHashMissingEvidence(rawEvidence);
  const nextDatum = Data.to(
    {
      fraud_prover: args.signer.paymentKeyHash,
      data: {
        subject: evidence.subject,
        script_integrity_hash: evidence.scriptIntegrityHash,
        contains_non_native_script: evidence.scriptLanguages.some(
          (language) => language !== 0,
        ),
        has_redeemers: evidence.redeemerCount > 0,
      },
    } as never,
    ScriptIntegrityStep04DatumSchema as never,
  );
  const scriptCarriage: FieldCarriage = {
    Inline: { preimage: evidence.scriptWitnessesPreimageCbor },
  };
  const redeemerCarriage: FieldCarriage = {
    Inline: { preimage: evidence.redeemersPreimageCbor },
  };
  return await buildScriptIntegrityHashMissingStep03({
    ...args,
    nextDatum,
    buildArgs: ({ input_index, output_index }) => ({
      Direct: {
        input_index,
        output_index,
        native_tx_compact_cbor: nativeTxCompactCbor,
        witness_set: witnessSet,
        script_witnesses: scriptCarriage,
        redeemers: redeemerCarriage,
      },
    }),
  });
};

export const buildScriptIntegrityHashMissingStep03DirectNonEmptyHash = async ({
  evidence: rawEvidence,
  nativeTxCompactCbor,
  ...args
}: Common & {
  readonly evidence: ScriptIntegrityHashMissingEvidence;
  readonly nativeTxCompactCbor: string;
}) => {
  const evidence = prepareScriptIntegrityHashMissingEvidence(rawEvidence);
  if (!scriptIntegrityHashMissingUsesDirectNonEmptyHash(evidence))
    throw new Error(
      "scriptIntegrityHashMissing DirectNonEmptyHash requires Dir B with non-empty script_integrity_hash",
    );
  const nextDatum = Data.to(
    {
      fraud_prover: args.signer.paymentKeyHash,
      data: {
        subject: evidence.subject,
        script_integrity_hash: evidence.scriptIntegrityHash,
        contains_non_native_script: false,
        has_redeemers: false,
      },
    } as never,
    ScriptIntegrityStep04DatumSchema as never,
  );
  return await buildScriptIntegrityHashMissingStep03({
    ...args,
    nextDatum,
    buildArgs: ({ input_index, output_index }) => ({
      DirectNonEmptyHash: {
        input_index,
        output_index,
        native_tx_compact_cbor: nativeTxCompactCbor,
      },
    }),
  });
};
