/**
 * The two no-index families, `input-no-idx` (a spent input) and
 * `reference-input-no-idx` (a reference input), share their step-01 and
 * step-03 builders. A subject holds what differs between them: the deployed
 * chain, the labels, and the on-chain schemas whose field names differ.
 */
import { type NativeTxInclusionCarriage } from "@al-ft/midgard-sdk/core";
import {
  InputNoIdxStep01SpendRedeemer,
  InputNoIdxStep02Datum,
  inputNoIdxStep02StateFromBadTx,
  InputNoIdxStep03Datum,
  InputNoIdxStep03SpendRedeemer,
  InputNoIdxStep04Datum,
  ReferenceInputNoIdxStep01SpendRedeemer,
  ReferenceInputNoIdxStep02Datum,
  referenceInputNoIdxStep02StateFromBadTx,
  ReferenceInputNoIdxStep03Datum,
  ReferenceInputNoIdxStep03SpendRedeemer,
  ReferenceInputNoIdxStep04Datum,
  referenceInputNoIdxStep04StateFromBadInput,
} from "@al-ft/midgard-sdk/fraud-proof";
import { Data, type Network } from "@lucid-evolution/lucid";

import {
  resolveInputNoIdxDeploymentContracts,
  resolveReferenceInputNoIdxDeploymentContracts,
} from "./runtime.js";

type NoIdxChain = Awaited<
  ReturnType<typeof resolveInputNoIdxDeploymentContracts>
>["contracts"]["nonExistentInputNoIndex"];

export type NoIdxDeployment = {
  readonly categoryId: string;
  readonly hubOraclePolicyId: string;
  readonly stateQueuePolicyId: string;
  readonly computationThreadPolicyId: string;
  readonly chain: NoIdxChain;
};

/** The challenged item a step-03 thread datum carries. */
export type NoIdxStep03Datum = {
  readonly fraudProver: string;
  readonly badItem: {
    readonly txId: string;
    readonly outputIndex: bigint;
  } | null;
};

export type NoIdxSubject = {
  /** The family label in diagnostics, e.g. `input-no-idx`. */
  readonly label: string;
  /** The deployment manifest's role prefix for the family's step scripts. */
  readonly scriptRole: string;
  /** What the family challenges: `input`. */
  readonly item: string;
  /** The same with its article: `an input`. */
  readonly challenged: string;
  readonly resolveDeployment: (params: {
    readonly blueprint: unknown;
    readonly deploymentInfo: unknown;
    readonly network: Network;
  }) => Promise<NoIdxDeployment>;
  readonly step01Redeemer: (args: NativeTxInclusionCarriage) => string;
  readonly step02Datum: (fraudProver: string, verifiedTxId: string) => string;
  readonly readStep03Datum: (datum: string) => NoIdxStep03Datum;
  readonly step03Redeemer: (args: NativeTxInclusionCarriage) => string;
  readonly step04Datum: (
    fraudProver: string,
    badItem: { readonly txId: string; readonly outputIndex: bigint },
    producingTxId: string,
  ) => string;
};

export const INPUT_NO_IDX_SUBJECT: NoIdxSubject = {
  label: "input-no-idx",
  scriptRole: "non-existent-input-no-index",
  item: "input",
  challenged: "an input",
  resolveDeployment: async (params) => {
    const resolved = await resolveInputNoIdxDeploymentContracts({
      ...params,
      requireStateQueueMint: true,
    });
    return {
      categoryId: resolved.nonExistentInputNoIndexCategory.categoryId,
      hubOraclePolicyId: resolved.hubOraclePolicyId,
      stateQueuePolicyId: resolved.stateQueuePolicyId!,
      computationThreadPolicyId: resolved.contracts.computationThread.policyId,
      chain: resolved.contracts.nonExistentInputNoIndex,
    };
  },
  step01Redeemer: (args) =>
    Data.to({ Continue: [args] }, InputNoIdxStep01SpendRedeemer),
  step02Datum: (fraudProver, verifiedTxId) =>
    Data.to(
      {
        fraud_prover: fraudProver,
        data: inputNoIdxStep02StateFromBadTx(verifiedTxId),
      },
      InputNoIdxStep02Datum,
    ),
  readStep03Datum: (datum) => {
    const { fraud_prover, data } = Data.from(datum, InputNoIdxStep03Datum);
    return {
      fraudProver: fraud_prover,
      badItem:
        data === null
          ? null
          : {
              txId: data.bad_input_tx_id,
              outputIndex: data.bad_input_output_index,
            },
    };
  },
  step03Redeemer: (args) =>
    Data.to({ Continue: [args] }, InputNoIdxStep03SpendRedeemer),
  step04Datum: (fraudProver, badItem, producingTxId) =>
    Data.to(
      {
        fraud_prover: fraudProver,
        data: {
          producing_tx_id: producingTxId,
          bad_input_output_index: badItem.outputIndex,
        },
      },
      InputNoIdxStep04Datum,
    ),
};

export const REFERENCE_INPUT_NO_IDX_SUBJECT: NoIdxSubject = {
  label: "reference-input-no-idx",
  scriptRole: "reference-input-no-idx",
  item: "reference input",
  challenged: "a reference input",
  resolveDeployment: async (params) => {
    const resolved = await resolveReferenceInputNoIdxDeploymentContracts({
      ...params,
      requireStateQueueMint: true,
    });
    return {
      categoryId: resolved.referenceInputNoIdxCategory.categoryId,
      hubOraclePolicyId: resolved.hubOraclePolicyId,
      stateQueuePolicyId: resolved.stateQueuePolicyId!,
      computationThreadPolicyId: resolved.contracts.computationThread.policyId,
      chain: resolved.contracts.referenceInputNoIdx,
    };
  },
  step01Redeemer: (args) =>
    Data.to({ Continue: [args] }, ReferenceInputNoIdxStep01SpendRedeemer),
  step02Datum: (fraudProver, verifiedTxId) =>
    Data.to(
      {
        fraud_prover: fraudProver,
        data: referenceInputNoIdxStep02StateFromBadTx(verifiedTxId),
      },
      ReferenceInputNoIdxStep02Datum,
    ),
  readStep03Datum: (datum) => {
    const { fraud_prover, data } = Data.from(
      datum,
      ReferenceInputNoIdxStep03Datum,
    );
    return {
      fraudProver: fraud_prover,
      badItem:
        data === null
          ? null
          : {
              txId: data.bad_reference_input_tx_id,
              outputIndex: data.bad_reference_input_output_index,
            },
    };
  },
  step03Redeemer: (args) =>
    Data.to({ Continue: [args] }, ReferenceInputNoIdxStep03SpendRedeemer),
  step04Datum: (fraudProver, badItem, producingTxId) =>
    Data.to(
      {
        fraud_prover: fraudProver,
        data: referenceInputNoIdxStep04StateFromBadInput({
          badReferenceInput: {
            tx_id: badItem.txId,
            output_index: badItem.outputIndex,
          },
          producingTxId,
        }),
      },
      ReferenceInputNoIdxStep04Datum,
    ),
};
