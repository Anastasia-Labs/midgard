import {
  commitCountedRootProgram,
  getHeaderFromStateQueueDatum,
  getLinkedListNodeViewFromUTxO,
  type Header,
  HUB_ORACLE_ASSET_NAME,
  OutputReference,
  Proof,
  requireInputIndex,
  requireOwnSpendPurpose,
  requireReferenceInputIndex,
  requireUniqueOutputIndex,
  ROOT_DOMAINS,
  type RootMembershipProof,
  WithdrawalInfo,
} from "@al-ft/midgard-sdk/core";
import {
  committedWithdrawalKeyBytes,
  committedWithdrawalValueBytes,
  DoubleWithdrawStep01CarriedSpendRedeemer,
  DoubleWithdrawStep01SpendRedeemer,
  DoubleWithdrawStep02Datum,
  type DoubleWithdrawStep02State,
  doubleWithdrawStep02State,
  isPayableWithdrawalLeaf,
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

import { parseHex, requireRecord } from "../json-file.js";
import {
  requireLinearFaultReferenceScript,
  requireLinearFaultThreadUtxo,
} from "../linear-fault-family.js";
import type { PreparedDoubleWithdrawInclusion } from "../prepare-double-withdraw.js";
import {
  fetchUtxoByOutRef,
  parseOutRef,
  requireSingletonUtxo,
  type ResolvedProverSigner,
  resolveFraudulentHeaderHash,
} from "../runtime.js";
import { completeStep, fundStep } from "../step-completion.js";
import { finishStep } from "../step-completion.js";
import { requireInitialStepDatum } from "../step-support.js";
import { computationThreadOutputPredicate, uniqueUtxos } from "../tx-layout.js";
import { workflowReferenceScript } from "../workflow/transaction-boundary.js";
import { type LocallyEvaluatedTransaction } from "../workflow/transaction-boundary.js";
import {
  DOUBLE_WITHDRAW_CATEGORY_LABEL,
  type DoubleWithdrawContracts,
} from "./contracts.js";
import {
  buildDoubleWithdrawStructuredEvidenceTree,
  type DoubleWithdrawMembershipCarriageMode,
  doubleWithdrawSubmitError,
  resolveDoubleWithdrawStructuredEvidence,
} from "./submit-common.js";

export type SubmitDoubleWithdrawInclusion = PreparedDoubleWithdrawInclusion & {
  readonly withdrawalMembershipProof: Proof;
};

export const parseSubmitDoubleWithdrawInclusion = (
  value: unknown,
): SubmitDoubleWithdrawInclusion => {
  const record = requireRecord(value, "--withdrawal-inclusion");
  const withdrawalIdCbor = parseHex(
    record.withdrawalIdCbor,
    "--withdrawal-inclusion.withdrawalIdCbor",
  );
  const withdrawalInfoCbor = parseHex(
    record.withdrawalInfoCbor,
    "--withdrawal-inclusion.withdrawalInfoCbor",
  );
  const withdrawalsPhasRoot = parseHex(
    record.withdrawalsPhasRoot,
    "--withdrawal-inclusion.withdrawalsPhasRoot",
    32,
  );
  const withdrawalMembershipProofCbor = parseHex(
    record.withdrawalMembershipProofCbor,
    "--withdrawal-inclusion.withdrawalMembershipProofCbor",
  );
  return {
    withdrawalIdCbor,
    withdrawalInfoCbor,
    withdrawalsPhasRoot,
    withdrawalMembershipProofCbor,
    withdrawalMembershipProof: Data.from(withdrawalMembershipProofCbor, Proof),
  };
};

export type DerivedDoubleWithdrawMembership = {
  readonly committedWithdrawal: RootMembershipProof<
    OutputReference,
    WithdrawalInfo
  >;
};

export const deriveDoubleWithdrawMembership = async ({
  header,
  inclusion,
}: {
  readonly header: Header;
  readonly inclusion: SubmitDoubleWithdrawInclusion;
}): Promise<DerivedDoubleWithdrawMembership> => {
  const root = await Effect.runPromise(
    commitCountedRootProgram({
      domain: ROOT_DOMAINS.withdrawals,
      phasRoot: inclusion.withdrawalsPhasRoot,
      count: header.withdrawalCount,
    }),
  );
  if (root !== header.withdrawalsRoot) {
    throw doubleWithdrawSubmitError(
      `withdrawals PHAS root does not open the on-chain counted root: derived=${root} header=${header.withdrawalsRoot}.`,
    );
  }
  const key = Data.from(inclusion.withdrawalIdCbor, OutputReference);
  const value = Data.from(inclusion.withdrawalInfoCbor, WithdrawalInfo);
  if (committedWithdrawalKeyBytes(key) !== inclusion.withdrawalIdCbor) {
    throw doubleWithdrawSubmitError(
      "withdrawal id bytes are not in canonical serialiseData form.",
    );
  }
  if (committedWithdrawalValueBytes(value) !== inclusion.withdrawalInfoCbor) {
    throw doubleWithdrawSubmitError(
      "withdrawal info bytes are not in canonical serialiseData form.",
    );
  }
  return {
    committedWithdrawal: {
      domain: ROOT_DOMAINS.withdrawals,
      root: header.withdrawalsRoot,
      phas_root: inclusion.withdrawalsPhasRoot,
      count: header.withdrawalCount,
      key,
      value,
      proof: inclusion.withdrawalMembershipProof,
    },
  };
};

export type DoubleWithdrawStep01Build = {
  readonly transaction: LocallyEvaluatedTransaction;
  readonly nextThreadOutRef: string;
  readonly fraudulentHeaderHash: string;
  readonly computationThreadUnit: string;
  readonly secondStepAddress: string;
  readonly step02State: DoubleWithdrawStep02State;
  readonly inputIndex: number;
  readonly outputIndex: number;
  readonly hubOracleRefInputIndex: number;
  readonly stateQueueNodeRefInputIndex: number;
};

export const buildDoubleWithdrawStep01 = async ({
  lucid,
  contracts,
  categoryId,
  network,
  signer,
  threadOutRef,
  stateQueueBlockOutRef,
  inclusion,
  evidenceReferences,
  membershipCarriageMode,
  referenceScriptUtxo,
}: {
  readonly lucid: LucidEvolution;
  readonly contracts: DoubleWithdrawContracts;
  readonly categoryId: string;
  readonly network: Network;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly stateQueueBlockOutRef: string;
  readonly inclusion: SubmitDoubleWithdrawInclusion;
  /** Published `StructuredDataCarriage` inline-datum UTxOs; when present, step-01 sends `StructuredEvidence`. */
  readonly evidenceReferences?: readonly UTxO[];
  /** Optional inline envelope selector when `evidenceReferences` is omitted (`"bare"` by default). */
  readonly membershipCarriageMode?: DoubleWithdrawMembershipCarriageMode;
  readonly referenceScriptUtxo: UTxO;
}): Promise<DoubleWithdrawStep01Build> => {
  const [{ threadUtxo, threadToken }, hubOracleUtxo, stateQueueBlockUtxo] =
    await Promise.all([
      requireLinearFaultThreadUtxo({
        family: DOUBLE_WITHDRAW_CATEGORY_LABEL,
        lucid,
        contracts,
        categoryId,
        stepIndex: 0,
        threadOutRef,
      }),
      requireSingletonUtxo({
        lucid,
        address: credentialToAddress(
          network,
          scriptHashToCredential(contracts.hubOraclePolicyId),
        ),
        unit: toUnit(contracts.hubOraclePolicyId, HUB_ORACLE_ASSET_NAME),
        label: "double-withdraw step-01 hub oracle",
      }),
      fetchUtxoByOutRef({
        lucid,
        outRef: parseOutRef(
          stateQueueBlockOutRef,
          "--state-queue-block-out-ref",
        ),
        label: "double-withdraw step-01 state-queue block",
      }),
    ]);
  requireInitialStepDatum({ threadUtxo, signer });
  const stateQueueHeaderHash = resolveFraudulentHeaderHash({
    stateQueuePolicyId: contracts.stateQueuePolicyId,
    fraudulentBlockUtxo: stateQueueBlockUtxo,
  });
  if (stateQueueHeaderHash !== threadToken.fraudulentHeaderHash) {
    throw doubleWithdrawSubmitError(
      `state-queue header ${stateQueueHeaderHash} does not match thread ${threadToken.fraudulentHeaderHash}.`,
    );
  }
  const node = await Effect.runPromise(
    getLinkedListNodeViewFromUTxO(stateQueueBlockUtxo),
  );
  const header = await Effect.runPromise(getHeaderFromStateQueueDatum(node));
  const { committedWithdrawal } = await deriveDoubleWithdrawMembership({
    header,
    inclusion,
  });
  if (!isPayableWithdrawalLeaf(committedWithdrawal.value)) {
    throw doubleWithdrawSubmitError(
      "step-01 refuses a non-payable first leaf; expected WithdrawalIsValid.",
    );
  }
  const step02State = doubleWithdrawStep02State({
    challengedHeaderHash: stateQueueHeaderHash,
    committedWithdrawal,
  });
  const structuredPlan = resolveDoubleWithdrawStructuredEvidence({
    membership: committedWithdrawal,
    evidenceReferences,
    membershipCarriageMode,
  });

  const funding = await fundStep(lucid, {
    signer,
    ...(evidenceReferences === undefined
      ? {}
      : { excluding: evidenceReferences }),
  });
  const step02Datum = Data.to(
    { fraud_prover: signer.paymentKeyHash, data: step02State },
    DoubleWithdrawStep02Datum,
  );
  const outputMatches = computationThreadOutputPredicate({
    address: contracts.steps[1].spendingScriptAddress,
    datum: step02Datum,
    unit: threadToken.unit,
  });
  let layout:
    | {
        inputIndex: bigint;
        outputIndex: bigint;
        hubOracleRefInputIndex: bigint;
        stateQueueNodeRefInputIndex: bigint;
      }
    | undefined;
  const redeemer = ((ctx) => {
    requireOwnSpendPurpose(ctx, threadUtxo, "double-withdraw step-01");
    layout = {
      inputIndex: requireInputIndex(ctx, threadUtxo, "double-withdraw step-01"),
      outputIndex: requireUniqueOutputIndex(
        ctx.outputs,
        outputMatches,
        "double-withdraw step-01 output",
      ),
      hubOracleRefInputIndex: requireReferenceInputIndex(
        ctx,
        hubOracleUtxo,
        "double-withdraw step-01 hub oracle",
      ),
      stateQueueNodeRefInputIndex: requireReferenceInputIndex(
        ctx,
        stateQueueBlockUtxo,
        "double-withdraw step-01 state-queue node",
      ),
    };
    if (structuredPlan !== undefined && evidenceReferences !== undefined) {
      return Data.to(
        {
          Continue: [
            {
              input_index: layout.inputIndex,
              output_index: layout.outputIndex,
              hub_ref_input_index: layout.hubOracleRefInputIndex,
              state_queue_node_ref_input_index:
                layout.stateQueueNodeRefInputIndex,
              committed_withdrawal: {
                StructuredEvidence: {
                  tree: buildDoubleWithdrawStructuredEvidenceTree({
                    planned: structuredPlan,
                    evidenceReferences,
                    ctx,
                    stepLabel: "double-withdraw step-01",
                  }),
                },
              },
            },
          ],
        },
        DoubleWithdrawStep01CarriedSpendRedeemer,
      );
    }
    if (membershipCarriageMode === "inline") {
      return Data.to(
        {
          Continue: [
            {
              input_index: layout.inputIndex,
              output_index: layout.outputIndex,
              hub_ref_input_index: layout.hubOracleRefInputIndex,
              state_queue_node_ref_input_index:
                layout.stateQueueNodeRefInputIndex,
              committed_withdrawal: {
                InlineEvidence: { value: committedWithdrawal },
              },
            },
          ],
        },
        DoubleWithdrawStep01CarriedSpendRedeemer,
      );
    }
    return Data.to(
      {
        Continue: [
          {
            input_index: layout.inputIndex,
            output_index: layout.outputIndex,
            hub_ref_input_index: layout.hubOracleRefInputIndex,
            state_queue_node_ref_input_index:
              layout.stateQueueNodeRefInputIndex,
            committed_withdrawal: committedWithdrawal,
          },
        ],
      },
      DoubleWithdrawStep01SpendRedeemer,
    );
  }) satisfies BuildTxWithRedeemer;
  const stepReference = requireLinearFaultReferenceScript({
    family: DOUBLE_WITHDRAW_CATEGORY_LABEL,
    utxo: referenceScriptUtxo,
    expectedScriptHash: contracts.steps[0].spendingScriptHash,
    stepIndex: 0,
  });
  const tx = funding.tx
    .collectFrom([threadUtxo], redeemer)
    .readFrom([
      ...uniqueUtxos([
        ...(evidenceReferences ?? []),
        hubOracleUtxo,
        stateQueueBlockUtxo,
        stepReference,
      ]),
    ])
    .pay.ToContract(
      contracts.steps[1].spendingScriptAddress,
      { kind: "inline", value: step02Datum },
      {
        lovelace: threadUtxo.assets.lovelace ?? 0n,
        [threadToken.unit]: 1n,
      },
    );
  const signed = await completeStep(tx, funding);
  if (layout === undefined) {
    throw doubleWithdrawSubmitError("step-01 layout was not resolved.");
  }
  const transaction = finishStep(signed, {
    referenceScripts: [
      workflowReferenceScript({
        role: "V1 fraud-proof double-withdraw step-01",
        utxo: referenceScriptUtxo,
        expectedScript: contracts.steps[0].spendingScript,
      }),
    ],
  });
  return {
    transaction,
    nextThreadOutRef: `${transaction.txHash}#${layout.outputIndex.toString()}`,
    fraudulentHeaderHash: threadToken.fraudulentHeaderHash,
    computationThreadUnit: threadToken.unit,
    secondStepAddress: contracts.steps[1].spendingScriptAddress,
    step02State,
    inputIndex: Number(layout.inputIndex),
    outputIndex: Number(layout.outputIndex),
    hubOracleRefInputIndex: Number(layout.hubOracleRefInputIndex),
    stateQueueNodeRefInputIndex: Number(layout.stateQueueNodeRefInputIndex),
  };
};
