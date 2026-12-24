import { aikenSerialisedPlutusDataCborPreservingMapOrder } from "@al-ft/midgard-core/plutus-data-cbor";
import {
  commitCountedRootProgram,
  DepositInfo,
  EMPTY_MERKLE_TREE_ROOT,
  type Header,
  OutputReference,
  Proof,
  ROOT_DOMAINS,
  type RootMembershipProof,
} from "@al-ft/midgard-sdk/core";
import {
  depositCommittedInfoHashFromInlineDataCbor,
  depositCommittedInfoHashTotalCbor,
  depositInfoCommitmentCbor,
  FABRICATED_DEPOSIT_MAX_EVENT_LEAF_BYTES,
  type FabricatedDepositStep02State,
} from "@al-ft/midgard-sdk/fraud-proof";
import { Data, type Script } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { type FabricatedHistoryEnvironment } from "./fabricated-history-witness.js";
import { parseHex, requireRecord } from "./json-file.js";
import { type LocallyEvaluatedTransaction } from "./workflow/transaction-boundary.js";

/** Human-readable family label used in every local failure message. */
export const FABRICATED_DEPOSIT_CATEGORY_LABEL = "fabricated-deposit";

/** One deployed step of the `fabricated-deposit` chain. */
export type FabricatedDepositStepContract = {
  readonly spendingScript: Script;
  readonly spendingScriptHash: string;
  readonly spendingScriptAddress: string;
};

/**
 * The already-resolved contracts a `fabricated-deposit` submission needs.
 *
 * Passed in explicitly after canonical deployment resolution. This keeps the
 * arity guard in `applyBlueprintParams` the single place where scripts are
 * parameterized.
 */
export type FabricatedDepositContracts = {
  readonly history: FabricatedHistoryEnvironment;
  /** Steps 01..04, in order. */
  readonly steps: readonly [
    FabricatedDepositStepContract,
    FabricatedDepositStepContract,
    FabricatedDepositStepContract,
    FabricatedDepositStepContract,
  ];
  readonly computationThread: {
    readonly policyId: string;
    readonly mintingScript: Script;
  };
  readonly fraudProof: {
    readonly policyId: string;
    readonly mintingScript: Script;
    readonly spendingScriptAddress: string;
  };
  readonly hubOraclePolicyId: string;
  readonly stateQueuePolicyId: string;
  /** Catalogue category id of `fabricatedDeposit`, as deployed. */
  readonly categoryId: string;
};

/** Prepared committed-deposit inclusion produced by `prepare-fabricated-deposit`. */
export type SubmitFabricatedDepositInclusion = {
  readonly committedDepositIdCbor: string;
  readonly committedDepositInfoCbor: string;
  readonly depositsPhasRoot: string;
  readonly depositMembershipProof: Proof;
  readonly depositMembershipProofCbor: string;
};

export const parseSubmitFabricatedDepositInclusion = (
  value: unknown,
): SubmitFabricatedDepositInclusion => {
  const record = requireRecord(value, "--deposit-inclusion");
  const committedDepositIdCbor = parseHex(
    record.committedDepositIdCbor,
    "--deposit-inclusion.committedDepositIdCbor",
  );
  const committedDepositInfoCbor = parseHex(
    record.committedDepositInfoCbor,
    "--deposit-inclusion.committedDepositInfoCbor",
  );
  const depositsPhasRoot = parseHex(
    record.depositsPhasRoot,
    "--deposit-inclusion.depositsPhasRoot",
    32,
  );
  const depositMembershipProofCbor = parseHex(
    record.depositMembershipProofCbor,
    "--deposit-inclusion.depositMembershipProofCbor",
  );
  return {
    committedDepositIdCbor,
    committedDepositInfoCbor,
    depositsPhasRoot,
    depositMembershipProof: Data.from(depositMembershipProofCbor, Proof),
    depositMembershipProofCbor,
  };
};

/** The membership witness the step-01 redeemer carries, plus its handoff state. */
export type FabricatedDepositStep01Handoff = {
  readonly committedDeposit: RootMembershipProof<OutputReference, DepositInfo>;
  readonly step02State: FabricatedDepositStep02State;
};

/**
 * Re-derives the step-01 handoff from the **on-chain** header.
 *
 * Fails closed when the supplied raw PHAS root and the header's own
 * `deposit_count` do not commit the header's `deposits_root`: that is exactly the
 * counted-root equality the L1 step re-establishes, so a witness that cannot
 * satisfy it locally can never satisfy it on chain.
 */
export const deriveFabricatedDepositStep01Handoff = async ({
  stateQueuePolicyId,
  header,
  blockTime,
  headerHash,
  inclusion,
}: {
  readonly stateQueuePolicyId: string;
  readonly header: Header;
  /** The challenged state-queue node's `block_time`. */
  readonly blockTime: bigint;
  readonly headerHash: string;
  readonly inclusion: SubmitFabricatedDepositInclusion;
}): Promise<FabricatedDepositStep01Handoff> => {
  const countedDepositsRoot = await Effect.runPromise(
    commitCountedRootProgram({
      domain: ROOT_DOMAINS.deposits,
      phasRoot: inclusion.depositsPhasRoot,
      count: header.depositCount,
    }),
  );
  if (countedDepositsRoot !== header.depositsRoot) {
    throw new Error(
      `--deposit-inclusion.depositsPhasRoot does not open the committed deposits_root: derived=${countedDepositsRoot}, header=${header.depositsRoot}.`,
    );
  }
  const key = Data.from(inclusion.committedDepositIdCbor, OutputReference);
  const value = Data.from(inclusion.committedDepositInfoCbor, DepositInfo);
  if (
    aikenSerialisedPlutusDataCborPreservingMapOrder(
      inclusion.committedDepositInfoCbor,
    ) !== inclusion.committedDepositInfoCbor
  )
    throw new Error(
      "--deposit-inclusion.committedDepositInfoCbor is not in serialiseData form",
    );
  const committedDeposit: RootMembershipProof<OutputReference, DepositInfo> = {
    domain: ROOT_DOMAINS.deposits,
    root: header.depositsRoot,
    phas_root: inclusion.depositsPhasRoot,
    count: header.depositCount,
    key,
    value,
    proof: inclusion.depositMembershipProof,
  };
  const step02State: FabricatedDepositStep02State = {
    state_queue_policy: stateQueuePolicyId,
    challenged_header_hash: headerHash,
    header_start_time: header.startTime,
    header_end_time: header.endTime,
    header_block_time: blockTime,
    committed_deposit_id: key,
    committed_deposit_info_hash: await Effect.runPromise(
      depositInfoCommitmentCbor(inclusion.committedDepositInfoCbor),
    ),
  };
  return { committedDeposit, step02State };
};

/** Whether a deposit leaf can be submitted via Step-01 Arm 0 (inline `DepositInfo` membership). */
export const canUseFabricatedDepositStep01InlineArm = (
  committedDepositInfoCbor: string,
): boolean => {
  const normalized = committedDepositInfoCbor.toLowerCase();
  if (normalized.length / 2 > FABRICATED_DEPOSIT_MAX_EVENT_LEAF_BYTES) {
    return false;
  }
  try {
    Data.from(normalized, DepositInfo);
    return (
      aikenSerialisedPlutusDataCborPreservingMapOrder(normalized) === normalized
    );
  } catch {
    return false;
  }
};

/** Step-01 Arm 1 handoff (carried leaf bytes/Data + carried membership-by-hash). */
export type FabricatedDepositStep01CarriedHandoff = {
  readonly committedDepositId: OutputReference;
  readonly step02State: FabricatedDepositStep02State;
};

/**
 * Re-derives the step-01 Arm 1 handoff from the on-chain header.
 * Supports oversized (> 16,384 B -> `""` sentinel), raw-byte, and `RefInlineData`
 * deposit leaves as well as 64-depth `mpf_chunked_verify` proofs.
 */
export const deriveFabricatedDepositStep01CarriedHandoff = async ({
  stateQueuePolicyId,
  header,
  blockTime,
  headerHash,
  inclusion,
  valueCarriageMode = "inline_bytes",
}: {
  readonly stateQueuePolicyId: string;
  readonly header: Header;
  readonly blockTime: bigint;
  readonly headerHash: string;
  readonly inclusion: SubmitFabricatedDepositInclusion;
  readonly valueCarriageMode?:
    | "inline_bytes"
    | "ref_chunks"
    | "ref_inline_data";
}): Promise<FabricatedDepositStep01CarriedHandoff> => {
  if (
    header.depositCount <= 0n ||
    inclusion.depositsPhasRoot === EMPTY_MERKLE_TREE_ROOT ||
    header.depositsRoot === EMPTY_MERKLE_TREE_ROOT
  ) {
    throw new Error(
      "--deposit-inclusion: Arm 1 requires non-empty deposits_root and deposit_count > 0.",
    );
  }
  const countedDepositsRoot = await Effect.runPromise(
    commitCountedRootProgram({
      domain: ROOT_DOMAINS.deposits,
      phasRoot: inclusion.depositsPhasRoot,
      count: header.depositCount,
    }),
  );
  if (countedDepositsRoot !== header.depositsRoot) {
    throw new Error(
      `--deposit-inclusion.depositsPhasRoot does not open the committed deposits_root: derived=${countedDepositsRoot}, header=${header.depositsRoot}.`,
    );
  }
  const key = Data.from(inclusion.committedDepositIdCbor, OutputReference);
  const committedDepositInfoHash = await Effect.runPromise(
    valueCarriageMode === "ref_inline_data"
      ? depositCommittedInfoHashFromInlineDataCbor(
          inclusion.committedDepositInfoCbor,
        )
      : depositCommittedInfoHashTotalCbor(inclusion.committedDepositInfoCbor),
  );
  const step02State: FabricatedDepositStep02State = {
    state_queue_policy: stateQueuePolicyId,
    challenged_header_hash: headerHash,
    header_start_time: header.startTime,
    header_end_time: header.endTime,
    header_block_time: blockTime,
    committed_deposit_id: key,
    committed_deposit_info_hash: committedDepositInfoHash,
  };
  return { committedDepositId: key, step02State };
};

export type FabricatedDepositStep01Build = {
  readonly transaction: LocallyEvaluatedTransaction;
  readonly walletSource: string;
  readonly proverAddress: string;
  readonly fraudProver: string;
  readonly threadOutRef: string;
  readonly nextThreadOutRef: string;
  readonly stateQueueBlockOutRef: string;
  readonly fraudulentHeaderHash: string;
  readonly computationThreadPolicyId: string;
  readonly computationThreadAssetName: string;
  readonly computationThreadUnit: string;
  readonly firstStepAddress: string;
  readonly secondStepAddress: string;
  readonly committedDepositIdCbor: string;
  readonly committedDepositInfoHash: string;
  readonly depositsPhasRoot: string;
  readonly committedDepositsRoot: string;
  readonly inputIndex: number;
  readonly outputIndex: number;
  readonly hubOracleRefInputIndex: number;
  readonly stateQueueNodeRefInputIndex: number;
};

export type FabricatedDepositStep01Layout = {
  readonly inputIndex: bigint;
  readonly outputIndex: bigint;
  readonly hubOracleRefInputIndex: bigint;
  readonly stateQueueNodeRefInputIndex: bigint;
};
