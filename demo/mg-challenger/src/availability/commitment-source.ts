import type { FraudProofRawL1Transaction } from "@al-ft/midgard-fault-proofs/workflow/raw-l1-snapshot";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { CML } from "@lucid-evolution/lucid";

/** Re-assembles the full transaction CBOR from an admitted raw-L1 read. */
export const watcherRawTransactionCbor = (
  raw: Pick<
    FraudProofRawL1Transaction,
    "bodyCbor" | "witnessSetCbor" | "isValid"
  >,
): string => {
  const body = CML.TransactionBody.from_cbor_hex(raw.bodyCbor);
  const witnessSet = CML.TransactionWitnessSet.from_cbor_hex(
    raw.witnessSetCbor,
  );
  const transaction = CML.Transaction.new(
    body,
    witnessSet,
    raw.isValid,
    undefined,
  );
  try {
    return transaction.to_cbor_hex();
  } finally {
    transaction.free();
    witnessSet.free();
    body.free();
  }
};

const mintsUnit = (
  raw: FraudProofRawL1Transaction,
  policyId: string,
  assetName: string,
): boolean => {
  const body = CML.TransactionBody.from_cbor_hex(raw.bodyCbor);
  let mint: ReturnType<typeof body.mint> | undefined;
  let scriptHash: CML.ScriptHash | undefined;
  let tokens: ReturnType<NonNullable<typeof mint>["get_assets"]> | undefined;
  let assetNameObj: CML.AssetName | undefined;
  try {
    mint = body.mint();
    if (mint === undefined) return false;
    scriptHash = CML.ScriptHash.from_hex(policyId);
    tokens = mint.get_assets(scriptHash);
    if (tokens === undefined) return false;
    assetNameObj = CML.AssetName.from_hex(assetName);
    return tokens.get(assetNameObj) === 1n;
  } finally {
    assetNameObj?.free();
    tokens?.free();
    scriptHash?.free();
    mint?.free();
    body.free();
  }
};

/**
 * Sources the full `CommitmentV1` of a `committee-v1` state-queue node from
 * its `CommitBlockHeader` transaction's `da_verifier.committee.withdraw`
 * withdrawal redeemer.
 *
 * The recovered commitment must hash to the node's immutable `da_commitment`;
 * anything else is refused with the SDK's typed `commitment-hash-mismatch`
 * error, never used.
 */
export const recoverWatcherAttestedCommitment = async (input: {
  headerHash: string;
  expectedCommitmentHash: string;
  stateQueuePolicyId: string;
  daVerifierScriptHash: string;
  /** The admitted canonical history of one unit, in chain order. */
  readHistory(unit: string): Promise<readonly FraudProofRawL1Transaction[]>;
}): Promise<SDKDa.RecoveredDaAvailabilityCommitment> => {
  const nodeAssetName =
    SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX + input.headerHash;
  const history = await input.readHistory(
    input.stateQueuePolicyId + nodeAssetName,
  );
  const commits = history.filter(
    (transaction) =>
      transaction.isValid &&
      mintsUnit(transaction, input.stateQueuePolicyId, nodeAssetName),
  );
  if (commits.length !== 1)
    throw new SDKDa.DaAvailabilityTransactionError(
      `Committed header ${input.headerHash} has ${commits.length.toString()} canonical CommitBlockHeader transactions; exactly one is required`,
      "apply-commitment-unrecoverable",
    );
  const commitTx = commits[0]!;
  return await SDKDa.recoverDaAvailabilityCommitmentFromCommitTx({
    commitTxHash: commitTx.txHash,
    daVerifierScriptHash: input.daVerifierScriptHash,
    expectedCommitmentHash: input.expectedCommitmentHash,
    expectedHeaderHash: input.headerHash,
    fetchTransactionCbor: async (txHash) =>
      txHash === commitTx.txHash
        ? watcherRawTransactionCbor(commitTx)
        : undefined,
  });
};
