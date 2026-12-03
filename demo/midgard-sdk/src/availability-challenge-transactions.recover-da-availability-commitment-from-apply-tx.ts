import { CML, Data, type UTxO } from "@lucid-evolution/lucid";

import * as Availability from "./availability-challenge.js";
import { fail } from "./availability-challenge-transactions.at.js";
import {
  cborTransaction,
  type RecoverDaAvailabilityCommitmentParams,
  type RecoveredDaAvailabilityCommitment,
} from "./availability-challenge-transactions.build-timeout-da-availability-challenge-tx-program.js";
import { DaVerifierRedeemer } from "./da-commit-proof.js";
import { CommitteeDaProof } from "./da-verifier.js";

/**
 * Recovers the full attested `CommitmentV1` an availability-challenge Open
 * needs directly from the `CommitBlockHeader` transaction's withdraw-zero
 * `committee_da_verifier` redeemer (`DaVerifierRedeemer.proof ->
 * CommitteeDaProof.availability_commitment`).
 */
export const recoverDaAvailabilityCommitmentFromCommitTx = async (
  params: RecoverDaAvailabilityCommitmentParams,
): Promise<RecoveredDaAvailabilityCommitment> => {
  const commitTx =
    (await cborTransaction(params.fetchTransactionCbor, params.commitTxHash)) ??
    fail(
      `Commit transaction ${params.commitTxHash} is unknown`,
      "apply-commitment-unrecoverable",
    );
  try {
    const withdrawals = commitTx.body().withdrawals();
    if (!withdrawals) {
      return fail(
        "Commit transaction carries no withdrawals",
        "apply-commitment-unrecoverable",
      );
    }
    const keys = withdrawals.keys();
    const sortedWithdrawals: {
      readonly networkId: number;
      readonly credentialRank: number;
      readonly credentialHashHex: string;
      readonly scriptHash: string | undefined;
      readonly coin: bigint;
    }[] = [];
    for (let i = 0; i < keys.len(); i++) {
      const rewardAddress = keys.get(i);
      const payment = rewardAddress.payment();
      const scriptHash = payment.as_script()?.to_hex().toLowerCase();
      const pubKeyHash = payment.as_pub_key()?.to_hex().toLowerCase();
      const coin = withdrawals.get(rewardAddress) ?? -1n;
      sortedWithdrawals.push({
        networkId: rewardAddress.to_address().network_id(),
        // Cardano Ledger Ord Credential places ScriptHash before KeyHash.
        credentialRank: scriptHash !== undefined ? 0 : 1,
        credentialHashHex: scriptHash ?? pubKeyHash ?? "",
        scriptHash,
        coin,
      });
    }
    sortedWithdrawals.sort(
      (a, b) =>
        a.networkId - b.networkId ||
        a.credentialRank - b.credentialRank ||
        (a.credentialHashHex < b.credentialHashHex
          ? -1
          : a.credentialHashHex > b.credentialHashHex
            ? 1
            : 0),
    );

    const targetScriptHash = params.daVerifierScriptHash.toLowerCase();
    const matchingIndexes = sortedWithdrawals
      .map((entry, idx) => ({ entry, idx }))
      .filter(({ entry }) => entry.scriptHash === targetScriptHash);
    if (matchingIndexes.length !== 1 || matchingIndexes[0]!.entry.coin !== 0n) {
      return fail(
        `Commit transaction must carry a unique 0-ADA withdrawal for da_verifier ${targetScriptHash}`,
        "apply-commitment-unrecoverable",
      );
    }
    const rewardIndex = BigInt(matchingIndexes[0]!.idx);
    const flatRedeemers = commitTx.witness_set().redeemers()?.to_flat_format();
    let redeemerDataHex: string | undefined;
    for (let i = 0; i < (flatRedeemers?.len() ?? 0); i++) {
      const candidate = flatRedeemers!.get(i);
      if (
        candidate.tag() === CML.RedeemerTag.Reward &&
        candidate.index() === rewardIndex
      ) {
        redeemerDataHex = candidate.data().to_cbor_hex();
        break;
      }
    }
    if (redeemerDataHex === undefined) {
      return fail(
        `Commit transaction is missing the Reward redeemer at index ${rewardIndex.toString()}`,
        "apply-commitment-unrecoverable",
      );
    }
    let outer: DaVerifierRedeemer;
    let proof: CommitteeDaProof;
    try {
      outer = Data.from(redeemerDataHex, DaVerifierRedeemer);
      proof = Data.castFrom(outer.proof, CommitteeDaProof);
    } catch (cause) {
      return fail(
        `Commit transaction da_verifier redeemer is not a valid CommitteeDaProof: ${cause instanceof Error ? cause.message : String(cause)}`,
        "apply-commitment-unrecoverable",
      );
    }
    const commitment = proof.availability_commitment;
    Availability.assertCanonicalDaAvailabilityCommitment(commitment);
    const headerHash = commitment.header_hash;
    if (outer.header_hash !== headerHash) {
      return fail(
        "da_verifier redeemer header_hash does not match availability_commitment.header_hash",
        "apply-commitment-unrecoverable",
      );
    }
    const commitmentHash =
      Availability.daAvailabilityCommitmentHash(commitment);
    if (outer.da_commitment !== commitmentHash) {
      return fail(
        "da_verifier redeemer da_commitment does not match availability_commitment hash",
        "commitment-hash-mismatch",
      );
    }
    if (
      params.expectedHeaderHash !== undefined &&
      headerHash !== params.expectedHeaderHash
    ) {
      return fail(
        `Recovered commitment header_hash ${headerHash} does not match ${params.expectedHeaderHash}`,
        "apply-commitment-unrecoverable",
      );
    }
    if (
      params.expectedCommitmentHash !== undefined &&
      commitmentHash !== params.expectedCommitmentHash
    ) {
      return fail(
        `Recovered commitment hash ${commitmentHash} does not match ${params.expectedCommitmentHash}`,
        "commitment-hash-mismatch",
      );
    }
    return {
      commitment,
      commitmentHash,
      headerHash,
      commitTxHash: params.commitTxHash,
    };
  } finally {
    commitTx.free();
  }
};

export type DaAvailabilitySnapshotUtxos = {
  readonly availabilityUtxos: readonly UTxO[];
  readonly stateQueueUtxos: readonly UTxO[];
  readonly correctionLockUtxos: readonly UTxO[];
  /** UTxOs at the DA bond pool address; the pool is omitted when absent. */
  readonly poolUtxos?: readonly UTxO[];
  readonly carrierUtxos?: readonly UTxO[];
};
