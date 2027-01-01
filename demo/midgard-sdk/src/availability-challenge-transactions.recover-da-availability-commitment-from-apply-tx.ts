import { formatUnknownError } from "@al-ft/midgard-core/error-format";
import { CML, Data, type UTxO } from "@lucid-evolution/lucid";

import * as Availability from "./availability-challenge.js";
import { fail } from "./availability-challenge-transactions.at.js";
import {
  cborTransaction,
  type RecoverDaAvailabilityCommitmentParams,
  type RecoveredDaAvailabilityCommitment,
} from "./availability-challenge-transactions.build-timeout-da-availability-challenge-tx-program.js";
import {
  CommitteeContinuation,
  CommitteeDaProof,
  DaVerifierRedeemers,
} from "./da-commit-proof.js";

/**
 * Recover one child's commitment from its admitted append's withdrawal.
 * The queue binds each entry to a node. Select by immutable header hash,
 * since a continuation or challenge can change the node's current outref.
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
    const { expectedHeaderHash, expectedCommitmentHash } = params;
    let commitment: Availability.DaAvailabilityCommitment;
    let commitmentHash: string;
    let attestedHash: string;
    try {
      const entries = Data.from(redeemerDataHex, DaVerifierRedeemers);
      const [entry, duplicate] = entries.filter(
        (item) => item.header_hash === expectedHeaderHash,
      );
      if (entry === undefined || duplicate !== undefined)
        throw new Error(
          `Expected exactly one proof for header ${expectedHeaderHash}`,
        );
      attestedHash = entry.da_commitment;
      const first = entries[0]!;
      const base = Data.castFrom(
        first.proof,
        CommitteeDaProof,
      ).availability_commitment;
      if (base.header_hash !== first.header_hash)
        throw new Error(
          "Commitment names a different header from its verifier entry",
        );
      if (entry === first) commitment = base;
      else {
        const child = Data.castFrom(entry.proof, CommitteeContinuation);
        commitment = {
          ...base,
          header_hash: entry.header_hash,
          payload_byte_length: child.payload_byte_length,
          tranche_descriptors: child.tranche_descriptors,
        };
      }
      commitmentHash = Availability.daAvailabilityCommitmentHash(commitment);
    } catch (cause) {
      return fail(
        `Cannot recover committee proof from the DA verifier withdrawal: ${formatUnknownError(cause)}`,
        "apply-commitment-unrecoverable",
      );
    }
    if (
      attestedHash !== commitmentHash ||
      commitmentHash !== expectedCommitmentHash
    ) {
      return fail(
        `Commitment hash mismatch for ${expectedHeaderHash} (proof ${attestedHash}, recovered ${commitmentHash}, queue ${expectedCommitmentHash})`,
        "commitment-hash-mismatch",
      );
    }
    return {
      commitment,
      commitmentHash,
      headerHash: expectedHeaderHash,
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
