import {
  CML,
  getAddressDetails,
  type LucidEvolution,
} from "@lucid-evolution/lucid";

import * as Availability from "./availability-challenge.js";
import {
  type BuiltDaAvailabilityTransaction,
  type DaAvailabilityDeployment,
  type DaAvailabilityRemovalParams,
  DaAvailabilityTransactionError,
  effect,
  fail,
  type TimeoutDaAvailabilityChallengeParams,
} from "./availability-challenge-transactions.at.js";
import { authenticPool } from "./availability-challenge-transactions.build-close-da-availability-challenge-tx-program.js";
import { daAvailabilityLedgerMinFee } from "./availability-challenge-transactions.complete.js";
import {
  daAvailabilityTimeoutChallengerFee,
  protocolParameters,
} from "./availability-challenge-transactions.plan-da-availability-timeout.js";
import { removal } from "./availability-challenge-transactions.removal.js";
import { planDaBondPoolSlash } from "./da-bond-pool.js";

const isCompletionFailure = (cause: unknown) =>
  cause instanceof DaAvailabilityTransactionError &&
  cause.reason === "completion-failed";

/** Distinct key hashes that must sign: key-address inputs, collateral, required signers. */
const vkeyWitnessCount = (built: BuiltDaAvailabilityTransaction): number => {
  const keys = new Set<string>();
  for (const u of [...built.spentOutRefs, ...built.collateralOutRefs]) {
    const credential = getAddressDetails(u.address).paymentCredential;
    if (credential?.type === "Key") keys.add(credential.hash);
  }
  const signers = built.tx.toTransaction().body().required_signers();
  for (let i = 0; i < (signers?.len() ?? 0); i++)
    keys.add(signers!.get(i).to_hex());
  return keys.size;
};

/**
 * Times out an expired challenge: burns the record and terminal
 * accumulator, removes the challenged block (the head, or its immediate
 * descendant first) under an Idle correction lock, and slashes the pooled DA
 * bond in the same transaction.
 *
 * Outputs, in order: the continued queue node (0), the correction lock (1),
 * the ONE challenger output `remaining - c + challenge_record_lovelace +
 * payout` (2), the pool continuing with `pool_in - taken` beside its NFT and
 * its datum unchanged (3), the removed node's rent (4). The inputs pay the
 * outputs and the fee exactly, so no wallet coin is spent; the wallet only
 * backs collateral.
 *
 * The fee is exactly `feePart + c`, `feePart = min(penalty, taken)`. `c` is
 * the least the ledger needs:
 * 1. with a slashed penalty (`feePart > 0`), `c = 0` is tried first; a full
 *    pool's penalty covers any timeout's fee;
 * 2. otherwise the transaction is built at `c = max_timeout_fee`, which also
 *    proves the cap suffices, and its ledger minimum fee is measured
 *    (`daAvailabilityLedgerMinFee`);
 * 3. `c = max(0, measured - feePart)` is rebuilt; should Lucid still refuse
 *    that fee, the capped build stands.
 * A `c` above the cap is refused (`timeout-challenger-fee-cap`).
 */
export const buildTimeoutDaAvailabilityChallengeTxProgram = (
  lucid: LucidEvolution,
  d: DaAvailabilityDeployment,
  p: TimeoutDaAvailabilityChallengeParams,
) =>
  effect(async () => {
    Availability.assertCanonicalDaAvailabilityParameters(d.parameters);
    authenticPool(d, p.pool);
    const { feePart } = planDaBondPoolSlash({
      poolLovelace: p.pool.assets.lovelace ?? 0n,
      parameters: d.parameters,
    });
    const { record, terminal, pool, challengerFeeLovelace, ...rest } = p;
    const attempt = (c: bigint) =>
      removal(
        lucid,
        d,
        { ...rest, feeLovelace: feePart + c },
        { record, terminal, pool, feePart },
      );
    if (challengerFeeLovelace !== undefined)
      return attempt(challengerFeeLovelace);
    if (feePart > 0n) {
      try {
        return await attempt(0n);
      } catch (cause) {
        if (!isCompletionFailure(cause)) throw cause;
      }
    }
    const cap = d.parameters.max_timeout_fee_lovelace;
    let capped: BuiltDaAvailabilityTransaction;
    try {
      capped = await attempt(cap);
    } catch (cause) {
      if (!isCompletionFailure(cause)) throw cause;
      return fail(
        `Timeout does not complete even at c = max_timeout_fee_lovelace ${cap}: ${(cause as Error).message}`,
        "timeout-challenger-fee-cap",
      );
    }
    const referenceScriptBytes = [
      ...capped.referenceOutRefs,
      ...capped.spentOutRefs,
    ].reduce(
      (total, u) =>
        total + (u.scriptRef ? BigInt(u.scriptRef.script.length / 2) : 0n),
      0n,
    );
    const measured = daAvailabilityLedgerMinFee({
      unsignedCbor: capped.unsignedCbor,
      protocolParameters: protocolParameters(lucid),
      referenceScriptBytes,
      vkeyWitnessCount: vkeyWitnessCount(capped),
    });
    const c = daAvailabilityTimeoutChallengerFee({
      feePartLovelace: feePart,
      requiredFeeLovelace: measured,
      parameters: d.parameters,
    });
    if (c >= cap) return capped;
    try {
      return await attempt(c);
    } catch (cause) {
      if (!isCompletionFailure(cause)) throw cause;
      return capped;
    }
  });

export const buildPruneDaUnavailableBlockDescendantTxProgram = (
  lucid: LucidEvolution,
  d: DaAvailabilityDeployment,
  p: DaAvailabilityRemovalParams,
) =>
  effect(() => {
    if (!p.descendant) fail("Pruning requires an immediate descendant");
    return removal(lucid, d, p);
  });

export const buildRemoveDaUnavailableBlockTxProgram = (
  lucid: LucidEvolution,
  d: DaAvailabilityDeployment,
  p: DaAvailabilityRemovalParams,
) =>
  effect(() => {
    if (p.descendant) fail("Block removal cannot include a descendant");
    return removal(lucid, d, p);
  });

export type RecoverDaAvailabilityCommitmentParams = {
  /** Transaction hash of the `CommitBlockHeader` transaction that created the node. */
  readonly commitTxHash: string;
  /** The committee `da_verifier` withdrawal script hash whose redeemer carries `CommitteeDaProof`. */
  readonly daVerifierScriptHash: string;
  /**
   * A transaction's CBOR by id, or `undefined` when unknown.
   */
  readonly fetchTransactionCbor: (
    txHash: string,
  ) => Promise<string | undefined>;
  /** When given, the recovered commitment must hash to it. */
  readonly expectedCommitmentHash?: string;
  /** When given, the recovered commitment must name this header hash. */
  readonly expectedHeaderHash?: string;
};

export type RecoveredDaAvailabilityCommitment = {
  readonly commitment: Availability.DaAvailabilityCommitment;
  readonly commitmentHash: string;
  readonly headerHash: string;
  readonly commitTxHash: string;
};

export const cborTransaction = async (
  fetch: RecoverDaAvailabilityCommitmentParams["fetchTransactionCbor"],
  txHash: string,
) => {
  const cbor = await fetch(txHash);
  if (cbor === undefined) return undefined;
  const tx = CML.Transaction.from_cbor_hex(cbor);
  if (CML.hash_transaction(tx.body()).to_hex() !== txHash) {
    tx.free();
    return fail(
      `Fetched transaction does not hash to ${txHash}`,
      "apply-commitment-unrecoverable",
    );
  }
  return tx;
};
