/**
 * `missing-signature` fault-proof family — off-chain wire
 * twins.
 *
 * **Rule.** Every required signer of every committed accepted transaction must
 * be witnessed: `∀t ∈ Ledger, ∀h ∈ required_signers(t): ∃(v, s) ∈
 * addr_tx_wits(t): blake2b_224(v) == h`.
 *
 * **Violation.** A block commits an accepted transaction naming a required
 * signer (body field 4) whose witness is absent from the address-witness
 * collection (witness field 7). The forced direction instead authenticates
 * RequiredSignerUnsigned and proves that exact required signer genuinely
 * signed, or that the reason coordinate names no required signer.
 *
 * The accepted-invalid proof is a three-step computation thread (`step_01`,
 * `step_02`, `step_04`):
 *
 * 1. bind the bad transaction to the block's counted `transactions_root` and
 *    forward the §2.5 anchor — the transaction id plus the `witness_set_hash`
 *    read off the block-committed compact structure (§3's id preimage is the
 *    body alone, so the id says nothing about the witness set);
 * 2. open body field 4 (`required_signers`) through the §8.8 door, select
 *    the accused 28-byte signer hash by its fixed-28-byte-stride ordinal, and
 *    hand it directly to `step_04` with an empty walk checkpoint; and
 * 3. (`step_04`) open witness field 7 (`address_witnesses`) through the door
 *    against the thread-anchored `witness_set_hash`, then walk the
 *    authenticated preimage in bounded batches, proving no witness carries a
 *    valid Ed25519 signature for the accused signer hash. Each non-terminal
 *    batch commits a canonical checkpoint into the thread datum; the terminal
 *    batch burns the thread and mints the permanent proof.
 *
 * Production catalogue category: `missingSignature` (`0000000e`). The
 * asset-name helper accepts the deployed category id so callers remain bound
 * to the manifest they are submitting against.
 *
 * This module is the strict TypeScript twin of
 * `onchain/plutarch/src/Midgard/FaultProof/MissingSignature.hs`.
 * Field order in every `Data.Object` mirrors the on-chain record declarations
 * 1:1 — the PlutusData encoding is positional, so re-ordering here would
 * silently produce redeemers the validators reject.
 */

export {
  MISSING_SIGNATURE_VIOLATION_ID,
  missingSignatureRequiredSignerIsPresent,
  MissingSignatureStep01Args,
  MissingSignatureStep01ArgsSchema,
  MissingSignatureStep01CarriedSpendRedeemer,
  MissingSignatureStep01CarriedSpendRedeemerSchema,
  MissingSignatureStep01ForcedAcceptedContinue,
  MissingSignatureStep01ForcedAcceptedContinueSchema,
  MissingSignatureStep01SpendRedeemer,
  MissingSignatureStep01SpendRedeemerSchema,
  MissingSignatureStep02Args,
  MissingSignatureStep02ArgsSchema,
  MissingSignatureStep02Datum,
  MissingSignatureStep02DatumSchema,
  MissingSignatureStep02SpendRedeemer,
  MissingSignatureStep02SpendRedeemerSchema,
  MissingSignatureStep02State,
  MissingSignatureStep02StateSchema,
  MissingSignatureStep04Datum,
  MissingSignatureStep04DatumSchema,
  MissingSignatureStep04State,
  MissingSignatureStep04StateSchema,
  missingSignatureThreadTokenAssetName,
  missingSignatureVkeyHash,
} from "./missing-signature.find-missing-required-signer-index.js";
export {
  MISSING_SIGNATURE_ADDRESS_WITNESS_STRIDE,
  MISSING_SIGNATURE_WITNESS_SCAN_BATCH_SIZE,
  type MissingSignatureFieldWalkCheckpoint,
  missingSignatureFieldWalkCheckpoint,
  MissingSignatureForcedSignerArgsSchema,
  MissingSignatureForcedSignerDatumSchema,
  MissingSignatureForcedSignerSpendRedeemerSchema,
  MissingSignatureForcedSignerStateSchema,
  MissingSignatureForcedStepArgsSchema,
  MissingSignatureForcedStepDatum,
  MissingSignatureForcedStepDatumSchema,
  MissingSignatureForcedStepSpendRedeemer,
  MissingSignatureForcedStepSpendRedeemerSchema,
  MissingSignatureForcedWitnessArgsSchema,
  MissingSignatureForcedWitnessStateSchema,
  missingSignatureStep02StateFromVerifiedTx,
  MissingSignatureStep04Args,
  MissingSignatureStep04ArgsSchema,
  MissingSignatureStep04SpendRedeemer,
  MissingSignatureStep04SpendRedeemerSchema,
  resolveMissingSignatureFieldWalkCheckpoint,
} from "./missing-signature.missing-signature-field-walk-checkpoint.js";
export {
  decodeMissingSignatureStep02Datum,
  decodeMissingSignatureStep04Datum,
  encodeMissingSignatureStep02Datum,
  encodeMissingSignatureStep04Datum,
  MissingSignatureForcedSignerDatum,
  MissingSignatureForcedSignerSpendRedeemer,
  MissingSignatureForcedWitnessDatum,
  MissingSignatureForcedWitnessDatumSchema,
  MissingSignatureForcedWitnessSpendRedeemer,
  MissingSignatureForcedWitnessSpendRedeemerSchema,
  type MissingSignatureSourceKind,
  MissingSignatureStep02ForcedAcceptedDatum,
  MissingSignatureStep02ForcedAcceptedDatumSchema,
  MissingSignatureStep02ForcedAcceptedState,
  MissingSignatureStep02ForcedAcceptedStateSchema,
  type MissingSignatureStep02ResolvedState,
  MissingSignatureStep04ForcedAcceptedDatum,
  MissingSignatureStep04ForcedAcceptedDatumSchema,
  MissingSignatureStep04ForcedAcceptedState,
  MissingSignatureStep04ForcedAcceptedStateSchema,
  type MissingSignatureStep04ResolvedState,
} from "./missing-signature.missing-signature-forced-signer-datum.js";
