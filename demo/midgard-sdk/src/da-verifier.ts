import { asDataType } from "@al-ft/midgard-core/lucid-data";
import { Data } from "@lucid-evolution/lucid";

import {
  type DaAvailabilityCommitment,
  daAvailabilityCommitmentHash,
  DaAvailabilityCommitmentSchema,
  type DaAvailabilityParameters,
  encodeDaAvailabilityParameters,
} from "./availability-challenge.js";
import type { WithdrawalValidator } from "./common.js";
import {
  type DaCommitProof,
  type DaOutRef,
  DaVerifierRedeemer,
} from "./da-commit-proof.js";
import {
  applyBlueprintParams,
  type FaultProofBlueprint,
  makeWithdrawalValidator,
} from "./fraud-proof/contracts/blueprint.js";

export const DA_VERIFIER_SCRIPT_TITLES = {
  committee: "da_verifier.committee.withdraw",
  celestia: "da_verifier.celestia.withdraw",
} as const;

/** Committee-specific proof carried inside `DaVerifierRedeemer.proof`. */
export const CommitteeDaProofSchema = Data.Object({
  availability_commitment: DaAvailabilityCommitmentSchema,
  da_params_ref_input_index: Data.Integer(),
  pool_ref_input_index: Data.Integer(),
  signatures: Data.Bytes(),
});
export type CommitteeDaProof = Data.Static<typeof CommitteeDaProofSchema>;
export const CommitteeDaProof = asDataType<CommitteeDaProof>(
  CommitteeDaProofSchema,
);

export const encodeCommitteeDaVerifierRedeemer = (params: {
  readonly headerHash: string;
  readonly daCommitmentHex: string;
  readonly availabilityCommitment: DaAvailabilityCommitment;
  readonly daParamsRefInputIndex: number;
  readonly poolRefInputIndex: number;
  readonly signaturesHex: string;
}): string => {
  const proofData = Data.castTo(
    {
      availability_commitment: params.availabilityCommitment,
      da_params_ref_input_index: BigInt(params.daParamsRefInputIndex),
      pool_ref_input_index: BigInt(params.poolRefInputIndex),
      signatures: params.signaturesHex,
    },
    CommitteeDaProof,
  );
  return Data.to(
    {
      header_hash: params.headerHash,
      da_commitment: params.daCommitmentHex,
      proof: proofData,
    },
    DaVerifierRedeemer,
  );
};

/** Build a `DaCommitProof` for `committee-v1`. */
export const makeCommitteeDaCommitProof = (params: {
  readonly verifierScriptHash: string;
  readonly availabilityCommitment: DaAvailabilityCommitment;
  readonly daParamsOutRef: DaOutRef;
  readonly poolOutRef: DaOutRef;
  readonly signaturesHex: string;
}): DaCommitProof => {
  const commitmentHashHex = daAvailabilityCommitmentHash(
    params.availabilityCommitment,
  );
  const daCommitment = Buffer.from(commitmentHashHex, "hex");
  const extraRefInputs: readonly DaOutRef[] = [
    params.daParamsOutRef,
    params.poolOutRef,
  ];
  return {
    scheme: "committee-v1",
    daCommitment,
    verifierScriptHash: params.verifierScriptHash,
    extraRefInputs,
    encodeVerifierRedeemer: (layout) =>
      encodeCommitteeDaVerifierRedeemer({
        headerHash: params.availabilityCommitment.header_hash,
        daCommitmentHex: commitmentHashHex,
        availabilityCommitment: params.availabilityCommitment,
        daParamsRefInputIndex: layout.refInputIndexOf(params.daParamsOutRef),
        poolRefInputIndex: layout.refInputIndexOf(params.poolOutRef),
        signaturesHex: params.signaturesHex,
      }),
  };
};

/** Build the committee withdraw-zero DA verifier (`da_verifier.committee.withdraw`). */
export const buildCommitteeDaVerifierValidator = (
  blueprint: FaultProofBlueprint,
  contracts: {
    readonly daParamsGovernor: { readonly policyId: string };
    readonly hubOracle: { readonly policyId: string };
    readonly daBondPool: { readonly policyId: string };
  },
  availabilityParameters: DaAvailabilityParameters,
): WithdrawalValidator =>
  makeWithdrawalValidator(
    applyBlueprintParams(blueprint, DA_VERIFIER_SCRIPT_TITLES.committee, [
      contracts.daParamsGovernor.policyId,
      contracts.hubOracle.policyId,
      contracts.daBondPool.policyId,
      Data.from(encodeDaAvailabilityParameters(availabilityParameters)),
    ]),
  );

const VERIFICATION_KEY_HASH_HEX_REGEX = /^[0-9a-f]{56}$/u;

/** Build the Phase-1 Celestia withdraw-zero DA verifier (`da_verifier.celestia.withdraw`). */
export const buildCelestiaDaVerifierValidator = (
  blueprint: FaultProofBlueprint,
  celestiaAuthorityKeyHash: string,
): WithdrawalValidator => {
  const normalizedAuthority = celestiaAuthorityKeyHash.trim().toLowerCase();
  if (!VERIFICATION_KEY_HASH_HEX_REGEX.test(normalizedAuthority)) {
    throw new Error(
      `Invalid celestia_authority key hash: expected 28-byte (56-hex) VerificationKeyHash, got "${celestiaAuthorityKeyHash}"`,
    );
  }
  return makeWithdrawalValidator(
    applyBlueprintParams(blueprint, DA_VERIFIER_SCRIPT_TITLES.celestia, [
      normalizedAuthority,
    ]),
  );
};
