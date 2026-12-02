import { createPublicKey, verify as verifySignature } from "node:crypto";

import {
  computeDeploymentManifestJsonDigest,
  deploymentManifestHubOraclePolicyId,
  parseDeploymentManifestAvailabilityChallenge,
  parseDeploymentManifestEconomics,
  parseDeploymentManifestEventHistoryRecipe,
} from "@al-ft/midgard-core/deployment-manifest-identity";
import {
  computeFraudProofReleaseEconomicsPolicyDigest,
  FRAUD_PROOF_RELEASE_ECONOMICS_AUTHORITY,
  FRAUD_PROOF_RELEASE_ECONOMICS_POLICY_SCHEMA_VERSION,
  type FraudProofReleaseEconomicsAuthority,
  type ReleaseFraudProofEconomicsPolicy,
  validateVerifiedFraudProofReleaseEconomicsPolicy,
  type VerifiedFraudProofReleaseEconomicsPolicy,
} from "@al-ft/midgard-fault-proofs/workflow/release-economics-policy";
import {
  computeFraudProofReleaseFinalityPolicyDigest,
  FRAUD_PROOF_RELEASE_FINALITY_AUTHORITY,
  FRAUD_PROOF_RELEASE_FINALITY_POLICY_SCHEMA_VERSION,
  type FraudProofReleaseFinalityAuthority,
  releaseL1FinalityPolicyOf,
  validateVerifiedFraudProofReleaseFinalityPolicy,
  type VerifiedFraudProofReleaseFinalityPolicy,
} from "@al-ft/midgard-fault-proofs/workflow/release-finality-policy";

import {
  exactRecord,
  exactString,
  fail,
  HEX_28,
  HEX_32,
  HEX_64,
  WATCHER_DEPLOYMENT_AVAILABILITY_CHALLENGE_AUTHORITY_SCHEMA_VERSION,
  WATCHER_DEPLOYMENT_PROTOCOL_SCRIPT_AUTHORITY_SCHEMA_VERSION,
  WATCHER_SIGNED_DEPLOYMENT_IDENTITY_SCHEMA_VERSION,
  type WatcherDeploymentIdentityPolicy,
  type WatcherDeploymentTrustRoot,
} from "./deployment-identity.catalogue-category-to-contract.js";
import {
  parsePolicy,
  parseReleaseBindings,
  signaturePayload,
} from "./deployment-identity.parse-policy.js";
import {
  appliedScriptHashesByDeploymentIdentity,
  assertPolicyBindings,
  authenticatedWatcherDeploymentIdentities,
  authenticatedWatcherReleaseEconomicsAuthorities,
  authenticatedWatcherReleaseFinalityAuthorities,
  availabilityChallengeAuthorityByDeploymentIdentity,
  parseTrustRoots,
  protocolScriptAuthorityByDeploymentIdentity,
  releaseEconomicsAuthorityByDeploymentIdentity,
  releaseFinalityAuthorityByDeploymentIdentity,
  releaseFinalityByDeploymentIdentity,
  signedManifestByDeploymentIdentity,
  type SignedUserEventScript,
  USER_EVENT_SIGNED_CONTRACT_NAMES,
  userEventScriptsByDeploymentIdentity,
  type UserEventSignedContractName,
  type VerifiedWatcherDeploymentIdentity,
  verifyCanonicalManifest,
} from "./deployment-identity.parse-trust-roots.js";

export const verifyWatcherDeploymentIdentity = (input: {
  readonly signedIdentity: unknown;
  readonly policy: WatcherDeploymentIdentityPolicy;
  readonly trustRoots: readonly WatcherDeploymentTrustRoot[];
}): VerifiedWatcherDeploymentIdentity => {
  const policy = parsePolicy(input.policy);
  const trustRoots = parseTrustRoots(input.trustRoots);
  const envelope = exactRecord(input.signedIdentity, "$", [
    "schemaVersion",
    "manifest",
    "releaseBindings",
    "attestation",
  ]);
  if (
    envelope.schemaVersion !== WATCHER_SIGNED_DEPLOYMENT_IDENTITY_SCHEMA_VERSION
  ) {
    fail("invalid_field", "$.schemaVersion");
  }
  const manifest = verifyCanonicalManifest(envelope.manifest);
  const hubOraclePolicyId = deploymentManifestHubOraclePolicyId(manifest);
  const bindings = parseReleaseBindings(
    envelope.releaseBindings,
    "$.releaseBindings",
  );
  const attestation = exactRecord(envelope.attestation, "$.attestation", [
    "algorithm",
    "trustRootId",
    "signature",
  ]);
  if (attestation.algorithm !== "ed25519") {
    fail("invalid_field", "$.attestation.algorithm");
  }
  const trustRootId = exactString(
    attestation.trustRootId,
    "$.attestation.trustRootId",
    HEX_32,
  );
  const trustRoot =
    trustRoots.get(trustRootId) ??
    fail("untrusted_signer", "$.attestation.trustRootId");
  const signature = Buffer.from(
    exactString(attestation.signature, "$.attestation.signature", HEX_64),
    "hex",
  );
  let signatureValid = false;
  try {
    signatureValid = verifySignature(
      null,
      signaturePayload(manifest, bindings),
      createPublicKey({
        key: trustRoot.publicKeySpkiDer,
        format: "der",
        type: "spki",
      }),
      signature,
    );
  } catch {
    fail("invalid_signature", "$.attestation.signature");
  }
  if (!signatureValid) {
    fail("invalid_signature", "$.attestation.signature");
  }
  assertPolicyBindings(manifest, bindings, policy);

  const verified = Object.freeze({
    hubOraclePolicyId,
    network: policy.network,
    trustRootId,
    blueprintHash: policy.blueprintHash,
    fundingProfileBundleDigest: policy.fundingProfileBundleDigest,
    ...(bindings.artifacts.releaseProvenanceDigest === undefined
      ? {}
      : {
          releaseProvenanceDigest: bindings.artifacts.releaseProvenanceDigest,
        }),
    ruleBundleCommitment: policy.ruleBundleCommitment,
    programCommitments: policy.programCommitments,
  });
  const optionalScriptHashes = {
    ...(policy.appliedScriptHashes.availabilityChallengeSpend === undefined
      ? {}
      : {
          availabilityChallengeSpend:
            policy.appliedScriptHashes.availabilityChallengeSpend,
        }),
    ...(policy.appliedScriptHashes.availabilityChallengeMint === undefined
      ? {}
      : {
          availabilityChallengeMint:
            policy.appliedScriptHashes.availabilityChallengeMint,
        }),
    ...(policy.appliedScriptHashes.daBondPoolSpend === undefined
      ? {}
      : { daBondPoolSpend: policy.appliedScriptHashes.daBondPoolSpend }),
    ...(policy.appliedScriptHashes.daBondPoolMint === undefined
      ? {}
      : { daBondPoolMint: policy.appliedScriptHashes.daBondPoolMint }),
    ...(policy.appliedScriptHashes.availabilityChallengeOpenWithdraw ===
    undefined
      ? {}
      : {
          availabilityChallengeOpenWithdraw:
            policy.appliedScriptHashes.availabilityChallengeOpenWithdraw,
        }),
    ...(policy.appliedScriptHashes.availabilityChallengeSettleWithdraw ===
    undefined
      ? {}
      : {
          availabilityChallengeSettleWithdraw:
            policy.appliedScriptHashes.availabilityChallengeSettleWithdraw,
        }),
    ...(policy.appliedScriptHashes.availabilityChallengeCloseWithdraw ===
    undefined
      ? {}
      : {
          availabilityChallengeCloseWithdraw:
            policy.appliedScriptHashes.availabilityChallengeCloseWithdraw,
        }),
    ...(policy.appliedScriptHashes.availabilityChallengeTimeoutWithdraw ===
    undefined
      ? {}
      : {
          availabilityChallengeTimeoutWithdraw:
            policy.appliedScriptHashes.availabilityChallengeTimeoutWithdraw,
        }),
  };
  const protocolScriptHashes = Object.freeze({
    hubOracleMint: policy.appliedScriptHashes.hubOracleMint!,
    stateQueueSpend: policy.appliedScriptHashes.stateQueueSpend!,
    stateQueueMint: policy.appliedScriptHashes.stateQueueMint!,
    correctionLockSpend: policy.appliedScriptHashes.correctionLockSpend!,
    fraudProofSpend: policy.appliedScriptHashes.fraudProofSpend!,
    fraudProofMint: policy.appliedScriptHashes.fraudProofMint!,
    referenceScriptAuthMint:
      policy.appliedScriptHashes.referenceScriptAuthMint!,
    daVerifierWithdraw: policy.appliedScriptHashes.daVerifierWithdraw!,
    ...optionalScriptHashes,
  });
  appliedScriptHashesByDeploymentIdentity.set(
    verified,
    Object.freeze({ ...policy.appliedScriptHashes }),
  );
  if (
    Object.values(protocolScriptHashes).some(
      (hash) => typeof hash !== "string" || !HEX_28.test(hash),
    ) ||
    (manifest.da.scheme === "committee-v1" &&
      (protocolScriptHashes.availabilityChallengeSpend === undefined ||
        protocolScriptHashes.availabilityChallengeMint === undefined ||
        protocolScriptHashes.daBondPoolSpend === undefined ||
        protocolScriptHashes.daBondPoolMint === undefined ||
        protocolScriptHashes.availabilityChallengeOpenWithdraw === undefined ||
        protocolScriptHashes.availabilityChallengeSettleWithdraw ===
          undefined ||
        protocolScriptHashes.availabilityChallengeCloseWithdraw === undefined ||
        protocolScriptHashes.availabilityChallengeTimeoutWithdraw ===
          undefined))
  ) {
    fail("mismatched_identity", "$.policy.appliedScriptHashes");
  }
  const referenceScripts = Object.freeze(
    Object.fromEntries(
      Object.entries(policy.referenceScripts)
        .sort(([left], [right]) => left.localeCompare(right))
        .map(([role, reference]) => [role, Object.freeze({ ...reference })]),
    ),
  );
  const authorityInput = Object.freeze({
    schemaVersion: WATCHER_DEPLOYMENT_PROTOCOL_SCRIPT_AUTHORITY_SCHEMA_VERSION,
    network: policy.network,
    hubOracleOneShotOutRef: policy.hubOracleOneShotOutRef,
    ...(manifest.l1Origin === undefined
      ? {}
      : { recordedL1Origin: manifest.l1Origin }),
    protocolScriptHashes,
    referenceScripts,
  });
  const protocolScriptAuthority = Object.freeze({
    ...authorityInput,
    authorityDigest: computeDeploymentManifestJsonDigest(authorityInput),
  });
  const availabilityChallengeAuthority =
    manifest.availabilityChallenge === null
      ? undefined
      : (() => {
          const availabilityChallengeParameters =
            parseDeploymentManifestAvailabilityChallenge(
              manifest.availabilityChallenge,
            );
          const availabilityChallengeAuthorityInput = Object.freeze({
            schemaVersion:
              WATCHER_DEPLOYMENT_AVAILABILITY_CHALLENGE_AUTHORITY_SCHEMA_VERSION,
            hubOraclePolicyId,
            parameters: availabilityChallengeParameters,
            parametersDigest: computeDeploymentManifestJsonDigest(
              availabilityChallengeParameters,
            ),
          });
          return Object.freeze({
            ...availabilityChallengeAuthorityInput,
            authorityDigest: computeDeploymentManifestJsonDigest(
              availabilityChallengeAuthorityInput,
            ),
          });
        })();
  const releaseFinalityPolicy = releaseL1FinalityPolicyOf(manifest.l1Finality);
  const releaseFinality = validateVerifiedFraudProofReleaseFinalityPolicy({
    schemaVersion: FRAUD_PROOF_RELEASE_FINALITY_POLICY_SCHEMA_VERSION,
    hubOraclePolicyId,
    blueprintHash: manifest.artifacts.blueprintHash,
    policyDigest: computeFraudProofReleaseFinalityPolicyDigest(
      releaseFinalityPolicy,
    ),
    policy: releaseFinalityPolicy,
  });
  const releaseFinalityAuthority: FraudProofReleaseFinalityAuthority =
    Object.freeze({
      authorityVersion: FRAUD_PROOF_RELEASE_FINALITY_AUTHORITY,
      async verifyForWorkflow(
        this: FraudProofReleaseFinalityAuthority,
        input: { readonly hubOraclePolicyId: string },
      ): Promise<VerifiedFraudProofReleaseFinalityPolicy> {
        if (!authenticatedWatcherReleaseFinalityAuthorities.has(this)) {
          fail("invalid_field", "$.releaseFinalityAuthority");
        }
        if (input.hubOraclePolicyId !== hubOraclePolicyId) {
          fail(
            "mismatched_identity",
            "$.releaseFinalityAuthority.hubOraclePolicyId",
          );
        }
        return releaseFinality;
      },
    });
  const manifestEconomics = parseDeploymentManifestEconomics(
    manifest.economics,
  );
  const releaseEconomicsPolicy = Object.freeze({
    profile: manifestEconomics.profile,
    requiredBondLovelace: manifestEconomics.requiredBondLovelace.toString(),
    slashingPenaltyLovelace:
      manifestEconomics.slashingPenaltyLovelace.toString(),
    fraudProverRewardLovelace:
      manifestEconomics.fraudProverRewardLovelace.toString(),
    inactivitySlashingPenaltyLovelace:
      manifestEconomics.inactivitySlashingPenaltyLovelace.toString(),
    proverCollateralFloorLovelace:
      manifestEconomics.proverCollateralFloorLovelace.toString(),
  }) satisfies ReleaseFraudProofEconomicsPolicy;
  const releaseEconomics = validateVerifiedFraudProofReleaseEconomicsPolicy({
    schemaVersion: FRAUD_PROOF_RELEASE_ECONOMICS_POLICY_SCHEMA_VERSION,
    blueprintHash: manifest.artifacts.blueprintHash,
    policyDigest: computeFraudProofReleaseEconomicsPolicyDigest(
      releaseEconomicsPolicy,
    ),
    policy: releaseEconomicsPolicy,
  });
  const releaseEconomicsAuthority: FraudProofReleaseEconomicsAuthority =
    Object.freeze({
      authorityVersion: FRAUD_PROOF_RELEASE_ECONOMICS_AUTHORITY,
      async verifyForWorkflow(
        this: FraudProofReleaseEconomicsAuthority,
        input: { readonly hubOraclePolicyId: string },
      ): Promise<VerifiedFraudProofReleaseEconomicsPolicy> {
        if (!authenticatedWatcherReleaseEconomicsAuthorities.has(this)) {
          fail("invalid_field", "$.releaseEconomicsAuthority");
        }
        if (input.hubOraclePolicyId !== hubOraclePolicyId) {
          fail(
            "mismatched_identity",
            "$.releaseEconomicsAuthority.hubOraclePolicyId",
          );
        }
        return releaseEconomics;
      },
    });
  const signedUserEventContracts = Object.freeze(
    Object.fromEntries(
      USER_EVENT_SIGNED_CONTRACT_NAMES.map((name) => {
        const entry = manifest.contracts[name];
        return [
          name,
          Object.freeze({
            type: entry.contract.type,
            cborHex: entry.contract.cborHex,
            scriptHash: entry.scriptHash,
          }),
        ];
      }),
    ),
  ) as Readonly<Record<UserEventSignedContractName, SignedUserEventScript>>;
  userEventScriptsByDeploymentIdentity.set(
    verified,
    Object.freeze({
      blueprintSha256: policy.blueprintHash,
      historyRecipes: Object.freeze({
        deposit: parseDeploymentManifestEventHistoryRecipe(
          manifest.contracts.depositMint.eventHistoryRecipe,
        ),
        withdrawal: parseDeploymentManifestEventHistoryRecipe(
          manifest.contracts.withdrawalMint.eventHistoryRecipe,
        ),
      }),
      contracts: signedUserEventContracts,
    }),
  );
  authenticatedWatcherDeploymentIdentities.add(verified);
  authenticatedWatcherReleaseFinalityAuthorities.add(releaseFinalityAuthority);
  authenticatedWatcherReleaseEconomicsAuthorities.add(
    releaseEconomicsAuthority,
  );
  protocolScriptAuthorityByDeploymentIdentity.set(
    verified,
    protocolScriptAuthority,
  );
  releaseFinalityAuthorityByDeploymentIdentity.set(
    verified,
    releaseFinalityAuthority,
  );
  releaseFinalityByDeploymentIdentity.set(verified, releaseFinality);
  releaseEconomicsAuthorityByDeploymentIdentity.set(
    verified,
    releaseEconomicsAuthority,
  );
  if (availabilityChallengeAuthority !== undefined) {
    availabilityChallengeAuthorityByDeploymentIdentity.set(
      verified,
      availabilityChallengeAuthority,
    );
  }
  signedManifestByDeploymentIdentity.set(verified, manifest);
  return verified;
};
