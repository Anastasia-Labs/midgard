import {
  DEPLOYMENT_MANIFEST_COMMITTEE_ONLY_CONTRACTS,
  DEPLOYMENT_MANIFEST_CONTRACT_NAMES,
  DEPLOYMENT_MANIFEST_REFERENCE_SCRIPT_CONTRACT_BY_ROLE,
  type DeploymentManifest,
} from "@al-ft/midgard-core/deployment-manifest-identity";
import { deploymentFraudProofCatalogueCategories } from "@al-ft/midgard-core/deployment-profile";
import {
  DeploymentReleaseBindingError,
  type DeploymentReleaseBindings,
  makeDeploymentReleaseSignaturePayload,
  parseDeploymentReleaseBindings,
} from "@al-ft/midgard-core/deployment-release";

import {
  exactDynamicHexMap,
  exactRecord,
  exactString,
  fail,
  HEX_28,
  HEX_32,
  OUT_REF,
  type ParsedPolicy,
  plainRecord,
  REFERENCE_SCRIPT_ROLES,
  type WatcherDeploymentIdentityPolicy,
  type WatcherFraudProofCatalogueIdentity,
  type WatcherReferenceScriptIdentity,
} from "./deployment-identity.catalogue-category-to-contract.js";

const COMMITTEE_ONLY_CONTRACT_SET = new Set<string>(
  DEPLOYMENT_MANIFEST_COMMITTEE_ONLY_CONTRACTS,
);

const expectedContractNamesForDaMode = (
  daMode: ParsedPolicy["daMode"],
): readonly string[] =>
  daMode === "celestia-v1"
    ? DEPLOYMENT_MANIFEST_CONTRACT_NAMES.filter(
        (name) => !COMMITTEE_ONLY_CONTRACT_SET.has(name),
      )
    : DEPLOYMENT_MANIFEST_CONTRACT_NAMES;

const expectedReferenceScriptRolesForDaMode = (
  daMode: ParsedPolicy["daMode"],
): readonly string[] =>
  daMode === "celestia-v1"
    ? REFERENCE_SCRIPT_ROLES.filter((role) => {
        const contract =
          DEPLOYMENT_MANIFEST_REFERENCE_SCRIPT_CONTRACT_BY_ROLE[
            role as keyof typeof DEPLOYMENT_MANIFEST_REFERENCE_SCRIPT_CONTRACT_BY_ROLE
          ];
        return !COMMITTEE_ONLY_CONTRACT_SET.has(contract);
      })
    : REFERENCE_SCRIPT_ROLES;

const parseReferenceScriptPolicy = (
  value: unknown,
  path: string,
  daMode: ParsedPolicy["daMode"],
): Readonly<Record<string, WatcherReferenceScriptIdentity>> => {
  const record = plainRecord(value, path);
  const actualRoles = Object.keys(record).sort();
  const expectedRoles = [
    ...expectedReferenceScriptRolesForDaMode(daMode),
  ].sort();
  if (
    actualRoles.length !== expectedRoles.length ||
    actualRoles.some((role, index) => role !== expectedRoles[index])
  ) {
    fail("mismatched_identity", path);
  }
  return Object.freeze(
    Object.fromEntries(
      actualRoles.map((role) => {
        const identity = exactRecord(record[role], `${path}.${role}`, [
          "scriptHash",
          "outRef",
        ]);
        return [
          role,
          Object.freeze({
            scriptHash: exactString(
              identity.scriptHash,
              `${path}.${role}.scriptHash`,
              HEX_28,
            ),
            outRef: exactString(
              identity.outRef,
              `${path}.${role}.outRef`,
              OUT_REF,
            ),
          }),
        ];
      }),
    ),
  );
};

const parseCataloguePolicy = (
  value: unknown,
  path: string,
): WatcherFraudProofCatalogueIdentity => {
  const catalogue = exactRecord(value, path, ["root", "categories"]);
  // The deployment's catalogue is the profile's set.
  const catalogueCategories = deploymentFraudProofCatalogueCategories();
  const categories = exactRecord(
    catalogue.categories,
    `${path}.categories`,
    catalogueCategories,
  );
  return Object.freeze({
    root: exactString(catalogue.root, `${path}.root`, HEX_32),
    categories: Object.freeze(
      Object.fromEntries(
        catalogueCategories.map((category) => {
          const entry = exactRecord(
            categories[category],
            `${path}.categories.${category}`,
            ["categoryId", "scriptHash"],
          );
          return [
            category,
            Object.freeze({
              categoryId: exactString(
                entry.categoryId,
                `${path}.categories.${category}.categoryId`,
                /^[0-9a-f]{8}$/u,
              ),
              scriptHash: exactString(
                entry.scriptHash,
                `${path}.categories.${category}.scriptHash`,
                HEX_28,
              ),
            }),
          ];
        }),
      ),
    ) as WatcherFraudProofCatalogueIdentity["categories"],
  });
};

export const parsePolicy = (
  value: WatcherDeploymentIdentityPolicy,
): ParsedPolicy => {
  const policy = exactRecord(value, "$.policy", [
    "network",
    "hubOracleOneShotOutRef",
    "appliedScriptHashes",
    "referenceScripts",
    "fraudProofCatalogue",
    "ruleBundleCommitment",
    "programCommitments",
    "daMode",
    "daIdentityDigest",

    "fundingProfileBundleDigest",
    "blueprintHash",
  ]);
  if (
    policy.network !== "Mainnet" &&
    policy.network !== "Preprod" &&
    policy.network !== "Preview" &&
    policy.network !== "Custom"
  ) {
    fail("invalid_field", "$.policy.network");
  }
  const network = policy.network as ParsedPolicy["network"];
  if (policy.daMode !== "committee-v1" && policy.daMode !== "celestia-v1") {
    fail("invalid_field", "$.policy.daMode");
  }
  const daMode = policy.daMode as ParsedPolicy["daMode"];
  return Object.freeze({
    network,
    hubOracleOneShotOutRef: exactString(
      policy.hubOracleOneShotOutRef,
      "$.policy.hubOracleOneShotOutRef",
      OUT_REF,
    ),
    appliedScriptHashes: exactDynamicHexMap(
      policy.appliedScriptHashes,
      "$.policy.appliedScriptHashes",
      expectedContractNamesForDaMode(daMode),
      HEX_28,
    ),
    referenceScripts: parseReferenceScriptPolicy(
      policy.referenceScripts,
      "$.policy.referenceScripts",
      daMode,
    ),
    fraudProofCatalogue: parseCataloguePolicy(
      policy.fraudProofCatalogue,
      "$.policy.fraudProofCatalogue",
    ),
    ruleBundleCommitment: exactString(
      policy.ruleBundleCommitment,
      "$.policy.ruleBundleCommitment",
      HEX_32,
    ),
    programCommitments: exactDynamicHexMap(
      policy.programCommitments,
      "$.policy.programCommitments",
      null,
      HEX_32,
    ),
    daMode,
    daIdentityDigest: exactString(
      policy.daIdentityDigest,
      "$.policy.daIdentityDigest",
      HEX_32,
    ),

    fundingProfileBundleDigest: exactString(
      policy.fundingProfileBundleDigest,
      "$.policy.fundingProfileBundleDigest",
      HEX_32,
    ),
    blueprintHash: exactString(
      policy.blueprintHash,
      "$.policy.blueprintHash",
      HEX_32,
    ),
  });
};

export type ReleaseBindings = DeploymentReleaseBindings;

export const parseReleaseBindings = (
  value: unknown,
  path: string,
): ReleaseBindings => {
  try {
    return parseDeploymentReleaseBindings(value, path);
  } catch (error) {
    if (error instanceof DeploymentReleaseBindingError)
      return fail(error.code, error.path);
    throw error;
  }
};

export const signaturePayload = (
  manifest: DeploymentManifest,
  bindings: ReleaseBindings,
): Buffer => makeDeploymentReleaseSignaturePayload(manifest, bindings);

export const makeWatcherDeploymentIdentitySignaturePayload = (
  manifest: DeploymentManifest,
  releaseBindings: unknown,
): Buffer =>
  signaturePayload(
    manifest,
    parseReleaseBindings(releaseBindings, "$.releaseBindings"),
  );

export type ParsedTrustRoot = Readonly<{
  trustRootId: string;
  publicKeySpkiDer: Buffer;
}>;
