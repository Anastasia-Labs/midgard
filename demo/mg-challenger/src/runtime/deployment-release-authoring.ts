import { createHash, createPublicKey, type KeyObject, sign } from "node:crypto";
import { readFile, rename } from "node:fs/promises";
import { dirname, join } from "node:path";

import {
  computeDeploymentManifestJsonDigest,
  DEPLOYMENT_MANIFEST_CONTRACT_NAMES,
  DEPLOYMENT_MANIFEST_REFERENCE_SCRIPT_CONTRACT_BY_ROLE,
  deploymentManifestHubOraclePolicyId,
  parseDeploymentManifestEconomics,
  verifyFinalizedDeploymentManifest,
} from "@al-ft/midgard-core/deployment-manifest-identity";
import {
  deploymentFraudProofCatalogueCategories,
  isProductionDeploymentProfileName,
} from "@al-ft/midgard-core/deployment-profile";
import {
  DEPLOYMENT_RELEASE_BINDINGS_SCHEMA_VERSION as WATCHER_DEPLOYMENT_RELEASE_BINDINGS_SCHEMA_VERSION,
  parseDeploymentReleaseProvenance,
  SIGNED_DEPLOYMENT_RELEASE_SCHEMA_VERSION as WATCHER_SIGNED_DEPLOYMENT_IDENTITY_SCHEMA_VERSION,
} from "@al-ft/midgard-core/deployment-release";
import { computeFraudProofReleaseEconomicsPolicyDigest } from "@al-ft/midgard-fault-proofs/workflow/release-economics-policy";

import {
  createWatcherWorkflowFundingProfileBundle,
  loadWatcherWorkflowFundingProfileOverlay,
  type WatcherWorkflowFundingProfileBody,
} from "../funding/workflow-funding-profile-overlay.js";
import {
  computeWatcherRuleBundleCommitment,
  makeWatcherCanonicalRuleBundle,
} from "../verification/rule-bundle.parse-watcher-rule-bundle.js";
import { loadWatcherVerifiedDeploymentAuthority } from "./deployment-authority.js";
import type { WatcherDeploymentIdentityPolicy } from "./deployment-identity.catalogue-category-to-contract.js";
import { makeWatcherDeploymentIdentitySignaturePayload } from "./deployment-identity.parse-policy.js";
import { matchesWatcherSignedDeploymentManifest } from "./deployment-identity.watcher-deployment-availability-challenge-authority.js";
import { verifyDeploymentReleaseParameterRegistry } from "./deployment-release-parameter-registry.js";

/** Where a release's artifacts live; the watcher process config names them. */
export type WatcherDeploymentReleasePaths = Readonly<{
  authority: string;
  rules: string;
  funding: string;
  manifest: string;
  blueprint: string;
  /** Contract deployment info: the finalized manifest, as the node writes it. */
  deploymentInfo: string;
  /** Required for a public release: metadata signed by the same authority. */
  provenance?: string;
  parameterRegistry?: string;
}>;

/** Durable file writes; `create` fails with EEXIST instead of replacing. */
export type WatcherDeploymentReleaseWriter = Readonly<{
  replace: (path: string, contents: string | Uint8Array) => Promise<void>;
  create: (path: string, contents: string | Uint8Array) => Promise<void>;
}>;

/**
 * What to do with an authority already saved at `paths.authority` under a
 * trust root other than the signing key's: `refuse` fails, `replace` sets it
 * aside beside itself and signs a new one. An authority under the signing
 * key's own root is reused when it attests exactly this release, and refused
 * otherwise, under either policy.
 */
export type WatcherExistingAuthorityPolicy = "refuse" | "replace";

type SavedAuthority = Readonly<{
  signedIdentity: unknown;
  policy: WatcherDeploymentIdentityPolicy;
  trustRoots: readonly Readonly<{
    trustRootId: string;
    publicKeySpkiDerHex: string;
  }>[];
}>;

const json = (value: unknown) => `${JSON.stringify(value, null, 2)}\n`;

const readSavedAuthority = async (
  path: string,
): Promise<SavedAuthority | undefined> => {
  try {
    return JSON.parse(await readFile(path, "utf8")) as SavedAuthority;
  } catch (error) {
    if ((error as NodeJS.ErrnoException).code === "ENOENT") return undefined;
    throw error;
  }
};

/**
 * Signs one watcher release for a finalized deployment manifest: the rule
 * bundle, any measured funding profiles (optional for every profile) and the
 * release bindings, under the supplied ed25519 trust-root key. Every bound artifact is written durably
 * before the authority that attests it, and the authority is only ever
 * created, never overwritten. Measurements that do not belong to this
 * deployment or funding wallet are refused, never substituted.
 */
export const authorWatcherDeploymentRelease = async ({
  manifest: manifestValue,
  blueprintJson,
  programCommitments,
  fundingProfiles,
  fundingPaymentKeyHash,
  signingKey,
  releaseProvenance,
  deploymentParameterRegistry,
  paths,
  existingAuthority,
  writer,
}: {
  readonly manifest: unknown;
  readonly blueprintJson: string | Uint8Array;
  readonly programCommitments: Readonly<Record<string, string>>;
  readonly fundingProfiles: readonly WatcherWorkflowFundingProfileBody[];
  readonly fundingPaymentKeyHash: string;
  readonly signingKey: KeyObject;
  readonly releaseProvenance?: unknown;
  readonly deploymentParameterRegistry?: unknown;
  readonly paths: WatcherDeploymentReleasePaths;
  readonly existingAuthority: WatcherExistingAuthorityPolicy;
  readonly writer: WatcherDeploymentReleaseWriter;
}) => {
  const manifest = verifyFinalizedDeploymentManifest(manifestValue);
  if (signingKey.asymmetricKeyType !== "ed25519")
    throw new Error("Release signing key must be ed25519");
  const publicProfile = isProductionDeploymentProfileName(
    manifest.deploymentProfile.name,
  );
  if (publicProfile && releaseProvenance === undefined)
    throw new Error("Public release requires source and image provenance");
  const provenance =
    releaseProvenance === undefined
      ? undefined
      : parseDeploymentReleaseProvenance(releaseProvenance);
  if (
    provenance !== undefined &&
    (paths.provenance === undefined ||
      provenance.deploymentProfileName !== manifest.deploymentProfile.name ||
      provenance.deploymentProfileDigest !== manifest.deploymentProfileDigest ||
      provenance.blueprintHash !== manifest.artifacts.blueprintHash)
  )
    throw new Error(
      "Release provenance differs from deployment or has no durable path",
    );
  const releaseProvenanceDigest =
    provenance === undefined
      ? undefined
      : computeDeploymentManifestJsonDigest(provenance);

  if (publicProfile && deploymentParameterRegistry === undefined)
    throw new Error(
      "Public release requires the complete deployment parameter registry",
    );
  const parameterRegistry =
    deploymentParameterRegistry === undefined
      ? undefined
      : verifyDeploymentReleaseParameterRegistry(
          deploymentParameterRegistry,
          blueprintJson,
          manifest,
        );
  if (
    provenance !== undefined &&
    (parameterRegistry === undefined ||
      paths.parameterRegistry === undefined ||
      provenance.evidence.parameterRegistryDigest !==
        computeDeploymentManifestJsonDigest(parameterRegistry))
  )
    throw new Error(
      "Signed provenance differs from complete deployment parameter registry or its durable path",
    );
  const blueprintHash = createHash("sha256")
    .update(blueprintJson)
    .digest("hex");
  if (blueprintHash !== manifest.artifacts.blueprintHash)
    throw new Error("Blueprint differs from the deployed release");
  const economics = parseDeploymentManifestEconomics(manifest.economics);
  const economicsPolicyDigest = computeFraudProofReleaseEconomicsPolicyDigest({
    profile: economics.profile,
    requiredBondLovelace: economics.requiredBondLovelace.toString(),
    slashingPenaltyLovelace: economics.slashingPenaltyLovelace.toString(),
    fraudProverRewardLovelace: economics.fraudProverRewardLovelace.toString(),
    inactivitySlashingPenaltyLovelace:
      economics.inactivitySlashingPenaltyLovelace.toString(),
    proverCollateralFloorLovelace:
      economics.proverCollateralFloorLovelace.toString(),
  });
  const publishedScriptHashes = new Set(
    Object.values(manifest.referenceScripts).map(
      (reference) => reference!.scriptHash,
    ),
  );
  for (const profile of fundingProfiles) {
    if (
      profile.blueprintSha256 !== blueprintHash ||
      profile.protocolParametersDigest !==
        manifest.cardanoProtocolParameters.digest ||
      profile.economicsPolicyDigest !== economicsPolicyDigest ||
      profile.fundingPaymentKeyHash !== fundingPaymentKeyHash ||
      profile.actions.some((action) =>
        action.referenceInputs.some(
          (reference) =>
            reference.scriptHash !== null &&
            !publishedScriptHashes.has(reference.scriptHash),
        ),
      )
    )
      throw new Error(
        "Measured funding profiles differ from this deployment or funding wallet",
      );
  }
  const funding = createWatcherWorkflowFundingProfileBundle({
    profiles: fundingProfiles,
  });
  const catalogue =
    manifest.contracts.fraudProofCatalogueMint?.fraudProofCatalogue;
  if (catalogue === undefined)
    throw new Error("Deployment manifest has no fraud-proof catalogue");
  const rules = makeWatcherCanonicalRuleBundle({
    constructionIdentity: {
      hubOraclePolicyId: deploymentManifestHubOraclePolicyId(manifest),
      network: manifest.network,
      blueprintHash,
      l1SlotConfig: manifest.l1SlotConfig,
      programCommitments,
    },
    targetParameterSnapshot: manifest.cardanoProtocolParameters.snapshot,
  });
  const ruleBundleCommitment = computeWatcherRuleBundleCommitment(rules);
  const publicKeySpkiDerHex = createPublicKey(signingKey)
    .export({ format: "der", type: "spki" })
    .toString("hex");
  const trustRootId = createHash("sha256")
    .update(Buffer.from(publicKeySpkiDerHex, "hex"))
    .digest("hex");

  const reopen = async () => {
    const deploymentAuthority = await loadWatcherVerifiedDeploymentAuthority({
      path: paths.authority,
      ruleBundlePath: paths.rules,
    });
    const identity = deploymentAuthority.deploymentIdentity;
    if (
      !matchesWatcherSignedDeploymentManifest(identity, manifest) ||
      identity.blueprintHash !== blueprintHash ||
      identity.ruleBundleCommitment !== ruleBundleCommitment ||
      identity.fundingProfileBundleDigest !==
        funding.fundingProfileBundleDigest ||
      identity.trustRootId !== trustRootId ||
      identity.releaseProvenanceDigest !== releaseProvenanceDigest
    )
      throw new Error(
        "Saved watcher authority differs from the requested deployment or release",
      );
    if (provenance !== undefined && parameterRegistry !== undefined) {
      const retainedProvenance = JSON.parse(
        await readFile(paths.provenance!, "utf8"),
      );
      const retainedParameters = JSON.parse(
        await readFile(paths.parameterRegistry!, "utf8"),
      );
      if (
        computeDeploymentManifestJsonDigest(retainedProvenance) !==
          releaseProvenanceDigest ||
        computeDeploymentManifestJsonDigest(retainedParameters) !==
          provenance.evidence.parameterRegistryDigest
      )
        throw new Error(
          "Saved public release artifacts differ from signed provenance",
        );
    }
    return {
      authority: (await readSavedAuthority(paths.authority))!,
      deploymentAuthority,
      fundingProfileOverlay: await loadWatcherWorkflowFundingProfileOverlay({
        bundlePath: paths.funding,
        deploymentIdentity: identity,
      }),
    };
  };

  const saved = await readSavedAuthority(paths.authority);
  if (saved !== undefined) {
    const savedRoot = saved.trustRoots[0]?.trustRootId;
    if (savedRoot === trustRootId) return reopen();
    if (existingAuthority === "refuse")
      throw new Error(
        `Saved watcher authority is signed by trust root ${savedRoot ?? "unknown"}, not the configured signing key`,
      );
    await rename(
      paths.authority,
      join(
        dirname(paths.authority),
        `deployment-authority.superseded-${savedRoot ?? "unknown"}.json`,
      ),
    );
  }

  const daMode: WatcherDeploymentIdentityPolicy["daMode"] =
    manifest.da.scheme === "celestia-v1" ? "celestia-v1" : "committee-v1";
  const releaseBindings = {
    schemaVersion: WATCHER_DEPLOYMENT_RELEASE_BINDINGS_SCHEMA_VERSION,
    ruleBundleCommitment,
    programCommitments,
    fundingProfileBundleDigest: funding.fundingProfileBundleDigest,
    da: {
      mode: daMode,
      identityDigest: computeDeploymentManifestJsonDigest(manifest.da),
    },
    artifacts: {
      blueprintHash,
      ...(releaseProvenanceDigest === undefined
        ? {}
        : { releaseProvenanceDigest }),
    },
  };
  const signedIdentity = {
    schemaVersion: WATCHER_SIGNED_DEPLOYMENT_IDENTITY_SCHEMA_VERSION,
    manifest,
    releaseBindings,
    attestation: {
      algorithm: "ed25519",
      trustRootId,
      signature: sign(
        null,
        makeWatcherDeploymentIdentitySignaturePayload(
          manifest,
          releaseBindings,
        ),
        signingKey,
      ).toString("hex"),
    },
  };
  const policy: WatcherDeploymentIdentityPolicy = {
    network: manifest.network,
    hubOracleOneShotOutRef: manifest.hubOracleOneShot.outRef,
    appliedScriptHashes: Object.fromEntries(
      DEPLOYMENT_MANIFEST_CONTRACT_NAMES.flatMap((name) => {
        const entry = manifest.contracts[name];
        return entry === undefined ? [] : [[name, entry.scriptHash] as const];
      }),
    ),
    referenceScripts: Object.fromEntries(
      Object.keys(
        DEPLOYMENT_MANIFEST_REFERENCE_SCRIPT_CONTRACT_BY_ROLE,
      ).flatMap((role) => {
        const reference = manifest.referenceScripts[role];
        return reference === undefined
          ? []
          : [
              [
                role,
                {
                  scriptHash: reference.scriptHash,
                  outRef: reference.outRef,
                },
              ] as const,
            ];
      }),
    ),
    fraudProofCatalogue: {
      root: catalogue.root,
      categories: Object.fromEntries(
        deploymentFraudProofCatalogueCategories().map((category) => {
          const entry = catalogue.categories[category]!;
          return [
            category,
            { categoryId: entry.categoryId, scriptHash: entry.scriptHash },
          ];
        }),
      ) as WatcherDeploymentIdentityPolicy["fraudProofCatalogue"]["categories"],
    },
    ruleBundleCommitment,
    programCommitments,
    fundingProfileBundleDigest: funding.fundingProfileBundleDigest,
    daMode,
    daIdentityDigest: releaseBindings.da.identityDigest,
    blueprintHash,
  };
  await writer.replace(paths.rules, json(rules));
  await writer.replace(paths.manifest, json(manifest));
  // The node's contract-deployment-info.json is the finalized manifest.
  await writer.replace(paths.deploymentInfo, json(manifest));
  await writer.replace(paths.blueprint, blueprintJson);
  // Funding bundles require canonical bytes, including no trailing newline.
  await writer.replace(paths.funding, funding.fundingProfileBundleBytes);
  if (parameterRegistry !== undefined)
    await writer.replace(paths.parameterRegistry!, json(parameterRegistry));
  if (provenance !== undefined)
    await writer.replace(paths.provenance!, json(provenance));
  // Publish the signed authority only after every bound artifact is durable.
  await writer.create(
    paths.authority,
    json({
      signedIdentity,
      policy,
      trustRoots: [{ trustRootId, publicKeySpkiDerHex }],
    }),
  );
  return reopen();
};
