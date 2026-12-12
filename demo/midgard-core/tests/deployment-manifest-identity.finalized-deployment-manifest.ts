import {
  credentialToAddress,
  scriptFromNative,
  validatorToScriptHash,
} from "@lucid-evolution/lucid";
import { describe, expect, expectTypeOf, it } from "vitest";

import { deploymentDaRetentionDays } from "../src/da-transport.js";
import {
  computeDeploymentManifestJsonDigest,
  DEPLOYMENT_MANIFEST_COMMITTEE_ONLY_CONTRACTS,
  DEPLOYMENT_MANIFEST_REFERENCE_SCRIPT_TOKEN_NAMES,
  expectedReferenceScriptRolesForDaScheme,
  verifyDeploymentManifestIdentity,
  verifyFinalizedDeploymentManifest,
} from "../src/deployment-manifest-identity.js";
import { validateFinalizedDa } from "../src/deployment-manifest-identity/finalized.validate-finalized-da.js";
import { finalizedManifest } from "./deployment-manifest-identity.finalized-manifest.js";

describe("finalized deployment manifest", () => {
  it("returns a typed view of the original document, including on repeated verification", () => {
    const document = finalizedManifest();
    const verified = verifyFinalizedDeploymentManifest(document);
    expectTypeOf(verified.network).toEqualTypeOf<
      "Mainnet" | "Preprod" | "Preview" | "Custom"
    >();
    expectTypeOf(verified.artifacts.blueprintHash).toEqualTypeOf<string>();
    expectTypeOf(
      verified.cardanoProtocolParameters.snapshot.maxTxSize,
    ).toEqualTypeOf<string>();
    expect(verified).toBe(document);
    expect(verifyFinalizedDeploymentManifest(document)).toBe(document);
    expect(Object.isFrozen(document)).toBe(false);
    expect(Object.isFrozen(document.artifacts)).toBe(false);
  });

  it("binds the manifest DA minimum to the actual compiled deployment profile", () => {
    const da = finalizedManifest().da;
    const withRetention = (retentionDays: number) => ({
      ...da,
      transportProfile: { ...da.transportProfile, retentionDays },
    });
    const minimum = deploymentDaRetentionDays();
    expect(() => validateFinalizedDa(withRetention(minimum))).not.toThrow();
    expect(() => validateFinalizedDa(withRetention(120))).not.toThrow();
    expect(() => validateFinalizedDa(withRetention(minimum - 1))).toThrow(
      /da\.transportProfile\.retentionDays/u,
    );
  });

  it.each([
    [
      "network",
      (manifest: ReturnType<typeof finalizedManifest>) => {
        manifest.network = "unsupported";
      },
      /compiled profile/,
    ],
    [
      "blueprint identity",
      (manifest: ReturnType<typeof finalizedManifest>) => {
        manifest.artifacts.blueprintHash = "00";
      },
      /blueprintHash/,
    ],
    [
      "protocol parameter snapshot",
      (manifest: ReturnType<typeof finalizedManifest>) => {
        manifest.cardanoProtocolParameters.snapshot.maxTxSize = "0";
        manifest.cardanoProtocolParameters.digest =
          computeDeploymentManifestJsonDigest(
            manifest.cardanoProtocolParameters.snapshot,
          );
      },
      /bounds must be positive/,
    ],
    [
      "protocol parameter digest",
      (manifest: ReturnType<typeof finalizedManifest>) => {
        manifest.cardanoProtocolParameters.digest = "66".repeat(32);
      },
      /cardanoProtocolParameters\.digest mismatch/,
    ],
    [
      "contract hash",
      (manifest: ReturnType<typeof finalizedManifest>) => {
        manifest.contracts.hubOracleMint.scriptHash = "00".repeat(28);
      },
      /scriptHash mismatch/,
    ],
    [
      "missing DA bond pool contract",
      (manifest: ReturnType<typeof finalizedManifest>) => {
        delete manifest.contracts.daBondPoolMint;
      },
      /contracts\.daBondPoolMint is required/,
    ],
    [
      "availability contract outside the four arms",
      (manifest: ReturnType<typeof finalizedManifest>) => {
        manifest.contracts.availabilityChallengeExtraWithdraw = {
          ...manifest.contracts.availabilityChallengeTimeoutWithdraw!,
        };
      },
      /contracts\.availabilityChallengeExtraWithdraw is unexpected/,
    ],
    [
      "noncanonical dispute maturity",
      (manifest: ReturnType<typeof finalizedManifest>) => {
        Object.assign(manifest.validationDispute, { maturityMs: 39_600_000 });
      },
      /validationDispute\.maturityMs must equal/,
    ],
    [
      "removed dispute response window",
      (manifest: ReturnType<typeof finalizedManifest>) => {
        Object.assign(manifest.validationDispute, {
          responseWindowMs: 300_000,
        });
      },
      /validationDispute\.responseWindowMs is unexpected/,
    ],
    [
      "fraud-proof catalogue root",
      (manifest: ReturnType<typeof finalizedManifest>) => {
        const mint = manifest.contracts.fraudProofCatalogueMint!;
        mint.fraudProofCatalogue = {
          ...mint.fraudProofCatalogue!,
          root: "33".repeat(32),
        };
      },
      /catalogue root mismatch/,
    ],
    [
      "DA committee with a duplicate key",
      (manifest: ReturnType<typeof finalizedManifest>) => {
        manifest.da.committeeVkeys.push(manifest.da.committeeVkeys[0]!);
      },
      /committeeVkeys must be unique/,
    ],
    [
      "DA threshold above the committee size",
      (manifest: ReturnType<typeof finalizedManifest>) => {
        manifest.da.threshold = manifest.da.committeeVkeys.length + 1;
      },
      /threshold exceeds committee size/,
    ],
    [
      "DA zstd level above the highest standard level",
      (manifest: ReturnType<typeof finalizedManifest>) => {
        manifest.da.transportProfile.zstdLevel = 22;
      },
      /zstdLevel must not exceed 19/,
    ],
    [
      "reference publication",
      (manifest: ReturnType<typeof finalizedManifest>) => {
        manifest.referenceScripts["hub-oracle minting"].status = "pending";
      },
      /status must be confirmed/,
    ],
    [
      "required initialization",
      (manifest: ReturnType<typeof finalizedManifest>) => {
        manifest.steps.initProtocol.status = "pending";
      },
      /initProtocol.status must be complete/,
    ],
    [
      "optional step status",
      (manifest: ReturnType<typeof finalizedManifest>) => {
        manifest.steps.operatorActivation.status = "unsupported";
      },
      /operatorActivation.status is unsupported/,
    ],
    [
      "non-string step status",
      (manifest: ReturnType<typeof finalizedManifest>) => {
        (manifest.steps.operatorActivation as { status: unknown }).status = [
          "pending",
        ];
      },
      /operatorActivation.status is unsupported/,
    ],
  ] as const)("rejects invalid %s", (_name, mutate, error) => {
    const manifest = finalizedManifest();
    mutate(manifest);
    // Identity-only verification deliberately does not claim finalization.
    if (_name !== "network") {
      expect(verifyDeploymentManifestIdentity(manifest)).toBe(manifest);
    }
    expect(() => verifyFinalizedDeploymentManifest(manifest)).toThrow(error);
  });

  it("refuses a noncanonical consensus profile or profile digest", () => {
    const manifest = finalizedManifest();
    expect(() =>
      verifyFinalizedDeploymentManifest({
        ...manifest,
        consensusProfile: {
          ...manifest.consensusProfile,
          profileId: "unsupported-profile-99",
        },
      }),
    ).toThrow(/consensusProfile must exactly match canonical V1/u);
    expect(() =>
      verifyFinalizedDeploymentManifest({
        ...manifest,
        consensusProfileDigest: "77".repeat(32),
      }),
    ).toThrow(/consensusProfileDigest must exactly match canonical V1/u);
  });

  it("accepts publisher-signed authority with a distinct script reference recipient", () => {
    const manifest = finalizedManifest();
    const policy = scriptFromNative({
      type: "all",
      scripts: [
        { type: "sig", keyHash: "ab".repeat(28) },
        {
          type: "before",
          slot: manifest.referenceScriptAuthPolicy.nativeScript.expiresAtSlot,
        },
      ],
    });
    const policyId = validatorToScriptHash(policy);
    manifest.referenceScriptDeployAddress = credentialToAddress("Preview", {
      type: "Script",
      hash: "cd".repeat(28),
    });
    manifest.referenceScriptAuthPolicy.policyId = policyId;
    manifest.referenceScriptAuthPolicy.nativeScript.cborHex = policy.script;
    manifest.referenceScriptAuthPolicy.postTimelockAudit = {
      required: false,
      rule: "Audit after publisher-authorized publication completes.",
    };
    manifest.contracts.referenceScriptAuthMint = {
      ...manifest.contracts.referenceScriptAuthMint!,
      contract: { type: "Native", cborHex: policy.script },
      scriptHash: policyId,
    };
    for (const [role, reference] of Object.entries(manifest.referenceScripts)) {
      reference.roleUnit = `${policyId}${Buffer.from(
        DEPLOYMENT_MANIFEST_REFERENCE_SCRIPT_TOKEN_NAMES[
          role as keyof typeof DEPLOYMENT_MANIFEST_REFERENCE_SCRIPT_TOKEN_NAMES
        ],
      ).toString("hex")}`;
      if (role === "reference-script-auth minting")
        reference.scriptHash = policyId;
    }
    expect(verifyFinalizedDeploymentManifest(manifest)).toBe(manifest);
  });

  it("verifies a previously verified caller-owned value again after it changes", () => {
    const manifest = finalizedManifest();
    verifyFinalizedDeploymentManifest(manifest);
    manifest.steps.initProtocol.status = "pending";
    expect(() => verifyFinalizedDeploymentManifest(manifest)).toThrow(
      /steps\.initProtocol\.status must be complete/,
    );
  });

  it("verifies finalized celestia-v1 manifests and binds validationDispute.disputeBondLovelace", () => {
    const committeeRoles =
      expectedReferenceScriptRolesForDaScheme("committee-v1");
    const celestiaRoles =
      expectedReferenceScriptRolesForDaScheme("celestia-v1");
    expect(committeeRoles.length - celestiaRoles.length).toBe(
      DEPLOYMENT_MANIFEST_COMMITTEE_ONLY_CONTRACTS.length,
    );
    expect(celestiaRoles).toContain("da-verifier withdrawal");
    expect(celestiaRoles).not.toContain("da-params-governor minting");
    expect(celestiaRoles).not.toContain("da-bond-pool spending");
    expect(celestiaRoles).not.toContain(
      "availability-challenge open withdrawal",
    );

    const base = finalizedManifest() as Record<string, unknown>;
    const committeeOnlyContracts = new Set<string>(
      DEPLOYMENT_MANIFEST_COMMITTEE_ONLY_CONTRACTS,
    );
    const allowedRoles = new Set(celestiaRoles);
    const authPolicy = base.referenceScriptAuthPolicy as Record<
      string,
      unknown
    >;
    const celestiaManifest = {
      ...base,
      availabilityChallenge: null,
      da: {
        scheme: "celestia-v1" as const,
        namespaceHex: `${"00".repeat(19)}6d696467617264310000`,
        authorityKeyHash: "cc".repeat(28),
        maxBlobBytes: 1_800_000,
        envelopeEncoding: "zstd" as const,
        zstdLevel: 3,
      },
      contracts: Object.fromEntries(
        Object.entries(base.contracts as Record<string, unknown>).filter(
          ([name]) => !committeeOnlyContracts.has(name),
        ),
      ),
      referenceScripts: Object.fromEntries(
        Object.entries(base.referenceScripts as Record<string, unknown>).filter(
          ([role]) => allowedRoles.has(role),
        ),
      ),
      referenceScriptAuthPolicy: {
        ...authPolicy,
        tokenNames: Object.fromEntries(
          Object.entries(
            authPolicy.tokenNames as Record<string, unknown>,
          ).filter(([role]) => allowedRoles.has(role)),
        ),
      },
      steps: {
        ...(base.steps as Record<string, unknown>),
        availabilityRegistration: { status: "pending" },
      },
      validationDispute: {
        ...(base.validationDispute as Record<string, unknown>),
        disputeBondLovelace: 10_000_000_000,
      },
    };

    expect(verifyFinalizedDeploymentManifest(celestiaManifest)).toBe(
      celestiaManifest,
    );

    const missingAuthority = structuredClone(celestiaManifest);
    delete (missingAuthority.da as Record<string, unknown>).authorityKeyHash;
    expect(() => verifyFinalizedDeploymentManifest(missingAuthority)).toThrow(
      /da\.authorityKeyHash/u,
    );

    const badAuthority = structuredClone(celestiaManifest);
    (badAuthority.da as Record<string, unknown>).authorityKeyHash = "deadbeef";
    expect(() => verifyFinalizedDeploymentManifest(badAuthority)).toThrow(
      /da\.authorityKeyHash/u,
    );

    const missingBond = structuredClone(celestiaManifest);
    delete (missingBond.validationDispute as Record<string, unknown>)
      .disputeBondLovelace;
    expect(() => verifyFinalizedDeploymentManifest(missingBond)).toThrow(
      /validationDispute\.disputeBondLovelace is required/u,
    );

    const zeroBond = structuredClone(celestiaManifest);
    (
      zeroBond.validationDispute as Record<string, unknown>
    ).disputeBondLovelace = 0;
    expect(() => verifyFinalizedDeploymentManifest(zeroBond)).toThrow(
      /validationDispute\.disputeBondLovelace/u,
    );

    const extraOnCommittee = finalizedManifest();
    Object.assign(extraOnCommittee.validationDispute, {
      disputeBondLovelace:
        extraOnCommittee.availabilityChallenge.challengerBondLovelace,
    });
    expect(() => verifyFinalizedDeploymentManifest(extraOnCommittee)).toThrow(
      /validationDispute\.disputeBondLovelace is unexpected/u,
    );
  });
});
