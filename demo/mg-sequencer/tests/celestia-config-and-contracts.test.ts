import { mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import path from "node:path";

import { type CborInput, CborTag, encodeCbor } from "@al-ft/l1-node-transport";
import { type DeploymentManifest } from "@al-ft/midgard-core/deployment-manifest-identity";
import { SELECTED_DEPLOYMENT_PROFILE } from "@al-ft/midgard-core/deployment-profile";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import { userNamespaceV0 } from "@al-ft/midgard-da";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { mintingPolicyToId, scriptFromNative } from "@lucid-evolution/lucid";
import { ConfigProvider, Effect, Layer } from "effect";
import { describe, expect, it } from "vitest";

import { writeLiveContractDeploymentInfoProgram } from "../src/commands/contract-deployment-info.build-live-deployment-manifest-program.js";
import {
  buildReferenceScriptOutRefMap,
  collectScriptDescriptors,
} from "../src/commands/contract-deployment-info.build-reference-script-out-ref-map.js";
import { buildDeploymentManifestIdentityContext } from "../src/commands/contract-deployment-info.exact-protocol-parameter-snapshot.js";
import { disputeBondLovelaceFromEnvironment } from "../src/environment.js";
import { deploymentConfig } from "../src/services/config.deployment.js";
import { NodeConfig } from "../src/services/config.js";
import { protocolPaymentCredentials } from "../src/services/intent-journal.tracked-set.js";
import { Lucid } from "../src/services/lucid.js";
import { buildRealDaVerifierValidator } from "../src/services/midgard-contracts.build-real-hub-oracle-validator.js";
import { buildRealCorrectionLockValidator } from "../src/services/midgard-contracts.build-real-no-reference-input-first-step-validator.js";
import { MidgardContracts } from "../src/services/midgard-contracts.make-midgard-contract-runtime.js";
import {
  buildFraudProofCatalogueDeploymentInfo,
  fraudProofsToIndexedValidators,
} from "../src/transactions/initialization.atomic-protocol-init-reference-scripts-from-publications.js";
import { nodeRuntimeReferenceScriptTargets } from "../src/transactions/reference-scripts.js";
import {
  AUTHORITY_SEED,
  buildFinalizedCelestiaTestManifest,
  OP_SEED,
  REF_SEED,
  TEST_CELESTIA_AUTHORITY_KEY_HASH,
  TEST_NAMESPACE_HEX,
} from "./celestia-init-and-manifest.helpers.js";
import { TEST_AVAILABILITY_PARAMETERS } from "./helpers/availability-challenge.js";
import { loadRealCelestiaMidgardContractsForTest } from "./helpers/real-midgard-contracts.js";

const BASE_DEPLOYMENT_ENV: Record<string, string> = {
  NETWORK: SELECTED_DEPLOYMENT_PROFILE.network,
  MIDGARD_DEPLOYMENT_PROFILE: SELECTED_DEPLOYMENT_PROFILE.name,
  L1_OPERATOR_SEED_PHRASE: OP_SEED,
  L1_OPERATOR_SEED_PHRASE_FOR_MERGE_TX:
    "second salad helmet humble left noise inform person swamp surround twice animal fitness sing laundry saddle stove guess cabin rural kidney reject oil fee",
  L1_REFERENCE_SCRIPT_SEED_PHRASE: REF_SEED,
};

const loadDeploymentConfig = (overrides: Record<string, string>) =>
  Effect.runPromise(
    deploymentConfig.pipe(
      Effect.withConfigProvider(
        ConfigProvider.fromMap(
          new Map(Object.entries({ ...BASE_DEPLOYMENT_ENV, ...overrides })),
        ),
      ),
    ),
  );

describe("celestia-v1 config parsing and real contract derivation", () => {
  it("parses MIDGARD_DA_SCHEME, MIDGARD_CELESTIA_NAMESPACE, and disputeBondLovelaceFromEnvironment cleanly", async () => {
    const unset = await loadDeploymentConfig({});
    expect(unset.MIDGARD_DA_SCHEME).toBeUndefined();
    expect(unset.MIDGARD_CELESTIA_NAMESPACE).toBe("");
    expect(unset.MIDGARD_CELESTIA_AUTHORITY_KEY_HASH).toBe("");
    expect(unset.MIDGARD_CELESTIA_AUTHORITY_SEED_PHRASE).toBe("");
    expect(unset.MIDGARD_CELESTIA_MAX_BLOB_BYTES).toBe(1_800_000);

    const byShortId = await loadDeploymentConfig({
      MIDGARD_DA_SCHEME: "celestia-v1",
      MIDGARD_CELESTIA_NAMESPACE: "midgard1",
      MIDGARD_CELESTIA_AUTHORITY_SEED_PHRASE: AUTHORITY_SEED,
      MIDGARD_CELESTIA_MAX_BLOB_BYTES: "1500000",
    });
    expect(byShortId.MIDGARD_DA_SCHEME).toBe("celestia-v1");
    expect(byShortId.MIDGARD_CELESTIA_NAMESPACE).toBe(TEST_NAMESPACE_HEX);
    expect(byShortId.MIDGARD_CELESTIA_AUTHORITY_KEY_HASH).toBe(
      TEST_CELESTIA_AUTHORITY_KEY_HASH,
    );
    expect(byShortId.MIDGARD_CELESTIA_MAX_BLOB_BYTES).toBe(1_500_000);

    const byFullHex = await loadDeploymentConfig({
      MIDGARD_DA_SCHEME: "celestia-v1",
      MIDGARD_CELESTIA_NAMESPACE: TEST_NAMESPACE_HEX.toUpperCase(),
      MIDGARD_CELESTIA_AUTHORITY_KEY_HASH:
        TEST_CELESTIA_AUTHORITY_KEY_HASH.toUpperCase(),
    });
    expect(byFullHex.MIDGARD_CELESTIA_NAMESPACE).toBe(TEST_NAMESPACE_HEX);
    expect(byFullHex.MIDGARD_CELESTIA_AUTHORITY_KEY_HASH).toBe(
      TEST_CELESTIA_AUTHORITY_KEY_HASH,
    );

    await expect(
      loadDeploymentConfig({ MIDGARD_DA_SCHEME: "unknown-v9" }),
    ).rejects.toThrow(/MIDGARD_DA_SCHEME/u);
    await expect(
      loadDeploymentConfig({ MIDGARD_CELESTIA_NAMESPACE: "00".repeat(29) }),
    ).rejects.toThrow(/reserved/iu);
    await expect(
      loadDeploymentConfig({ MIDGARD_CELESTIA_AUTHORITY_KEY_HASH: "deadbeef" }),
    ).rejects.toThrow(/MIDGARD_CELESTIA_AUTHORITY_KEY_HASH/u);
    await expect(
      loadDeploymentConfig({
        MIDGARD_CELESTIA_AUTHORITY_KEY_HASH: "ff".repeat(28),
        MIDGARD_CELESTIA_AUTHORITY_SEED_PHRASE: AUTHORITY_SEED,
      }),
    ).rejects.toThrow(/does not match MIDGARD_CELESTIA_AUTHORITY_SEED_PHRASE/u);

    const savedDispute = process.env.MIDGARD_DISPUTE_BOND_LOVELACE;
    try {
      delete process.env.MIDGARD_DISPUTE_BOND_LOVELACE;
      expect(() => disputeBondLovelaceFromEnvironment()).toThrow(
        /MIDGARD_DISPUTE_BOND_LOVELACE/u,
      );
      process.env.MIDGARD_DISPUTE_BOND_LOVELACE = "10000000000";
      expect(disputeBondLovelaceFromEnvironment()).toBe(10_000_000_000n);
    } finally {
      if (savedDispute === undefined) {
        delete process.env.MIDGARD_DISPUTE_BOND_LOVELACE;
      } else {
        process.env.MIDGARD_DISPUTE_BOND_LOVELACE = savedDispute;
      }
    }
  });

  it("derives celestia-v1 contracts with null correctionLock availability policy and omits committee contracts", async () => {
    const nonce = { txHash: "11".repeat(32), outputIndex: 0 };
    const authScript = scriptFromNative({
      type: "all",
      scripts: [
        { type: "sig", keyHash: "22".repeat(28) },
        { type: "before", slot: 1_000_000 },
      ],
    });
    const authPolicy: SDKStateQueue.ReferenceScriptAuthPolicy = {
      mintingScript: authScript,
      mintingScriptCBOR: authScript.script,
      policyId: mintingPolicyToId(authScript),
      expiresAtSlot: 1_000_000,
      expiresAtUnixTime: 1_900_000_000_000,
      timelockDurationMs: 600_000,
    };
    const celestia = await loadRealCelestiaMidgardContractsForTest(
      nonce,
      authPolicy,
    );
    const [expectedNullLock, committeeLock, committeeVerifier] =
      await Promise.all([
        Effect.runPromise(
          buildRealCorrectionLockValidator(
            "Preprod",
            celestia.hubOracle.policyId,
            null,
          ),
        ),
        Effect.runPromise(
          buildRealCorrectionLockValidator(
            "Preprod",
            celestia.hubOracle.policyId,
            "33".repeat(28),
          ),
        ),
        Effect.runPromise(
          buildRealDaVerifierValidator({
            daScheme: "committee-v1",
            contracts: {
              daParamsGovernor: { policyId: "33".repeat(28) } as never,
              hubOracle: celestia.hubOracle,
              daBondPool: { policyId: "44".repeat(28) } as never,
            },
            availabilityParameters: TEST_AVAILABILITY_PARAMETERS,
          }),
        ),
      ]);
    expect(celestia.daScheme).toBe("celestia-v1");
    expect(celestia.daParamsGovernor).toBeUndefined();
    expect(celestia.daBondPool).toBeUndefined();
    expect(celestia.availabilityChallenge).toBeUndefined();
    expect(celestia.correctionLock.spendingScriptHash).toBe(
      expectedNullLock.spendingScriptHash,
    );
    expect(celestia.correctionLock.spendingScriptHash).not.toBe(
      committeeLock.spendingScriptHash,
    );
    expect(celestia.daVerifier.withdrawalScriptHash).not.toBe(
      committeeVerifier.withdrawalScriptHash,
    );
    expect(protocolPaymentCredentials(celestia)).toContain(
      celestia.stateQueue.spendingScriptHash.toLowerCase(),
    );

    const targets = nodeRuntimeReferenceScriptTargets(celestia).map(
      ({ name }) => name,
    );
    expect(targets).toContain("da-verifier withdrawal");
    expect(targets).not.toContain("da-params-governor minting");
    expect(targets).not.toContain("da-bond-pool minting");
    expect(targets).not.toContain("availability-challenge open withdrawal");

    // buildReferenceScriptOutRefMap maps celestia-v1 auth roles without requiring committee roles.
    const outRefMap = buildReferenceScriptOutRefMap(
      [
        {
          txHash: "aa".repeat(32),
          outputIndex: 0,
          address:
            "addr_test1vr00000000000000000000000000000000000000000000000",
          assets: {
            lovelace: 2_000_000n,
            [SDKStateQueue.referenceScriptAuthUnit(
              authPolicy.policyId,
              "da-verifier withdrawal",
            )]: 1n,
          },
          scriptRef: celestia.daVerifier.withdrawalScript,
        },
      ],
      collectScriptDescriptors(celestia),
      authPolicy,
    );
    expect(outRefMap.get("daVerifierWithdraw")).toEqual({
      txHash: "aa".repeat(32),
      outputIndex: 0,
    });

    // Live manifest rewrite preserves existingManifest.da.namespaceHex (never silently overwrites on drift)
    // and fails closed when liveContracts.daScheme disagrees with existingManifest.da.scheme.
    const catalogue = await Effect.runPromise(
      buildFraudProofCatalogueDeploymentInfo(
        fraudProofsToIndexedValidators(celestia.fraudProofs),
      ),
    );
    const existingManifest: DeploymentManifest =
      await buildFinalizedCelestiaTestManifest({
        contracts: celestia,
        referenceScriptAuth: authPolicy,
        catalogue,
        refDeployAddr:
          "addr_test1qz2fxv2umyhttkxyxp8x0dlpdt3k6cwng5pxj3jhsydzer3jcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwq2ytjqp",
        nonceUtxo: nonce,
        initTxHash: "bb".repeat(32),
      });
    const driftedNamespaceHex = userNamespaceV0(
      Buffer.from("drifted"),
    ).toString("hex");
    const pparamsFields: CborInput[] = Array.from({ length: 31 }, () => 0n);
    pparamsFields[0] = 44n;
    pparamsFields[1] = 155_381n;
    pparamsFields[3] = 16_384n;
    pparamsFields[14] = 4_310n;
    pparamsFields[16] = [
      new CborTag(30, [577n, 10_000n]),
      new CborTag(30, [721n, 10_000_000n]),
    ];
    pparamsFields[17] = [16_500_000n, 10_000_000_000n];
    pparamsFields[19] = 5_000n;
    pparamsFields[20] = 150n;
    pparamsFields[21] = 3n;
    pparamsFields[30] = new CborTag(30, [15n, 1n]);
    const fakeLucid = {
      l1ProtocolParametersCbor: async () => encodeCbor(pparamsFields),
      api: {
        config: () => ({
          network: SELECTED_DEPLOYMENT_PROFILE.network,
          slotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
        }),
      },
    };
    const driftedConfig = {
      NETWORK: SELECTED_DEPLOYMENT_PROFILE.network,
      MIDGARD_DA_SCHEME: "celestia-v1" as const,
      MIDGARD_CELESTIA_NAMESPACE: driftedNamespaceHex,
      MIDGARD_CELESTIA_MAX_BLOB_BYTES: 1_800_000,
      MIDGARD_DA_PAYLOAD_ENVELOPE: "zstd" as const,
      MIDGARD_DA_ZSTD_LEVEL: 3,
      L1_REFERENCE_SCRIPT_DEPLOY_ADDRESS:
        existingManifest.referenceScriptDeployAddress,
      HUB_ORACLE_ONE_SHOT_TX_HASH: nonce.txHash,
      HUB_ORACLE_ONE_SHOT_OUTPUT_INDEX: nonce.outputIndex,
      DEPLOYMENT_ECONOMICS_PROFILE:
        SELECTED_DEPLOYMENT_PROFILE.economics.profile,
    };
    const savedProfile = process.env.MIDGARD_DEPLOYMENT_PROFILE;
    const tmpDir = mkdtempSync(
      path.join(tmpdir(), "midgard-celestia-manifest-"),
    );
    try {
      process.env.MIDGARD_DEPLOYMENT_PROFILE = SELECTED_DEPLOYMENT_PROFILE.name;
      const manifestPath = path.join(tmpDir, "manifest.json");
      writeFileSync(manifestPath, JSON.stringify(existingManifest));
      const baseLayer = Layer.mergeAll(
        Layer.succeed(Lucid, fakeLucid as never),
        Layer.succeed(NodeConfig, driftedConfig as never),
      );
      const preserved = await Effect.runPromise(
        buildDeploymentManifestIdentityContext(existingManifest).pipe(
          Effect.provide(baseLayer),
        ),
      );
      expect(preserved.da).toMatchObject({
        scheme: "celestia-v1",
        namespaceHex: TEST_NAMESPACE_HEX,
        authorityKeyHash: TEST_CELESTIA_AUTHORITY_KEY_HASH,
      });

      // Live rewrite with mismatched liveContracts.daScheme fails closed before touching L1.
      await expect(
        Effect.runPromise(
          writeLiveContractDeploymentInfoProgram(manifestPath).pipe(
            Effect.provide(
              Layer.mergeAll(
                Layer.succeed(Lucid, {
                  l1ProtocolParametersCbor: () => {
                    throw new Error("unexpected L1 read");
                  },
                } as never),
                Layer.succeed(NodeConfig, driftedConfig as never),
                Layer.succeed(MidgardContracts, {
                  daScheme: "committee-v1",
                } as never),
              ),
            ),
          ),
        ),
      ).rejects.toThrow(
        /DA scheme mismatch: live contracts daScheme=committee-v1/u,
      );
    } finally {
      rmSync(tmpDir, { recursive: true, force: true });
      if (savedProfile === undefined) {
        delete process.env.MIDGARD_DEPLOYMENT_PROFILE;
      } else {
        process.env.MIDGARD_DEPLOYMENT_PROFILE = savedProfile;
      }
    }
  });
});
