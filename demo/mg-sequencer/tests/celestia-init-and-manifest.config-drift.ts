import type { DeploymentManifest } from "@al-ft/midgard-core/deployment-manifest-identity";
import { SELECTED_DEPLOYMENT_PROFILE } from "@al-ft/midgard-core/deployment-profile";
import { userNamespaceV0 } from "@al-ft/midgard-da";
import { expect } from "vitest";

import { verifyDeploymentManifestAgainstConfig } from "../src/commands/contract-deployment-info.build-deployment-manifest.js";
import { assertDeploymentManifestMatchesConfig } from "../src/services/midgard-contracts.assert-deployment-manifest-matches-config.js";

// The finalized celestia-v1 manifest matches the configuration it was built
// from, and each DA field that drifts from it is named in the refusal.
export const expectManifestRefusesConfigDrift = (
  manifest: DeploymentManifest,
  refDeployAddr: string,
  nonce: { readonly txHash: string; readonly outputIndex: number },
): void => {
  const baseVerifyConfig = {
    network: SELECTED_DEPLOYMENT_PROFILE.network,
    referenceScriptDeployAddress: refDeployAddr,
    hubOracleOneShotTxHash: nonce.txHash,
    hubOracleOneShotOutputIndex: nonce.outputIndex,
    economicsProfile: SELECTED_DEPLOYMENT_PROFILE.economics.profile,
  };
  expect(
    verifyDeploymentManifestAgainstConfig(manifest, baseVerifyConfig).ok,
  ).toBe(true);
  const schemeDrift = verifyDeploymentManifestAgainstConfig(manifest, {
    ...baseVerifyConfig,
    daScheme: "committee-v1",
  });
  expect(schemeDrift.ok).toBe(false);
  expect(schemeDrift.mismatches).toEqual([
    "da.scheme manifest=celestia-v1 config=committee-v1",
  ]);
  const otherNamespaceHex = userNamespaceV0(Buffer.from("other")).toString(
    "hex",
  );
  const namespaceDrift = verifyDeploymentManifestAgainstConfig(manifest, {
    ...baseVerifyConfig,
    daScheme: "celestia-v1",
    celestiaNamespaceHex: otherNamespaceHex,
  });
  expect(namespaceDrift.ok).toBe(false);
  expect(namespaceDrift.mismatches).toEqual([
    expect.stringMatching(/^da\.namespaceHex manifest=/u),
  ]);
  const authorityDrift = verifyDeploymentManifestAgainstConfig(manifest, {
    ...baseVerifyConfig,
    daScheme: "celestia-v1",
    celestiaAuthorityKeyHash: "ff".repeat(28),
  });
  expect(authorityDrift.ok).toBe(false);
  expect(authorityDrift.mismatches).toEqual([
    expect.stringMatching(/^da\.authorityKeyHash manifest=/u),
  ]);

  const assertCfg = {
    NETWORK: SELECTED_DEPLOYMENT_PROFILE.network,
    L1_REFERENCE_SCRIPT_DEPLOY_ADDRESS: refDeployAddr,
    HUB_ORACLE_ONE_SHOT_TX_HASH: nonce.txHash,
    HUB_ORACLE_ONE_SHOT_OUTPUT_INDEX: nonce.outputIndex,
    DEPLOYMENT_ECONOMICS_PROFILE: SELECTED_DEPLOYMENT_PROFILE.economics.profile,
    OPERATOR_REQUIRED_BOND_LOVELACE: BigInt(
      SELECTED_DEPLOYMENT_PROFILE.economics.requiredBondLovelace,
    ),
    OPERATOR_SLASHING_PENALTY_LOVELACE: BigInt(
      SELECTED_DEPLOYMENT_PROFILE.economics.slashingPenaltyLovelace,
    ),
  };
  expect(() =>
    assertDeploymentManifestMatchesConfig(manifest, "celestia.json", assertCfg),
  ).not.toThrow();
  expect(() =>
    assertDeploymentManifestMatchesConfig(manifest, "celestia.json", {
      ...assertCfg,
      MIDGARD_DA_SCHEME: "committee-v1",
    }),
  ).toThrow(/da\.scheme manifest=celestia-v1 config=committee-v1/u);
  expect(() =>
    assertDeploymentManifestMatchesConfig(manifest, "celestia.json", {
      ...assertCfg,
      MIDGARD_DA_SCHEME: "celestia-v1",
      MIDGARD_CELESTIA_NAMESPACE: otherNamespaceHex,
    }),
  ).toThrow(/da\.namespaceHex/u);
  expect(() =>
    assertDeploymentManifestMatchesConfig(manifest, "celestia.json", {
      ...assertCfg,
      MIDGARD_DA_SCHEME: "celestia-v1",
      MIDGARD_CELESTIA_AUTHORITY_KEY_HASH: "ff".repeat(28),
    }),
  ).toThrow(/da\.authorityKeyHash/u);
};
