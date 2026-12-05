import type { DeploymentManifest } from "@al-ft/midgard-core/deployment-manifest-identity";
import { describe, expect, it } from "vitest";

import { assertDeploymentManifestMatchesConfig } from "../src/services/midgard-contracts.assert-deployment-manifest-matches-config.js";

/** Only the fields the startup check compares; every one matches `CONFIG`. */
const manifestDeclaring = (retentionDays: number) =>
  ({
    network: "Preprod",
    referenceScriptDeployAddress: "addr_test1reference",
    hubOracleOneShot: { txHash: "ab".repeat(32), outputIndex: 0 },
    economics: {
      profile: "bounded-acceptance-v1",
      requiredBondLovelace: "900000000",
      slashingPenaltyLovelace: "500000000",
    },
    da: { scheme: "committee-v1", transportProfile: { retentionDays } },
  }) as unknown as DeploymentManifest;

const CONFIG = {
  NETWORK: "Preprod",
  L1_REFERENCE_SCRIPT_DEPLOY_ADDRESS: "addr_test1reference",
  HUB_ORACLE_ONE_SHOT_TX_HASH: "ab".repeat(32),
  HUB_ORACLE_ONE_SHOT_OUTPUT_INDEX: 0,
  DEPLOYMENT_ECONOMICS_PROFILE: "bounded-acceptance-v1",
  OPERATOR_REQUIRED_BOND_LOVELACE: 900_000_000n,
  OPERATOR_SLASHING_PENALTY_LOVELACE: 500_000_000n,
} as const;

const check = (retentionDays: number | undefined) => () =>
  assertDeploymentManifestMatchesConfig(
    manifestDeclaring(15),
    "/deploy/manifest.json",
    { ...CONFIG, RETENTION_DAYS: retentionDays },
  );

describe("startup check of RETENTION_DAYS against the verified manifest", () => {
  it("refuses to start on a window shorter than the manifest's declared retention", () => {
    expect(check(14)).toThrow(
      /Deployment manifest at "\/deploy\/manifest\.json" does not match node config: da\.transportProfile\.retentionDays: RETENTION_DAYS=14 is shorter than the verified deployment manifest da\.transportProfile\.retentionDays=15/u,
    );
  });

  it("starts when the manifest matches the config", () => {
    expect(check(undefined)).not.toThrow();
  });
});
