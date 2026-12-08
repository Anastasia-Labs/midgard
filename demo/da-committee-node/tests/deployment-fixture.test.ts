import {
  DEPLOYMENT_MANIFEST_CONTRACT_NAMES,
  DEPLOYMENT_MANIFEST_REFERENCE_SCRIPT_CONTRACT_BY_ROLE,
  verifyFinalizedDeploymentManifest,
} from "@al-ft/midgard-core/deployment-manifest-identity";
import { deriveDaDeploymentInfo } from "mg-sequencer/tests/helpers/derived-da-deployment-info";
import { describe, expect, it } from "vitest";

import {
  buildDaDeploymentFixture,
  readDaDeploymentFixture,
} from "./helpers/deployment-fixture.js";

const readRawFixture = async (): Promise<Record<string, unknown>> =>
  (await deriveDaDeploymentInfo()) as unknown as Record<string, unknown>;

describe("DA deployment fixture", () => {
  it("contains exactly every canonical V1 contract record", async () => {
    const fixture = await readRawFixture();
    const contracts = fixture.contracts as Record<string, unknown>;

    expect(Object.keys(contracts).sort()).toEqual(
      [...DEPLOYMENT_MANIFEST_CONTRACT_NAMES].sort(),
    );
  });

  it("rejects a named missing contract before construction", async () => {
    const fixture = await readRawFixture();
    const contracts = {
      ...(fixture.contracts as Record<string, unknown>),
    };
    delete contracts.settlementMint;

    await expect(
      buildDaDeploymentFixture({ ...fixture, contracts }),
    ).rejects.toThrow(/settlementMint/u);
  });

  it("derives each manifest contract from its named source record", async () => {
    const fixture = await readRawFixture();
    const built = await buildDaDeploymentFixture(fixture);
    const sourceContracts = fixture.contracts as Record<string, unknown>;
    const manifestContracts = built.contracts as Record<string, unknown>;

    for (const contractName of DEPLOYMENT_MANIFEST_CONTRACT_NAMES) {
      const source = sourceContracts[contractName] as Record<string, unknown>;
      const manifest = manifestContracts[contractName] as Record<
        string,
        unknown
      >;

      // Only the catalogue is derived here; every source-backed field,
      // including role-specific history metadata, must survive exactly.
      const { fraudProofCatalogue: _derivedCatalogue, ...preserved } = manifest;
      expect(preserved).toEqual(source);
    }
  });

  it("gives every canonical reference-script role a source UTxO", async () => {
    const fixture = await readRawFixture();
    const contracts = fixture.contracts as Record<
      string,
      Record<string, unknown>
    >;

    for (const contractName of Object.values(
      DEPLOYMENT_MANIFEST_REFERENCE_SCRIPT_CONTRACT_BY_ROLE,
    )) {
      expect(contracts[contractName]!.refScriptUTxO).toMatchObject({
        txHash: expect.stringMatching(/^[0-9a-f]{64}$/u),
        outputIndex: expect.any(Number),
      });
    }
  });

  it("produces a finalized manifest that passes canonical verification", async () => {
    const manifest = await readDaDeploymentFixture();
    expect(() => verifyFinalizedDeploymentManifest(manifest)).not.toThrow();
  });
});
