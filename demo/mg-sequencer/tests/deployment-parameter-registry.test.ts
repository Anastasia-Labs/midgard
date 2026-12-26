import { copyFileSync, mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { DEPLOYMENT_MANIFEST_CONTRACT_NAMES } from "@al-ft/midgard-core/deployment-manifest-identity";
import * as SDK from "@al-ft/midgard-sdk/core";
import { expect, it, onTestFinished, vi } from "vitest";

import { publicDeploymentBlueprintRegistry } from "../src/deployment-blueprint-registry.js";
import { cachedRealBlueprint } from "../src/services/midgard-contracts.load-reference-script-auth-validator.js";
import { midgardContractsFromDeploymentManifest } from "../src/services/midgard-contracts.midgard-contracts-from-deployment-manifest.js";
import { nodeRuntimeReferenceScriptTargets } from "../src/transactions/reference-scripts.js";
import { makeGenuineDeploymentRegistryForTest } from "./helpers/deployment-parameter-registry.js";

vi.mock("@al-ft/midgard-core/deployment-profile", async (importOriginal) => ({
  ...(await importOriginal<
    typeof import("@al-ft/midgard-core/deployment-profile")
  >()),
  isProductionDeploymentProfileName: () => true,
}));

it("reapplies the complete genuine deployment roster and refuses a newly unclassified raw validator", async () => {
  const { blueprint, registry } = await makeGenuineDeploymentRegistryForTest();
  expect(registry.contracts.map((entry) => entry.contract).sort()).toEqual(
    [...DEPLOYMENT_MANIFEST_CONTRACT_NAMES].sort(),
  );
  expect(registry.validators.length).toBe(blueprint.validators.length);
  expect(
    SDK.verifyBlueprintDeploymentRegistry(
      SDK.parseFaultProofBlueprint(blueprint),
      registry,
    ),
  ).toEqual(registry);
  const unknown = SDK.parseFaultProofBlueprint({
    ...blueprint,
    validators: [
      ...blueprint.validators,
      {
        ...blueprint.validators[0]!,
        title: "unclassified.release_control.spend",
      },
    ],
  });
  expect(() =>
    SDK.verifyBlueprintDeploymentRegistry(unknown, registry),
  ).toThrow(
    "Unclassified raw blueprint validator: unclassified.release_control.spend",
  );
}, 120_000);

it("lists a public deployment restored from its manifest, and binds it to the blueprint through its retained registry", async () => {
  const { manifest, registry, retained, classifications } =
    await makeGenuineDeploymentRegistryForTest();
  // A later process: its own parse of the blueprint has applied no parameters.
  const directory = mkdtempSync(join(tmpdir(), "midgard-restored-"));
  onTestFinished(() => {
    vi.unstubAllEnvs();
    rmSync(directory, { recursive: true, force: true });
  });
  const blueprintPath = join(directory, "plutus.json");
  const built = cachedRealBlueprint!.path;
  copyFileSync(built, blueprintPath);
  copyFileSync(`${built}.deployment.json`, `${blueprintPath}.deployment.json`);
  vi.stubEnv("MIDGARD_REAL_BLUEPRINT_PATH", blueprintPath);
  const mount = (key: string, value: unknown) => {
    const path = join(directory, `${key}.json`);
    writeFileSync(path, JSON.stringify(value));
    vi.stubEnv(key, path);
  };
  mount("MIDGARD_BLUEPRINT_CLASSIFICATION_FILE", classifications);

  const restored = midgardContractsFromDeploymentManifest(
    "Preprod",
    manifest,
    "restored-contract-deployment-info.json",
  );
  expect(
    nodeRuntimeReferenceScriptTargets(restored)
      .map(({ name }) => name)
      .sort(),
  ).toEqual(Object.keys(manifest.referenceScripts).sort());
  expect(() => publicDeploymentBlueprintRegistry(restored)).toThrow(
    "Deployment script differs from its declared blueprint application",
  );
  mount("MIDGARD_DEPLOYMENT_PARAMETER_REGISTRY_FILE", retained);
  expect(publicDeploymentBlueprintRegistry(restored)).toEqual(registry);
}, 120_000);
