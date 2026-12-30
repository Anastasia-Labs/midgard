import { parseFaultProofBlueprint } from "@al-ft/midgard-sdk/core";
import { describe, expect, it } from "vitest";

import {
  applyCompiledScript,
  getCompiledScript,
  readBlueprint,
  readEmulatorBlueprint,
  realBlueprintPath,
} from "./support/emulator/blueprints.js";
import { applyExpectedScriptParams } from "./support/expected-parameter-application.js";

const title = "computation_thread.mint.mint";
const policyId = "ab".repeat(28);

describe("emulator blueprint application boundary", () => {
  it("reuses the SDK identity but serializes the compiler document for manifests", () => {
    const parsed = readEmulatorBlueprint(realBlueprintPath);
    expect(readEmulatorBlueprint(realBlueprintPath)).toBe(parsed);
    expect(parseFaultProofBlueprint(parsed)).toBe(parsed);
    expect(JSON.stringify(parsed)).toBe(
      JSON.stringify(readBlueprint(realBlueprintPath)),
    );
    expect(() => applyCompiledScript(parsed, title, [policyId, "ab"])).toThrow(
      /28-byte hash/,
    );
  });

  it("preserves raw schema metadata through loading, and rejects wrong shapes", () => {
    const blueprint = readBlueprint(realBlueprintPath);
    const normalized = parseFaultProofBlueprint(blueprint);
    expect(
      normalized.validators.find((entry) => entry.title === title)?.parameters,
    ).toEqual([
      {
        title: "fraud_proof_catalogue_script_hash",
        schemaRef: "#/definitions/ByteArray",
      },
      {
        title: "hub_oracle_script_hash",
        schemaRef: "#/definitions/cardano~1assets~1PolicyId",
      },
    ]);
    expect(() =>
      applyCompiledScript(blueprint, title, [policyId, "ab"]),
    ).toThrow(/28-byte hash/);
  });

  it("preserves applied bytes and refuses missing, extra, or bare parameters", () => {
    const blueprint = readBlueprint(realBlueprintPath);
    const entry = blueprint.validators.find(
      (validator) => validator.title === title,
    )!;
    const params = [policyId, policyId];
    const expected = applyExpectedScriptParams(entry.compiledCode, params);
    expect(applyCompiledScript(blueprint, title, params)).toBe(expected);
    expect(applyCompiledScript(blueprint, title, params)).toBe(expected);
    expect(() => applyCompiledScript(blueprint, title, [policyId])).toThrow(
      /declares 2 parameter/,
    );
    expect(() =>
      applyCompiledScript(blueprint, title, [...params, policyId]),
    ).toThrow(/declares 2 parameter/);
    expect(() => getCompiledScript(blueprint, title)).toThrow(
      /declares 2 parameter/,
    );
    expect(() =>
      applyCompiledScript(blueprint, "missing.validator", []),
    ).toThrow(/not found/);
  });

  it("rechecks schema and arity even when the exact code and values are cached", () => {
    const original = readBlueprint(realBlueprintPath).validators.find(
      (entry) => entry.title === title,
    )!;
    const parameters = original.parameters!.map((parameter) => ({
      ...parameter,
    }));
    const blueprint = { validators: [{ ...original, parameters }] };
    applyCompiledScript(blueprint, title, [policyId, policyId]);
    parameters[1] = {
      ...parameters[1]!,
      schema: { $ref: "#/definitions/Int" },
    };
    expect(() =>
      applyCompiledScript(blueprint, title, [policyId, policyId]),
    ).toThrow(/must be an integer/);
    parameters.pop();
    expect(() =>
      applyCompiledScript(blueprint, title, [policyId, policyId]),
    ).toThrow(/declares 1 parameter/);
  });
});
