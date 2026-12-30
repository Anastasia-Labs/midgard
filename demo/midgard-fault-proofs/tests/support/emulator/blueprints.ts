import { readFileSync } from "node:fs";
import { dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";

import {
  applyBlueprintParams,
  getUnappliedScript,
  type ParsedFaultProofBlueprint,
  parseFaultProofBlueprint,
} from "@al-ft/midgard-sdk/core";
import { type Data } from "@lucid-evolution/lucid";

export const moduleDir = dirname(fileURLToPath(import.meta.url));

export const repoRoot = resolve(moduleDir, "../../../../..");

/**
 * The compiled artifact supplied to the emulator scenarios. These helpers read
 * it but never rebuild it. Build the pinned fork's testnet blueprint first, or
 * set MIDGARD_REAL_BLUEPRINT_PATH to an explicitly prepared artifact.
 *
 * Schema agreement and successful loading do not prove correct parameter
 * application: the deploying scenarios must exercise success and refusal with
 * the same artifact. Current acceptance requirements live in
 * docs/fault-proofs/testing-status.md; prior run results belong with their
 * release evidence rather than this loader.
 */
export const realBlueprintPath =
  process.env.MIDGARD_REAL_BLUEPRINT_PATH ??
  resolve(repoRoot, "onchain/plutarch/plutus.json");

export const alwaysSucceedsBlueprintPath = resolve(
  repoRoot,
  "demo/mg-sequencer/blueprints/always-succeeds/plutus.json",
);

export const network = "Preprod" as const;

export type BlueprintParameter = {
  readonly title: string;
  readonly schema?: { readonly $ref?: string };
};

export type BlueprintValidator = {
  readonly title: string;
  readonly compiledCode: string;
  /** Raw compiler parameters; normalization belongs at the SDK boundary. */
  readonly parameters?: readonly BlueprintParameter[];
};

/** Raw compiler JSON; normalized SDK parameters use schemaRef instead of schema.$ref. */
export type Blueprint = {
  readonly validators: readonly BlueprintValidator[];
};

const blueprints = new Map<string, Blueprint>();

/** Raw JSON, read once per path: production family callers normalize it themselves. */
export const readBlueprint = (path: string): Blueprint => {
  let blueprint = blueprints.get(path);
  if (blueprint === undefined) {
    blueprint = JSON.parse(readFileSync(path, "utf8")) as Blueprint;
    blueprints.set(path, blueprint);
  }
  return blueprint;
};

const emulatorBlueprints = new Map<string, ParsedFaultProofBlueprint>();

/**
 * Stable fixtures reuse the SDK's parsed identity within this worker. Snapshots
 * omit the blueprint so restoration always comes back through this reader.
 * Manifest fixtures serialize the original compiler document, including its
 * definitions and parameter schemas.
 */
export const readEmulatorBlueprint = (
  path: string,
): ParsedFaultProofBlueprint => {
  let parsed = emulatorBlueprints.get(path);
  if (parsed === undefined) {
    const document = readBlueprint(path);
    parsed = parseFaultProofBlueprint(document);
    Object.defineProperty(parsed, "toJSON", { value: () => document });
    emulatorBlueprints.set(path, parsed);
  }
  return parsed;
};

/** Delegate bare loading to the same strict zero-parameter boundary as production. */
export const getCompiledScript = (
  blueprint: Blueprint,
  title: string,
): string => getUnappliedScript(parseFaultProofBlueprint(blueprint), title);

/** Share production arity/shape validation and its cache for every application. */
export const applyCompiledScript = (
  blueprint: Blueprint,
  title: string,
  params: readonly Data[],
): string =>
  applyBlueprintParams(parseFaultProofBlueprint(blueprint), title, params);
