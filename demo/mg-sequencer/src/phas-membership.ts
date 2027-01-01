import { existsSync, readFileSync } from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";

import * as SDK from "@al-ft/midgard-sdk/core";
import { type Script } from "@lucid-evolution/lucid";

import { realBlueprintPathOverride } from "./environment.js";

const moduleDir = path.dirname(fileURLToPath(import.meta.url));
const blueprintCandidates = [
  path.resolve(moduleDir, "../../../onchain/plutarch/plutus.json"),
  path.resolve(moduleDir, "../../../../onchain/plutarch/plutus.json"),
  path.resolve(process.cwd(), "../../onchain/plutarch/plutus.json"),
  path.resolve(process.cwd(), "onchain/plutarch/plutus.json"),
] as const;

export const loadPhasMembershipWithdrawalScript = (): Script => {
  const blueprintPath =
    realBlueprintPathOverride() ??
    blueprintCandidates.find((candidate) => existsSync(candidate));
  if (blueprintPath === undefined) {
    throw new Error(
      `Failed to locate Plutarch blueprint for PHAS membership validator. Looked in: ${blueprintCandidates.join(", ")}`,
    );
  }
  const blueprint = SDK.parsePhasMembershipBlueprint(
    JSON.parse(readFileSync(blueprintPath, "utf8")),
  );
  try {
    return SDK.phasMembershipWithdrawalScriptFromBlueprint(blueprint);
  } catch (cause) {
    const detail = cause instanceof Error ? `: ${cause.message}` : "";
    throw new Error(
      `Missing phas.membership.withdraw in ${blueprintPath}${detail}`,
    );
  }
};
