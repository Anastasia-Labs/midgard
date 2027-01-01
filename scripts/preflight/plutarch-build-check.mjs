#!/usr/bin/env node
// Verifies that `midgard-export` builds a valid blueprint into a temporary file
// (never touching the working checkout's `onchain/plutarch/plutus.json`) and
// that the delegated verifier hashes match `config/deployments/plutarch-pins.json`.
import { spawnSync } from "node:child_process";
import { mkdtempSync, readFileSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";

import { verifyBlueprintVerifierPins } from "../../demo/scripts/deployment-profile-plutarch.mjs";
import { plutarchExporterBinary } from "../lib/plutarch.mjs";

const root = resolve(dirname(fileURLToPath(import.meta.url)), "../..");
const scratch = mkdtempSync(join(tmpdir(), "midgard-plutarch-build-check-"));

try {
  const outPath = join(scratch, "plutus.json");
  const binary = plutarchExporterBinary({ root });
  const run = spawnSync(binary, ["--profile", "preprod-testing", outPath], {
    cwd: resolve(root, "onchain/plutarch"),
    stdio: "inherit",
  });
  if (run.error) throw run.error;
  if (run.status !== 0) process.exit(run.status ?? 1);
  const blueprint = JSON.parse(readFileSync(outPath, "utf8"));
  if (
    !Array.isArray(blueprint.validators) ||
    blueprint.validators.length === 0
  ) {
    throw new Error("midgard-export produced a blueprint with no validators");
  }
  verifyBlueprintVerifierPins(
    blueprint,
    readFileSync(
      resolve(root, "config/deployments/plutarch-pins.json"),
      "utf8",
    ),
  );
  console.log(
    `plutarch-build-check: ${String(blueprint.validators.length)} validators exported and verifier pins verified`,
  );
} finally {
  rmSync(scratch, { recursive: true, force: true });
}
