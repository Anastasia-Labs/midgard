#!/usr/bin/env node

// Regenerates or verifies `config/deployments/plutarch-pins.json` from
// `midgard-export --print-pins`. Without `--check`, also refreshes generated
// deployment profile modules via `demo/scripts/deployment-profiles.mjs generate`.
//
// Usage: node scripts/update-plutarch-pins.mjs [--check | selected-profile]

import { spawnSync } from "node:child_process";
import { readFileSync, writeFileSync } from "node:fs";
import { dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";

import { plutarchExporterBinary } from "./lib/plutarch.mjs";

const root = resolve(dirname(fileURLToPath(import.meta.url)), "..");
const pinsPath = resolve(root, "config/deployments/plutarch-pins.json");
const expectedKeys = [
  "user_events_witness_script_prefix",
  "plutarch_phas_validator_hash",
  "plutarch_pexcludes_validator_hash",
  "mpf_chunked_verify_validator_hash",
];

const checkOnly = process.argv.includes("--check");
const selected =
  process.argv.slice(2).find((arg) => arg !== "--check") ?? "preprod-testing";
const exporter = plutarchExporterBinary({ root });
const run = spawnSync(exporter, ["--print-pins"], {
  cwd: resolve(root, "onchain/plutarch"),
  encoding: "utf8",
  stdio: ["ignore", "pipe", "inherit"],
});
if (run.error !== undefined || run.status !== 0) {
  throw new Error(
    `midgard-export --print-pins failed: ${run.error?.message ?? `exit ${String(run.status)}`}`,
  );
}
const parsed = JSON.parse(run.stdout);
for (const key of expectedKeys) {
  if (typeof parsed[key] !== "string" || !/^[0-9a-f]+$/u.test(parsed[key])) {
    throw new Error(`midgard-export --print-pins returned invalid ${key}`);
  }
}
const ordered = Object.fromEntries(
  expectedKeys.map((key) => [key, parsed[key]]),
);
const rendered = `${JSON.stringify(ordered, null, 2)}\n`;

if (checkOnly) {
  const actual = readFileSync(pinsPath, "utf8");
  if (actual !== rendered) {
    throw new Error(
      `config/deployments/plutarch-pins.json is out of date; run \`node scripts/update-plutarch-pins.mjs\``,
    );
  }
  console.log(`Verified ${pinsPath} matches midgard-export --print-pins.`);
  process.exit(0);
}

writeFileSync(pinsPath, rendered);

const gen = spawnSync(
  process.execPath,
  ["demo/scripts/deployment-profiles.mjs", "generate", selected],
  { cwd: root, stdio: "inherit" },
);
if (gen.error !== undefined || gen.status !== 0) {
  process.exit(gen.status ?? 1);
}
console.log(
  `Updated ${pinsPath} and regenerated deployment profiles (${selected}).`,
);
