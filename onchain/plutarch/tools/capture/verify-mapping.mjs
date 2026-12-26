// verify-mapping.mjs <out dir> <real plutus.json>: for every distinct
// (real-blueprint title, parameters) in the capture, re-apply the parameters
// with Lucid's JavaScript applier (not the wasm one the SDK uses) and compare
// the resulting script hash with the hash the transaction actually ran.
// Also prints the redeemer constructor per fraud-proof redeemer.
import { readdirSync, readFileSync } from "node:fs";
import { join } from "node:path";
import { applyParamsToScript, applyDoubleCborEncoding, Data, validatorToScriptHash } from "@lucid-evolution/lucid";

const [outDir, blueprintPath] = process.argv.slice(2);
const blueprint = JSON.parse(readFileSync(blueprintPath, "utf8"));
const byTitle = new Map(blueprint.validators.map((v) => [v.title, v]));
const checked = new Map();
const arms = new Map();
for (const dir of readdirSync(outDir)) for (const file of readdirSync(join(outDir, dir))) {
  const record = JSON.parse(readFileSync(join(outDir, dir, file), "utf8"));
  for (const redeemer of record.redeemers ?? []) for (const app of redeemer.applications) {
    if (app.blueprint !== "real") continue;
    const key = JSON.stringify([app.title, app.parameters.map((p) => p.cborHex)]);
    if (!checked.has(key)) {
      const validator = byTitle.get(app.title);
      const params = app.parameters.map((p) => Data.from(p.cborHex));
      const applied = params.length === 0 ? validator.compiledCode : applyParamsToScript(validator.compiledCode, params);
      const hash = validatorToScriptHash({ type: "PlutusV3", script: applyDoubleCborEncoding(applied) });
      checked.set(key, { title: app.title, ok: hash === redeemer.scriptHash, n: params.length, unappliedOk: validator.hash === app.unappliedHash });
    }
    if (app.title.startsWith("fraud_proofs/")) {
      const data = Data.from(redeemer.dataCbor);
      const arm = `${app.title} constr=${data?.index ?? typeof data} accepted=${record.emulatorAccepted}`;
      arms.set(arm, (arms.get(arm) ?? 0) + 1);
    }
  }
}
let bad = 0;
for (const v of checked.values()) if (!v.ok || !v.unappliedOk) { bad += 1; console.log("MISMATCH", v); }
console.log(`${checked.size} distinct (title, parameters) re-applied; ${bad} mismatches`);
for (const [arm, n] of [...arms].sort()) console.log(n, arm);
