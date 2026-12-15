import { execFileSync } from "node:child_process";
import { copyFileSync, existsSync } from "node:fs";
import { dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";

const pkgDir = resolve(dirname(fileURLToPath(import.meta.url)), "..");
const crateDir = resolve(pkgDir, "native/uplc-evaluator");
const manifestPath = resolve(crateDir, "Cargo.toml");

execFileSync(
  "cargo",
  ["build", "--release", "--locked", "--manifest-path", manifestPath],
  { stdio: "inherit" },
);

const releaseDir = resolve(crateDir, "target/release");
const libraryName =
  process.platform === "darwin"
    ? "libmidgard_uplc_evaluator.dylib"
    : process.platform === "win32"
      ? "midgard_uplc_evaluator.dll"
      : "libmidgard_uplc_evaluator.so";
const builtLibrary = resolve(releaseDir, libraryName);
if (!existsSync(builtLibrary)) {
  throw new Error(`Expected compiled native library at ${builtLibrary}`);
}

const addonPath = resolve(releaseDir, "midgard-uplc-evaluator.node");
copyFileSync(builtLibrary, addonPath);
console.log(`Built native UPLC addon: ${addonPath}`);
