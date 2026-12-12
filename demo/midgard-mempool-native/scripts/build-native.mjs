import { execFileSync } from "node:child_process";
import { copyFileSync, existsSync } from "node:fs";
import { dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";

const pkgDir = resolve(dirname(fileURLToPath(import.meta.url)), "..");
const crateDir = resolve(pkgDir, "native");
const manifestPath = resolve(crateDir, "Cargo.toml");

execFileSync(
  "cargo",
  [
    "build",
    "--release",
    "--locked",
    "--features",
    "napi",
    "--manifest-path",
    manifestPath,
  ],
  { stdio: "inherit" },
);

const releaseDir = resolve(crateDir, "target/release");
const libraryName =
  process.platform === "darwin"
    ? "libmidgard_mempool_native.dylib"
    : process.platform === "win32"
      ? "midgard_mempool_native.dll"
      : "libmidgard_mempool_native.so";
const builtLibrary = resolve(releaseDir, libraryName);
if (!existsSync(builtLibrary)) {
  throw new Error(`Expected compiled native library at ${builtLibrary}`);
}

const addonPath = resolve(releaseDir, "midgard-mempool-native.node");
copyFileSync(builtLibrary, addonPath);
console.log(`Built native mempool addon: ${addonPath}`);
