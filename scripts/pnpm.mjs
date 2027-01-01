#!/usr/bin/env node
import { spawn } from "node:child_process";
import { resolve } from "node:path";
import { pinnedPnpm, pinnedPnpmEnvironment } from "./contrib/pnpm.mjs";

if (process.env.MIDGARD_PNPM_NO_SHIM === "1") {
  console.error("Refusing recursive scripts/bin/pnpm invocation");
  process.exit(1);
}

// Select the project before Corepack resolves packageManager. The child's PATH
// leads with scripts/bin, so a bare pnpm inside a package script comes back
// here instead of reaching a pnpm of another version.
const args = process.argv.slice(2);
let cwd = process.cwd();
let selected = false;
while (args.length && args[0].startsWith("-")) {
  const option = args[0];
  if (["--dir", "-C"].includes(option) || /^(?:--dir|-C)=/u.test(option)) {
    if (selected) throw new Error("pnpm directory selected more than once");
    const value = option.includes("=")
      ? args.shift().split("=").slice(1).join("=")
      : (args.shift(), args.shift());
    if (!value || value.startsWith("-"))
      throw new Error("pnpm directory needs a path");
    cwd = resolve(cwd, value);
    selected = true;
  } else break;
}
const step = pinnedPnpm(cwd, args);
const child = spawn(step.argv[0], step.argv.slice(1), {
  cwd: step.cwd,
  env: pinnedPnpmEnvironment(process.env),
  stdio: "inherit",
});
child.on("error", (error) => {
  console.error(error.message);
  process.exitCode = 1;
});
child.on("exit", (code, signal) => {
  process.exitCode = code ?? (signal ? 1 : 0);
});
