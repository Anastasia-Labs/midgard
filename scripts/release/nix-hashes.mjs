#!/usr/bin/env node
// The Nix packages (demo/flake.nix) fetch two sets of dependencies as
// fixed-output derivations, each pinned by a hash: the workspace's pnpm store
// and the Go modules of the node transport. A stale hash fails Nix CI only: a
// local `nix build` reuses what it already built under the old hash and never
// recomputes it.
//
// So each hash is kept with a record of what it was taken from, in
// demo/nix/fixed-output-hashes.json, and this check compares the record with
// the tree. It needs no Nix and takes milliseconds.
//
//   node scripts/release/nix-hashes.mjs                  check the records
//   node scripts/release/nix-hashes.mjs --write          take each stale hash with Nix
//   node scripts/release/nix-hashes.mjs --write NAME     take that hash with Nix
//   node scripts/release/nix-hashes.mjs --write NAME --hash sha256-...
//                                         record a hash Nix CI printed
import { spawnSync } from "node:child_process";
import { createHash } from "node:crypto";
import { readdirSync, readFileSync, writeFileSync } from "node:fs";
import { relative, resolve, sep } from "node:path";
import { fileURLToPath } from "node:url";

export const PIN_FILE = "demo/nix/fixed-output-hashes.json";
const COMMAND = "node scripts/release/nix-hashes.mjs";

// What decides which fetcher runs and how its output is normalised.
const FLAKE = ["demo/flake.nix", "demo/flake.lock"];

const GO_MODULE = "demo/l1-node-transport/native";

// Per pin: the flake attribute that is the fetch, and everything its output
// is a function of. `fields` are single values of a JSON file, so that an
// unrelated edit to the same file does not make the hash look stale.
export const PINS = {
  "pnpm-deps": {
    attribute: ".#mg-node.pnpmDeps",
    files: [
      ...FLAKE,
      "demo/pnpm-lock.yaml",
      "demo/pnpm-workspace.yaml",
      "demo/nix/workspace.nix",
      "demo/nix/pnpm-store-side-effect-times.mjs",
    ],
    trees: [{ directory: "demo/patches", only: /\.patch$/u }],
    fields: {
      // The store's index is a SQLite file, stamped with the version of the
      // SQLite that the Node running pnpm carries.
      node: ["demo/toolchain.json", "node"],
      pnpm: ["demo/package.json", "packageManager"],
    },
  },
  "go-modules": {
    attribute: ".#midgard-l1-node-transport.goModules",
    files: [...FLAKE, `${GO_MODULE}/go.mod`, `${GO_MODULE}/go.sum`],
    trees: [],
    fields: { go: ["demo/toolchain.json", "go"] },
    // `go mod vendor` keeps only the packages the sources import, so a new
    // import moves the hash with go.sum unchanged. Any other edit does not.
    computed: {
      "go imports": (root) =>
        sha256(
          [
            ...new Set(
              tree(root, { directory: GO_MODULE, only: /\.go$/u }).flatMap(
                (path) => goImports(readFileSync(resolve(root, path), "utf8")),
              ),
            ),
          ]
            .sort()
            .join("\n"),
        ),
    },
  },
};

/** Repository globs whose change can make a record stale. */
export const INPUT_GLOBS = [
  ...new Set([
    ...Object.values(PINS).flatMap(({ files, trees, fields }) => [
      ...files,
      ...trees.map(({ directory }) => `${directory}/**`),
      ...Object.values(fields).map(([path]) => path),
    ]),
    `${GO_MODULE}/**/*.go`,
  ]),
];

const isSri = (hash) =>
  typeof hash === "string" && /^sha256-[A-Za-z0-9+/]{43}=$/u.test(hash);

const field = (root, [path, name]) => {
  const value = JSON.parse(readFileSync(resolve(root, path), "utf8"))[name];
  if (typeof value !== "string")
    throw new Error(`${path} has no "${name}" string`);
  return value;
};

function sha256(bytes) {
  return createHash("sha256").update(bytes).digest("hex");
}

function tree(root, { directory, only }) {
  return readdirSync(resolve(root, directory), {
    recursive: true,
    withFileTypes: true,
  })
    .filter((entry) => entry.isFile() && only.test(entry.name))
    .map((entry) =>
      relative(resolve(root), resolve(entry.parentPath, entry.name))
        .split(sep)
        .join("/"),
    );
}

// The import paths of one Go source: `import "a"`, `import b "a"` and the
// parenthesised block.
function goImports(source) {
  const quoted = (text) =>
    [...text.matchAll(/"([^"]+)"/gu)].map(([, path]) => path);
  return [
    ...[...source.matchAll(/^import\s*\(([^)]*)\)/gmu)].flatMap(([, block]) =>
      quoted(block),
    ),
    ...[...source.matchAll(/^import\s+[^("\n]*("[^"]+")/gmu)].flatMap(
      ([, path]) => quoted(path),
    ),
  ];
}

/** What the tree would record for a pin now: one entry per input, by name. */
export const currentInputs = (root, name) => {
  const { files, trees, fields, computed = {} } = PINS[name];
  const paths = [...files, ...trees.flatMap((entry) => tree(root, entry))];
  return Object.fromEntries([
    ...Object.entries(fields).map(([key, at]) => [key, field(root, at)]),
    ...Object.entries(computed).map(([key, digest]) => [key, digest(root)]),
    ...paths
      .sort()
      .map((path) => [path, sha256(readFileSync(resolve(root, path)))]),
  ]);
};

export const readPins = (root) => {
  const pins = JSON.parse(readFileSync(resolve(root, PIN_FILE), "utf8"));
  for (const name of Object.keys(PINS)) {
    const pin = pins[name];
    if (!isSri(pin?.hash) || typeof pin.inputs !== "object" || !pin.inputs)
      throw new Error(
        `${PIN_FILE} must hold a sha256 "hash" and its "inputs" for ${name}`,
      );
  }
  return pins;
};

/** Per pin, the inputs that differ between its record and the tree. */
export const staleInputs = (root) => {
  const pins = readPins(root);
  return Object.fromEntries(
    Object.keys(PINS).flatMap((name) => {
      const recorded = pins[name].inputs;
      const current = currentInputs(root, name);
      const stale = [
        ...new Set([...Object.keys(recorded), ...Object.keys(current)]),
      ]
        .filter((input) => recorded[input] !== current[input])
        .sort();
      return stale.length ? [[name, stale]] : [];
    }),
  );
};

export const staleMessage = (stale) =>
  [
    ...Object.entries(stale).map(
      ([name, inputs]) =>
        `${PIN_FILE}: the ${name} hash was taken before a change to ${inputs.join(", ")}.`,
    ),
    "The Nix packages may not build until each such hash is taken again.",
    `  With Nix:    ${COMMAND} --write`,
    "  Without Nix: push the change. If Nix CI fails on a hash mismatch, read the hash",
    `               it prints after \`got:\`; if it passes, keep the hash in ${PIN_FILE}. Then`,
    `               ${COMMAND} --write ${Object.keys(stale)[0]} --hash sha256-...`,
  ].join("\n");

const MISMATCH = /specified:\s+(sha256-\S+)\s+got:\s+(sha256-\S+)/u;

/**
 * The hash a pin's fetcher produces for the tree as it is, asked of Nix.
 *
 * An output already built under the pinned hash would satisfy a plain build
 * without a fetch, which is the trap: that one is rebuilt and compared.
 */
export const fetchedHash = ({ root, name, pinned, run = spawnSync }) => {
  const { attribute } = PINS[name];
  const nix = (args) => {
    const result = run("nix", args, {
      cwd: resolve(root, "demo"),
      encoding: "utf8",
      maxBuffer: 256 * 1024 * 1024,
    });
    if (result.error)
      throw new Error(`could not run nix: ${result.error.message}`);
    return result;
  };
  const path = nix(["eval", "--raw", `${attribute}.outPath`]);
  if (path.status !== 0)
    throw new Error(
      `nix could not evaluate ${attribute}:\n${path.stderr.trim()}`,
    );
  const built = nix(["path-info", path.stdout.trim()]).status === 0;
  const build = nix([
    "build",
    "--no-link",
    attribute,
    ...(built ? ["--rebuild"] : []),
  ]);
  if (build.status === 0) return pinned;
  const mismatch = MISMATCH.exec(build.stderr);
  if (mismatch === null)
    throw new Error(
      `nix could not fetch ${name}:\n${build.stderr.trim().split("\n").slice(-20).join("\n")}`,
    );
  return mismatch[2];
};

const USAGE = `usage: ${COMMAND} [--write [NAME...] [--hash sha256-...]]
  NAME is one of: ${Object.keys(PINS).join(", ")}; --hash takes exactly one NAME`;

export const main = (
  argv,
  {
    root = resolve(fileURLToPath(import.meta.url), "../../.."),
    out = (line) => process.stdout.write(`${line}\n`),
    err = (line) => process.stderr.write(`${line}\n`),
    run = spawnSync,
  } = {},
) => {
  const write = argv.includes("--write");
  const at = argv.indexOf("--hash");
  const given = at === -1 ? undefined : argv[at + 1];
  const names = argv.filter(
    (arg, index) => !arg.startsWith("--") && (at === -1 || index !== at + 1),
  );
  if (
    argv.some(
      (arg) => arg.startsWith("--") && !["--write", "--hash"].includes(arg),
    ) ||
    names.some((name) => !(name in PINS)) ||
    (!write && (names.length > 0 || at !== -1)) ||
    (at !== -1 && (names.length !== 1 || !isSri(given)))
  ) {
    err(USAGE);
    return 2;
  }
  const stale = staleInputs(root);
  if (!write) {
    if (Object.keys(stale).length) {
      err(staleMessage(stale));
      return 1;
    }
    out(
      `nix-hashes: ${Object.keys(PINS).join(" and ")} were taken from the current tree`,
    );
    return 0;
  }
  const pins = readPins(root);
  const chosen = names.length ? names : Object.keys(stale);
  if (chosen.length === 0) out("nix-hashes: no hash is stale; nothing taken");
  for (const name of chosen) {
    const pinned = pins[name].hash;
    const hash = given ?? fetchedHash({ root, name, pinned, run });
    pins[name] = { hash, inputs: currentInputs(root, name) };
    writeFileSync(
      resolve(root, PIN_FILE),
      `${JSON.stringify(pins, null, 2)}\n`,
    );
    out(
      hash === pinned
        ? `nix-hashes: ${name} is unchanged (${hash}); recorded the current inputs`
        : `nix-hashes: ${name} ${pinned} -> ${hash}`,
    );
  }
  return 0;
};

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  try {
    process.exitCode = main(process.argv.slice(2));
  } catch (error) {
    process.stderr.write(`nix-hashes: ${error.message}\n`);
    process.exitCode = 1;
  }
}
