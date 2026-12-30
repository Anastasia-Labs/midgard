import {
  packageBuildTask,
  packageOutputDirectories,
} from "../../demo/scripts/package-tasks.mjs";
import {
  existsSync,
  lstatSync,
  readFileSync,
  readdirSync,
  realpathSync,
} from "node:fs";
import { relative, resolve, sep } from "node:path";
import { fileURLToPath } from "node:url";

import {
  BUILD_CONFIGS,
  INSTALLED_LOCKS,
  buildClosure,
  buildConfigText,
  filesUnder,
  gitIgnored,
  hashFiles,
  identityOf,
  packageByName,
  sha256,
} from "./files.mjs";

// What a package's dist was built from. Every Node process of a guarded build
// is traced (build-trace.cjs), so a finished build has a list of what it read.
// The stamp binds those files, and beside them only what the trace cannot
// report: files that did not exist yet, and the variables the build code names.
// A build whose reads cannot all be bound is left without a stamp, so the next
// check rebuilds it.

const posix = (path) => path.split(sep).join("/");
const within = (path, directory) =>
  path === directory || path.startsWith(`${directory}${sep}`);
const realOrSelf = (path) => {
  try {
    return realpathSync(path);
  } catch {
    return resolve(path);
  }
};

// The installed package store, bound by the installed lock record: a path in
// the checkout's demo/node_modules, or in the store entry that one of its
// .pnpm links resolves to (a linked store resolves elsewhere).
const STORE_ENTRY =
  /^(.*[\\/]node_modules[\\/]\.pnpm[\\/])([^\\/]+)(?:[\\/]|$)/u;
const installedPath = (root, absolute) => {
  const path = realOrSelf(absolute);
  const modules = resolve(realpathSync(root), "demo/node_modules");
  if (within(path, modules)) return true;
  const entry = STORE_ENTRY.exec(path);
  if (!entry) return false;
  const linked = resolve(modules, ".pnpm", entry[2]);
  return (
    existsSync(linked) &&
    realOrSelf(linked) === resolve(entry[1], entry[2]) &&
    within(path, realOrSelf(linked))
  );
};

// --- inputs -----------------------------------------------------------------

const CONFIG = /^(?:package\.json|tsconfig[^/]*\.json|tsup\.config\.\w+)$/u;
const DECLARATION = /\.d\.[cm]?ts$/u;
const PACKAGE = /^demo\/[^/]+(?=\/)/u;

/**
 * What the dist of a package depends on, as it is now. `reads` (repository
 * paths) and `inlined` (directories of the packages whose sources the bundler
 * put into this one) come from the trace of the build that made the dist; both
 * are empty before a first build.
 *
 * Bound by content: every traced read, the sources and configuration of the
 * package and of each inlined one, the manifest of every dependency built
 * before it (its exports decide what an import resolves to), and the installed
 * packages. Bound by name only, as "present": the other files that could
 * change what is resolved or included when one is added, namely the sources of
 * every package read from and this package's own declaration files, which
 * TypeScript includes wherever tsconfig points.
 */
export const buildInputs = (root, name, { reads = [], inlined = [] } = {}) => {
  const self = packageByName(root, name).directory;
  const base = realpathSync(root);
  const listed = (directory, options) =>
    filesUnder(resolve(base, directory), options).map((path) =>
      posix(relative(base, path)),
    );
  const readPackages = new Set([
    self,
    ...reads.flatMap((path) => PACKAGE.exec(path)?.[0] ?? []),
  ]);
  const bound = new Set([
    ...reads,
    ...INSTALLED_LOCKS,
    // tsup looks for its configuration above the package as well.
    ...BUILD_CONFIGS.flatMap((path) => [`demo/${path}`, path]),
    ...[
      ...readPackages,
      ...buildClosure(root, name).map((pkg) => pkg.directory),
    ].map((directory) => `${directory}/package.json`),
    ...[self, ...inlined].flatMap((directory) => [
      ...listed(`${directory}/src`),
      ...readdirSync(resolve(base, directory))
        .filter((path) => CONFIG.test(path))
        .map((path) => `${directory}/${path}`),
    ]),
  ]);
  return identityOf({
    ...Object.fromEntries(
      [
        ...[...readPackages].flatMap((directory) => listed(`${directory}/src`)),
        ...listed(self, { ignored: gitIgnored(base) }).filter((path) =>
          DECLARATION.test(path),
        ),
      ].map((path) => [path, "present"]),
    ),
    ...hashFiles(
      base,
      [...bound].filter((path) => existsSync(resolve(base, path))),
    ).files,
  });
};

/** The values of the variables the build code names, as digests (a dist is
 * copied around), or null when unset. */
export const buildVariables = (names, env = process.env) =>
  Object.fromEntries(
    [...names]
      .sort()
      .map((name) => [
        name,
        env[name] === undefined ? null : sha256(env[name]),
      ]),
  );

// --- the recipe and its code ------------------------------------------------

const NODE_SCRIPT = /^[^-].*\.(?:mjs|cjs|js)$/u;
const CODE = /\.[cm]?[jt]s$/u;
const VARIABLE =
  /\bprocess\.env(?:\.([A-Za-z_$][\w$]*)|\[\s*["']([^"']+)["']\s*\])/gu;
// The whole environment, or a variable under a computed name.
const UNNAMED_VARIABLE =
  /\bprocess\.env\b(?!\.[A-Za-z_$]|\[\s*["'][^"']+["']\s*\])|=\s*process\s*[;,)\n]|\bimport\s*\{[^}]*\benv\b[^}]*\}\s*from\s*["'](?:node:)?process["']/u;

// What a recipe can do that leaves nothing in the trace.
const recipeRefusals = (root, pkg) => {
  const reasons = [];
  const steps = packageBuildTask(pkg)?.steps ?? [];
  for (const { command } of steps) {
    const [program, first] = command;
    if (program === "node") {
      // Node reads --env-file and its like before the tracer is loaded.
      if (!NODE_SCRIPT.test(first ?? ""))
        reasons.push(
          `build recipe runs node on ${first ?? "nothing"}, not directly on a .mjs, .cjs or .js script`,
        );
    } else if (program !== "tsup")
      reasons.push(
        `build recipe runs ${program}, which the trace cannot check`,
      );
  }
  // Its files are traced as they are copied; one added later would not be.
  if (
    `${buildConfigText(root, pkg)} ${JSON.stringify(steps)}`.includes(
      "publicDir",
    )
  )
    reasons.push(
      "build copies a public directory, whose new files no stamp binds",
    );
  return reasons;
};

// --- the trace --------------------------------------------------------------

// A file path, not a URL pathname: a checkout path with a space must not
// arrive percent-encoded.
export const TRACER = fileURLToPath(
  new URL("./build-trace.cjs", import.meta.url),
);

const TSUP_CLI = /[\\/]tsup[\\/]dist[\\/]cli-[\w-]+\.js$/u;

// A node_modules directory above the checkout (TypeScript walks every
// ancestor for @types) is no input any stamp binds; name what to remove.
const aboveCheckout = (base, real) => {
  const match =
    /^(.*?)[\\/]node_modules[\\/](@types[\\/][^\\/]+|[^\\/]+)/u.exec(real);
  if (!match || !base.startsWith(`${match[1]}${sep}`)) return undefined;
  const modules = `${match[1]}${sep}node_modules`;
  return match[2].startsWith("@types")
    ? `TypeScript loaded ${modules}${sep}${match[2]}, a type package above the checkout that every build includes and no stamp binds; types above checkout: ${modules}${sep}@types`
    : `build read ${real} from a node_modules directory above the checkout, which no stamp binds`;
};
// Advice only: the directory is outside the repository and may serve other
// projects, so the guard names it and never offers to delete it. Callers add
// the rebuild step.
export const unstampedFix = (reasons) => {
  const types = [
    ...new Set(
      reasons.flatMap(
        (reason) => /; types above checkout: (\S+)$/u.exec(reason)?.[1] ?? [],
      ),
    ),
  ];
  return types.length
    ? `TypeScript includes every node_modules/@types above the checkout; if nothing else needs ${types.join(" and ")}, move it aside`
    : undefined;
};

/**
 * What a finished build's trace says about its dist: the repository files it
 * read (`reads`), the packages it inlined, the variables its code names, and
 * the reasons, if any, that a stamp could not bind everything it did.
 *
 * Not bound, because something else vouches for them: the installed store
 * (its lock record), the package's own outputs (checked byte for byte), and
 * files the build wrote before reading them. Every command of the recipe must
 * appear as a traced process, and every tsup process must report what esbuild
 * bundled, so a step the tracer missed cannot pass as one that read nothing.
 */
export const tracedBuild = (root, name, records) => {
  const self = packageByName(root, name);
  const base = realpathSync(root);
  const outputs = packageOutputDirectories(self).map((directory) =>
    resolve(base, directory),
  );
  const reasons = recipeRefusals(root, self);
  const reads = new Set();
  const inlined = new Set();
  const code = new Set();
  const written = new Set();
  const processes = new Map();
  const bundled = new Set();
  const loaded = new Set();
  for (const [kind, value, pid] of records) {
    if (kind === "write") written.add(value);
    else if (kind === "process")
      processes.set(value, [...(processes.get(value) ?? []), pid]);
    else if (kind === "service") {
      if (!installedPath(root, value))
        reasons.push(
          `build ran esbuild binary ${value}, which is not installed`,
        );
    } else if (kind === "untraced")
      reasons.push(`build ran ${value}, which the trace cannot follow`);
    if (!["read", "bundle", "load"].includes(kind)) continue;
    if (kind === "load") loaded.add(pid);
    if (kind === "bundle") bundled.add(pid);
    if (written.has(value) || written.has(realOrSelf(value))) continue;
    if (!existsSync(value)) {
      reasons.push(`build read ${value}, which no longer exists`);
      continue;
    }
    const real = realOrSelf(value);
    if (
      installedPath(root, real) ||
      outputs.some((directory) => within(real, directory))
    )
      continue;
    if (!within(real, base)) {
      reasons.push(
        aboveCheckout(base, real) ??
          `build read ${real}, which is outside the checkout and its installed packages`,
      );
      continue;
    }
    const path = posix(relative(base, real));
    reads.add(path);
    if (kind === "load" && CODE.test(path)) code.add(real);
    const owner = PACKAGE.exec(path)?.[0];
    if (kind === "bundle" && owner && owner !== self.directory)
      inlined.add(owner);
  }
  const { steps } = packageBuildTask(self);
  const tsup = [...processes]
    .filter(([path]) => TSUP_CLI.test(path))
    .flatMap(([, pids]) => pids);
  const expected = steps.filter(({ command }) => command[0] === "tsup").length;
  if (tsup.length < expected)
    reasons.push(
      `build recipe runs tsup ${expected} time(s), but the trace saw ${tsup.length}`,
    );
  for (const pid of tsup)
    if (!bundled.has(pid))
      reasons.push(
        `tsup process ${pid} reported no esbuild metafile, so what it bundled is not traced`,
      );
  // Every traced process loads at least its entry through the module hooks;
  // one that loaded nothing was not seen by them.
  for (const pid of [...processes.values()].flat())
    if (!loaded.has(pid))
      reasons.push(
        `process ${pid} reported no module loads, so the module hooks did not trace it`,
      );
  for (const { command } of steps) {
    if (command[0] !== "node" || !NODE_SCRIPT.test(command[1] ?? "")) continue;
    const path = realOrSelf(resolve(root, self.directory, command[1]));
    if (!processes.has(path))
      reasons.push(
        `build recipe runs ${posix(relative(base, path))}, but the trace saw no such process`,
      );
  }
  const variables = new Set(
    steps.flatMap((step) => Object.keys(step.appendEnvironment ?? {})),
  );
  for (const file of code) {
    const text = readFileSync(file, "utf8");
    for (const [, dotted, quoted] of text.matchAll(VARIABLE))
      variables.add(dotted ?? quoted);
    if (UNNAMED_VARIABLE.test(text))
      reasons.push(
        `build code ${posix(relative(base, file))} reads the environment without naming the variable`,
      );
  }
  return {
    reads: [...reads].sort(),
    inlined: [...inlined].sort(),
    variables,
    reasons: [...new Set(reasons)],
  };
};

/**
 * The bound files that changed while the build ran, which may have read them
 * before the change. A change of content always moves a file's ctime.
 */
export const changedSince = (root, inputs, startedAt) =>
  Object.keys(inputs.files).filter(
    (path) => lstatSync(resolve(root, path)).ctimeMs >= startedAt,
  );
