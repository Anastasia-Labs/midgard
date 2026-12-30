import {
  packageBuildTask,
  taskProcess,
} from "../../demo/scripts/package-tasks.mjs";
import {
  existsSync,
  mkdirSync,
  readFileSync,
  readdirSync,
  realpathSync,
  rmSync,
  statSync,
} from "node:fs";
import { resolve } from "node:path";
import { randomUUID } from "node:crypto";

import {
  TRACER,
  buildInputs,
  buildVariables,
  changedSince,
  tracedBuild,
  unstampedFix,
} from "./build-inputs.mjs";
import {
  atomicJson,
  buildOutputIdentity,
  changedInputs,
  json,
  nameChangedInputs,
  packageByName,
  buildClosure,
  scoped,
  withIdentityScope,
  workspacePackages,
} from "./files.mjs";
import { runProcess } from "./process.mjs";
import { requireInstalled } from "./pnpm.mjs";
import { writeReceipt } from "./receipts.mjs";
import { resourceDirectory, withResource } from "./resources.mjs";

// A run folder holds one command's logs and receipt, kept a week so a
// failure can still be read back; nothing reads an older one. The first run
// folder a process makes clears the older ones, or they pile up forever.
const RUN_RETENTION_MS = 7 * 24 * 3_600_000;
let oldRunsCleared = false;

const clearOldRuns = (runs) => {
  const cutoff = Date.now() - RUN_RETENTION_MS;
  for (const name of readdirSync(runs)) {
    const path = resolve(runs, name);
    try {
      if (statSync(path).mtimeMs < cutoff)
        rmSync(path, { recursive: true, force: true });
    } catch (error) {
      // Another process cleared it first.
      if (error.code !== "ENOENT") throw error;
    }
  }
};

export const runDirectory = () => {
  const runs = resolve(resourceDirectory(), "runs");
  const directory = resolve(runs, randomUUID());
  mkdirSync(directory, { recursive: true, mode: 0o700 });
  if (!oldRunsCleared) {
    oldRunsCleared = true;
    clearOldRuns(runs);
  }
  return directory;
};

const STAMP = "midgard-contrib-build/v2";
const stampPath = (root, pkg) =>
  resolve(root, pkg.directory, "dist/.contrib-build-v1.json");

// The stamp of the build that made a package's dist (buildInputs says what
// its inputs are), or, for a build whose inputs could not all be bound, the
// reasons in its place: that dist is usable, but the next check rebuilds it.
export const writeStamp = (root, pkg, fields) =>
  atomicJson(stampPath(root, pkg), {
    schema: STAMP,
    root: realpathSync(root),
    package: pkg.name,
    ...fields,
  });

const ownVerdict = (root, pkg, env) => {
  const path = stampPath(root, pkg);
  if (!existsSync(path))
    return {
      status: "missing",
      reason: `missing digest stamp for ${pkg.name}; run contrib build --package ${pkg.name}`,
    };
  try {
    const stamp = json(path);
    if (
      stamp.schema !== STAMP ||
      stamp.package !== pkg.name ||
      stamp.root !== realpathSync(root)
    )
      throw new Error(
        "dist was built for another package or checkout, or by another version of this guard",
      );
    if (Array.isArray(stamp.unstamped))
      return {
        status: "missing",
        reason: `${pkg.name}: dist left unstamped: ${stamp.unstamped.join("; ")}`,
        ...(stamp.fix ? { fix: stamp.fix } : {}),
      };
    const inputs = buildInputs(root, pkg.name, stamp.traced);
    if (stamp.inputs.sha256 !== inputs.sha256)
      throw new Error(
        `build inputs changed (${nameChangedInputs(changedInputs(stamp.inputs, inputs)) || "Node version or platform"})`,
      );
    if (
      JSON.stringify(stamp.variables) !==
      JSON.stringify(buildVariables(Object.keys(stamp.variables), env))
    )
      throw new Error("build environment changed");
    if (
      stamp.outputs.sha256 !== buildOutputIdentity(root, pkg).sha256 ||
      Object.keys(stamp.outputs.files).length === 0
    )
      throw new Error("compiled artifact contents changed or are empty");
    return { status: "fresh", stamp };
  } catch (error) {
    return {
      status: "stale",
      reason: `${pkg.name}: ${error.message}; run contrib build --package ${pkg.name}`,
    };
  }
};

/**
 * Whether a package's dist is the one its present inputs would build, with
 * every dist it imports at run time in the same state. A dependency's rebuilt
 * dist does not by itself make a dependent stale: only one the build read is
 * among its inputs.
 */
export const checkBuild = (root, name, { env = process.env } = {}) =>
  withIdentityScope(() => {
    const verdict = (pkg) =>
      scoped(`verdict\0${root}\0${pkg.name}`, () => ownVerdict(root, pkg, env));
    const pkg = packageByName(root, name);
    const own = verdict(pkg);
    if (own.status !== "fresh") return own;
    for (const dependency of buildClosure(root, pkg.name).filter(
      packageBuildTask,
    )) {
      const { status } = verdict(dependency);
      if (status !== "fresh")
        return {
          status: "stale",
          reason: `${pkg.name}: dependency ${dependency.name} is ${status}; run contrib build --package ${pkg.name}`,
        };
    }
    return own;
  });

// A fresh dist is a verified no-op: same checkout, inputs, named variables
// and emitted bytes as its stamp. The receipt says so and points at the
// receipt of the build that made it.
const freshReceipt = (root, pkg, stamp) => {
  const receipt = {
    schema: "midgard-contrib-receipt/v1",
    kind: "build",
    package: pkg.name,
    root: realpathSync(root),
    status: "fresh",
    fresh: "skipped",
    reason:
      "dist matches its digest stamp; --force or MIDGARD_CONTRIB_FORCE_BUILD=1 rebuilds it",
    inputs: stamp.inputs,
    builtBy: stamp.receipt,
    steps: [],
    artifacts: [{ name: pkg.name, outputs: stamp.outputs }],
    createdAt: new Date().toISOString(),
    path: resolve(runDirectory(), "receipt.json"),
  };
  atomicJson(receipt.path, receipt);
  return { ...receipt, exitCode: 0 };
};

// The trace is complete once the recipe exits.
const readTrace = (path) =>
  existsSync(path)
    ? readFileSync(path, "utf8")
        .split("\n")
        .filter(Boolean)
        .map((line) => JSON.parse(line))
    : [];

export const buildPackage = async (root, name, options) =>
  (await buildTargets(root, { name }, options)).at(-1);

export const buildWorkspace = async (root, options) => {
  const packages = await buildTargets(root, { all: true }, options);
  return { packages, exitCode: packages.at(-1)?.exitCode ?? 0 };
};

const runBuildRecipe = async ({ root, pkg, task, buildEnv, signal }) => {
  const directory = runDirectory();
  const before = buildInputs(root, pkg.name);
  rmSync(stampPath(root, pkg), { force: true });
  // Every Node process of the recipe records what it reads.
  const trace = resolve(directory, "reads.jsonl");
  const startedAt = Date.now();
  const steps = [];
  for (const [index, declared] of task.steps.entries()) {
    const invocation = taskProcess(
      declared,
      resolve(root, pkg.directory),
      buildEnv,
    );
    const step = await runProcess({
      ...invocation,
      env: {
        ...invocation.env,
        MIDGARD_CONTRIB_BUILD_TRACE: trace,
        NODE_OPTIONS:
          `${invocation.env.NODE_OPTIONS ?? ""} --require ${JSON.stringify(TRACER)}`.trim(),
      },
      signal,
      logPath: resolve(directory, `build-${index}.log`),
      echo: process.env.MIDGARD_CONTRIB_VERBOSE === "1",
    });
    steps.push(step);
    if (step.exitCode !== 0) break;
  }
  const receipt = writeReceipt({
    root,
    pkg,
    directory,
    kind: "build",
    before,
    after: buildInputs(root, pkg.name),
    steps,
  });
  const outputs = buildOutputIdentity(root, pkg);
  receipt.artifacts = [{ name: pkg.name, outputs }];
  if (receipt.exitCode === 0 && !Object.keys(outputs.files).length) {
    receipt.status = "failed";
    receipt.exitCode = 1;
    receipt.reason = "build produced no outputs";
  }
  if (receipt.exitCode === 0) {
    const { reads, inlined, variables, reasons } = tracedBuild(
      root,
      pkg.name,
      readTrace(trace),
    );
    const traced = { reads, inlined };
    const inputs = buildInputs(root, pkg.name, traced);
    receipt.inputs = inputs;
    receipt.finalInputSha256 = inputs.sha256;
    receipt.traced = traced;
    reasons.push(
      ...changedSince(root, inputs, startedAt).map(
        (path) => `${path} changed while the build ran`,
      ),
    );
    if (reasons.length) {
      receipt.unstamped = reasons;
      receipt.reason = `dist left unstamped: ${reasons.slice(0, 5).join("; ")}`;
      receipt.fix = unstampedFix(reasons);
      writeStamp(root, pkg, {
        unstamped: reasons,
        fix: receipt.fix,
        receipt: receipt.path,
      });
    } else
      writeStamp(root, pkg, {
        traced,
        inputs,
        variables: buildVariables(variables, buildEnv),
        outputs,
        receipt: receipt.path,
      });
  }
  atomicJson(receipt.path, receipt);
  return receipt;
};

const buildTargets = (
  root,
  { name, all = false },
  { signal, env = process.env, force = false, exclude = [] } = {},
) => {
  const excluded = new Set(
    exclude.map((entry) => packageByName(root, entry).name),
  );
  const targets = all
    ? workspacePackages(root).filter(
        (pkg) => pkg.scripts?.build && !excluded.has(pkg.name),
      )
    : [packageByName(root, name)];
  const targetName = all ? undefined : targets[0].name;
  const isTarget = (pkg) =>
    all ? !excluded.has(pkg.name) : pkg.name === targetName;
  for (const pkg of targets) {
    if (!packageBuildTask(pkg))
      throw new Error(`${pkg.name} has no guarded build recipe`);
    // A package with nothing to import builds without an install.
    if (Object.keys({ ...pkg.dependencies, ...pkg.devDependencies }).length)
      requireInstalled(root);
  }
  const forced = force || env.MIDGARD_CONTRIB_FORCE_BUILD === "1";
  return withResource(
    `workspace:${realpathSync(root)}`,
    async (buildEnv) => {
      const ordered = buildClosure(
        root,
        ...targets.map((pkg) => pkg.name),
      ).filter(packageBuildTask);
      const receipts = [];
      let index = 0;
      while (index < ordered.length) {
        // Share digests and verdicts across fresh checks, then drop the scope
        // before running a recipe so consumers re-read any rebuilt outputs.
        let toBuild = null;
        withIdentityScope(() => {
          while (index < ordered.length) {
            const pkg = ordered[index];
            const mustBuild = forced && isTarget(pkg);
            if (mustBuild) {
              toBuild = pkg;
              break;
            }
            const verdict = checkBuild(root, pkg.name, { env });
            if (verdict.status !== "fresh") {
              toBuild = pkg;
              break;
            }
            if (isTarget(pkg))
              receipts.push(freshReceipt(root, pkg, verdict.stamp));
            index += 1;
          }
        });
        if (!toBuild) break;
        const receipt = await runBuildRecipe({
          root,
          pkg: toBuild,
          task: packageBuildTask(toBuild),
          buildEnv,
          signal,
        });
        receipts.push(receipt);
        if (receipt.exitCode !== 0) return receipts;
        index += 1;
      }
      return receipts;
    },
    { signal, env },
  );
};
