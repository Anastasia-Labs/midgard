import {
  packageBuildTask,
  packageTestTask,
  taskEnvironment,
} from "../../demo/scripts/package-tasks.mjs";
import { execFile } from "node:child_process";
import { existsSync, readdirSync, realpathSync, readFileSync } from "node:fs";
import { relative, resolve, sep } from "node:path";
import { randomUUID } from "node:crypto";
import { createRequire } from "node:module";
import { promisify } from "node:util";

import { probePostgres } from "../preflight/probes.mjs";
import { blueprintReadiness, ensureBlueprint } from "./blueprint.mjs";
import {
  dropRemovedWorktreeDatabases,
  dropTestDatabases,
  invocationDatabasePrefix,
} from "./databases.mjs";
import { buildPackage, checkBuild, runDirectory } from "./build.mjs";
import {
  atomicJson,
  inputIdentity,
  inside,
  packageByName,
  buildClosure,
  sha256,
  buildOutputIdentity,
  hashFiles,
  withIdentityScope,
} from "./files.mjs";
import { logTail, runProcess } from "./process.mjs";
import { writeReceipt } from "./receipts.mjs";
import { withResource } from "./resources.mjs";
import { buildNative, checkNative } from "./native.mjs";
import { pinnedPnpm } from "./pnpm.mjs";
import {
  failures,
  declaredTestCommand,
  skippedLines,
  vitestFlags,
  withCallerFlags,
} from "./vitest-command.mjs";

const VITEST_CONFIG = /^vitest\.[\w-]+\.config\.[cm]?[jt]s$/u;
// Its run writes evidence the receipt binds.
const PUBLICATION_DRIVER = "tests/published-workflow-deployment.test.ts";

// What a package's test task declares it needs, without checking any of it.
const declaredPreparation = (root, name, { sourceOnly = false } = {}) => {
  const pkg = packageByName(root, name);
  const task = packageTestTask(pkg);
  const declared = task?.prerequisites ?? [];
  for (const entry of declared.filter((entry) => entry.kind === "build"))
    if (!packageBuildTask(packageByName(root, entry.package)))
      throw new Error(
        `${pkg.name}: test build prerequisite ${entry.package} has no build task`,
      );
  const ordered = sourceOnly
    ? []
    : [
        ...new Set(
          declared
            .filter((entry) => entry.kind === "build")
            .flatMap((entry) =>
              buildClosure(root, entry.package)
                .filter(packageBuildTask)
                .map((pkg) => pkg.name),
            ),
        ),
      ];
  return {
    schema: "midgard-contrib-plan/v1",
    package: pkg.name,
    directory: pkg.directory,
    sourceOnly,
    postgres: declared.some((entry) => entry.kind === "postgres"),
    blueprint: declared.some((entry) => entry.kind === "blueprint"),
    native: declared
      .filter((entry) => entry.kind === "native")
      .map((entry) => entry.package),
    ordered,
  };
};

// The plan with every prerequisite's verdict. Nothing builds or edits while
// it is computed, so one identity scope serves all of them.
export const preparationPlan = (root, name, options = {}) =>
  withIdentityScope(() => {
    const { ordered, ...plan } = declaredPreparation(root, name, options);
    return {
      ...plan,
      prerequisites: ordered.map((name) => ({
        name,
        ...checkBuild(root, name),
      })),
    };
  });

const failedBuild = (what, receipt) =>
  new Error(
    [
      `${what} failed: ${receipt.package}${receipt.reason ? `: ${receipt.reason}` : ""}`,
      logTail(receipt.steps.at(-1)?.logPath ?? ""),
      `  receipt: ${receipt.path}`,
    ]
      .filter(Boolean)
      .join("\n"),
  );

/**
 * Build what the named packages' suites need before they start: a ready
 * blueprint where they read it (copied from a checkout with identical inputs
 * and profile, else built; never a stale or other-profile one) and every
 * stale prerequisite dist, in dependency order.
 */
export const prepareArtifacts = async (
  root,
  names,
  { signal, env = process.env, sourceOnly = false } = {},
) => {
  const plans = names.map((name) =>
    declaredPreparation(root, name, { sourceOnly }),
  );
  const blueprintAction = plans.some((plan) => plan.blueprint)
    ? await ensureBlueprint(root, { signal, env })
    : undefined;
  const prerequisites = [...new Set(plans.flatMap((plan) => plan.ordered))];
  const built = [];
  // The verdicts up to the next stale prerequisite share one identity scope;
  // a build ends it, so what follows a build is checked afresh.
  for (let next = 0; next < prerequisites.length; next += 1) {
    const stale = withIdentityScope(() =>
      prerequisites.findIndex(
        (prerequisite, index) =>
          index >= next && checkBuild(root, prerequisite).status !== "fresh",
      ),
    );
    if (stale === -1) break;
    const result = await buildPackage(root, prerequisites[stale], {
      signal,
      env,
    });
    if (result.exitCode !== 0) throw failedBuild("prerequisite build", result);
    built.push(prerequisites[stale]);
    next = stale;
  }
  return { blueprintAction, built };
};

/** Native artifacts share their owner across ordinary and guarded tests. */
export const prepareNativeArtifacts = async (
  root,
  packageName,
  { signal, env = process.env } = {},
) => {
  const artifacts = [];
  if (env.MIDGARD_SKIP_NATIVE_BUILD !== "1")
    for (const name of declaredPreparation(root, packageName).native) {
      if (checkNative(root, name).status !== "fresh") {
        const built = await buildNative(root, name, { signal, env });
        if (built.exitCode)
          throw failedBuild("native prerequisite build", built);
      }
      artifacts.push({ name, outputs: checkNative(root, name).stamp.outputs });
    }
  return artifacts;
};

// A blueprint override passes only as a byte-identical copy of this
// checkout's own ready blueprint: a devnet campaign freezes one for the
// journeys, which require the variable. Anything else tests other contracts.
const requireOwnBlueprint = (root, env) => {
  const override = resolve(env.MIDGARD_REAL_BLUEPRINT_PATH);
  const readiness = blueprintReadiness(root);
  if (
    !readiness.ready ||
    !existsSync(override) ||
    sha256(readFileSync(override)) !== blueprintHash(root)
  )
    throw new Error(
      `guarded runs refuse MIDGARD_REAL_BLUEPRINT_PATH=${override} unless it is a byte-identical copy of this checkout's ready blueprint: they test this checkout's own contracts${readiness.ready ? "" : ` (${readiness.reason})`}; unset it`,
    );
};

/**
 * The shared test Postgres on 5433 stops with the machine. Its start script
 * reuses a live server and otherwise starts the durable one, so a run starts
 * it instead of failing.
 */
export const ensureTestPostgres = async (root, { env = process.env } = {}) => {
  if (
    env.POSTGRES_HOST &&
    !["127.0.0.1", "localhost"].includes(env.POSTGRES_HOST)
  )
    throw new Error("guarded tests require the local test Postgres on 5433");
  if ((await probePostgres({ env })).status === "available") return;
  try {
    await promisify(execFile)(
      "bash",
      [resolve(root, "scripts/start-test-postgres.sh"), "start"],
      {
        env: { ...env, PGHOST: "127.0.0.1", PGPORT: "5433" },
        timeout: 120_000,
      },
    );
  } catch (error) {
    throw new Error(
      `the test Postgres is down and scripts/start-test-postgres.sh start failed: ${(error.stderr || error.message).trim()}`,
    );
  }
  const postgres = await probePostgres({ env });
  if (postgres.status !== "available")
    throw new Error(`${postgres.detail}; ${postgres.fix}`);
};

export const prepare = async (
  root,
  name,
  { signal, env = process.env, sourceOnly = false } = {},
) => {
  const plan = declaredPreparation(root, name, { sourceOnly });
  if (plan.postgres && env.MIDGARD_SKIP_DB_TESTS !== "1")
    await ensureTestPostgres(root, { env });
  const { blueprintAction } = await prepareArtifacts(root, [name], {
    signal,
    env,
    sourceOnly,
  });
  if (env.MIDGARD_REAL_BLUEPRINT_PATH) requireOwnBlueprint(root, env);
  return { ...preparationPlan(root, name, { sourceOnly }), blueprintAction };
};

/** The package's declared test command, shared with ordinary package tests. */
export const testCommand = (pkg) => {
  const task = packageTestTask(pkg);
  if (!task)
    throw new Error(
      `${pkg.name} has no Vitest suites; declare midgardTasks.test`,
    );
  return declaredTestCommand(task);
};

const blueprintHash = (root) => {
  const path = resolve(root, "onchain/plutarch/plutus.json");
  return existsSync(path) ? sha256(readFileSync(path)) : undefined;
};

// A test file named from the package, from the repository root or absolutely,
// as the package's Vitest knows it.
const packageFile = (root, cwd, file) => {
  const path = [resolve(cwd, file), resolve(root, file)].find(
    (path) => path.startsWith(`${cwd}${sep}`) && existsSync(path),
  );
  return path ? relative(cwd, path) : file;
};

/**
 * Run a package's Vitest suites as its `test` script does (environment,
 * Vitest flags, and for a whole-package run its plain-Node preludes), plus
 * the caller's allowed flags. `files` narrows the run to those test files,
 * `changed` (a git ref) to the files Vitest relates to what changed since
 * that ref; without either it is the whole package, as CI runs it.
 *
 * The workspace lease is held only while prerequisites (blueprint, dist,
 * native) are written; the suites themselves run beside other runs, each
 * with its own database prefix. Anything those writes would change under a
 * running suite is caught afterwards and fails the receipt.
 */
export const runTests = async (
  root,
  name,
  {
    files = [],
    changed,
    testName,
    seed = 1,
    signal,
    env = process.env,
    sourceOnly = false,
    proofKind,
    flags = {},
    timeoutMs,
    refuseUncollected = false,
    tier,
  } = {},
) => {
  const pkg = packageByName(root, name);
  const command = withCallerFlags(testCommand(pkg), flags);
  const cwd = resolve(root, pkg.directory);
  if (changed !== undefined && files.length)
    throw new Error("--changed and --file are exclusive");
  // One tier of a package with a duration table (`withDurationTier` in
  // @al-ft/midgard-test-support/vitest): the fast tier while iterating, the
  // slow one before a push. Named files need no tier.
  if (tier !== undefined && tier !== "fast" && tier !== "slow")
    throw new Error(`--tier must be fast or slow, got ${tier}`);
  if (tier !== undefined && (files.length || changed !== undefined))
    throw new Error("--tier is exclusive with --file and --changed");
  if (tier !== undefined && flags.config !== undefined)
    throw new Error("--tier is for the package's default config, not --config");
  if (
    tier !== undefined &&
    !existsSync(
      resolve(root, pkg.directory, "tests/support/ci-file-durations.json"),
    )
  )
    throw new Error(`${pkg.name} has no duration table, so no tiers`);
  // Another config is for a selection the default run leaves out on purpose
  // (the watcher journeys, some of which need a live devnet): name its files.
  if (flags.config !== undefined) {
    if (
      !VITEST_CONFIG.test(flags.config) ||
      !existsSync(resolve(cwd, flags.config))
    )
      throw new Error(
        `--config takes a Vitest config file in ${pkg.directory}, such as vitest.watcher-journeys.config.ts: ${flags.config}`,
      );
    if (!files.length)
      throw new Error("--config runs only the files --file names");
  }
  files = files.map((file) => packageFile(root, cwd, file));
  for (const file of files) {
    const absolute = inside(cwd, file);
    if (!existsSync(absolute) || !/\.test\.[cm]?[jt]sx?$/u.test(file))
      throw new Error(`not a test file: ${file}`);
  }
  if (!Number.isSafeInteger(seed) || seed < 0)
    throw new Error("--seed must be a nonnegative integer");
  // Node timers fire at once beyond 2^31-1 ms (about 24.8 days).
  if (
    timeoutMs !== undefined &&
    !(Number.isSafeInteger(timeoutMs) && timeoutMs > 0 && timeoutMs < 2 ** 31)
  )
    throw new Error(
      "--timeout-seconds must be a positive whole number of seconds below 2147484",
    );
  if (
    (env.POSTGRES_PORT && env.POSTGRES_PORT !== "5433") ||
    (env.POSTGRES_HOST &&
      !["localhost", "127.0.0.1"].includes(env.POSTGRES_HOST))
  )
    throw new Error(
      "unset non-test Postgres destination overrides before guarded tests",
    );
  // Refuse ambient destructive destinations even though we choose our own.
  if (
    env.POSTGRES_DB &&
    !/^midgard_(?:test|tools_test|contrib)_/u.test(env.POSTGRES_DB)
  )
    throw new Error(
      `refusing ambient POSTGRES_DB=${env.POSTGRES_DB}; unset it before tests`,
    );
  if (proofKind === "live-acceptance")
    throw new Error("synthetic tests cannot be labeled live acceptance");
  const directory = runDirectory();
  const overrides = {
    // The script's own environment, as `pnpm test` would set it; suites
    // that set none need Vitest's test runtime for test-only constructors.
    NODE_ENV: "test",
    ...command.env,
    MIDGARD_TEST_DATABASE_PREFIX: invocationDatabasePrefix(
      root,
      randomUUID().replaceAll("-", "").slice(0, 8),
    ),
    POSTGRES_HOST: "127.0.0.1",
    POSTGRES_PORT: "5433",
    // An ambient tier never narrows a run that did not ask for one.
    MIDGARD_TEST_TIER: tier ?? "all",
  };
  if (files.includes(PUBLICATION_DRIVER))
    overrides.MIDGARD_PUBLISHED_WORKFLOW_RECEIPT_PATH = resolve(
      directory,
      "published-workflow.json",
    );
  const runEnv = { ...env, ...overrides };
  const require = createRequire(resolve(cwd, "package.json"));
  const runner = resolve(
    require.resolve("vitest/package.json"),
    "../vitest.mjs",
  );
  if (
    !realpathSync(runner).startsWith(
      `${realpathSync(resolve(root, "demo/node_modules"))}/`,
    )
  )
    throw new Error(
      "vitest resolves outside this checkout; install its locked workspace dependencies",
    );
  // The test files Vitest itself relates to what git reports changed since
  // the ref (`vitest list --changed`): committed since, staged, unstaged and
  // untracked. It follows imports, so it is asked from source: the per-run
  // workspace bundles would hide every edge into another module. None
  // related skips the run, except in a package with plain-Node test steps,
  // which Vitest cannot select among: that one runs whole.
  let related;
  if (changed !== undefined) {
    related = (
      await listFiles({
        runner,
        cwd,
        env: { ...runEnv, MIDGARD_TEST_WORKSPACE_BUNDLE: "0" },
        args: [...vitestFlags(command), `--changed=${changed}`],
        directory,
        name: "changed",
        signal,
      })
    ).map((file) => relative(cwd, file));
    if (!related.length && !command.preludes.length)
      return {
        schema: "midgard-contrib-changed/v1",
        kind: "test",
        package: pkg.name,
        status: "nothing-related",
        exitCode: 0,
        changed: { since: changed, files: [] },
      };
    files = related;
  }
  const { prepared, native, artifacts } = await withResource(
    `workspace:${realpathSync(root)}`,
    async (ownedEnv) => {
      const leased = { ...ownedEnv, ...overrides };
      const prepared = await prepare(root, pkg.name, {
        signal,
        env: leased,
        sourceOnly,
      });
      const native = await prepareNativeArtifacts(root, pkg.name, {
        signal,
        env: leased,
      });
      // Whatever state they are in, the suites run against these bytes.
      const artifacts = prepared.prerequisites.map(({ name }) => ({
        name,
        outputs: buildOutputIdentity(root, packageByName(root, name)),
      }));
      return { prepared, native, artifacts };
    },
    { signal, env },
  );
  // The native binaries this run just found fresh or built, so the suite's own
  // setup need not rebuild them; the receipt rechecks them after the run.
  runEnv.MIDGARD_CONTRIB_PREPARED_NATIVE = JSON.stringify(
    native.flatMap(({ outputs }) =>
      Object.keys(outputs.files).map((file) => resolve(root, file)),
    ),
  );
  const { selected: selectedFiles, missing } = await collect({
    runner,
    cwd,
    env: runEnv,
    files,
    command,
    directory,
    signal,
    // Related files are Vitest's own paths; whatever else their substring
    // filters select only widens the run.
    widen: Boolean(related),
  });
  // A named file the declared run does not collect is skipped, saying what
  // runs it; a --changed run, a gate or the caller's own --config or
  // --exclude refuses it instead.
  if (
    missing.length &&
    (related ||
      refuseUncollected ||
      flags.config !== undefined ||
      flags.exclude?.length)
  )
    throw new Error(
      `vitest does not collect ${missing.map((file) => relative(cwd, file)).join(", ")} (excluded by the package's Vitest config or an --exclude)`,
    );
  const whole = files.length === 0;
  const skipped = missing.map((file) => skippedFile(pkg, cwd, file));
  files = files.filter((file) => !missing.includes(resolve(cwd, file)));
  if (!whole && !files.length)
    throw new Error(
      [
        `none of the named files runs under the ${pkg.name} test run`,
        ...skipped.flatMap(skippedLines),
      ].join("\n"),
    );
  const blueprintBefore = prepared.blueprint ? blueprintHash(root) : undefined;
  const before = inputIdentity(root, pkg.name);
  const reportPath = resolve(directory, "vitest.json");
  const steps = [];
  let databaseCleanup;
  let removedWorktreeCleanup;
  try {
    // A focused run is the package's Vitest suites only; the plain-Node
    // preludes belong to the whole-package run CI makes.
    if ((whole || related) && !testName)
      for (const [index, prelude] of command.preludes.entries()) {
        const [tool, ...args] = prelude.command;
        if (tool !== "pnpm")
          throw new Error(`cannot run test script step: ${prelude}`);
        steps.push(
          await runProcess({
            ...pinnedPnpm(cwd, args),
            env: taskEnvironment(prelude, runEnv),
            signal,
            logPath: resolve(directory, `prelude-${index}.log`),
          }),
        );
      }
    steps.push(
      await runProcess({
        argv: [
          process.execPath,
          runner,
          "run",
          ...files,
          ...vitestFlags(command),
          "--reporter=default",
          "--reporter=json",
          `--outputFile=${reportPath}`,
          // Files run in seeded order, which exposes state leaking between
          // files; tests in a file keep their declared order, as in CI, since
          // a lifecycle suite's last test checks what the earlier ones did.
          `--sequence.seed=${seed}`,
          "--sequence.shuffle.files",
          ...(testName ? ["--testNamePattern", testName] : []),
        ],
        cwd,
        env: runEnv,
        signal,
        logPath: resolve(directory, "test.log"),
        echo: process.env.MIDGARD_CONTRIB_VERBOSE === "1",
        // A whole package is what CI shards, and a caller's deadline (a
        // devnet journey) can be longer still; give either room to finish.
        ...(timeoutMs !== undefined
          ? { timeoutMs, maxBytes: 256 << 20 }
          : whole
            ? { timeoutMs: 3 * 3_600_000, maxBytes: 256 << 20 }
            : {}),
      }),
    );
  } finally {
    // The invocation's databases and schemas die with it; the prefix is
    // fresh, so nothing else can be using them.
    databaseCleanup = await dropTestDatabases(
      root,
      [runEnv.MIDGARD_TEST_DATABASE_PREFIX],
      { env: runEnv },
    ).catch((error) => ({ status: "failed", detail: error.message }));
    // So do the databases of worktrees removed since, which nothing else drops.
    removedWorktreeCleanup = await dropRemovedWorktreeDatabases(root, {
      env: runEnv,
    }).catch((error) => ({ status: "failed", detail: error.message }));
  }
  const after = inputIdentity(root, pkg.name);
  const receipt = writeReceipt({
    root,
    pkg,
    directory,
    kind: "test",
    before,
    after,
    steps,
    reportPath,
    proofKind,
    testName,
    selectedFiles,
  });
  // What makes the run's own passes untrustworthy, beside failed tests.
  const integrity = [];
  const fail = (reason) => {
    receipt.status = "failed";
    receipt.exitCode = 1;
    receipt.reason = reason;
    integrity.push(reason);
  };
  const changedArtifacts = withIdentityScope(() =>
    artifacts.filter(
      ({ name, outputs }) =>
        outputs.sha256 !==
        buildOutputIdentity(root, packageByName(root, name)).sha256,
    ),
  );
  if (changedArtifacts.length)
    fail(
      `artifacts changed during test: ${changedArtifacts.map(({ name }) => name).join(", ")}`,
    );
  if (
    native.some(
      ({ outputs }) =>
        outputs.sha256 !==
        hashFiles(
          root,
          Object.keys(outputs.files).filter((path) =>
            existsSync(resolve(root, path)),
          ),
        ).sha256,
    )
  )
    fail("native artifact changed during test");
  if (prepared.blueprint && blueprintHash(root) !== blueprintBefore)
    fail("the blueprint changed during test");
  let failed = [];
  try {
    failed = failures(JSON.parse(readFileSync(reportPath, "utf8")), cwd);
  } catch {
    // No report: the receipt's reportError and step logs say why.
  }
  const final = {
    ...receipt,
    seed,
    flags: vitestFlags(command),
    failures: failed,
    // Nothing to name: the run stopped outside any test.
    ...(receipt.exitCode === 1 && !failed.length
      ? {
          logTail: logTail(
            (
              steps.find((step) => step.exitCode !== 0 || step.reason) ??
              steps.at(-1)
            ).logPath,
          ),
        }
      : {}),
    blueprintAction: prepared.blueprintAction,
    ...(related ? { changed: { since: changed, files: related } } : {}),
    ...(tier ? { tier } : {}),
    databasePrefix: runEnv.MIDGARD_TEST_DATABASE_PREFIX,
    databaseCleanup,
    removedWorktreeCleanup,
    sourceOnly,
    nativeArtifacts: native,
    evidenceFiles: [runEnv.MIDGARD_PUBLISHED_WORKFLOW_RECEIPT_PATH]
      .filter(Boolean)
      .map((path) => ({
        path,
        sha256: existsSync(path) ? sha256(readFileSync(path)) : undefined,
      })),
    artifacts,
  };
  if (final.evidenceFiles.some((entry) => !entry.sha256)) {
    final.status = "failed";
    final.exitCode = 1;
    final.reason =
      "selected publication driver did not emit its measurement evidence";
    integrity.push(final.reason);
  }
  // A named file left unrun cannot pass: a run of the rest is partial
  // (exit 4), not one whose own tests skipped (exit 3).
  if (skipped.length) {
    final.skipped = skipped;
    if (final.status !== "failed") {
      Object.assign(final, { status: "partial", exitCode: 4 });
      final.reason ??= `not run: ${skipped.map(({ file }) => file).join(", ")}`;
    }
  }
  atomicJson(receipt.path, final);
  return final;
};

/**
 * What runs a named file the declared run does not collect: a `test:*`
 * script naming it or its directory, else another Vitest config.
 */
const skippedFile = (pkg, cwd, absolute) => {
  const file = relative(cwd, absolute);
  const script = Object.entries(pkg.scripts ?? {}).find(
    ([name, text]) =>
      name.startsWith("test:") &&
      text
        .split(/\s+/u)
        .some((word) => word && (file === word || file.startsWith(`${word}/`))),
  )?.[0];
  if (script)
    return {
      file,
      reason: `only the script ${script} runs it`,
      commands: [`pnpm --dir ${pkg.directory} run ${script}`],
    };
  const configs = readdirSync(cwd).filter((name) => VITEST_CONFIG.test(name));
  return {
    file,
    reason: configs.length
      ? "the declared config does not collect it; another config may"
      : `no script or config in ${pkg.directory} runs it`,
    commands: configs.map(
      (config) =>
        `node scripts/contrib.mjs test --package ${pkg.name} --config ${config} --file ${file}`,
    ),
  };
};

/**
 * The files the run will execute, as Vitest itself collects them with the
 * same configuration, environment and flags, and the named files it does
 * not collect (`missing`, an `--exclude` can drop one without a word). Named
 * files select nothing else: Vitest's file arguments are substring filters.
 */
const collect = async ({
  runner,
  cwd,
  env,
  files,
  command,
  directory,
  signal,
  widen = false,
}) => {
  const collected = await listFiles({
    runner,
    cwd,
    env,
    args: [...files, ...vitestFlags(command)],
    directory,
    name: "list",
    signal,
  });
  if (!files.length) {
    if (!collected.length) throw new Error("vitest collected no test files");
    return { selected: collected, missing: [] };
  }
  const named = [...new Set(files.map((file) => resolve(cwd, file)))].sort();
  const missing = named.filter((file) => !collected.includes(file));
  const extra = collected.filter((file) => !named.includes(file));
  if (widen) return { selected: collected, missing };
  if (extra.length)
    throw new Error(
      `the file filters also select ${extra.map((file) => relative(cwd, file)).join(", ")}; name a path that selects only the intended file`,
    );
  return {
    selected: named.filter((file) => !missing.includes(file)),
    missing,
  };
};

/** The test files `vitest list` prints for the arguments, absolute, sorted. */
const listFiles = async ({
  runner,
  cwd,
  env,
  args,
  directory,
  name,
  signal,
}) => {
  const listPath = resolve(directory, `vitest-${name}.json`);
  const listed = await runProcess({
    argv: [
      process.execPath,
      runner,
      "list",
      ...args,
      "--filesOnly",
      `--json=${listPath}`,
    ],
    cwd,
    env,
    signal,
    logPath: resolve(directory, `${name}.log`),
  });
  if (listed.exitCode !== 0 || !existsSync(listPath))
    throw new Error(
      `vitest list failed; log: ${listed.logPath}\n${logTail(listed.logPath)}`,
    );
  return [
    ...new Set(
      JSON.parse(readFileSync(listPath, "utf8")).map(({ file }) => file),
    ),
  ].sort();
};
