import { existsSync } from "node:fs";
import { resolve } from "node:path";
import { packageTestTask } from "../../demo/scripts/package-tasks.mjs";

import {
  DEMO,
  deploymentProfileInputs,
  matchesAny,
  packageNeedsPostgres,
  PLUTARCH_PROJECT,
  workflowRunsCheck,
  workspaceDependentClosure,
} from "./derive.mjs";

// A change to any of these can move the result of every check, so it selects
// all of them at full scope. Recall beats precision: add to this list when a
// shared input is found.
const SHARED_INPUTS = [
  // Plutarch project manifest, schema, and toolchain lock.
  `${PLUTARCH_PROJECT}/midgard-plutarch.cabal`,
  `${PLUTARCH_PROJECT}/cabal.project`,
  `${PLUTARCH_PROJECT}/blueprint-schema.json`,
  `${PLUTARCH_PROJECT}/flake.lock`,
  // Blueprint profile inputs: the generated Haskell profile module and the
  // deployment configuration that generates it.
  `${PLUTARCH_PROJECT}/src/Midgard/Env/**`,
  "config/deployments/**",
  // Workspace manifests, lockfile, toolchain pin, patched and vendored
  // dependencies.
  `${DEMO}/package.json`,
  `${DEMO}/pnpm-lock.yaml`,
  `${DEMO}/pnpm-workspace.yaml`,
  `${DEMO}/.nvmrc`,
  `${DEMO}/patches/**`,
  `${DEMO}/vendor/**`,
  // Shared task semantics drive every declared package build and test.
  `${DEMO}/scripts/package-tasks.mjs`,
  `${DEMO}/scripts/package-test.mjs`,
  // Shared test fixtures and harness every package's suite loads.
  `${DEMO}/midgard-test-support/**`,
  // Preflight itself: a selection bug cannot be allowed to select itself out.
  "scripts/preflight.mjs",
  "scripts/preflight/**",
  // Contributor execution and package-manager dispatch are shared by builds,
  // registered generators and all preflight children.
  "scripts/contrib.mjs",
  "scripts/contrib/**",
  "scripts/pnpm.mjs",
  "scripts/bin/**",
];

// The shared inputs, then the deployment-profile generator's own files that
// they do not already cover.
export const fullRunPaths = (root) => [
  ...SHARED_INPUTS,
  ...deploymentProfileInputs(root).filter(
    (path) => !matchesAny(path, SHARED_INPUTS),
  ),
];

// These modules are consumed only by preflight, not package builds, artifacts
// or protocol runtimes. Their tests run in Repo Tools CI on every PR;
// derive/probes/shared execution helpers remain full-run inputs. Protocol CI
// keeps its existing source-path triggers, assertions and acceptance profile.
export const VERIFICATION_ONLY = [
  "scripts/preflight.mjs",
  "scripts/preflight/run.mjs",
  "scripts/preflight/registry.mjs",
  "scripts/preflight/registry.demo-checks.mjs",
  "scripts/preflight/registry.select-checks.mjs",
  "scripts/preflight/registry.tooling-checks.mjs",
  "scripts/preflight/runtime-owner.mjs",
  "scripts/preflight/*.test.mjs",
];

// What lint reads for every file: the configuration, each file it imports
// (the registry test holds this list to those imports), the runner and the
// compiler options. A change here can fail a file the change does not touch.
const LINT_WIDE_INPUTS = [
  `${DEMO}/eslint.config.mjs`,
  `${DEMO}/module-size-exceptions.json`,
  `${DEMO}/scripts/lib/eslint-fault-proof-restricted-syntax.mjs`,
  `${DEMO}/scripts/lib/eslint-plugin-midgard/**`,
  `${DEMO}/scripts/lint-by-package.mjs`,
  `${DEMO}/**/tsconfig*.json`,
];

// The kill switch. It forces a full run; it never disables checks.
export const FULL_RUN_ENV = "MIDGARD_PREFLIGHT_FULL";

export const node = (script, ...args) => ["node", script, ...args];

export const step = (argv, options = {}) => ({ argv, cwd: ".", ...options });

const quote = (arg) => (/^[\w@%+=:,./-]+$/u.test(arg) ? arg : `'${arg}'`);

export const formatCommand = ({ argv, cwd, env }) =>
  [
    ...(cwd && cwd !== "." ? [`(cd ${cwd} &&`] : []),
    ...Object.entries(env ?? {}).map(
      ([key, value]) => `${key}=${quote(value)}`,
    ),
    ...argv.map(quote),
  ].join(" ") + (cwd && cwd !== "." ? ")" : "");

const existing = (root, paths) =>
  paths.filter((path) => existsSync(resolve(root, path)));

const pnpmRun = (filters, script, extra = []) => [
  "pnpm",
  "--dir",
  DEMO,
  ...(filters === undefined
    ? ["-r"]
    : filters.flatMap((name) => ["--filter", name])),
  ...extra,
  "run",
  "--if-present",
  script,
];

// --- Plutarch ------------------------------------------------------------

export const plutarchChecks = () => [
  {
    id: "plutarch-tests",
    title: "Plutarch validator and library tests (cabal test midgard-tests)",
    triggers: [
      `${PLUTARCH_PROJECT}/src/**`,
      `${PLUTARCH_PROJECT}/app/**`,
      `${PLUTARCH_PROJECT}/tests/**`,
    ],
    capabilities: ["plutarch"],
    display: "(cd onchain/plutarch && cabal test midgard-tests)",
    plan: () => [
      step(["cabal", "test", "midgard-tests"], { cwd: PLUTARCH_PROJECT }),
    ],
  },
  {
    id: "plutarch-blueprint",
    title:
      "Blueprint export into a temporary file (never the working plutus.json)",
    triggers: [
      `${PLUTARCH_PROJECT}/src/**`,
      `${PLUTARCH_PROJECT}/app/**`,
      `${PLUTARCH_PROJECT}/blueprint-schema.json`,
    ],
    capabilities: ["plutarch"],
    display: "node scripts/preflight/plutarch-build-check.mjs",
    plan: () => [step(node("scripts/preflight/plutarch-build-check.mjs"))],
  },
];

// Every compiled validator in the stamped blueprint at or under the L1
// publication limit, which the gate reads from the built midgard-core. Its
// test first feeds it blueprints over and at the limit.
const PUBLICATION_SIZE_GATE = `${DEMO}/scripts/check-validator-publication-sizes.mjs`;
const PUBLICATION_SIZE_TEST = `${DEMO}/scripts/check-validator-publication-sizes.test.mjs`;

export const validatorPublicationSizeCheck = (ciText) => {
  const id = "validator-publication-size";
  const gated = workflowRunsCheck(ciText, id);
  const steps = [
    step(node("--test", PUBLICATION_SIZE_TEST)),
    step(node(PUBLICATION_SIZE_GATE)),
  ];
  return {
    id,
    title:
      "Compiled validators within the L1 reference-script publication limit",
    triggers: [
      `${PLUTARCH_PROJECT}/src/**`,
      `${PLUTARCH_PROJECT}/app/**`,
      `${PLUTARCH_PROJECT}/blueprint-schema.json`,
      PUBLICATION_SIZE_GATE,
      PUBLICATION_SIZE_TEST,
      `${DEMO}/midgard-core/src/consensus-profile.ts`,
    ],
    capabilities: ["node-modules", "blueprint", "core-dist"],
    warnOnly: !gated,
    warnReason: gated
      ? undefined
      : "no workflow runs the publication size gate, so a red verdict does not block",
    display: steps.map(formatCommand).join(" && "),
    plan: () => steps,
  };
};

// --- TypeScript workspace -----------------------------------------------

export const demoChecks = (root, packages) => {
  const triggers = packages.map((pkg) => `${pkg.directory}/**`);
  const postgres = new Set(
    packages
      .filter((pkg) => packageNeedsPostgres(root, pkg))
      .map((p) => p.name),
  );
  // Packages whose files changed, and every package depending on them.
  const affected = (matched) =>
    workspaceDependentClosure(
      packages,
      packages
        .filter((pkg) =>
          matched.some((path) => path.startsWith(`${pkg.directory}/`)),
        )
        .map((pkg) => pkg.name),
    );
  const ordered = (names) =>
    packages.map((pkg) => pkg.name).filter((name) => names.has(name));
  const task = (id, title, script, options = {}) => ({
    id,
    title,
    triggers,
    triggerNote:
      "any file of a workspace package; runs for it and every package that depends on it",
    capabilities: ["node-modules", ...(options.capabilities ?? [])],
    invalidates: options.invalidates,
    display: `${formatCommand(step(pnpmRun(["<touched package and its dependents>"], script)))}`,
    plan: ({ matched, full }) => {
      const names = full
        ? new Set(packages.map((pkg) => pkg.name))
        : affected(matched);
      const selected = ordered(names);
      if (selected.length === 0) {
        return null;
      }
      return [
        step(
          pnpmRun(
            selected.length === packages.length ? undefined : selected,
            script,
          ),
        ),
      ];
    },
  });
  // The package suites, as the package `test` script runs them: in every
  // package the change touches or that depends on one it touches, the test
  // files Vitest relates to what changed since the base (`contrib test
  // --changed`). Contract sources are no import: a change to them runs the
  // whole suite of every package whose tests read the blueprint. A full run
  // is every package's whole suite.
  const contracts = [
    `${PLUTARCH_PROJECT}/src/**`,
    `${PLUTARCH_PROJECT}/app/**`,
  ];
  const readsBlueprint = new Set(
    packages
      .filter((pkg) =>
        packageTestTask(pkg)?.prerequisites?.some(
          ({ kind }) => kind === "blueprint",
        ),
      )
      .map((pkg) => pkg.name),
  );
  const suites = (id, title, include, capabilities) => ({
    id,
    title,
    triggers: [...triggers, ...contracts],
    triggerNote:
      "any file of a workspace package (runs the tests related to the change, in it and every package that depends on it), or a contract source (runs every suite that reads the blueprint)",
    capabilities: ["node-modules", ...capabilities],
    display:
      "node scripts/contrib.mjs test --package <each affected package> --changed <base>",
    plan: ({ matched, full, base }) => {
      // Vitest follows imports, and no test imports a contract: a contract
      // change runs the whole suite of each package that reads the blueprint.
      const whole = matched.some((path) => matchesAny(path, contracts))
        ? readsBlueprint
        : new Set();
      const names = full
        ? new Set(packages.map((pkg) => pkg.name))
        : new Set([...affected(matched), ...whole]);
      const selected = ordered(names).filter(include);
      if (selected.length === 0) return null;
      if (full)
        return [step(pnpmRun(selected, "test", ["--workspace-concurrency=1"]))];
      return selected.map((name) => {
        const pkg = packages.find((pkg) => pkg.name === name);
        // Only declared Vitest tasks support a selection.
        return packageTestTask(pkg) === undefined
          ? step(pnpmRun([name], "test"))
          : step(
              node(
                "scripts/contrib.mjs",
                "test",
                "--package",
                name,
                ...(whole.has(name) ? [] : ["--changed", base]),
              ),
              { skippedTestsPass: true },
            );
      });
    },
  });
  return {
    build: task(
      "demo-build",
      "Build the touched packages and their dependents (dist)",
      "build",
      { invalidates: ["core-dist"] },
    ),
    boundary: {
      id: "demo-boundary",
      title:
        "Installed production packages resolve public Node exports and CLI help",
      triggers: [...triggers, ".github/workflows/midgard-node-ci.yml"],
      capabilities: ["node-modules"],
      invalidates: ["core-dist"],
      display:
        "node scripts/contrib.mjs boundary --package <each affected built package>",
      plan: ({ matched, full }) => {
        const names =
          full || matched.includes(".github/workflows/midgard-node-ci.yml")
            ? new Set(packages.map((pkg) => pkg.name))
            : affected(matched);
        const selected = packages.filter(
          (pkg) => names.has(pkg.name) && pkg.scripts.build,
        );
        return selected.length
          ? selected.map((pkg) =>
              step(
                node("scripts/contrib.mjs", "boundary", "--package", pkg.name),
              ),
            )
          : null;
      },
    },
    typecheck: task(
      "demo-typecheck",
      "Typecheck the touched packages and their dependents",
      "typecheck",
    ),
    format: {
      id: "demo-format",
      title: "Prettier on touched workspace files (CI's format-check scope)",
      triggers: [
        `${DEMO}/**/*.{ts,tsx,md,mjs,cjs}`,
        `${DEMO}/**/package.json`,
        `${DEMO}/**/tsconfig*.json`,
      ],
      capabilities: ["node-modules"],
      prePush: true,
      display:
        "(cd demo && node_modules/.bin/prettier --check <touched files>)",
      fix: "(cd demo && node_modules/.bin/prettier --write <files>)",
      plan: ({ matched, full }) => {
        if (full) {
          return [step(["pnpm", "--dir", DEMO, "run", "format-check"])];
        }
        const files = existing(root, matched).map((path) =>
          path.slice(`${DEMO}/`.length),
        );
        return files.length === 0
          ? null
          : [
              step(["node_modules/.bin/prettier", "--check", ...files], {
                cwd: DEMO,
              }),
            ];
      },
    },
    // CI lints the whole workspace, which takes minutes. A push pays them
    // only when a file it does not touch can turn red: a full run (a
    // dependency or toolchain change) or a change to what lint reads for
    // every file. Otherwise it lints the files it touches, as the pre-commit
    // hook would have (`commit-paths` runs no hook).
    lint: {
      id: "demo-lint",
      title: "Workspace ESLint rules and their reasoned baseline",
      triggers: [
        `${DEMO}/**/*.{ts,tsx,js,mjs,cjs,json}`,
        ".github/workflows/midgard-node-ci.yml",
      ],
      capabilities: ["node-modules"],
      prePush: true,
      display:
        "pnpm --dir demo run lint (a push of a bounded change: eslint on the touched .ts files)",
      fix: "(cd demo && node_modules/.bin/eslint --fix <files>)",
      plan: ({ matched, full, prePush = false }) => {
        if (
          !prePush ||
          full ||
          matched.some((path) => matchesAny(path, LINT_WIDE_INPUTS))
        ) {
          return [step(["pnpm", "--dir", DEMO, "run", "lint"])];
        }
        const files = existing(
          root,
          matched.filter((path) => /\.tsx?$/u.test(path)),
        ).map((path) => path.slice(`${DEMO}/`.length));
        // One eslint process over a large merge exhausts the default heap.
        const steps = [];
        for (let start = 0; start < files.length; start += 150) {
          steps.push(
            step(
              [
                "node_modules/.bin/eslint",
                "--no-warn-ignored",
                "--max-warnings=0",
                ...files.slice(start, start + 150),
              ],
              { cwd: DEMO },
            ),
          );
        }
        return steps.length === 0 ? null : steps;
      },
    },
    test: suites(
      "demo-test",
      "Test suites of the affected packages that need no database",
      (name) => !postgres.has(name),
      ["blueprint"],
    ),
    testDb: suites(
      "demo-test-db",
      `Postgres-backed test suites (${[...postgres].join(", ")}) of the affected packages`,
      (name) => postgres.has(name),
      ["blueprint", "postgres", "db-prefix"],
    ),
  };
};
