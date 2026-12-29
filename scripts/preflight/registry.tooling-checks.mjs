import { readFileSync } from "node:fs";
import { posix, resolve } from "node:path";

import {
  DEMO,
  deploymentProfileInputs,
  goldenChannels,
  matchesAny,
  workflowRunsCheck,
  workspaceDependencyClosure,
} from "./derive.mjs";
import { formatCommand, node, step } from "./registry.demo-checks.mjs";

// --- golden channels -----------------------------------------------------

// The files a channel writes: the generated JSON fixture or a generated
// document. Used only for advisories.
const isGeneratedArtifact = (path) =>
  /\.generated\.json$|\.canonical\.json$/u.test(path) ||
  /^docs\/(?!spec\/)/u.test(path) ||
  /tests\/fixtures\/[^/]+\.json$/u.test(path);

// The deployment-profile and interactive-emulator cache tests, outside
// demo/scripts/lib, and the files outside demo/scripts/** they read.
const DEMO_SCRIPT_TESTS = [
  "demo/scripts/deployment-profiles.test.mjs",
  "demo/scripts/deployment-profiles.retention.test.mjs",
  "demo/scripts/interactive-emulator.test.mjs",
];
const DEMO_SCRIPT_TEST_INPUTS = [
  "config/deployments/**",
  "demo/midgard-test-support/interactive-emulator.js",
  "demo/midgard-core/src/generated-deployment-profiles.ts",
  "onchain/plutarch/src/Midgard/Env/Profiles.hs",
];

export const goldenChecks = (root, packages, ciText) =>
  goldenChannels(root, packages).map((channel) => {
    const { package: pkg } = channel;
    const dependencies = workspaceDependencyClosure(packages, [pkg.name]);
    const sourceGlobs = packages
      .filter((candidate) => dependencies.has(candidate.name))
      .map((candidate) => `${candidate.directory}/src/**`);
    const readsCoreDist =
      pkg.name !== "@al-ft/midgard-core" &&
      dependencies.has("@al-ft/midgard-core") &&
      !channel.buildsCore;
    const [kind, ...rest] = channel.script
      .slice(0, -":check".length)
      .split(":");
    const id = `${kind === "docs" ? "docs" : "golden"}:${rest.join(":")}`;
    const gated =
      ciText.includes(channel.script) || workflowRunsCheck(ciText, id);
    const command = step([
      "pnpm",
      "--dir",
      pkg.directory,
      "run",
      channel.script,
    ]);
    return {
      id,
      title:
        kind === "docs"
          ? `Generated document ${rest.join(":")} matches its producer`
          : `Golden channel ${rest.join(":")} (${pkg.name})`,
      triggers: [channel.generator, ...channel.references, ...sourceGlobs],
      capabilities: ["node-modules", ...(readsCoreDist ? ["core-dist"] : [])],
      warnOnly: !gated,
      warnReason: gated
        ? undefined
        : "no workflow runs this channel, so a red check does not block",
      artifacts: channel.references.filter(isGeneratedArtifact),
      display: formatCommand(command),
      fix:
        channel.sync === undefined
          ? undefined
          : formatCommand(
              step(["pnpm", "--dir", pkg.directory, "run", channel.sync]),
            ),
      plan: () => [command],
    };
  });

// --- independent documentation and devnet validation ----------------------

const docsSiteTriggers = [
  "docs-site/**",
  "**/*.md",
  "**/*.mdx",
  "demo/lucid-midgard/**",
  "demo/midgard-core/**",
  ".github/workflows/docs-site-ci.yml",
];

export const independentChecks = () => [
  ...["sdk", "node", "emulator"].map((lane) => ({
    id: `tx-preparation:${lane}`,
    title: `Transaction preparation ${lane} acceptance lane`,
    triggers: [
      "demo/lucid-midgard/src/**",
      "demo/midgard-sdk/src/**",
      "demo/mg-sequencer/src/fibers/**",
      "demo/mg-sequencer/src/workers/**",
      "demo/midgard-node-tools/src/**",
    ],
    capabilities: [
      "node-modules",
      "blueprint",
      ...(lane === "sdk" ? [] : ["postgres", "db-prefix"]),
    ],
    ...(lane === "sdk"
      ? {
          requiresFiles: [
            "demo/lucid-midgard/package.json",
            "demo/midgard-sdk/package.json",
          ],
        }
      : {}),
    display: `pnpm --dir demo run test:tx-prep:${lane}`,
    plan: () => [step(["pnpm", "--dir", DEMO, "run", `test:tx-prep:${lane}`])],
  })),
  {
    id: "docs-site-links",
    title: "Repository-local Markdown and MDX links resolve",
    triggers: [...docsSiteTriggers, ".gitignore"],
    requiresFiles: ["docs-site/scripts/check-docs-links.mjs"],
    display: "node docs-site/scripts/check-docs-links.mjs",
    plan: () => [step(node("docs-site/scripts/check-docs-links.mjs"))],
  },
  ...[
    [
      "docs-site-build",
      "Build the documentation site and its SDK examples",
      "build",
    ],
    [
      "docs-site-typecheck",
      "Generate and typecheck the documentation site's types",
      "types:check",
    ],
  ].map(([id, title, script]) => ({
    id,
    title,
    triggers: docsSiteTriggers,
    capabilities: ["node-modules", "docs-site-node-modules"],
    display: `(cd docs-site && corepack pnpm run ${script})`,
    // These scripts build their SDK dependencies in prebuild/pretypes:check.
    invalidates: ["core-dist"],
    plan: () => [
      step(["corepack", "pnpm", "run", script], { cwd: "docs-site" }),
    ],
  })),
  {
    id: "spec-build",
    title:
      "Build the technical specification PDF with the repository's Nix environment",
    triggers: [
      "technical-spec/**",
      "Makefile",
      ".github/workflows/latex-ci.yml",
    ],
    capabilities: ["nix"],
    display: "make spec",
    plan: () => [step(["make", "spec"])],
  },
  {
    id: "devnet-assets",
    title:
      "Isolated-chain devnet generator and shell asset tests (no running devnet)",
    triggers: ["demo/midgard-node-tools/devnet/isolated-chain/**"],
    capabilities: ["node-modules"],
    requiresFiles: [
      "demo/midgard-node-tools/devnet/isolated-chain/tests/assets.test.mjs",
      "demo/midgard-node-tools/devnet/isolated-chain/tests/lifecycle-scripts.test.mjs",
    ],
    display:
      "node --test demo/midgard-node-tools/devnet/isolated-chain/tests/assets.test.mjs demo/midgard-node-tools/devnet/isolated-chain/tests/lifecycle-scripts.test.mjs",
    plan: () => [
      step(
        node(
          "--test",
          "demo/midgard-node-tools/devnet/isolated-chain/tests/assets.test.mjs",
          "demo/midgard-node-tools/devnet/isolated-chain/tests/lifecycle-scripts.test.mjs",
        ),
      ),
    ],
  },
];

// --- repository tooling, CI and agent docs -------------------------------

const E2E_SKILL = ".agents/skills/midgard-e2e-acceptance";

// The agent-facing files the agent-documentation checks read.
const AGENT_FILES = [
  "docs/**",
  "**/AGENTS.md",
  "**/CLAUDE.md",
  "CONTEXT.md",
  ".agents/**",
];

// The self-tests of everything under scripts/ and of the scripts skills ship.
const TOOLING_TESTS = [
  "scripts/**/*.test.mjs",
  ".agents/skills/*/scripts/*.test.mjs",
];

// demo/scripts/check-module-size-exceptions.mjs holds each listed file to its
// recorded line count, so an edit of one of them can fail it. Entries are
// relative to demo/; those outside it are spelled `../<path>`.
const MODULE_SIZE_CAPS = `${DEMO}/module-size-exceptions.json`;
const moduleSizeCapped = (root) => [
  MODULE_SIZE_CAPS,
  ...JSON.parse(readFileSync(resolve(root, MODULE_SIZE_CAPS), "utf8")).map(
    ({ file }) => posix.normalize(`${DEMO}/${file}`),
  ),
];

export const toolingChecks = (root) => [
  {
    id: "contributor-build-guards",
    title: "Workspace builds use the resource and provenance guard",
    triggers: [
      "scripts/contrib/**",
      "scripts/contrib.mjs",
      "demo/*/package.json",
    ],
    display: "node scripts/contrib/enroll-builds.mjs",
    fix: "node scripts/contrib/enroll-builds.mjs --write",
    plan: () => [step(node("scripts/contrib/enroll-builds.mjs"))],
  },
  {
    id: "merge-conflicts",
    title:
      "Predicted merge conflicts with the base (git merge-tree, no checkout)",
    always: true,
    internal: "merge-tree",
    capabilities: ["git-merge-tree"],
    warnOnly: true,
    warnReason: "a predicted conflict is news, not a defect in the change",
    display:
      "git merge-tree --write-tree --name-only --no-messages HEAD <base>",
    plan: () => [],
  },
  {
    // Any deletion or rename can leave a registry naming nothing.
    id: "registry-paths",
    title: "Registries name only files that exist",
    always: true,
    display: "node scripts/ci/check-registry-paths.mjs",
    plan: () => [step(node("scripts/ci/check-registry-paths.mjs"))],
  },
  {
    id: "toolchain-pins",
    title: "Docker, compose and CI version pins match demo/toolchain.json",
    // A superset of the files toolchain.mjs enrolls, kept out of the runner's
    // import closure.
    triggers: [
      "demo/toolchain.json",
      "demo/.nvmrc",
      "demo/*/Dockerfile",
      "demo/**/docker-compose*.yaml",
      "demo/mg-sequencer/.env.example",
      "demo/l1-node-transport/native/go.mod",
      "demo/midgard-node-tools/src/full-stack/prerequisites.ts",
      "demo/midgard-node-tools/devnet/isolated-chain/**",
      ".github/workflows/**",
      "scripts/release/toolchain.mjs",
    ],
    display: "node scripts/release/toolchain.mjs",
    plan: () => [step(node("scripts/release/toolchain.mjs"))],
  },
  {
    id: "nix-hashes",
    title:
      "The Nix dependency hashes were taken from the current lockfiles and toolchain",
    // Every input scripts/release/nix-hashes.mjs records, kept out of the
    // runner's import closure; that script's test holds the two lists
    // together.
    triggers: [
      "demo/flake.nix",
      "demo/flake.lock",
      "demo/nix/**",
      "demo/pnpm-lock.yaml",
      "demo/pnpm-workspace.yaml",
      "demo/patches/**",
      "demo/toolchain.json",
      "demo/package.json",
      "demo/l1-node-transport/native/go.mod",
      "demo/l1-node-transport/native/go.sum",
      "demo/l1-node-transport/native/**/*.go",
      "scripts/release/nix-hashes.mjs",
    ],
    display: "node scripts/release/nix-hashes.mjs",
    fix: "node scripts/release/nix-hashes.mjs --write",
    plan: () => [step(node("scripts/release/nix-hashes.mjs"))],
  },
  {
    id: "repo-tooling-tests",
    title:
      "Self-tests of the repository's tooling and of the scripts skills ship",
    triggers: ["scripts/**", ".githooks/**", ".agents/skills/*/scripts/**"],
    display: `node --test ${TOOLING_TESTS.map((glob) => `"${glob}"`).join(" ")}`,
    plan: () => [step(["node", "--test", ...TOOLING_TESTS])],
  },
  {
    id: "agent-skills",
    title: "Skills load, their links resolve and .claude/skills reaches them",
    // A skill goes stale when something it names moves, wherever that is.
    always: true,
    display: "node scripts/ci/check-agent-skills.mjs",
    plan: () => [step(node("scripts/ci/check-agent-skills.mjs"))],
  },
  {
    id: "demo-script-tests",
    title:
      "Workspace helper, ESLint plugin, deployment-profile and interactive-emulator cache self-tests",
    triggers: [
      "demo/scripts/**",
      "demo/eslint.config.mjs",
      ".github/workflows/repo-tools-ci.yml",
      ...DEMO_SCRIPT_TEST_INPUTS,
      ...moduleSizeCapped(root),
    ],
    triggerNote: `\`demo/scripts/**\`, \`demo/eslint.config.mjs\`, \`.github/workflows/repo-tools-ci.yml\`, ${DEMO_SCRIPT_TEST_INPUTS.map((path) => `\`${path}\``).join(", ")}, \`demo/module-size-exceptions.json\` and every file it caps`,
    capabilities: ["node-modules"],
    display: `node --test "demo/scripts/lib/*.test.mjs" ${DEMO_SCRIPT_TESTS.join(" ")} && node demo/scripts/check-module-size-exceptions.mjs`,
    plan: () => [
      step([
        "node",
        "--test",
        "demo/scripts/lib/*.test.mjs",
        ...DEMO_SCRIPT_TESTS,
      ]),
      step(node("demo/scripts/check-module-size-exceptions.mjs")),
    ],
  },
  {
    id: "workflow-lint",
    title: "Workflow lint",
    triggers: [".github/workflows/**", ".github/actions/**", "scripts/ci/**"],
    requiresFiles: ["scripts/ci/lint-workflows.mjs"],
    display: "node scripts/ci/lint-workflows.mjs",
    plan: () => [step(node("scripts/ci/lint-workflows.mjs"))],
  },
  {
    id: "workflow-triggers",
    title: "Workflow trigger table and the by-id runner's path filters",
    // The runner-filter test walks the by-id runner's imports, so a change
    // to any module it could reach selects it.
    triggers: [
      ".github/workflows/**",
      "scripts/ci/**",
      "scripts/preflight.mjs",
      "scripts/preflight/**",
      "scripts/contrib/**",
      "scripts/lib/**",
      "demo/scripts/lib/blueprint-stamp.mjs",
      "demo/scripts/assert-midgard-core-dist-current.mjs",
      "demo/midgard-core/scripts/write-dist-source-digest.mjs",
    ],
    requiresFiles: [
      "scripts/ci/workflow-triggers.test.mjs",
      "scripts/ci/preflight-runner-filters.test.mjs",
    ],
    display:
      "node --test scripts/ci/workflow-triggers.test.mjs scripts/ci/preflight-runner-filters.test.mjs",
    plan: () => [
      step([
        "node",
        "--test",
        "scripts/ci/workflow-triggers.test.mjs",
        "scripts/ci/preflight-runner-filters.test.mjs",
      ]),
    ],
  },
  {
    id: "agent-doc-links",
    title: "Agent documentation links resolve",
    triggers: [...AGENT_FILES, "scripts/agents/**"],
    display: "node scripts/agents/check-doc-links.mjs",
    plan: () => [step(node("scripts/agents/check-doc-links.mjs"))],
  },
  {
    // The runbook names CLI commands, the stack's steps and its stop messages,
    // so a renamed command, step or message breaks it too.
    id: "e2e-runbook",
    title: "The e2e acceptance runbook matches the CLIs it drives",
    triggers: [
      `${E2E_SKILL}/**`,
      "demo/mg-node/src/cli-args.ts",
      "demo/mg-sequencer/src/index*.ts",
      "demo/mg-sequencer/src/commands/prepare-hub-oracle-nonce.resume-signed.ts",
      "demo/midgard-node-tools/src/**",
      "demo/midgard-node-tools/docs/PREPROD_STACK.md",
      "demo/midgard-node-tools/package.json",
    ],
    requiresFiles: [`${E2E_SKILL}/scripts/validate-runbook.mjs`],
    display: `node ${E2E_SKILL}/scripts/validate-runbook.mjs`,
    plan: () => [step(node(`${E2E_SKILL}/scripts/validate-runbook.mjs`))],
  },
];
