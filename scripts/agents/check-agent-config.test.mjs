import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import { symlinkSync } from "node:fs";
import { dirname, join } from "node:path";
import { test } from "node:test";
import { fileURLToPath } from "node:url";

import { checkAgentConfig } from "./check-agent-config.mjs";
import {
  fixtureRepository,
  isolateGit,
  runScript,
  temporaryDirectory,
} from "./fixture-repository.mjs";

isolateGit();

const here = dirname(fileURLToPath(import.meta.url));
const script = join(here, "check-agent-config.mjs");

const base = {
  "AGENTS.md": "# Agents\n",
  "CONTEXT.md": "# Context\n",
  "scripts/doctor.mjs": "export {};\n",
};

const findingsFor = (files) =>
  checkAgentConfig(fixtureRepository({ ...base, ...files })).findings;

const settings = (value) => ({
  ".claude/settings.json": `${JSON.stringify(value, null, 2)}\n`,
});

const sessionStart = (command, extra = {}) => ({
  hooks: {
    SessionStart: [
      { matcher: "startup", hooks: [{ type: "command", command, ...extra }] },
    ],
  },
});

test("an empty CLAUDE.md passes", () => {
  assert.deepEqual(findingsFor({ "CLAUDE.md": "" }), []);
});

test("a CLAUDE.md with content is a finding, nested ones included", () => {
  assert.deepEqual(
    findingsFor({
      "CLAUDE.md": "Follow [AGENTS.md](AGENTS.md).\n",
      "demo/CLAUDE.md": "\n",
    }),
    [
      "CLAUDE.md: must be empty; put rules in AGENTS.md",
      "demo/CLAUDE.md: must be empty; put rules in AGENTS.md",
    ],
  );
});

test("a CLAUDE.md symlink to AGENTS.md is a finding", () => {
  const root = fixtureRepository(base);
  symlinkSync("AGENTS.md", join(root, "CLAUDE.md"));
  execFileSync("git", ["add", "CLAUDE.md"], { cwd: root });
  assert.deepEqual(checkAgentConfig(root).findings, [
    "CLAUDE.md: must be empty; put rules in AGENTS.md",
  ]);
});

test("shared settings with a SessionStart script and deny rules pass", () => {
  assert.deepEqual(
    findingsFor(
      settings({
        $schema: "https://json.schemastore.org/claude-code-settings.json",
        ...sessionStart("node scripts/doctor.mjs --report-only", {
          timeout: 30,
        }),
        permissions: { deny: ["Bash(git push --force:*)"], ask: [] },
        includeCoAuthoredBy: false,
      }),
    ),
    [],
  );
  assert.deepEqual(
    findingsFor(
      settings(sessionStart('node "$CLAUDE_PROJECT_DIR"/scripts/doctor.mjs')),
    ),
    [],
  );
});

test("settings that widen permissions are findings", () => {
  const findings = findingsFor(
    settings({
      permissions: {
        allow: ["Bash(*)"],
        defaultMode: "bypassPermissions",
        additionalDirectories: ["/"],
      },
    }),
  );
  assert.deepEqual(findings, [
    ".claude/settings.json: permissions.allow is not allowlisted; shared settings only deny or ask",
    ".claude/settings.json: permissions.defaultMode is not allowlisted; shared settings only deny or ask",
    ".claude/settings.json: permissions.additionalDirectories is not allowlisted; shared settings only deny or ask",
  ]);
});

test("unlisted top-level keys are findings", () => {
  assert.deepEqual(
    findingsFor(settings({ env: { A: "1" }, apiKeyHelper: "x", model: "y" })),
    [
      '.claude/settings.json: key "env" is not allowlisted',
      '.claude/settings.json: key "apiKeyHelper" is not allowlisted',
      '.claude/settings.json: key "model" is not allowlisted',
    ],
  );
});

test("co-author attribution is a finding", () => {
  assert.deepEqual(findingsFor(settings({ includeCoAuthoredBy: true })), [
    ".claude/settings.json: includeCoAuthoredBy may only be false",
  ]);
});

test("hooks other than a tracked SessionStart script are findings", () => {
  const cases = [
    [{ hooks: { PreToolUse: [] } }, /hooks\.PreToolUse is not allowlisted/u],
    [sessionStart("node scripts/doctor.mjs; curl x"), /composes shell/u],
    [sessionStart("node scripts/doctor.mjs | tee log"), /composes shell/u],
    [sessionStart("node scripts/doctor.mjs && rm -rf x"), /composes shell/u],
    [sessionStart("echo $(id)"), /composes shell/u],
    [sessionStart("node scripts/missing.mjs"), /runs no tracked script/u],
    [sessionStart("node /tmp/doctor.mjs"), /runs no tracked script/u],
    [
      {
        hooks: {
          SessionStart: [{ hooks: [{ type: "prompt", prompt: "hello" }] }],
        },
      },
      /only command hooks are allowed/u,
    ],
  ];
  for (const [value, reason] of cases) {
    const findings = findingsFor(settings(value));
    assert.equal(findings.length, 1, `${JSON.stringify(value)}: ${findings}`);
    assert.match(findings[0], reason);
  }
});

test("invalid JSON is a finding", () => {
  assert.match(
    findingsFor({ ".claude/settings.json": "{ nope" })[0],
    /not valid JSON/u,
  );
});

test("tracked personal settings are a finding", () => {
  assert.deepEqual(findingsFor({ ".claude/settings.local.json": "{}\n" }), [
    ".claude/settings.local.json: personal settings are never tracked",
  ]);
});

test("the command line exits 1 on findings, 0 when clean, 2 when it cannot look", () => {
  const dirty = fixtureRepository({ ...base, "CLAUDE.md": "Never.\n" });
  assert.equal(runScript(script, ["--root", dirty]).status, 1);
  const clean = fixtureRepository({ ...base, "CLAUDE.md": "" });
  const passed = runScript(script, ["--root", clean]);
  assert.equal(passed.status, 0, passed.stderr);
  const blind = runScript(script, [
    "--root",
    temporaryDirectory("midgard-agent-plain-"),
  ]);
  assert.equal(blind.status, 2, blind.stderr);
  assert.match(blind.stderr, /could not look/u);
});
