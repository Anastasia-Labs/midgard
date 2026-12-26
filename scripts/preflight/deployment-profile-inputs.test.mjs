import assert from "node:assert/strict";
import {
  mkdirSync,
  mkdtempSync,
  readFileSync,
  rmSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join, resolve } from "node:path";
import { test } from "node:test";
import { fileURLToPath } from "node:url";

import { loadYaml } from "../ci/lint-workflows.mjs";
import { matchesFilter } from "../ci/workflow-path-filters.mjs";
import {
  DEPLOYMENT_PROFILE_GENERATOR,
  deploymentProfileInputs,
  matchesAny,
} from "./derive.mjs";
import { fullRunPaths } from "./registry.demo-checks.mjs";

const root = resolve(dirname(fileURLToPath(import.meta.url)), "../..");
const yaml = loadYaml(root);

const plutarchCiPaths = () => {
  const { on } = yaml.parse(
    readFileSync(resolve(root, ".github/workflows/plutarch-ci.yml"), "utf8"),
  );
  return { push: on.push.paths, pull_request: on.pull_request.paths };
};

test("a module the profile generator imports is a full-run input without a list edit", () => {
  const fixture = mkdtempSync(join(tmpdir(), "deployment-profile-inputs-"));
  try {
    const write = (path, source) => {
      mkdirSync(dirname(join(fixture, path)), { recursive: true });
      writeFileSync(join(fixture, path), source);
    };
    write(
      DEPLOYMENT_PROFILE_GENERATOR,
      'import { x } from "./deployment-profile-x.mjs";\n',
    );
    write(
      "demo/scripts/deployment-profile-x.mjs",
      'export { x } from "./lib/profile-helper.mjs";\n',
    );
    write("demo/scripts/lib/profile-helper.mjs", "export const x = 1;\n");
    const inputs = deploymentProfileInputs(fixture);
    assert.deepEqual(inputs, [
      DEPLOYMENT_PROFILE_GENERATOR,
      "demo/scripts/deployment-profile-x.mjs",
      "demo/scripts/lib/profile-helper.mjs",
    ]);
    const fullRun = fullRunPaths(fixture);
    for (const path of inputs) assert.ok(matchesAny(path, fullRun), path);
  } finally {
    rmSync(fixture, { recursive: true, force: true });
  }
});

test(
  "Plutarch CI runs for every deployment-profile input and any new profile module",
  {
    skip: yaml === undefined && "install demo dependencies to parse workflows",
  },
  () => {
    for (const [event, paths] of Object.entries(plutarchCiPaths()))
      for (const path of [
        ...deploymentProfileInputs(root),
        "demo/scripts/deployment-profile-new.mjs",
      ])
        assert.ok(matchesFilter(paths, path), `${event}: ${path}`);
  },
);
