import {
  IGNORED_PATHS,
  matchesAny,
  workflowText,
  workspacePackages,
} from "./derive.mjs";
import {
  demoChecks,
  fullRunPaths,
  plutarchChecks,
  validatorPublicationSizeCheck,
  VERIFICATION_ONLY,
} from "./registry.demo-checks.mjs";
import {
  goldenChecks,
  independentChecks,
  toolingChecks,
} from "./registry.tooling-checks.mjs";
import { readRuntimeWorkflow, sdkLaneMatches } from "./runtime-owner.mjs";

// The registry, in run order: cheap and independent first, then builds, then
// the checks that consume what the builds produced.
export const buildRegistry = (root) => {
  const packages = workspacePackages(root);
  const ciText = workflowText(root);
  const runtimeWorkflow = readRuntimeWorkflow(root);
  const demo = demoChecks(root, packages);
  const [plutarchTests, plutarchBlueprint] = plutarchChecks();
  const checks = [
    ...toolingChecks(root),
    demo.format,
    demo.lint,
    demo.build,
    demo.typecheck,
    demo.boundary,
    ...goldenChecks(root, packages, ciText),
    plutarchTests,
    plutarchBlueprint,
    validatorPublicationSizeCheck(ciText),
    ...independentChecks(),
    demo.test,
    demo.testDb,
  ].map((check) => ({
    triggers: [],
    capabilities: [],
    warnOnly: false,
    prePush: false,
    always: false,
    ...check,
  }));
  const ids = new Set();
  for (const check of checks) {
    if (ids.has(check.id)) {
      throw new Error(`duplicate preflight check id '${check.id}'`);
    }
    ids.add(check.id);
  }
  return {
    checks,
    fullRun: fullRunPaths(root),
    packages,
    runtimeWorkflow,
    sdkLane: sdkLaneMatches(root),
  };
};

// Which checks a change selects. `changed` is repository-relative paths.
// Returns the selected checks with the paths that selected each, the reasons a
// full run was forced, and the changed paths no check covers.
export const selectChecks = (
  registry,
  changed,
  { full = false, fullReasons = [], prePush = false } = {},
) => {
  const relevant = changed.filter((path) => !IGNORED_PATHS.includes(path));
  const reasons = [
    ...fullReasons,
    ...relevant
      .filter(
        (path) =>
          matchesAny(path, registry.fullRun) &&
          !matchesAny(path, VERIFICATION_ONLY),
      )
      .map((path) => `${path} is a full-run path`),
  ];
  const isFull = full || reasons.length > 0;
  const selected = [];
  const covered = new Set();
  for (const check of registry.checks) {
    const matched = relevant.filter((path) => matchesAny(path, check.triggers));
    if (!check.always) {
      for (const path of matched) {
        covered.add(path);
      }
    }
    if (prePush && !check.prePush) {
      continue;
    }
    if (check.always || isFull || matched.length > 0) {
      selected.push({ check, matched });
    }
  }
  return {
    full: isFull,
    fullReasons: reasons,
    selected,
    uncovered: relevant.filter((path) => !covered.has(path)),
  };
};
