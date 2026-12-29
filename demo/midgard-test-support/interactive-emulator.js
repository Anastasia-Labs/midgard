import { spawnSync } from "node:child_process";
import {
  existsSync,
  mkdirSync,
  readFileSync,
  rmSync,
  writeFileSync,
} from "node:fs";
import { dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";

import {
  generateProfiles,
  profileDigest,
  readProfiles,
} from "../scripts/deployment-profiles.mjs";
import {
  blueprintHash,
  blueprintSourceHash,
  buildRecordPath,
  checkBlueprintStamp,
} from "../scripts/lib/blueprint-stamp.mjs";
import { plutarchExporterBinary } from "../../scripts/lib/plutarch.mjs";
import { withBuildLock } from "./build-lock.js";

const root = resolve(dirname(fileURLToPath(import.meta.url)), "../..");
const profilesModule = resolve(
  root,
  "demo/midgard-core/src/generated-deployment-profiles.ts",
);

/**
 * Per-process deduplication for profile blueprint setups, keyed by profile,
 * output directory, and prebuilt enforcement mode so multi-project Vitest
 * configs validate each distinct profile once per run.
 */
const ONCE = Symbol.for(
  "@al-ft/midgard-test-support/emulator-profile-blueprint",
);

/**
 * One emulator-only profile's separately stamped blueprint, built under
 * `onchain/plutarch/build/<directory>/plutus.json`, and the Vitest pieces that
 * select it: a plugin that selects the matching TypeScript profile inside the
 * project's module graph, the same selection as a workspace-bundle source
 * transform, and a global setup that builds (or admits) the blueprint. The
 * checkout's selected profile and default blueprint never change.
 */
export const emulatorProfileBlueprint = (profileName, directory) => {
  const blueprintPath = resolve(
    root,
    `onchain/plutarch/build/${directory}/plutus.json`,
  );

  const name = `midgard-${directory}-profile`;

  /** The generated profiles module with this profile selected; undefined for
   * any other file. */
  const selectProfile = (code, id) => {
    if (id !== profilesModule) return undefined;
    for (const [exportName, table] of [
      ["SELECTED_DEPLOYMENT_PROFILE", "DEPLOYMENT_PROFILES"],
      ["SELECTED_DEPLOYMENT_PROFILE_DIGEST", "DEPLOYMENT_PROFILE_DIGESTS"],
    ]) {
      const pattern = new RegExp(`export const ${exportName} =[^;]+;`);
      if (!pattern.test(code))
        throw new Error(`Missing generated ${exportName}`);
      code = code.replace(
        pattern,
        `export const ${exportName} = ${table}["${profileName}"];`,
      );
    }
    return code;
  };

  /** Select the profile only inside this Vitest project's module graph. */
  const plugin = () => ({
    name,
    transform(code, id) {
      const selected = selectProfile(code, id);
      return selected === undefined ? null : { code: selected, map: null };
    },
  });

  /** The same selection for the workspace bundle (`workspaceBundleProjects`),
   * keyed by this module's text and the profile it selects. */
  const sourceTransform = {
    name,
    options: { profileName, directory },
    modules: [import.meta.url],
    transform: selectProfile,
  };

  /** Why the cached blueprint cannot be used, or undefined when it can. */
  const staleness = () => {
    const verdict = checkBlueprintStamp({ blueprintPath });
    if (verdict.status !== "fresh") return verdict.detail;
    const record = JSON.parse(
      readFileSync(buildRecordPath(blueprintPath), "utf8"),
    );
    if (record.profileDigest !== profileDigest(readProfiles()[profileName]))
      return `${blueprintPath} was built for another ${profileName} profile`;
    return undefined;
  };

  const fresh = () => staleness() === undefined;

  /** Cached separately: never changes the live-testing blueprint or selected source profile. */
  const runSetup = async (requirePrebuilt) => {
    // A stamp alone cannot prove generated constants agree with their producer.
    await generateProfiles("preprod-testing", true);
    if (requirePrebuilt) {
      const reason = staleness();
      if (reason !== undefined)
        throw new Error(
          `MIDGARD_REQUIRE_PREBUILT_BLUEPRINTS=1 forbids rebuilding the ${directory.replaceAll("-", " ")} blueprint, and the prebuilt one is unusable: ${reason}`,
        );
      return;
    }
    await withBuildLock(
      {
        lock: `${blueprintPath}.lock`,
        ready: fresh,
        timeoutMs: 600_000,
      },
      () => {
        const profile = readProfiles()[profileName];
        const sourceHash = blueprintSourceHash(root);
        const recordPath = buildRecordPath(blueprintPath);
        if (existsSync(recordPath)) rmSync(recordPath);
        mkdirSync(dirname(blueprintPath), { recursive: true });
        const result = spawnSync(
          plutarchExporterBinary({ root }),
          ["--profile", profileName, blueprintPath],
          {
            cwd: resolve(root, "onchain/plutarch"),
            stdio: "inherit",
          },
        );
        if (result.error) throw result.error;
        if (result.status !== 0)
          throw new Error(
            `${profileName} emulator blueprint build failed (${result.status})`,
          );
        writeFileSync(
          recordPath,
          JSON.stringify(
            {
              profile,
              profileDigest: profileDigest(profile),
              blueprintHash: blueprintHash(blueprintPath),
              sourceHash,
            },
            null,
            2,
          ) + "\n",
        );
        if (!fresh())
          throw new Error(
            `${profileName} emulator blueprint changed during its build`,
          );
      },
    );
  };

  const setup = (project) => {
    const requirePrebuilt = prebuiltBlueprintsRequired();
    const scope = project?.vitest;
    if (scope === undefined || scope === null || typeof scope !== "object") {
      return runSetup(requirePrebuilt);
    }
    const key = JSON.stringify([root, profileName, directory, requirePrebuilt]);
    const byVitest = (globalThis[ONCE] ??= new WeakMap());
    let runs = byVitest.get(scope);
    if (runs === undefined) {
      runs = new Map();
      byVitest.set(scope, runs);
    }
    let pending = runs.get(key);
    if (pending === undefined) {
      pending = runSetup(requirePrebuilt);
      runs.set(key, pending);
      project.onTestsRerun?.(() => runSetup(prebuiltBlueprintsRequired()));
    }
    return pending;
  };

  return {
    profile: profileName,
    blueprint: blueprintPath,
    plugin,
    sourceTransform,
    setup,
  };
};

/**
 * Set where an earlier job built the blueprint (CI's `test-blueprints`), so a
 * stale or mismatched copy fails the run instead of being rebuilt in place.
 */
const prebuiltBlueprintsRequired = () =>
  process.env.MIDGARD_REQUIRE_PREBUILT_BLUEPRINTS === "1";

const interactive = emulatorProfileBlueprint(
  "preprod-emulator-testing",
  "interactive-emulator",
);
export const interactiveEmulatorProfile = interactive.profile;
export const interactiveEmulatorBlueprint = interactive.blueprint;
export const interactiveEmulatorSetup = fileURLToPath(import.meta.url);
export const interactiveEmulatorPlugin = interactive.plugin;
export const interactiveEmulatorSourceTransform = interactive.sourceTransform;

export default interactive.setup;

// CLI: `node demo/midgard-test-support/interactive-emulator.js` builds the
// blueprint, or leaves a fresh one in place, outside Vitest.
if (
  process.argv[1] !== undefined &&
  resolve(process.argv[1]) === fileURLToPath(import.meta.url)
)
  await interactive.setup();
