import { dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";

import { checkBlueprintStamp } from "../scripts/lib/blueprint-stamp.mjs";
import { plutarchCompilerCheck } from "../../scripts/lib/plutarch.mjs";
import { withBuildLock } from "./build-lock.js";

const repositoryRoot = resolve(
  dirname(fileURLToPath(import.meta.url)),
  "../..",
);

/**
 * Vitest global setup for every package whose suites read the compiled
 * blueprint. A blueprint built from other sources turns every result that
 * touches a script hash or a budget into noise (the 2026-09 stale-blueprint
 * incident surfaced as 864 unrelated reds), so the setup makes the default
 * blueprint describe this tree before any file starts.
 *
 * A missing or stale default blueprint is rebuilt the way `contrib test`
 * prepares one (`scripts/contrib/blueprint.mjs`): copied from a checkout whose
 * build record names identical inputs, else built with `deployment:build` for
 * the selected profile. The run is refused only when it cannot be rebuilt:
 * the pinned compiler is unavailable, or the stamp cannot be judged.
 *
 * `MIDGARD_REAL_BLUEPRINT_PATH` names a blueprint explicitly, so it must exist
 * and be fresh: its build record must name this tree's sources (the
 * interactive-emulator build writes one).
 * A named blueprint is never rebuilt; it is refused.
 *
 * @returns {{ action: "run" } | { action: "rebuild", reason: string } | { action: "refuse", message: string }}
 */
export const blueprintStampDecision = ({ env = process.env, root } = {}) => {
  const override = env.MIDGARD_REAL_BLUEPRINT_PATH;
  const verdict = checkBlueprintStamp({
    ...(root === undefined ? {} : { root }),
    ...(override === undefined ? {} : { blueprintPath: resolve(override) }),
  });
  if (verdict.status === "fresh") return { action: "run" };
  if (override === undefined && verdict.status !== "unknown")
    return { action: "rebuild", reason: verdict.detail };
  return {
    action: "refuse",
    message: [
      `[blueprint-stamp] ${verdict.detail}`,
      ...(override === undefined
        ? []
        : [`(named by MIDGARD_REAL_BLUEPRINT_PATH=${override})`]),
      ...(verdict.fix === null ? [] : [`Rebuild it: ${verdict.fix}`]),
    ].join("\n"),
  };
};

/** The default build: `contrib`'s, loaded only when a rebuild is due. */
const contribEnsureBlueprint = async (root, { build }) => {
  const { deploymentBuild, ensureBlueprint } = await import(
    "../../scripts/contrib/blueprint.mjs"
  );
  return ensureBlueprint(root, {
    build: (...args) => build(deploymentBuild, ...args),
  });
};

/**
 * Makes the default blueprint of `root` fresh: one process rebuilds it under
 * a lock in `onchain/plutarch/build/`, and every other run that needs it waits
 * for that build and then reads the result. Copying needs no compiler; a
 * build is refused, with the reason, when the compiler is unavailable.
 */
export const rebuildBlueprint = async ({
  root = repositoryRoot,
  reason,
  ensure = contribEnsureBlueprint,
  compiler = plutarchCompilerCheck,
  log = (line) => process.stderr.write(`${line}\n`),
  timeoutMs = 1_800_000,
}) => {
  const fresh = () => checkBlueprintStamp({ root }).status === "fresh";
  await withBuildLock(
    {
      lock: resolve(root, "onchain/plutarch/build/default-blueprint.lock"),
      ready: fresh,
      timeoutMs,
    },
    async () => {
      log(`[blueprint-stamp] ${reason}; rebuilding it before the run`);
      const result = await ensure(root, {
        build: (deploymentBuild, ...args) => {
          try {
            compiler();
          } catch (cause) {
            throw new Error(
              `[blueprint-stamp] ${reason}\nIt cannot be rebuilt: the pinned compiler is unavailable (${cause instanceof Error ? cause.message : String(cause)})`,
              { cause },
            );
          }
          return deploymentBuild(...args);
        },
      });
      log(
        result.action === "copied"
          ? `[blueprint-stamp] copied a fresh blueprint from ${result.from}`
          : `[blueprint-stamp] rebuilt the ${String(result.profile)} blueprint (log: ${String(result.logPath)})`,
      );
    },
  );
  if (!fresh())
    throw new Error(
      `[blueprint-stamp] the rebuild left a stale blueprint: ${checkBlueprintStamp({ root }).detail}`,
    );
};

/**
 * Vitest runs `globalSetup` once per project in a multi-project config, each
 * through its own module runner in the same process. Deduplicate verification
 * per process keyed by `(root, blueprint override)` so multi-project runs do
 * not re-hash `onchain/plutarch` repeatedly.
 */
const ONCE = Symbol.for("@al-ft/midgard-test-support/blueprint-stamp-setup");

const verifyBlueprintStamp = async () => {
  const decision = blueprintStampDecision();
  if (decision.action === "refuse") throw new Error(decision.message);
  if (decision.action === "rebuild")
    await rebuildBlueprint({ reason: decision.reason });
};

export default function setup(project) {
  const scope = project?.vitest;
  if (scope === undefined || scope === null || typeof scope !== "object") {
    return verifyBlueprintStamp();
  }
  const override = process.env.MIDGARD_REAL_BLUEPRINT_PATH;
  const key = JSON.stringify([
    repositoryRoot,
    override === undefined ? null : resolve(override),
  ]);
  const byVitest = (globalThis[ONCE] ??= new WeakMap());
  let runs = byVitest.get(scope);
  if (runs === undefined) {
    runs = new Map();
    byVitest.set(scope, runs);
  }
  let pending = runs.get(key);
  if (pending === undefined) {
    pending = verifyBlueprintStamp();
    runs.set(key, pending);
    project.onTestsRerun?.(() => verifyBlueprintStamp());
  }
  return pending;
}
