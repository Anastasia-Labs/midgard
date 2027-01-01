import { dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";

import { checkBlueprintStamp } from "../scripts/lib/blueprint-stamp.mjs";
import { runOncePerVitestInstance, withBuildLock } from "./build-lock.js";

const repositoryRoot = resolve(
  dirname(fileURLToPath(import.meta.url)),
  "../..",
);

/**
 * Vitest global setup for every package whose suites read the compiled
 * blueprint. A blueprint built from other sources turns every result that
 * touches a script hash or a budget into noise, so the setup makes sure the
 * default blueprint describes this tree before any file starts.
 *
 * A missing or stale default blueprint is resolved the way `contrib test`
 * prepares one (`requireBlueprint` in `scripts/contrib/blueprint.mjs`): copied
 * from another checkout whose build record names identical inputs, or refused
 * with the explicit `deployment:build` command so a Vitest run never appears
 * hung while compiling Haskell contracts.
 *
 * `MIDGARD_REAL_BLUEPRINT_PATH` names a blueprint explicitly, so it must exist
 * and be fresh; a stale or missing override is always refused.
 *
 * @returns {{ action: "run" } | { action: "require", reason: string } | { action: "refuse", message: string }}
 */
export const blueprintStampDecision = ({ env = process.env, root } = {}) => {
  const override = env.MIDGARD_REAL_BLUEPRINT_PATH;
  const verdict = checkBlueprintStamp({
    ...(root === undefined ? {} : { root }),
    ...(override === undefined ? {} : { blueprintPath: resolve(override) }),
  });
  if (verdict.status === "fresh") return { action: "run" };
  if (override === undefined && verdict.status !== "unknown")
    return { action: "require", reason: verdict.detail };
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

/**
 * Makes the default blueprint of `root` ready via `requireBlueprint` under a
 * lock in `onchain/plutarch/build/` so concurrent Vitest processes do not race
 * while copying from another checkout.
 */
export const ensureBlueprintReady = async ({
  root = repositoryRoot,
  reason,
  requireOptions,
  log = (line) => process.stderr.write(`${line}\n`),
  timeoutMs = 60_000,
} = {}) => {
  const fresh = () => checkBlueprintStamp({ root }).status === "fresh";
  await withBuildLock(
    {
      lock: resolve(root, "onchain/plutarch/build/default-blueprint.lock"),
      ready: fresh,
      timeoutMs,
    },
    async () => {
      const { requireBlueprint } = await import(
        "../../scripts/contrib/blueprint.mjs"
      );
      const result = requireBlueprint(root, requireOptions);
      if (result.action === "copied") {
        log(
          `[blueprint-stamp] ${reason ? `${reason}; ` : ""}copied a fresh blueprint from ${result.from}`,
        );
      }
    },
  );
  if (!fresh())
    throw new Error(
      `[blueprint-stamp] blueprint is still stale: ${checkBlueprintStamp({ root }).detail}`,
    );
};

export const verifyBlueprintStamp = async ({
  root = repositoryRoot,
  env = process.env,
  requireOptions,
  log,
  timeoutMs,
} = {}) => {
  const decision = blueprintStampDecision({ root, env });
  if (decision.action === "refuse") throw new Error(decision.message);
  if (decision.action === "require") {
    await ensureBlueprintReady({
      root,
      reason: decision.reason,
      requireOptions,
      ...(log === undefined ? {} : { log }),
      ...(timeoutMs === undefined ? {} : { timeoutMs }),
    });
  }
};

const ONCE = Symbol.for("@al-ft/midgard-test-support/blueprint-stamp-setup");

export default function setup(project) {
  const override = process.env.MIDGARD_REAL_BLUEPRINT_PATH;
  const key = JSON.stringify([
    repositoryRoot,
    override === undefined ? null : resolve(override),
  ]);
  return runOncePerVitestInstance({
    symbol: ONCE,
    project,
    key,
    run: () => verifyBlueprintStamp(),
  });
}
