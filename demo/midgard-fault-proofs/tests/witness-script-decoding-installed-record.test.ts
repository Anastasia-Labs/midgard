/**
 * The script-decode record through the watcher's installed application:
 * the committed block's undecodable Plutus item is detected by the
 * watcher's classifier, and the admitted runner, funded by the prover
 * wallet, records the decode and convicts, turn by turn, from the chain,
 * with no proof material prepared outside it.
 */
import { describe, expect, it, vi } from "vitest";

const hooks = vi.hoisted(() => ({
  binding: undefined as unknown,
  authority: undefined as unknown,
}));
vi.mock("../src/workflow/deployment-manifest-binding.js", async (load) =>
  (await import("./support/installed-application-mocks.js")).mockBinding(
    await load(),
    hooks,
  ),
);
vi.mock("../src/workflow/family-l1-observation.js", async (load) =>
  (await import("./support/installed-application-mocks.js")).mockObservation(
    await load(),
    hooks,
  ),
);

import {
  INSTALLED_WITNESS as WITNESS,
  runInstalled,
} from "./support/script-decode-installed-run.js";
import { undecodablePlutusShape } from "./witness-script-decoding-lifecycle.scan-honest-accepted-to-close.js";

describe("script-decode record through the installed watcher application", () => {
  it("convicts an accepted undecodable Plutus witness from detection, recording it in the workflow", async () => {
    const run = await runInstalled(
      { ...WITNESS, nativeTx: () => undecodablePlutusShape().nativeTx },
      hooks,
    );
    expect(run.convicted).toBe(true);
    // A run that spins fails on this timeout.
  }, 180_000);
});
