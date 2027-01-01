import type { NativeMpfOwnerClient } from "@al-ft/midgard-mpf-native";
import { Effect, FiberRef } from "effect";

import { type NodeConfigDep } from "../services/index.js";

export type MpfScratchBuild = "insert" | "fromlist";
type ScratchOwner = Pick<NativeMpfOwnerClient, "buildScratchRoot">;
type ScratchRuntime = {
  readonly mode: MpfScratchBuild;
  readonly build?: NonNullable<ScratchOwner["buildScratchRoot"]>;
};

let defaultBuild: MpfScratchBuild = "fromlist";
export const setMpfScratchBuild = (mode: MpfScratchBuild): void => {
  defaultBuild = mode;
};
export const getMpfScratchBuild = (): MpfScratchBuild => defaultBuild;

// A commit's parallel root builders share its port. Landing and replay can
// run in the same process, including after that port has been closed.
const scratchRuntime = FiberRef.unsafeMake<ScratchRuntime | undefined>(
  undefined,
);
export const currentScratchRuntime: Effect.Effect<ScratchRuntime> = Effect.map(
  FiberRef.get(scratchRuntime),
  (runtime) => runtime ?? { mode: defaultBuild },
);

export const configureMpfScratch = (
  nodeConfig: Pick<NodeConfigDep, "MPF_SCRATCH_BUILD">,
  owner: ScratchOwner | undefined,
) => {
  const mode = nodeConfig.MPF_SCRATCH_BUILD;
  const build = mode === "fromlist" && owner?.buildScratchRoot?.bind(owner);
  return Effect.locallyScoped(
    scratchRuntime,
    build ? { mode, build } : { mode },
  );
};
