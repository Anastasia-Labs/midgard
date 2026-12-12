import { Effect, FiberRef } from "effect";

import { type NodeConfigDep } from "../services/index.js";
import type { NativeMpfWorkerPortClient } from "../services/mpf-native-owner/client.js";

export type MpfScratchBuild = "insert" | "fromlist";
type ScratchOwner = Pick<NativeMpfWorkerPortClient, "buildScratchRoot">;
type ScratchRuntime = {
  readonly mode: MpfScratchBuild;
  readonly owner?: ScratchOwner;
};

let defaultBuild: MpfScratchBuild = "fromlist";
export const setMpfScratchBuild = (mode: MpfScratchBuild): void => {
  defaultBuild = mode;
};
export const getMpfScratchBuild = (): MpfScratchBuild => defaultBuild;

// A commit's parallel root builders share its port. Landing and replay can
// run in the same process, including after that port has been closed.
const commitRuntime = FiberRef.unsafeMake<ScratchRuntime | undefined>(
  undefined,
);
export const currentScratchRuntime: Effect.Effect<ScratchRuntime> = Effect.map(
  FiberRef.get(commitRuntime),
  (runtime) => runtime ?? { mode: defaultBuild },
);

export const configureCommitMpfRuntime = (
  nodeConfig: Pick<NodeConfigDep, "MPF_SCRATCH_BUILD">,
  owner: ScratchOwner,
) =>
  Effect.locallyScoped(
    commitRuntime,
    nodeConfig.MPF_SCRATCH_BUILD === "fromlist"
      ? { mode: "fromlist", owner }
      : { mode: "insert" },
  );
