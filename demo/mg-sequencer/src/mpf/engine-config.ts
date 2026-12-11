/**
 * Process-wide MPF configuration for scratch trie construction.
 */

import { Effect } from "effect";

import { type NodeConfigDep } from "../services/index.js";
import { type MpfError } from "./errors.js";

export type MpfScratchBuild = "insert" | "fromlist";

export type MpfPathHydrationMode = "whole_block" | "chunked" | "chunked_arena";

export type MpfPathHydrationConfig = {
  readonly mode: MpfPathHydrationMode;
  readonly chunkOps: number;
  readonly retainDepth: number;
};

let configuredMpfScratchBuild: MpfScratchBuild = "fromlist";

let configuredMpfPathHydration: MpfPathHydrationConfig = {
  mode: "whole_block",
  chunkOps: 512,
  retainDepth: 2,
};

export const setMpfScratchBuild = (mode: MpfScratchBuild): void => {
  configuredMpfScratchBuild = mode;
};

export const getMpfScratchBuild = (): MpfScratchBuild =>
  configuredMpfScratchBuild;

export const configureMpfPathHydration = ({
  mode,
  chunkOps,
  retainDepth,
}: MpfPathHydrationConfig): void => {
  if (!Number.isSafeInteger(chunkOps) || chunkOps <= 0) {
    throw new Error("MPF hydration chunk ops must be a positive safe integer");
  }
  if (
    !Number.isSafeInteger(retainDepth) ||
    retainDepth < 0 ||
    retainDepth > 8
  ) {
    throw new Error("MPF retained hydration depth must be between 0 and 8");
  }
  configuredMpfPathHydration = { mode, chunkOps, retainDepth };
};

export const getMpfPathHydrationConfig = (): MpfPathHydrationConfig => ({
  ...configuredMpfPathHydration,
});

export const configureCommitMpfRuntime = (
  nodeConfig: Pick<NodeConfigDep, "MPF_SCRATCH_BUILD">,
): Effect.Effect<void, MpfError> =>
  Effect.sync(() => {
    setMpfScratchBuild(nodeConfig.MPF_SCRATCH_BUILD);
  });
