import type { JourneyFixture } from "./fixture.js";

export const WATCHER_LAUNCH_TIMEOUT_MS = 1_800_000;

export type JourneyExecution = {
  fixture: JourneyFixture;
  waitForAnchors: boolean;
  /** Optional subdirectory name under `work/journeys` (defaults to the fixture category). */
  directoryName?: string;
};
