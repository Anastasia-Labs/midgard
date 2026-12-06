import type { JourneyFixture } from "./fixture.js";
import { runJourney } from "./journey-runner.run-journey.js";
import { openJourneySession } from "./journey-session.open-journey-session.js";
import {
  type AttachedJourneySession,
  type JourneySession,
} from "./journey-session.types.js";

/**
 * One process-driven acceptance path for every non-interactive family, run
 * as one family of its session (`runFamily`): a failure, or the end of the
 * family's time limit `limit`, stops the family's work and closes the
 * session before this returns. `afterJourney` runs inside the family's run,
 * once its journey has passed. `excludingLimit` runs the family's
 * correction with its time limit paused (`journeyFamilyDeadline`).
 */
export const runAutonomousWatcherJourney = async (
  runDirectory: string,
  fixture: JourneyFixture,
  options: {
    waitForAnchors?: boolean;
    directoryName?: string;
    session?: JourneySession | AttachedJourneySession;
    limit?: AbortSignal;
    excludingLimit?<T>(work: () => Promise<T>): Promise<T>;
    afterJourney?(): Promise<unknown>;
  } = {},
) => {
  const session = options.session ?? (await openJourneySession(runDirectory));
  try {
    await session.runFamily(async (signal) => {
      await runJourney(
        runDirectory,
        {
          fixture,
          waitForAnchors: options.waitForAnchors ?? true,
          ...(options.directoryName === undefined
            ? {}
            : { directoryName: options.directoryName }),
        },
        session,
        signal,
        options.excludingLimit,
      );
      await options.afterJourney?.();
    }, options.limit);
  } finally {
    if (options.session === undefined) await session.close();
  }
};
