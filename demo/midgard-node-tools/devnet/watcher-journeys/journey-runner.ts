import { existsSync } from "node:fs";
import { join } from "node:path";

import { deploymentManifestHubOraclePolicyId } from "@al-ft/midgard-core/deployment-manifest-identity";

import { journeyFamilyDirectory, readJourneyArtifact } from "./artifacts.js";
import type { JourneyFixture } from "./fixture.js";
import { runAutonomousWatcherJourney } from "./journey-runner.run-autonomous-watcher-journey.js";
import { finalizeJourneyCampaign } from "./journey-runner.run-journey.js";
import type {
  AttachedJourneySession,
  JourneySession,
} from "./journey-session.types.js";

const isCompletedForDeployment = async (
  resultPath: string,
  hubOraclePolicyId: string,
): Promise<boolean> => {
  if (!existsSync(resultPath)) return false;
  try {
    const result = await readJourneyArtifact<{
      readonly status?: unknown;
      readonly executionPolicy?: unknown;
      readonly hubOraclePolicyId?: unknown;
      readonly completion?: unknown;
    }>(resultPath);
    return (
      result.status === "passed" &&
      result.executionPolicy === "authenticated-inclusion" &&
      result.hubOraclePolicyId === hubOraclePolicyId &&
      result.completion !== undefined
    );
  } catch {
    return false;
  }
};

/** A passed result releases the family slot. Only authenticated stamps complete the campaign. */
export const runJourneyCampaign = async (
  session: JourneySession | AttachedJourneySession,
  fixtures: readonly JourneyFixture[],
  prepareBeforeFamily: (
    fixture: JourneyFixture,
    directory: string,
  ) => Promise<void>,
  forced?: { fixture: JourneyFixture; directoryName: string },
) => {
  const hubOraclePolicyId = deploymentManifestHubOraclePolicyId(
    session.context.deployment.manifest,
  );
  const families: { fixture: JourneyFixture; directoryName?: string }[] =
    fixtures.map((fixture) => ({ fixture }));
  if (forced) families.push(forced);
  for (const { fixture, directoryName } of families) {
    const directory = journeyFamilyDirectory(
      session.context.runDirectory,
      directoryName ?? fixture.category,
    );
    const resultPath = join(directory, "result.json");
    if (await isCompletedForDeployment(resultPath, hubOraclePolicyId)) {
      console.info(
        `Skipping already-completed family journey ${directoryName ?? fixture.category} (${resultPath})`,
      );
      continue;
    }
    await prepareBeforeFamily(fixture, directory);
    await runAutonomousWatcherJourney(session.context.runDirectory, fixture, {
      session,
      waitForAnchors: false,
      directoryName,
    });
  }
  if (families.length > 0)
    await finalizeJourneyCampaign(session, families[0]!.fixture);
};
