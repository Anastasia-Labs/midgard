import { existsSync } from "node:fs";
import { join } from "node:path";

import { deploymentManifestHubOraclePolicyId } from "@al-ft/midgard-core/deployment-manifest-identity";
import { EXPECTED_NETWORK_ID } from "@al-ft/midgard-core/deployment-profile";
import { buildFixtureTransaction } from "@al-ft/midgard-fault-proofs/test-support/canonical-block-evidence-fixture";
import { retainedTransactionFixture } from "@al-ft/midgard-fault-proofs/test-support/retained-transaction";
import { FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER } from "@al-ft/midgard-sdk/core";

import { journeyFamilyDirectory, readJourneyArtifact } from "./artifacts.js";
import { selectJourneyFixtures } from "./catalogue.js";
import { selectJourneyDeploymentSource } from "./deployment-source.js";
import { spendsOwnerOutput } from "./family-owner-requirement.js";
import type { JourneyFixture } from "./fixture.js";
import { createForcedTransactionJourneyFixture } from "./forced-order.js";
import { runAutonomousWatcherJourney } from "./journey-runner.js";
import {
  openAttachedJourneySession,
  openJourneySession,
} from "./journey-session.js";
import { proverDisputeTopUpBeforeFamily } from "./prover-dispute-top-up.js";
import { STACK_DA_REFUSED_CATEGORIES } from "./stack-da-publication.js";
import { fundStackLedgerOwner } from "./stack-ledger-owner.js";
import { verifiedPredecessorBeforeFamily } from "./stack-verified-predecessor.before-family.js";
import { checkStackVerifiedPredecessor } from "./stack-verified-predecessor.js";
import { withdrawalOwnerTopUpBeforeFamily } from "./withdrawal-owner-top-up.js";

const FORCED_INVALID_MARKED_VALID_DIR = "forced-invalid-marked-valid";

const buildInvalidMarkedValidFixture = (): JourneyFixture =>
  createForcedTransactionJourneyFixture(
    "zeroInput",
    () => ({
      transaction: buildFixtureTransaction({
        spendInputs: [],
        fee: 0n,
        networkId: 0n,
      }),
    }),
    {
      buildFault: async (input) => {
        const tx = buildFixtureTransaction({
          spendInputs: [],
          fee: 0n,
          networkId: EXPECTED_NETWORK_ID,
        });
        const block = await retainedTransactionFixture({
          canonicalTransactionCbor: tx.canonicalCbor,
          predecessor: input.predecessor,
          ledgerEntries: input.predecessor.ledgerEntries,
          operatorVkey: input.operatorVkey,
          endTime: input.endTime,
          source: {
            kind: "forced",
            orderKey: input.orderKey,
            verdict: "ForcedTxValid",
          },
        });
        if (block.replay.trace.verdict !== "rejected") {
          throw new Error(
            "invalid-marked-valid forced fault unexpectedly passed honest replay",
          );
        }
        return block;
      },
      buildSuccessor: async (input) => {
        const tx = buildFixtureTransaction({
          spendInputs: [],
          fee: 0n,
          networkId: EXPECTED_NETWORK_ID,
        });
        const block = await retainedTransactionFixture({
          canonicalTransactionCbor: tx.canonicalCbor,
          predecessor: input.predecessor,
          ledgerEntries: input.predecessor.ledgerEntries,
          operatorVkey: input.operatorVkey,
          endTime: input.endTime,
          source: {
            kind: "forced",
            orderKey: input.orderKey,
            verdict: { ForcedTxInvalid: { reason: "EmptyInputs" } },
          },
        });
        if (block.replay.trace.verdict !== "rejected") {
          throw new Error(
            "invalid-marked-valid honest successor unexpectedly passed transaction replay",
          );
        }
        return block;
      },
    },
  );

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

const main = async (): Promise<void> => {
  const source = selectJourneyDeploymentSource(process.env);
  if (source === undefined) {
    throw new Error(
      "Set MIDGARD_WATCHER_JOURNEY_STACK_CONFIG (+ operator-2 env), MIDGARD_WATCHER_JOURNEY_DEVNET_STACK_RUN_DIR or MIDGARD_WATCHER_JOURNEY_RUN_DIR before running watcher journeys.",
    );
  }
  const runForcedInvalid =
    process.env.MIDGARD_WATCHER_JOURNEY_INCLUDE_FORCED_INVALID !== "false";
  const forcedOnly =
    runForcedInvalid &&
    (process.env.MIDGARD_WATCHER_JOURNEY_FORCED_ONLY === "true" ||
      process.env.MIDGARD_WATCHER_JOURNEY_CATEGORIES?.trim() === "");
  const requestedCategories =
    process.env.MIDGARD_WATCHER_JOURNEY_CATEGORIES ??
    FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER.filter(
      (category) =>
        category !== "daHashPreimage" &&
        (source.mode !== "stack" || !STACK_DA_REFUSED_CATEGORIES.has(category)),
    ).join(",");
  const fixtures = forcedOnly ? [] : selectJourneyFixtures(requestedCategories);

  const session =
    source.mode === "devnet"
      ? await openJourneySession(source.runDirectory)
      : await source.open().then(({ context, attachment }) =>
          openAttachedJourneySession(context, {
            ...attachment,
            families: fixtures,
          }),
        );

  try {
    const hubOraclePolicyId = deploymentManifestHubOraclePolicyId(
      session.context.deployment.manifest,
    );
    if (session.mode === "attached" && fixtures.length > 0) {
      await fundStackLedgerOwner(session, {
        category: fixtures[0]!.category,
        onStage: (name) => console.info(`Ledger-owner funding: ${name}`),
      });
    }

    const prepareBeforeFamily = async (
      fixture: JourneyFixture,
      familyDirectory = journeyFamilyDirectory(
        session.context.runDirectory,
        fixture.category,
      ),
    ) => {
      await session.familyUnwound();
      const onStage = (name: string) =>
        console.info(`Before ${fixture.category}: ${name}`);
      await proverDisputeTopUpBeforeFamily(session, {
        category: fixture.category,
        onStage,
      });
      if (source.mode !== "stack" && !spendsOwnerOutput(fixture.category)) {
        return;
      }
      await verifiedPredecessorBeforeFamily({
        familyDirectory,
        isClosed: session.isClosed,
        close: session.close,
        checkPredecessor: async ({ heal }) => {
          if (session.mode === "attached") {
            await checkStackVerifiedPredecessor(session, {
              category: fixture.category,
              heal,
              onStage,
            });
          }
        },
        checkFunding: () =>
          withdrawalOwnerTopUpBeforeFamily(session, {
            category: fixture.category,
            onStage,
          }),
        onStage,
      });
    };

    for (const [index, fixture] of fixtures.entries()) {
      const resultPath = join(
        journeyFamilyDirectory(session.context.runDirectory, fixture.category),
        "result.json",
      );
      if (await isCompletedForDeployment(resultPath, hubOraclePolicyId)) {
        console.info(
          `Skipping already-completed family journey ${fixture.category} (${resultPath})`,
        );
        continue;
      }
      await prepareBeforeFamily(fixture);
      const isLast = !runForcedInvalid && index === fixtures.length - 1;
      await runAutonomousWatcherJourney(session.context.runDirectory, fixture, {
        session,
        waitForAnchors: isLast,
      });
    }

    if (runForcedInvalid) {
      const forcedDir = join(
        session.context.runDirectory,
        "work/journeys",
        FORCED_INVALID_MARKED_VALID_DIR,
      );
      const forcedResultPath = join(forcedDir, "result.json");
      if (
        !(await isCompletedForDeployment(forcedResultPath, hubOraclePolicyId))
      ) {
        const forcedFixture = buildInvalidMarkedValidFixture();
        await prepareBeforeFamily(forcedFixture, forcedDir);
        await runAutonomousWatcherJourney(
          session.context.runDirectory,
          forcedFixture,
          {
            session,
            waitForAnchors: true,
            directoryName: FORCED_INVALID_MARKED_VALID_DIR,
          },
        );
      }
    }

    if (session.mode === "attached") {
      const resumed = await session.operator2.resume();
      if (resumed !== undefined)
        console.info(`Operator-2's node came back: ${resumed.terminal}`);
    }
  } finally {
    await session.close();
  }
};

await main();
