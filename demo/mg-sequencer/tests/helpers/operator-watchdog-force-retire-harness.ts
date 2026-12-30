/**
 * Shared node harness and fixture economics for the operator watchdog
 * forced-retirement emulator suites.
 */
import { SqlClient } from "@effect/sql";
import { generateSeedPhrase, walletFromSeed } from "@lucid-evolution/lucid";
import { Effect, Layer } from "effect";

import { listSlotAwareDueWork } from "../../src/fibers/slot-aware-due-work.js";
import { NodeConfig } from "../../src/services/config.make-config.js";
import { Database } from "../../src/services/database.js";
import { Globals } from "../../src/services/globals.globals.js";
import type { IntentJournal } from "../../src/services/intent-journal.js";
import { Lucid } from "../../src/services/lucid.js";
import { MidgardContracts } from "../../src/services/midgard-contracts.make-midgard-contract-runtime.js";
import { resetApplicationTables } from "../utils.js";
import { publishEmulatorOperatorSet } from "./emulator-operator-set.js";
import { withoutFollowerJournal } from "./intent-journal.js";
import {
  fetchInactivityDirectorySnapshot,
  type OperatorInactivityFixture,
} from "./operator-inactivity.js";
import { makeTestNodeConfig } from "./test-node-config.js";

export const PATIENCE_MS = 120_000;

/** The fixture deployment's economics. */
export const FORCE_RETIRE_ECONOMICS = {
  requiredBondLovelace: 900_000_000n,
  slashingPenaltyLovelace: 500_000_000n,
  inactivitySlashingPenaltyLovelace: 100_000_000n,
  fraudProverRewardLovelace: 400_000_000n,
};

/**
 * A node of `fixture`'s operators: runs an effect as one of them, with the
 * follower facts in the node database, and publishes its operator set.
 */
export const forceRetireNodeHarness = (fixture: OperatorInactivityFixture) => {
  const runAs = <A, E>(
    operator: OperatorInactivityFixture["operators"][number],
    effect: Effect.Effect<
      A,
      E,
      | Globals
      | IntentJournal
      | Lucid
      | MidgardContracts
      | NodeConfig
      | SqlClient.SqlClient
    >,
  ) =>
    Effect.runPromise(
      withoutFollowerJournal(effect).pipe(
        Effect.provide(
          Layer.mergeAll(
            Globals.Default,
            // The follower facts the operator set reads.
            Database.layer,
            Layer.succeed(Lucid, {
              api: fixture.lucid,
              operatorMainAddress: operator.address,
              operatorMergeAddress: walletFromSeed(generateSeedPhrase(), {
                network: "Custom",
              }).address,
              referenceScriptsAddress: fixture.referenceScriptsAddress,
              switchToOperatorsMainWallet: Effect.sync(() =>
                fixture.lucid.selectWallet.fromSeed(operator.seedPhrase),
              ),
              switchToOperatorsMergingWallet: Effect.void,
            } as unknown as Lucid),
            Layer.succeed(
              MidgardContracts,
              fixture.contracts as unknown as MidgardContracts,
            ),
            Layer.succeed(
              NodeConfig,
              makeTestNodeConfig({
                OPERATOR_WATCHDOG_ENABLED: true,
                OPERATOR_WATCHDOG_PATIENCE_MS: PATIENCE_MS,
              }),
            ),
          ),
        ),
      ),
    );
  const publishSetAs = (operatorKey: string) =>
    Effect.zipRight(
      resetApplicationTables,
      publishEmulatorOperatorSet(fixture.lucid, fixture.contracts, operatorKey),
    ).pipe(Effect.orDie);
  const retiredKeys = async () =>
    (await fetchInactivityDirectorySnapshot(fixture)).retired.flatMap((node) =>
      node.datum.key === "Empty" ? [] : [node.datum.key.Key.key],
    );
  const dueReasons = () =>
    listSlotAwareDueWork()
      .filter((entry) => entry.kind === "operator_watchdog")
      .map((entry) => entry.reason);

  return { runAs, publishSetAs, retiredKeys, dueReasons };
};
