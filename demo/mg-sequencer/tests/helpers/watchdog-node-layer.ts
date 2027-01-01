import { generateSeedPhrase, walletFromSeed } from "@lucid-evolution/lucid";
import { Effect, Layer } from "effect";

import { NodeConfig } from "../../src/services/config.make-config.js";
import { Database } from "../../src/services/database.js";
import { Globals } from "../../src/services/globals.globals.js";
import { Lucid } from "../../src/services/lucid.js";
import { MidgardContracts } from "../../src/services/midgard-contracts.make-midgard-contract-runtime.js";
import type { OperatorInactivityFixture } from "./operator-inactivity.js";
import { makeTestNodeConfig } from "./test-node-config.js";

/** The services a watchdog tick runs on, as the node of `operator`. */
export const watchdogNodeLayer = (
  fixture: OperatorInactivityFixture,
  operator: OperatorInactivityFixture["operators"][number],
  scriptsAddress: () => string = () => fixture.referenceScriptsAddress,
) =>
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
      get referenceScriptsAddress() {
        return scriptsAddress();
      },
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
        OPERATOR_WATCHDOG_PATIENCE_MS: 120_000,
      }),
    ),
  );
