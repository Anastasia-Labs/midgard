import "../funding/funding-handoff-fixture.js";
import "../support/deployment-authority-fixture.build-watcher-deployment-authority-fixture.js";
import "./fault-proof-application.raw-config.js";

import { FAMILY_APPLICATION_REGISTRY } from "@al-ft/midgard-fault-proofs/workflow/family-application-registry";
import { FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER } from "@al-ft/midgard-sdk/core";
import { expect, it } from "vitest";

import { unsafeCreateWatcherFaultProofApplicationForTest } from "../../src/fault-proofs/fault-proof-application.create-watcher-fault-proof-readiness-application.js";
import {
  admittedWatcherConfig,
  AUTHORITY,
  dependencies,
  infrastructure,
  invocation,
  testFaultProofL1,
  transportFactory,
} from "./fault-proof-application.raw-config.js";

it("checks every category's references at startup with no more L1 lookups outstanding than one category's roster", async () => {
  const deps = dependencies();
  let outstanding = 0;
  let peak = 0;
  const application = unsafeCreateWatcherFaultProofApplicationForTest(
    {
      l1: testFaultProofL1(),
      watcherConfig: admittedWatcherConfig(),
      deploymentIdentity: AUTHORITY.result,
      infrastructure: infrastructure(),
      unsafeTransportFactoryForTest: transportFactory().factory,
    },
    {
      ...deps,
      resolveReferenceScript: async (input) => {
        outstanding += 1;
        peak = Math.max(peak, outstanding);
        try {
          await new Promise((resolve) => setImmediate(resolve));
          return await deps.resolveReferenceScript(input);
        } finally {
          outstanding -= 1;
        }
      },
    },
    { MIDGARD_WATCHER_PROVER_KEY: "word ".repeat(24).trim() },
  );
  const readiness = await application.assertStartupReadyBatch!(
    FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER.map((category) =>
      invocation(category),
    ),
  );
  expect(readiness.map(({ category }) => category)).toEqual([
    ...FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER,
  ]);
  // The node transport refuses requests beyond its queue, so the whole
  // catalogue's lookups must never be outstanding at once.
  expect(peak).toBeLessThanOrEqual(
    Math.max(
      ...FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER.map(
        (category) =>
          Object.keys(FAMILY_APPLICATION_REGISTRY[category].roster).length,
      ),
    ),
  );
  await application.close();
});
