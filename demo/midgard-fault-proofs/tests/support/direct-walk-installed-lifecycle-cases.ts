/**
 * A direct-walk family's installed cursor actuator: complete replay detects
 * the fault, the port prepares an artifact, and the cursor adapter drives
 * every role from a genuine Init to the proof token across an emulated
 * restart after each broadcast; the block is then removed.
 */
import { expect, it } from "vitest";

import type { DirectPurposeReplay } from "../../src/direct-purpose-family/artifact-family.js";
import {
  createDirectWalkTransactionPort,
  type DirectWalkPortConfig,
} from "../../src/direct-purpose-family/transaction-port.js";
import type {
  DirectWalkFamily,
  DirectWalkProof,
} from "../../src/direct-purpose-family/walk-family.js";
import { canonicalBlockEvidenceFromVerifiedPayload } from "../../src/evidence/canonical-block-evidence.js";
import type { LedgerEntry } from "../../src/ledger-at.js";
import { admitCompleteCanonicalReplayPredecessor } from "../../src/workflow/complete-replay.admit-complete-canonical-replay-predecessor.js";
import type { CompleteCanonicalReplay } from "../../src/workflow/complete-replay.replay-context-identity.js";
import { authenticatedHeaderObservation } from "../helpers/canonical-block-evidence-fixture.js";
import {
  type DirectWalkCategory,
  type DirectWalkHarness,
  makeDirectWalkHarness,
  publishDirectWalkRoles,
} from "./direct-walk-emulator.js";
import { removeDirectWalkBlock } from "./direct-walk-removal.js";
import {
  type DirectWalkScene,
  driveDirectWalkLifecycle,
} from "./direct-walk-transcript.js";
import { singleLedgerAt } from "./predecessor-ledger.js";

type Scenario = DirectWalkScene["scenario"] &
  Readonly<{ setup: Readonly<{ stateQueueBlockUnit: string }> }>;

export type DirectWalkInstalledFamily<
  Category extends DirectWalkCategory,
  StepCount extends number,
  Prepared extends DirectPurposeReplay,
  Proof extends DirectWalkProof,
  Shape,
  Source,
> = Readonly<{
  walk: DirectWalkFamily<Category, StepCount, Prepared, Proof>;
  setupScenario: (args: {
    readonly harness: DirectWalkHarness;
    readonly shape: Shape;
    readonly source: Source;
  }) => Promise<Scenario>;
  /** The ledger the subject's inputs resolve against; absent where the
   * family replays without a predecessor. */
  predecessor?: (shape: Shape) => readonly LedgerEntry[];
}>;

/** The subject's spent and referenced entries. */
export const inputsOf = (shape: {
  readonly spend?: readonly LedgerEntry[];
  readonly reference?: readonly LedgerEntry[];
}) => [...(shape.spend ?? []), ...(shape.reference ?? [])];

/** Registers one capture case per row, each driven through proof mint and
 * removal. */
export const registerDirectWalkInstalledCases = <
  Category extends DirectWalkCategory,
  StepCount extends number,
  Prepared extends DirectPurposeReplay,
  Proof extends DirectWalkProof,
  Shape,
  Source,
>(
  {
    walk,
    setupScenario,
    predecessor,
  }: DirectWalkInstalledFamily<
    Category,
    StepCount,
    Prepared,
    Proof,
    Shape,
    Source
  >,
  cases: readonly Readonly<{
    name: string;
    shape: Shape;
    source: Source;
  }>[],
) =>
  it.each(cases)(
    "captures and restarts the $name through proof mint and removal",
    async ({ shape, source }) => {
      const harness = await makeDirectWalkHarness(walk);
      const scenario = await setupScenario({ harness, shape, source });
      const actions = await driveDirectWalkLifecycle(
        {
          label: walk.family.label,
          category: walk.spec.category,
          spec: walk.spec,
          replay: walk.replay,
          roleOrder: walk.family.roleOrder,
          createPort: (config: DirectWalkPortConfig<Category, StepCount>) =>
            createDirectWalkTransactionPort(walk, config),
        },
        {
          harness,
          contracts: harness.direct,
          scenario,
          ...(predecessor === undefined
            ? {}
            : { predecessor: predecessor(shape) }),
          publishRoles: () => publishDirectWalkRoles(harness, walk),
        },
      );
      expect(actions[0]?.stage).toBe("init");
      expect(actions.at(-1)?.stage).toBe(`step_${walk.spec.stepCount}`);
      await removeDirectWalkBlock(harness, scenario.setup, walk.spec.category);
    },
    1_800_000,
  );

/** The family's complete replay of the scenario's block over a predecessor
 * ledger holding `entries`. */
export const replayOverPredecessor = async (
  walk: Readonly<{
    family: Readonly<{ label: string }>;
    replay: CompleteCanonicalReplay;
  }>,
  scenario: DirectWalkScene["scenario"],
  entries: readonly LedgerEntry[],
) => {
  const evidence = await canonicalBlockEvidenceFromVerifiedPayload({
    observation: authenticatedHeaderObservation({
      header: scenario.block.header,
      headerHash: scenario.setup.headerHash,
    }),
    payloadEnvelopeCbor: scenario.block.reconstruction.payloadEnvelopeCbor,
    daProvenance: {
      trustClass: "public_or_permissionless_da",
      sourceId: `test/${walk.family.label}-retained-da`,
      grade: "security",
    },
  });
  return await walk.replay.replay(evidence, {
    predecessor: await admitCompleteCanonicalReplayPredecessor({
      ledgerAt: singleLedgerAt(
        evidence.header.prevHeaderHash,
        entries,
        evidence.header.prevUtxosRoot,
      ),
      currentEvidence: evidence,
    }),
  });
};
