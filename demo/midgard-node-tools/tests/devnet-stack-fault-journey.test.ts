import { expect, it } from "vitest";

import {
  type FaultJourneyPorts,
  runFaultJourney,
} from "../src/devnet-stack/fault-journey-cli.js";

const recording = (
  overrides: Partial<FaultJourneyPorts> & { exits?: number[] } = {},
) => {
  const exits = overrides.exits ?? [0, 0];
  const steps: { entry: string; env: Readonly<Record<string, string>> }[] = [];
  const rejoined: number[] = [];
  const ports: FaultJourneyPorts = {
    step: (args, env) => {
      steps.push({ entry: args.at(-1)!, env });
      return Promise.resolve(exits[steps.length - 1]!);
    },
    adversaryNode: () => 2,
    held: () => true,
    rejoin: (node) => Promise.resolve(void rejoined.push(node)),
    ...overrides,
  };
  return { steps, rejoined, ports };
};

it("warms the replay store, runs the families against the run, then rejoins the node the journey left stopped", async () => {
  const { steps, rejoined, ports } = recording();
  await runFaultJourney(
    "/run",
    { id: "fault-7", families: "invalidSignature", adversaryNode: "1" },
    ports,
  );
  expect(steps.map((step) => step.entry)).toEqual([
    "devnet/watcher-journeys/journey-replay-warm-up.main.ts",
    "devnet/watcher-journeys/journey.test.ts",
  ]);
  // Both steps read the same run, journey and choices.
  for (const { env } of steps)
    expect(env).toEqual({
      MIDGARD_WATCHER_JOURNEY_DEPLOYMENT: "devnet-stack",
      MIDGARD_WATCHER_JOURNEY_DEVNET_STACK_RUN_DIR: "/run",
      MIDGARD_WATCHER_JOURNEY_STACK_RUN_ID: "fault-7",
      MIDGARD_WATCHER_JOURNEY_CATEGORIES: "invalidSignature",
      MIDGARD_WATCHER_JOURNEY_DEVNET_STACK_ADVERSARY_NODE: "1",
    });
  expect(rejoined).toEqual([2]);
});

it("leaves the families and the adversary to the journey unless told", async () => {
  const { steps, ports } = recording();
  await runFaultJourney("/run", { id: "fault-1" }, ports);
  expect(Object.keys(steps[0]!.env)).toEqual([
    "MIDGARD_WATCHER_JOURNEY_DEPLOYMENT",
    "MIDGARD_WATCHER_JOURNEY_DEVNET_STACK_RUN_DIR",
    "MIDGARD_WATCHER_JOURNEY_STACK_RUN_ID",
  ]);
});

it("rejoins no node the journey left running", async () => {
  const { rejoined, ports } = recording({ held: () => false });
  await runFaultJourney("/run", { id: "fault-1" }, ports);
  expect(rejoined).toEqual([]);
});

it("stops at a failed step, naming it, and rejoins nothing", async () => {
  const { steps, rejoined, ports } = recording({ exits: [0, 1] });
  await expect(
    runFaultJourney("/run", { id: "fault-1" }, ports),
  ).rejects.toThrow("fault journey fault-1: journey exited 1");
  expect(steps).toHaveLength(2);
  expect(rejoined).toEqual([]);
});
