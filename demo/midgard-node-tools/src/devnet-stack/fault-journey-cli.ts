import { spawn } from "node:child_process";
import { join } from "node:path";

import type { Command } from "commander";

import { readJsonIfPresent } from "./durable.js";
import type { Layout } from "./layout.js";

type FaultJourneyOptions = {
  readonly id: string;
  /** Comma-separated fault families; `transitionTrace` when absent. */
  readonly families?: string;
  /** Fixes the adversary instead of taking the scheduled operator. */
  readonly adversaryNode?: string;
};

/** What `fault-journey` runs, starts and reads; the tests replace it. */
export type FaultJourneyPorts = {
  /** Runs one step of the journey from source; resolves to its exit code. */
  readonly step: (
    args: readonly string[],
    env: Readonly<Record<string, string>>,
  ) => Promise<number>;
  /** The adversary the journey recorded, once it has chosen one. */
  readonly adversaryNode: () => number | undefined;
  readonly held: (node: number) => boolean;
  readonly rejoin: (node: number) => Promise<void>;
};

const WARM_UP = [
  "devnet/watcher-journeys/run-journey-source.mjs",
  "devnet/watcher-journeys/journey-replay-warm-up.main.ts",
];
const JOURNEY = [
  "node_modules/vitest/vitest.mjs",
  "run",
  "-c",
  "vitest.watcher-journeys.config.ts",
  "devnet/watcher-journeys/journey.test.ts",
];

/**
 * Runs the watcher fault journeys against a run: warms the replay store, runs
 * the families, and registers the adversary's operator again when the
 * journey left its node stopped (a convicted operator's node stops itself).
 */
export const runFaultJourney = async (
  runDir: string,
  options: FaultJourneyOptions,
  ports: FaultJourneyPorts,
): Promise<void> => {
  const env = {
    MIDGARD_WATCHER_JOURNEY_DEPLOYMENT: "devnet-stack",
    MIDGARD_WATCHER_JOURNEY_DEVNET_STACK_RUN_DIR: runDir,
    MIDGARD_WATCHER_JOURNEY_STACK_RUN_ID: options.id,
    ...(options.families === undefined
      ? {}
      : { MIDGARD_WATCHER_JOURNEY_CATEGORIES: options.families }),
    ...(options.adversaryNode === undefined
      ? {}
      : {
          MIDGARD_WATCHER_JOURNEY_DEVNET_STACK_ADVERSARY_NODE:
            options.adversaryNode,
        }),
  };
  for (const [name, args] of [
    ["replay warm-up", WARM_UP],
    ["journey", JOURNEY],
  ] as const) {
    const code = await ports.step(args, env);
    if (code !== 0)
      throw new Error(`fault journey ${options.id}: ${name} exited ${code}`);
  }
  const adversary = ports.adversaryNode();
  if (adversary === undefined || !ports.held(adversary)) return;
  console.log(`fault journey ${options.id}: rejoining node ${adversary}`);
  await ports.rejoin(adversary);
};

export const registerFaultJourney = (
  program: Command,
  layoutFor: (runDir: string) => Layout,
  nodes: (stack: Layout) => Pick<FaultJourneyPorts, "held" | "rejoin">,
) =>
  program
    .command("fault-journey")
    .description(
      "Run the watcher fault journeys against the run: commit a faulty block as one of its two operators, let the run's watcher prove and remove it, check the other operator commits on, and register the removed operator again. Needs a run created with up --further-nodes 1 whose node 2 has joined",
    )
    .requiredOption("--run-dir <path>", "Absolute run directory")
    .option(
      "--id <name>",
      "Names the journey's directory under <run>/stack/fault-journeys; the same id resumes it",
      "fault-1",
    )
    .option(
      "--families <list>",
      "Comma-separated fault families; default transitionTrace",
    )
    .option(
      "--adversary-node <number>",
      "1 or 2: the node whose operator commits the fault; default the scheduled operator's",
    )
    .action(
      async (options: FaultJourneyOptions & { readonly runDir: string }) => {
        const stack = layoutFor(options.runDir);
        await runFaultJourney(stack.runDir, options, {
          step: (args, env) =>
            new Promise((resolve, reject) => {
              spawn(process.execPath, [...args], {
                cwd: stack.toolsRoot,
                env: { ...process.env, ...env },
                stdio: "inherit",
              })
                .once("error", reject)
                .once("exit", (code) => resolve(code ?? 1));
            }),
          adversaryNode: () =>
            readJsonIfPresent<{ adversaryNode: number }>(
              join(
                stack.state,
                "fault-journeys",
                options.id,
                "drill-roles.json",
              ),
            )?.adversaryNode,
          ...nodes(stack),
        });
      },
    );
