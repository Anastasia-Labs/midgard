import type { Command } from "commander";

import { type DeployContext, nodeCli } from "./deploy.js";
import {
  codeStamp,
  requireFreshDists,
  runtimeDistTargets,
} from "./dist-freshness.js";
import { readJsonIfPresent } from "./durable.js";
import { requireSuccess } from "./exec.js";
import { registerFaultJourney } from "./fault-journey-cli.js";
import {
  ensureFurtherNodeDatabase,
  furtherNode,
  furtherNodeContext,
  furtherNodeLayout,
  furtherNodeSpec,
  loadFurtherNodes,
} from "./further-nodes.js";
import type { Layout } from "./layout.js";
import { alive } from "./lock.js";
import type { HubOracleOneShot } from "./node-env.js";
import { holdService, releaseService, serviceHeld } from "./service-hold.js";
import { serviceSpecs, supervisorPaths } from "./services.js";
import {
  ensureSupervisor,
  runningSupervisor,
  serviceReport,
  startSupervisor,
  stopSupervisor,
  SUPERVISOR_STOP_MS,
  supervisorRuns,
  waitForService,
} from "./stack.js";

/** A deployed run's context, read from its records (the controller's). */
type RunningContext = (layout: Layout) => {
  readonly context: DeployContext;
  readonly oneShot: HubOracleOneShot;
};

export const furtherNodeNumber = (value: string): number => {
  const node = Number(value);
  if (!Number.isSafeInteger(node) || node < 2)
    throw new Error(
      `--node must be a further node, counted from 2, not ${JSON.stringify(value)}`,
    );
  return node;
};

/** `join-node`'s node: the stack's own node 1, or a further node from 2. */
const joinedNodeNumber = (value: string): number => {
  const node = Number(value);
  if (!Number.isSafeInteger(node) || node < 1)
    throw new Error(
      `--node must be a node of the run, counted from 1, not ${JSON.stringify(value)}`,
    );
  return node;
};

/** The context, service and paths of the run's further node `node`. */
export const furtherNodeService = (
  running: RunningContext,
  stack: Layout,
  node: number,
) => {
  const { context, oneShot } = running(stack);
  const further = furtherNode(stack, node);
  const own = furtherNodeContext(context, further);
  const spec = furtherNodeSpec(context, oneShot, further);
  return { context, oneShot, own, spec };
};

/** Each further node's supervisor and service, for `status`. */
export const furtherNodeReports = (running: RunningContext, stack: Layout) =>
  Promise.all(
    loadFurtherNodes(stack).map(async ({ node }) => {
      const { own, spec } = furtherNodeService(running, stack, node);
      return {
        supervisor: runningSupervisor(own.layout) ?? null,
        service: await serviceReport(own.layout, spec),
      };
    }),
  );

/** Stops every running further node of the run. */
export const stopFurtherNodes = async (stack: Layout) => {
  for (const { node } of loadFurtherNodes(stack))
    if (
      await stopSupervisor(furtherNodeLayout(stack, node), SUPERVISOR_STOP_MS)
    )
      console.log(`node-${node}: stopped`);
};

/** The stack's own node, a service of the run's supervisor. */
export const STACK_NODE_SERVICE = "node";

/**
 * Where the run's supervisor keeps the stack's own node: its hold record and
 * the record of the process it last started.
 */
export const stackNodeHold = (stack: Layout) => {
  const { pidDir } = supervisorPaths({ layout: stack });
  const stopped = () => {
    const pid = readJsonIfPresent<{ pid: number }>(
      `${pidDir}/${STACK_NODE_SERVICE}.json`,
    )?.pid;
    return pid === undefined || !alive(pid);
  };
  return {
    stopped,
    held: () => serviceHeld(pidDir, STACK_NODE_SERVICE),
    /** Holds the node and resolves once its process is gone. */
    hold: async (timeoutMs: number) => {
      holdService(pidDir, STACK_NODE_SERVICE);
      const deadline = Date.now() + timeoutMs;
      while (!stopped()) {
        if (Date.now() >= deadline)
          throw new Error(
            `the stack's node did not stop within ${timeoutMs / 1000} s of its hold`,
          );
        await new Promise((resolve) => setTimeout(resolve, 250));
      }
    },
    release: () => releaseService(pidDir, STACK_NODE_SERVICE),
  };
};

/** How `join-node` stops, starts, awaits and registers one node of the run. */
export type JoinNodePorts = {
  readonly name: string;
  /** Resolves once the node's process is gone. */
  readonly stop: () => Promise<void>;
  /** Starts the node; resolves to the supervisor that runs it. */
  readonly start: () => Promise<number>;
  readonly waitReady: (supervisor: number) => Promise<void>;
  /**
   * Registers and activates the node's operator: through the running node's
   * own L1 reader, or through the run's Kupo and Ogmios when the node is
   * stopped.
   */
  readonly register: (l1: "node" | "kupmios") => Promise<void>;
};

type JoinNodeOptions = {
  readonly register: boolean;
  readonly wait: boolean;
  readonly rejoin: boolean;
};

const requireJoinOptions = (options: JoinNodeOptions) => {
  // Registering needs the node ready, so it cannot go with not waiting.
  if (!options.wait && options.register)
    throw new Error("--no-wait registers nothing; pass --no-register");
  if (options.rejoin && !(options.wait && options.register))
    throw new Error(
      "--rejoin registers and waits; drop --no-register and --no-wait",
    );
};

/**
 * Starts a node and, unless told not to, registers its operator once it is
 * ready. With `rejoin` it registers first, with the node stopped: a node
 * whose operator was removed exits as soon as it starts, so it can register
 * nothing itself.
 */
export const joinNodeWith = async (
  ports: JoinNodePorts,
  options: JoinNodeOptions,
) => {
  if (options.rejoin) {
    await ports.stop();
    await ports.register("kupmios");
    console.log(`${ports.name}: operator registered`);
    await ports.waitReady(await ports.start());
    console.log(`${ports.name}: ready`);
    return;
  }
  const supervisor = await ports.start();
  if (!options.wait) {
    console.log(`${ports.name}: started`);
    return;
  }
  await ports.waitReady(supervisor);
  console.log(`${ports.name}: ready`);
  if (!options.register) return;
  await ports.register("node");
  console.log(`${ports.name}: operator registered`);
};

const registerOperator = async (
  context: DeployContext,
  oneShot: HubOracleOneShot,
  name: string,
  l1: "node" | "kupmios",
) => {
  const label = `${name}-register-active-operator`;
  requireSuccess(
    await nodeCli(
      context,
      [
        ...(l1 === "kupmios" ? ["--l1", "kupmios"] : []),
        "register-active-operator",
      ],
      label,
      oneShot,
    ),
    label,
  );
};

/** The stack's own node, which the run's supervisor holds and releases. */
const stackNodePorts = (
  running: RunningContext,
  stack: Layout,
  readyTimeoutMs: number,
): JoinNodePorts => {
  const { context, oneShot } = running(stack);
  const spec = serviceSpecs(context, oneShot).find(
    (service) => service.name === STACK_NODE_SERVICE,
  )!;
  const hold = stackNodeHold(stack);
  return {
    name: spec.name,
    stop: () => hold.hold(SUPERVISOR_STOP_MS),
    start: () => {
      // Released first: `up` then starts the node with the rest.
      hold.release();
      const supervisor = runningSupervisor(stack);
      if (supervisor === undefined)
        throw new Error(
          `${stack.runDir} runs no supervisor; start the run with up`,
        );
      return Promise.resolve(supervisor);
    },
    waitReady: async (supervisor) => {
      await waitForService(stack, spec, supervisor, readyTimeoutMs);
    },
    register: (l1) => registerOperator(context, oneShot, spec.name, l1),
  };
};

/**
 * A further node under its own supervisor. One that starts without a ledger
 * takes the confirmed one from the run's other nodes, so it can join after
 * blocks have merged.
 */
const furtherNodeJoinPorts = (
  running: RunningContext,
  stack: Layout,
  node: number,
  readyTimeoutMs: number,
): JoinNodePorts => {
  const { context, oneShot, own, spec } = furtherNodeService(
    running,
    stack,
    node,
  );
  return {
    name: spec.name,
    stop: async () => {
      await stopSupervisor(own.layout, SUPERVISOR_STOP_MS);
    },
    start: async () => {
      await ensureFurtherNodeDatabase(stack, context.run, node);
      // A node that stopped itself is held by the supervisor that ran it.
      releaseService(supervisorPaths({ layout: own.layout }).pidDir, spec.name);
      return ensureSupervisor({
        running: () => runningSupervisor(own.layout),
        runs: () =>
          supervisorRuns(
            own.layout,
            [spec],
            codeStamp(runtimeDistTargets(stack)),
          ),
        stop: () => stopSupervisor(own.layout, SUPERVISOR_STOP_MS),
        start: async () => startSupervisor(own.layout, node),
      });
    },
    waitReady: async (supervisor) => {
      await waitForService(own.layout, spec, supervisor, readyTimeoutMs);
    },
    register: (l1) => registerOperator(own, oneShot, spec.name, l1),
  };
};

const joinNode = async (
  running: RunningContext,
  stack: Layout,
  options: JoinNodeOptions & { node: string; readyTimeout: string },
) => {
  const node = joinedNodeNumber(options.node);
  requireJoinOptions(options);
  const readyTimeoutMs = Number(options.readyTimeout) * 1000;
  if (!(readyTimeoutMs > 0))
    throw new Error("--ready-timeout must be a number of seconds above 0");
  requireFreshDists(stack, "join-node");
  await joinNodeWith(
    node === 1
      ? stackNodePorts(running, stack, readyTimeoutMs)
      : furtherNodeJoinPorts(running, stack, node, readyTimeoutMs),
    options,
  );
};

/**
 * The nodes of a run as a fault journey leaves them: whether one is held
 * (its convicted operator's node stopped itself) and how it rejoins.
 */
const faultJourneyNodes = (running: RunningContext) => (stack: Layout) => ({
  held: (node: number) =>
    node === 1
      ? stackNodeHold(stack).held()
      : serviceHeld(
          supervisorPaths({ layout: furtherNodeLayout(stack, node) }).pidDir,
          `node-${node}`,
        ),
  rejoin: (node: number) =>
    joinNode(running, stack, {
      node: String(node),
      readyTimeout: "1200",
      register: true,
      wait: true,
      rejoin: true,
    }),
});

/** `join-node`, and `fault-journey`, which rejoins a node through it. */
export const registerNodeCommands = (
  program: Command,
  layoutFor: (runDir: string) => Layout,
  running: RunningContext,
) => {
  program
    .command("join-node")
    .description(
      "Start an operator's node of the run, wait until it is ready and register its operator: a further node of a run created with up --further-nodes, which takes the confirmed ledger from the run's other nodes when it has none, or with --node 1 the stack's own node",
    )
    .requiredOption("--run-dir <path>", "Absolute run directory")
    .requiredOption(
      "--node <number>",
      "The node: 1 for the stack's own, further nodes from 2",
    )
    .option(
      "--ready-timeout <seconds>",
      "How long to wait for the node to become ready",
      "1200",
    )
    .option("--no-register", "Start the node without registering its operator")
    .option(
      "--no-wait",
      "Start the node's supervisor and return without waiting for the node; needs --no-register",
    )
    .option(
      "--rejoin",
      "Register the operator again before starting its node, for a node that stopped because its operator was removed",
      false,
    )
    .action(
      (options: {
        runDir: string;
        node: string;
        readyTimeout: string;
        register: boolean;
        wait: boolean;
        rejoin: boolean;
      }) => joinNode(running, layoutFor(options.runDir), options),
    );
  registerFaultJourney(program, layoutFor, faultJourneyNodes(running));
};
