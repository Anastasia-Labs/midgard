import { isAbsolute } from "node:path";

import {
  devnetStackJourneyTimingPaths,
  devnetStackNodeEndpoint,
  openDevnetStackJourneyContext,
} from "./devnet-stack-context.js";
import { DEVNET_STACK_ADVERSARY_NODE_ENV } from "./devnet-stack-drill-roles.js";
import {
  devnetStackOperatorNodeControl,
  devnetStackWatcherEvidenceExec,
} from "./devnet-stack-node-control.js";
import type { JourneyContext } from "./fixture.js";
import { loadJourneyContext } from "./live-context.js";
import type { OperatorNodeControl } from "./operator-pause.js";
import {
  openStackJourneyContext,
  readStackJourneyTimingPaths,
} from "./stack-context.js";
import { type StackJourneyContext } from "./stack-journey-attachment.js";
import type { WatcherEvidenceExec } from "./watcher-evidence-reader.js";

/** The environment variables that choose where a journey's deployment comes from. */
export const JOURNEY_DEPLOYMENT_ENV = Object.freeze({
  /** `devnet` (the default), `stack` or `devnet-stack`. */
  mode: "MIDGARD_WATCHER_JOURNEY_DEPLOYMENT",
  /** Devnet mode: the journey devnet's run directory. */
  runDirectory: "MIDGARD_WATCHER_JOURNEY_RUN_DIR",
  /** Stack mode: the e2e-stack configuration file. */
  stackConfig: "MIDGARD_WATCHER_JOURNEY_STACK_CONFIG",
  /** Devnet-stack mode: the devnet stack's run directory. */
  devnetStackRunDirectory: "MIDGARD_WATCHER_JOURNEY_DEVNET_STACK_RUN_DIR",
  /**
   * Devnet-stack mode: the node whose operator the drill signs as, 1 (the
   * stack's own) or 2; unset, the drill takes the one that faults soonest.
   */
  devnetStackAdversaryNode: DEVNET_STACK_ADVERSARY_NODE_ENV,
  /** Both stack modes: the name of this drill run, kept across restarts to resume it. */
  stackRunId: "MIDGARD_WATCHER_JOURNEY_STACK_RUN_ID",
  /** Stack mode: the Compose project of operator-2's node, which the drill stops. */
  operator2ComposeProject: "MIDGARD_WATCHER_JOURNEY_OPERATOR2_COMPOSE_PROJECT",
  /** Stack mode: operator-2's node HTTP endpoint, whose `/readyz` proves it stopped. */
  operator2Endpoint: "MIDGARD_WATCHER_JOURNEY_OPERATOR2_ENDPOINT",
} as const);

/** The e2e-stack's own variables, which the other modes refuse. */
const E2E_STACK_ONLY_ENV = [
  JOURNEY_DEPLOYMENT_ENV.stackConfig,
  JOURNEY_DEPLOYMENT_ENV.operator2ComposeProject,
  JOURNEY_DEPLOYMENT_ENV.operator2Endpoint,
] as const;

/**
 * Operator-2's node, which the drill pauses while it signs as operator-2: a
 * second stack instance under its own Compose project, or a devnet stack's
 * second node, which has none.
 */
export type JourneyOperator2Node = Readonly<{
  composeProject?: string;
  endpoint: string;
}>;

/**
 * How a session attaches to a stack: operator-2's node, and, for a stack
 * whose services are host processes, how to stop and start that node and
 * how to run the evidence reader beside the watcher.
 */
export type JourneyStackAttachment = Readonly<{
  operator2: JourneyOperator2Node;
  operator2Control?: OperatorNodeControl;
  exec?: WatcherEvidenceExec;
}>;

/** A stack journey's context and how its session attaches to the stack. */
type OpenedStackJourney = Readonly<{
  context: StackJourneyContext;
  attachment: JourneyStackAttachment;
}>;

/**
 * Where a journey's deployment comes from.
 * - `devnet`: the journey devnet run directory's own deployment, which the
 *   journey runs its own watcher and committee against.
 * - `stack`: a running stack's deployment, whose services play every role
 *   but the adversary: an e2e-stack named by its configuration file, or a
 *   local devnet stack named by its run directory.
 */
type JourneyDeploymentSource =
  | Readonly<{
      mode: "devnet";
      runDirectory: string;
      open: () => Promise<JourneyContext>;
    }>
  | Readonly<{
      mode: "stack";
      runId: string;
      /** What the journey's timing reads; opens no provider. */
      timingPaths: () => Promise<
        Readonly<{ nodeConfigPath: string; manifestPath: string }>
      >;
      open: () => Promise<OpenedStackJourney>;
      /**
       * The context for a command that signs nothing (the replay warm-up),
       * on a stack whose `open` assigns the drill's roles: it assigns none.
       */
      openUnassigned?: () => Promise<StackJourneyContext>;
    }>;

const set = (value: string | undefined): value is string =>
  value !== undefined && value !== "";

/**
 * The deployment source the environment selects, or `undefined` when nothing
 * selects one (devnet mode without a run directory), so the journey skips.
 * Refuses an unknown mode and a variable of the other mode.
 */
export const selectJourneyDeploymentSource = (
  env: Readonly<Record<string, string | undefined>>,
): JourneyDeploymentSource | undefined => {
  const mode = set(env[JOURNEY_DEPLOYMENT_ENV.mode])
    ? env[JOURNEY_DEPLOYMENT_ENV.mode]
    : "devnet";
  const runDirectory = env[JOURNEY_DEPLOYMENT_ENV.runDirectory];
  const configPath = env[JOURNEY_DEPLOYMENT_ENV.stackConfig];
  const runId = env[JOURNEY_DEPLOYMENT_ENV.stackRunId];
  const stackRunDirectory = env[JOURNEY_DEPLOYMENT_ENV.devnetStackRunDirectory];
  if (mode !== "stack")
    for (const name of E2E_STACK_ONLY_ENV)
      if (set(env[name]))
        throw new Error(`${name} applies only to the stack deployment mode`);
  if (mode !== "devnet-stack")
    for (const name of [
      JOURNEY_DEPLOYMENT_ENV.devnetStackRunDirectory,
      JOURNEY_DEPLOYMENT_ENV.devnetStackAdversaryNode,
    ])
      if (set(env[name]))
        throw new Error(
          `${name} applies only to the devnet-stack deployment mode`,
        );
  if (mode !== "devnet" && set(runDirectory))
    throw new Error(
      `${JOURNEY_DEPLOYMENT_ENV.runDirectory} applies only to the devnet deployment mode`,
    );
  if (mode === "devnet") {
    if (set(runId))
      throw new Error(
        `${JOURNEY_DEPLOYMENT_ENV.stackRunId} applies only to the stack deployment modes`,
      );
    if (runDirectory === undefined) return undefined;
    return Object.freeze({
      mode,
      runDirectory,
      open: () => loadJourneyContext(runDirectory),
    });
  }
  if (mode === "devnet-stack") {
    if (!set(stackRunDirectory) || !isAbsolute(stackRunDirectory))
      throw new Error(
        `Devnet-stack mode requires an absolute ${JOURNEY_DEPLOYMENT_ENV.devnetStackRunDirectory}`,
      );
    if (!set(runId))
      throw new Error(
        `Devnet-stack mode requires ${JOURNEY_DEPLOYMENT_ENV.stackRunId}`,
      );
    return Object.freeze({
      mode: "stack" as const,
      runId,
      timingPaths: () =>
        Promise.resolve(devnetStackJourneyTimingPaths(stackRunDirectory)),
      // The adversary is the node the journey run's roles name.
      open: async (): Promise<OpenedStackJourney> => {
        const { context, roles } = await openDevnetStackJourneyContext(
          stackRunDirectory,
          runId,
          { env },
        );
        return Object.freeze({
          context,
          attachment: Object.freeze({
            operator2: Object.freeze({
              endpoint: devnetStackNodeEndpoint(
                stackRunDirectory,
                roles.adversaryNode,
              ),
            }),
            operator2Control: devnetStackOperatorNodeControl(
              stackRunDirectory,
              roles.adversaryNode,
            ),
            exec: devnetStackWatcherEvidenceExec(stackRunDirectory),
          }),
        });
      },
      openUnassigned: async () =>
        (
          await openDevnetStackJourneyContext(stackRunDirectory, runId, {
            assign: false,
          })
        ).context,
    });
  }
  if (mode === "stack") {
    if (!set(configPath) || !isAbsolute(configPath))
      throw new Error(
        `Stack mode requires an absolute ${JOURNEY_DEPLOYMENT_ENV.stackConfig}`,
      );
    if (!set(runId))
      throw new Error(
        `Stack mode requires ${JOURNEY_DEPLOYMENT_ENV.stackRunId}`,
      );
    const composeProject = env[JOURNEY_DEPLOYMENT_ENV.operator2ComposeProject];
    if (!set(composeProject) || !/^[a-z0-9][a-z0-9_-]*$/u.test(composeProject))
      throw new Error(
        `Stack mode requires ${JOURNEY_DEPLOYMENT_ENV.operator2ComposeProject}, a Compose project name`,
      );
    const endpoint = env[JOURNEY_DEPLOYMENT_ENV.operator2Endpoint];
    if (!set(endpoint) || !/^https?:\/\/[^/]+\/?$/u.test(endpoint))
      throw new Error(
        `Stack mode requires ${JOURNEY_DEPLOYMENT_ENV.operator2Endpoint}, an http(s) origin`,
      );
    return Object.freeze({
      mode,
      runId,
      timingPaths: () => readStackJourneyTimingPaths(configPath),
      open: async (): Promise<OpenedStackJourney> =>
        Object.freeze({
          context: await openStackJourneyContext(configPath, runId),
          attachment: Object.freeze({
            operator2: Object.freeze({ composeProject, endpoint }),
          }),
        }),
    });
  }
  throw new Error(
    `${JOURNEY_DEPLOYMENT_ENV.mode} must be devnet, stack or devnet-stack, not ${mode}`,
  );
};
