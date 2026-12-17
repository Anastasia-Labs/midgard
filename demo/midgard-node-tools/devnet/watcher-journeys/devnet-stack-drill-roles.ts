import { existsSync, mkdirSync, readFileSync } from "node:fs";
import { dirname, join } from "node:path";

import * as SDK from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";

import { writeDurableJson } from "../../src/devnet-stack/durable.js";
import { readKupoMatches } from "./honest-successor.observables.js";

/**
 * Which of a devnet stack's two operator nodes plays which part in a fault
 * drill: the adversary's node is held stopped while the drill signs with its
 * operator key, and the other node is the honest one that commits the
 * successor. Node 1 is the stack's own node and node 2 its first further
 * node.
 */
export type DevnetStackDrillRoles = Readonly<{
  adversaryNode: number;
  honestNode: number;
}>;

export const DEVNET_STACK_DRILL_NODES = [1, 2] as const;

/** The roles of a run that chose none: the further node is the adversary. */
export const DEFAULT_DEVNET_STACK_DRILL_ROLES: DevnetStackDrillRoles =
  Object.freeze({ adversaryNode: 2, honestNode: 1 });

const rolesWithAdversary = (adversaryNode: number): DevnetStackDrillRoles =>
  Object.freeze({ adversaryNode, honestNode: adversaryNode === 1 ? 2 : 1 });

/**
 * How much of the scheduled operator's shift must remain for the drill to
 * take it as the adversary. A run's first family funds the ledger owner with
 * a deposit, whose inclusion time is five minutes after it is published, and
 * the fault's header cannot end before the block that absorbs it. The fault's
 * commit must then still end inside the shift.
 */
export const DEVNET_STACK_ADVERSARY_SHIFT_NEED_MS = 15 * 60_000;

/**
 * The adversary that commits its fault soonest: the operator the scheduler
 * appoints now, while enough of its shift remains for the drill; otherwise
 * the other one, whose shift is next. A scheduler that appoints nobody yet
 * appoints the active operator with the highest key at the first commit
 * (`scheduler.ak`, `AppointFirstOperator`), which the ledger owner's funding
 * causes.
 */
export const chooseDevnetStackAdversary = (
  input: Readonly<{
    appointment:
      | Readonly<{ operator: string; startTimeMs: number }>
      | undefined;
    nowMs: number;
    shiftDurationMs: number;
    /** The operator key hash of each node of the run. */
    operators: Readonly<Record<number, string>>;
  }>,
): number => {
  const nodes = DEVNET_STACK_DRILL_NODES;
  if (input.appointment === undefined)
    return input.operators[1]! > input.operators[2]! ? 1 : 2;
  const { operator, startTimeMs } = input.appointment;
  const scheduled = nodes.find((node) => input.operators[node] === operator);
  if (scheduled === undefined)
    throw new Error(
      `The scheduler appoints ${operator}, which is neither operator of this devnet stack`,
    );
  const remainsMs = startTimeMs + input.shiftDurationMs - input.nowMs;
  return remainsMs >= DEVNET_STACK_ADVERSARY_SHIFT_NEED_MS
    ? scheduled
    : rolesWithAdversary(scheduled).honestNode;
};

/** The scheduler's current appointment, read off the run's Kupo. */
export const readDevnetStackAppointment = async (
  input: Readonly<{ kupoUrl: string; schedulerPolicyId: string }>,
  fetchImpl: typeof fetch = fetch,
) => {
  const schedulers = await readKupoMatches(
    input.kupoUrl,
    `/matches/${input.schedulerPolicyId}.${SDK.SCHEDULER_ASSET_NAME}?unspent&resolve_hashes`,
    fetchImpl,
  );
  const scheduler = schedulers[0];
  if (schedulers.length !== 1 || scheduler === undefined)
    throw new Error(
      `Expected one published scheduler, found ${schedulers.length.toString()}`,
    );
  if (scheduler.datum_type !== "inline" || typeof scheduler.datum !== "string")
    throw new Error("The scheduler has no inline datum in Kupo");
  const datum = Data.from(scheduler.datum, SDK.SchedulerDatum);
  return datum === "NoActiveOperators"
    ? undefined
    : {
        operator: datum.ActiveOperator.operator,
        startTimeMs: Number(datum.ActiveOperator.start_time),
      };
};

/** The environment name that fixes the adversary's node instead. */
export const DEVNET_STACK_ADVERSARY_NODE_ENV =
  "MIDGARD_WATCHER_JOURNEY_DEVNET_STACK_ADVERSARY_NODE";

/** The adversary node the environment fixes, if any. */
export const requestedDevnetStackAdversary = (
  env: Readonly<Record<string, string | undefined>>,
): number | undefined => {
  const value = env[DEVNET_STACK_ADVERSARY_NODE_ENV];
  if (value === undefined || value === "") return undefined;
  const node = DEVNET_STACK_DRILL_NODES.find(
    (candidate) => candidate.toString() === value,
  );
  if (node === undefined)
    throw new Error(
      `${DEVNET_STACK_ADVERSARY_NODE_ENV} must be 1 (the stack's own node) or 2 (its first further node)`,
    );
  return node;
};

const recordPath = (journeyDirectory: string) =>
  join(journeyDirectory, "drill-roles.json");

/** The roles this journey run recorded when it first opened, if it has. */
export const recordedDevnetStackDrillRoles = (
  journeyDirectory: string,
): DevnetStackDrillRoles | undefined => {
  const path = recordPath(journeyDirectory);
  if (!existsSync(path)) return undefined;
  const { adversaryNode } = JSON.parse(readFileSync(path, "utf8")) as {
    adversaryNode?: unknown;
  };
  const node = DEVNET_STACK_DRILL_NODES.find(
    (candidate) => candidate === adversaryNode,
  );
  if (node === undefined)
    throw new Error(`${path} names no adversary node of a devnet stack`);
  return rolesWithAdversary(node);
};

/**
 * The roles of the journey run in `journeyDirectory`: the ones it recorded,
 * so that a resumed run signs as the same operator; otherwise the requested
 * adversary, or the one `choose` picks, recorded before anything is signed.
 */
export const resolveDevnetStackDrillRoles = async (
  input: Readonly<{
    journeyDirectory: string;
    requested: number | undefined;
    choose(): Promise<number>;
  }>,
): Promise<DevnetStackDrillRoles> => {
  const recorded = recordedDevnetStackDrillRoles(input.journeyDirectory);
  if (recorded !== undefined) {
    if (
      input.requested !== undefined &&
      input.requested !== recorded.adversaryNode
    )
      throw new Error(
        `${DEVNET_STACK_ADVERSARY_NODE_ENV} names node ${input.requested.toString()}, but this journey run already signs as node ${recorded.adversaryNode.toString()}'s operator; use another run id`,
      );
    return recorded;
  }
  const roles = rolesWithAdversary(input.requested ?? (await input.choose()));
  const path = recordPath(input.journeyDirectory);
  mkdirSync(dirname(path), { recursive: true, mode: 0o700 });
  writeDurableJson(path, {
    ...roles,
    chosen: input.requested === undefined ? "scheduler" : "requested",
    recordedAt: new Date().toISOString(),
  });
  return roles;
};
