import { mkdtemp, readFile, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { afterAll, describe, expect, it } from "vitest";

import {
  chooseDevnetStackAdversary,
  DEVNET_STACK_ADVERSARY_NODE_ENV,
  DEVNET_STACK_ADVERSARY_SHIFT_NEED_MS,
  recordedDevnetStackDrillRoles,
  requestedDevnetStackAdversary,
  resolveDevnetStackDrillRoles,
} from "./devnet-stack-drill-roles.js";

const SHIFT_MS = 30 * 60_000;
const operators = { 1: "bb".repeat(28), 2: "aa".repeat(28) };
const choose = (
  appointment: { operator: string; startTimeMs: number } | undefined,
  nowMs: number,
) =>
  chooseDevnetStackAdversary({
    appointment,
    nowMs,
    shiftDurationMs: SHIFT_MS,
    operators,
  });

describe("the adversary of a devnet stack drill", () => {
  it("is the scheduled operator's node while enough of its shift remains", () => {
    expect(choose({ operator: operators[1], startTimeMs: 0 }, 60_000)).toBe(1);
    expect(choose({ operator: operators[2], startTimeMs: 0 }, 60_000)).toBe(2);
    expect(
      choose(
        { operator: operators[1], startTimeMs: 0 },
        SHIFT_MS - DEVNET_STACK_ADVERSARY_SHIFT_NEED_MS,
      ),
    ).toBe(1);
  });

  it("is the other node, whose shift is next, once too little of the shift remains", () => {
    const late = SHIFT_MS - DEVNET_STACK_ADVERSARY_SHIFT_NEED_MS + 1;
    expect(choose({ operator: operators[1], startTimeMs: 0 }, late)).toBe(2);
    expect(choose({ operator: operators[2], startTimeMs: 0 }, late)).toBe(1);
    // A shift that has ended passes to the other operator too.
    expect(
      choose({ operator: operators[1], startTimeMs: 0 }, 2 * SHIFT_MS),
    ).toBe(2);
  });

  it("is the node whose operator the scheduler appoints first when it appoints nobody yet", () => {
    // The first appointment goes to the active operator with the highest key.
    expect(choose(undefined, 0)).toBe(1);
    expect(
      chooseDevnetStackAdversary({
        appointment: undefined,
        nowMs: 0,
        shiftDurationMs: SHIFT_MS,
        operators: { 1: operators[2], 2: operators[1] },
      }),
    ).toBe(2);
  });

  it("refuses a scheduler that appoints an operator of another stack", () => {
    expect(() =>
      choose({ operator: "cc".repeat(28), startTimeMs: 0 }, 0),
    ).toThrow("neither operator of this devnet stack");
  });
});

describe("a journey run's drill roles", () => {
  const directories: string[] = [];
  afterAll(() =>
    Promise.all(
      directories.map((directory) =>
        rm(directory, { recursive: true, force: true }),
      ),
    ),
  );
  const journeyDirectory = async () => {
    const directory = await mkdtemp(join(tmpdir(), "drill-roles-"));
    directories.push(directory);
    return join(directory, "fault-journeys/drill-1");
  };

  it("are chosen once and kept by a run that opens again", async () => {
    const directory = await journeyDirectory();
    expect(recordedDevnetStackDrillRoles(directory)).toBeUndefined();
    expect(
      await resolveDevnetStackDrillRoles({
        journeyDirectory: directory,
        requested: undefined,
        choose: () => Promise.resolve(1),
      }),
    ).toEqual({ adversaryNode: 1, honestNode: 2 });
    // The scheduler has moved on; the run still signs as the same operator.
    expect(
      await resolveDevnetStackDrillRoles({
        journeyDirectory: directory,
        requested: undefined,
        choose: () => Promise.resolve(2),
      }),
    ).toEqual({ adversaryNode: 1, honestNode: 2 });
    expect(
      JSON.parse(await readFile(join(directory, "drill-roles.json"), "utf8")),
    ).toMatchObject({ adversaryNode: 1, honestNode: 2, chosen: "scheduler" });
  });

  it("take the adversary the environment names, and refuse another once recorded", async () => {
    const directory = await journeyDirectory();
    const requested = requestedDevnetStackAdversary({
      [DEVNET_STACK_ADVERSARY_NODE_ENV]: "2",
    });
    expect(
      await resolveDevnetStackDrillRoles({
        journeyDirectory: directory,
        requested,
        choose: () => Promise.reject(new Error("the scheduler was read")),
      }),
    ).toEqual({ adversaryNode: 2, honestNode: 1 });
    await expect(
      resolveDevnetStackDrillRoles({
        journeyDirectory: directory,
        requested: 1,
        choose: () => Promise.resolve(1),
      }),
    ).rejects.toThrow("already signs as node 2's operator");
  });

  it("refuse an adversary that is not a node of the stack", () => {
    expect(requestedDevnetStackAdversary({})).toBeUndefined();
    expect(() =>
      requestedDevnetStackAdversary({ [DEVNET_STACK_ADVERSARY_NODE_ENV]: "3" }),
    ).toThrow("must be 1");
  });
});
