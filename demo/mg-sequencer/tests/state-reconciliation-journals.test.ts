import { describe, expect, it } from "vitest";

import { evaluateStateReconciliation } from "../src/commands/state-reconciliation.check-ledger-cache.js";
import {
  CONFIRMED,
  expectOnlyFailure,
  GENESIS,
  h28,
  h32,
  input,
  journal,
  REMOVED,
  statuses,
  TIP,
  type World,
} from "./state-reconciliation.consistent-sql.js";

describe("state reconciliation journals", () => {
  it("groups active siblings by their prepared L1 transaction and rejects competing commits", () => {
    const first = h28("a2"),
      second = h28("a3");
    const check = (preparedTxHash: string) =>
      statuses(
        evaluateStateReconciliation(
          input(({ sql }) => ({
            sql: {
              ...sql,
              journals: [
                ...sql.journals,
                journal({
                  headerHash: first,
                  status: "unlanded",
                  baseTailHeaderHash: TIP,
                  preparedTxHash: h32("10"),
                  intendedTxHash: null,
                }),
                journal({
                  headerHash: second,
                  status: "unlanded",
                  baseTailHeaderHash: first,
                  preparedTxHash,
                  intendedTxHash: null,
                }),
              ],
              activeHeaderHashes: [first, second],
            },
          })),
        ),
      )["state-queue-journal"];
    expect(check(h32("10"))).toBe("PASS");
    expect(check(h32("11"))).toBe("FAIL");
  });

  it("state-queue-journal fails alone when an on-chain header has no journal", () => {
    const report = evaluateStateReconciliation(
      input(({ sql }) => ({
        sql: {
          ...sql,
          journals: sql.journals.filter((j) => j.headerHash !== TIP),
        },
      })),
    );
    expectOnlyFailure(report, "state-queue-journal", "no journal");
  });

  it("state-queue-journal fails alone when a finalized journal is neither on L1 nor merged", () => {
    const report = evaluateStateReconciliation(
      input(({ sql }) => ({
        sql: {
          ...sql,
          journals: [
            ...sql.journals,
            journal({ headerHash: h28("0f"), baseTailHeaderHash: TIP }),
          ],
        },
      })),
    );
    expectOnlyFailure(
      report,
      "state-queue-journal",
      "neither on the L1 queue nor merged",
    );
  });

  it("state-queue-journal accepts an older finalized journal beyond an incomplete merged walk only when it ends before the confirmed state", () => {
    const beyondGap = (endTimeMs: number) =>
      evaluateStateReconciliation(
        input(({ sql }) => ({
          sql: {
            ...sql,
            journals: [
              ...sql.journals.map((j) =>
                j.headerHash === CONFIRMED
                  ? { ...j, baseTailHeaderHash: h28("f7") }
                  : j,
              ),
              journal({
                headerHash: h28("01"),
                baseTailHeaderHash: GENESIS,
                endTimeMs,
              }),
            ],
          },
        })),
      );
    // Siblings of the merged frontier can share its end time.
    expectOnlyFailure(
      beyondGap(500),
      "state-queue-journal",
      "neither on the L1 queue nor merged",
    );
    const older = beyondGap(100);
    expect(statuses(older)["state-queue-journal"]).toBe("PASS");
    expect(
      older.checks
        .find((c) => c.id === "state-queue-journal")
        ?.notes.join("\n"),
    ).toContain("treated as merged");
    expectOnlyFailure(
      beyondGap(9_000),
      "state-queue-journal",
      "neither on the L1 queue nor merged",
    );
  });

  it("state-queue-journal treats a landed removal whose journal the rebase has not disposed of as in-flight", () => {
    const mutate = ({ sql }: World): Partial<World> => ({
      sql: {
        ...sql,
        journals: sql.journals.map((j) =>
          j.headerHash === REMOVED
            ? { ...j, status: "landed", deadCause: null }
            : j,
        ),
        activeHeaderHashes: [REMOVED],
      },
    });
    const strict = evaluateStateReconciliation(input(mutate));
    expect(statuses(strict)["state-queue-journal"]).toBe("FAIL");
    const accepted = evaluateStateReconciliation(input(mutate, true));
    expect(statuses(accepted)["state-queue-journal"]).toBe("PASS");
    expect(
      accepted.checks.find((c) => c.id === "state-queue-journal")?.reason,
    ).toContain("accepted");
  });

  it("passes a signed-intent journal dead for a replacement whose header never landed", () => {
    // The replaced intent shares its base with the landed replacement (TIP),
    // which took its slot, and no landed removal names it: nothing on L1
    // ever held it.
    const report = evaluateStateReconciliation(
      input(({ sql }) => ({
        sql: {
          ...sql,
          journals: [
            ...sql.journals,
            journal({
              headerHash: h28("3b"),
              status: "unlanded",
              deadCause: `block ${TIP} took the slot after its base ${CONFIRMED}`,
              intendedTxHash: h32("3e"),
            }),
          ],
        },
      })),
    );
    for (const check of report.checks) {
      expect(check.status, `${check.id}: ${check.reason}`).toBe("PASS");
    }
  });
});
