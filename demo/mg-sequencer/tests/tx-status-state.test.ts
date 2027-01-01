import { describe, expect, it } from "vitest";

import { resolveTxStatus } from "../src/commands/tx-status.js";

describe("resolveTxStatus", () => {
  const base = {
    admissionStatus: null,
    txIdHex: "ab",
    rejection: null,
    inImmutable: false,
    inMempool: false,
    inProcessedMempool: false,
  };

  it.each([
    [
      "rejected",
      {
        rejection: {
          rejectCode: "E_MIN_FEE",
          rejectDetail: "10 < 20",
          createdAtIso: "2026-01-01T00:00:00.000Z",
        },
      },
      "rejected",
    ],
    ["committed", { inImmutable: true }, "committed"],
    ["pending_commit", { inProcessedMempool: true }, "pending_commit"],
    ["accepted", { inMempool: true }, "accepted"],
    ["not_found", {}, "not_found"],
  ] as const)("returns %s", (_name, overrides, expected) => {
    expect(resolveTxStatus({ ...base, ...overrides }).status).toBe(expected);
  });

  it("marks committed as immutable inclusion, not a finalized ledger merge", () => {
    expect(resolveTxStatus({ ...base, inImmutable: true })).toMatchObject({
      committedMeaning: "immutable_db_inclusion_not_confirmed_ledger_merge",
      confirmedLedgerFinalized: false,
    });
  });
});
