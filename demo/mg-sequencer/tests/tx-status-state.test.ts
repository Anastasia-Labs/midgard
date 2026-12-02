import { describe, expect, it } from "vitest";

import {
  resolveTxStatus,
  resolveTxStatusBatch,
} from "../src/commands/tx-status.js";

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

  it("resolves batch statuses with the same priority as single status", () => {
    const statuses = resolveTxStatusBatch({
      txIdsHex: ["aa", "bb", "cc"],
      rejectionsByTxId: new Map([
        [
          "cc",
          {
            rejectCode: "E_PHASE_B",
            rejectDetail: "double spend",
            createdAtIso: "2026-01-01T00:00:00.000Z",
          },
        ],
      ]),
      admissionStatusByTxId: new Map([
        ["aa", "queued"],
        ["bb", "validating"],
      ]),
      immutableTxIds: new Set(["aa"]),
      mempoolTxIds: new Set(["bb"]),
      processedMempoolTxIds: new Set<string>(),
      headerEvidenceByTxId: new Map([
        [
          "aa",
          {
            headerHash: "11".repeat(28),
            headerStatus: "finalized",
            mergeStatus: "finalized",
            confirmedLedgerFinalized: true,
          },
        ],
      ]),
    });

    expect(statuses.map((status) => status.status)).toEqual([
      "committed",
      "accepted",
      "rejected",
    ]);
    expect(statuses[0]).toMatchObject({
      headerStatus: "finalized",
      confirmedLedgerFinalized: true,
    });
  });
});
