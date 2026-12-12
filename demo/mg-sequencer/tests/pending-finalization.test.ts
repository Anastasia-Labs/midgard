import { MIDGARD_CONSENSUS_PROFILE_ID } from "@al-ft/midgard-core/consensus-profile";
import * as SDK from "@al-ft/midgard-sdk/core";
import { describe, expect, it } from "vitest";

import { PendingBlockFinalizationsDB } from "../src/database/index.js";
import {
  compressJournalBytes,
  decodeLedgerDelta,
  encodeLedgerDelta,
} from "../src/database/pendingBlockFinalizations.parse-pending-block-finalization.js";
import {
  parseNativeMpfReplay,
  parsePendingBlockFinalizationMetadata,
} from "../src/database/pendingBlockFinalizations.parse-pending-block-finalization-metadata.js";

const ROOT = SDK.EMPTY_MERKLE_TREE_ROOT;
const CANDIDATE_ROOT = "11".repeat(32);
const HUB_ORACLE_POLICY_ID = "ab".repeat(28);

const metadata =
  (): PendingBlockFinalizationsDB.PendingBlockFinalizationMetadata => ({
    hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
    consensusProfileId: MIDGARD_CONSENSUS_PROFILE_ID,
    stateQueueLeaseToken: "lease-v1",
    baseSnapshotId: "snapshot-v1",
    baseTailOutRef: `${"12".repeat(32)}#0`,
    baseTailHeaderHash: Buffer.alloc(28, 0x12),
    baseTailDatumCbor: "d87980",
    baseRoots: {
      utxosRoot: ROOT,
      forcedTransactionsRoot: ROOT,
      transactionsRoot: ROOT,
      depositsRoot: ROOT,
      withdrawalsRoot: ROOT,
    },
    blockStartTime: new Date("2026-06-20T00:00:00.000Z"),
    expectedRoots: {
      utxosRoot: CANDIDATE_ROOT,
      forcedTransactionsRoot: ROOT,
      transactionsRoot: ROOT,
      depositsRoot: ROOT,
      withdrawalsRoot: ROOT,
      transitionTraceRoot: ROOT,
      eventToStepRoot: ROOT,
    },
    expectedCounts: {
      withdrawalCount: 0n,
      forcedTransactionCount: 0n,
      l2TransactionCount: 0n,
      depositCount: 0n,
      totalEventCount: 0n,
      transitionStepCount: 0n,
    },
  });

const ledgerDelta = (): PendingBlockFinalizationsDB.LedgerDeltaInput => ({
  spent: [Buffer.from("0102", "hex")],
  produced: [
    {
      [PendingBlockFinalizationsDB.UtxoColumns.OUTREF]: Buffer.from(
        "0304",
        "hex",
      ),
      [PendingBlockFinalizationsDB.UtxoColumns.OUTPUT]: Buffer.from(
        "0506",
        "hex",
      ),
    },
  ],
});

describe("pending journal metadata", () => {
  it("binds the consensus profile, roots, and event counts to the journal", () => {
    const valid = metadata();
    expect(parsePendingBlockFinalizationMetadata(valid)).toEqual(valid);
    const { consensusProfileId: _profile, ...missing } = valid;
    for (const invalid of [
      missing,
      { ...valid, consensusProfileId: "midgard-consensus-v0" },
      { ...valid, unknownSnapshot: [] },
      { ...valid, baseRoots: { ...valid.baseRoots, utxoRoot: ROOT } },
      {
        ...valid,
        expectedCounts: { ...valid.expectedCounts, depositCount: 1n },
      },
    ])
      expect(() => parsePendingBlockFinalizationMetadata(invalid)).toThrow();
  });

  it("binds replay roots to the journal and the event count to the replay", () => {
    const replay = {
      schema: 1,
      ownerBinarySha256: Buffer.alloc(32, 0x21),
      baseRoot: Buffer.from(ROOT, "hex"),
      candidateRoot: Buffer.from(CANDIDATE_ROOT, "hex"),
      eventLog: Buffer.alloc(92, 0x22),
      eventLogDigest: Buffer.alloc(32, 0x23),
      eventRoots: Buffer.alloc(0),
      eventCount: 0,
    };
    expect(parseNativeMpfReplay(replay, metadata())).toEqual(replay);
    for (const invalid of [
      { ...replay, candidateRoot: replay.baseRoot },
      { ...replay, eventLog: replay.eventLog.subarray(1) },
      { ...replay, eventCount: 1 },
    ])
      expect(() => parseNativeMpfReplay(invalid, metadata())).toThrow();
  });
});

describe("persisted ledger delta", () => {
  it("round trips spent references and output bytes, including an empty delta", () => {
    for (const delta of [ledgerDelta(), { spent: [], produced: [] }]) {
      expect(
        decodeLedgerDelta({ ledger_delta: encodeLedgerDelta(delta) }),
      ).toEqual(delta);
    }
  });

  it.each([
    ["wrong envelope length", "8180"],
    ["non-minimal array length", "82980080"],
    ["missing output", "828081814101"],
    ["truncated output", "82808182410141"],
    ["trailing data", "82808000"],
    ["non-byte spent reference", "82810080"],
    ["empty spent reference", "82814080"],
    ["empty produced reference", "82808182404101"],
    ["empty output", "82808182410140"],
    ["duplicate spent reference", "82824101410180"],
    ["duplicate produced reference", "82808282410141028241014103"],
    ["spent and produced overlap", "82814101818241014102"],
  ])("rejects %s", (_reason, hex) => {
    const bytes = compressJournalBytes(Buffer.from(hex, "hex"));
    expect(() => decodeLedgerDelta({ ledger_delta: bytes })).toThrow();
  });
});
