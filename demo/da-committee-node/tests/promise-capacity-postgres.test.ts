import { afterAll, afterEach, describe, expect, it } from "vitest";

import {
  type PromiseCapacityEvidence,
  promiseCapacityEvidenceKey,
} from "../src/availability/promise-capacity-evidence.js";
import type { L1SourceState } from "../src/store.committee-store.js";
import { PostgresCommitteeStore } from "../src/store/postgres.postgres-committee-store.js";
import { postgresTestDatabases } from "./helpers/postgres-database.js";

const databases = postgresTestDatabases("codex_rel_promise_capacity");
const stores = new Set<PostgresCommitteeStore>();
afterEach(async () => {
  for (const store of stores) await store.close();
  stores.clear();
});
afterAll(async () => databases.dropAll());
const identity = {
  deploymentFingerprint: "ab".repeat(28),
  actorId: "ef".repeat(28),
};
const record: PromiseCapacityEvidence = {
  ...identity,
  headerHash: "12".repeat(28),
  commitmentDigest: "34".repeat(32),
  cutoffTimeMs: 100000,
  recoveryDepth: 2160,
  retirementKind: "open_cutoff",
  point: { slot: 100, blockNo: 100, blockHash: "56".repeat(32) },
};
const source: L1SourceState = {
  schemaVersion: 1,
  sourceMode: "local_node",
  network: "Preprod",
  authoritySha256: "78".repeat(32),
  status: "healthy",
  observations: [],
  observedAt: "2026-10-02T00:00:00.000Z",
};
const open = async (url: string) => {
  const store = await PostgresCommitteeStore.open(url);
  stores.add(store);
  return store;
};

describe("Postgres durable promise capacity evidence", () => {
  it("requires durable source authority before any capacity write", async () => {
    const store = await open((await databases.create()).url);
    await expect(store.savePromiseCapacityEvidence(record)).rejects.toThrow(
      "lacks durable L1 source state",
    );
    await store.saveL1SourceState(source);
    await store.savePromiseCapacityEvidence(record);
    expect(
      await store.getPromiseCapacityEvidence(
        promiseCapacityEvidenceKey(record),
      ),
    ).toEqual(record);
  });
  it("serializes first capture and fences a stale point replacement", async () => {
    const store = await open((await databases.create()).url);
    await store.saveL1SourceState(source);
    const later = {
      ...record,
      point: { slot: 101, blockNo: 101, blockHash: "9a".repeat(32) },
    };
    const captures = await Promise.all([
      store.savePromiseCapacityEvidence(record),
      store.savePromiseCapacityEvidence(later),
    ]);
    expect(captures[0]).toEqual(captures[1]);
    const captured = captures[0]!;
    await expect(
      store.savePromiseCapacityEvidence(later, "stale-point"),
    ).rejects.toThrow("compare-and-set");
    expect(
      await store.getPromiseCapacityEvidence(
        promiseCapacityEvidenceKey(record),
      ),
    ).toEqual(captured);
  });
});
