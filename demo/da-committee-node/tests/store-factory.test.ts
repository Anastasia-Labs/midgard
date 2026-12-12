import { describe, expect, it } from "vitest";

import { openCommitteeStore } from "../src/store/factory.js";
import { PostgresCommitteeStore } from "../src/store/postgres.postgres-committee-store.js";
import {
  openTestCommitteeStore,
  testStoreDatabase,
} from "./helpers/committee-store.js";

describe("openCommitteeStore", () => {
  it("opens the Postgres store for a database config", async () => {
    const database = await testStoreDatabase();
    const store = await openCommitteeStore({
      kind: "database",
      url: database.url,
    });
    try {
      expect(store).toBeInstanceOf(PostgresCommitteeStore);
    } finally {
      await store.close?.();
    }
  });

  it("rejects non-Postgres DA_COMMITTEE_DATABASE_URL values", async () => {
    await expect(
      openCommitteeStore({
        kind: "database",
        url: "sqlite:///tmp/watcher.db",
      }),
    ).rejects.toThrow(/postgres/);
  });

  it("refuses a store stamped with another deployment's hubOraclePolicyId", async () => {
    const store = await openTestCommitteeStore();
    const hubOraclePolicyId = "11".repeat(28);
    await store.initDeployment(hubOraclePolicyId);
    await expect(store.getDeployment()).resolves.toEqual({ hubOraclePolicyId });
    await expect(store.initDeployment("44".repeat(28))).rejects.toThrow(
      /stale_deployment_state_requires_fresh_redeploy/u,
    );
  });
});
