import { deriveBridgedL1PolicyId } from "@al-ft/midgard-core/bridged-assets";
import { openSqliteFactStore } from "@al-ft/midgard-l1-follower";
import {
  BRIDGED_POLICIES_TABLE,
  eventSchema,
} from "@al-ft/midgard-l1-follower/events";
import { describe, expect, it } from "vitest";

import { createFollowerL1EventsReader } from "../src/projection/l1-events.js";

describe("createFollowerL1EventsReader.bridgedPolicies", () => {
  it("resolves persisted bridged policies with filtering, deduplication, and empty queries", async () => {
    const store = openSqliteFactStore({
      path: ":memory:",
      securityParameter: 10,
      trackedSet: {
        addresses: new Set(),
        paymentCredentials: new Set(),
        policies: new Set(),
      },
      schemas: [eventSchema("sqlite")],
    });
    const started = await store.start();
    expect(started.kind).toBe("ready");
    try {
      const l1A = "0a".repeat(28);
      const l1B = "ab".repeat(28);
      const l2A = deriveBridgedL1PolicyId(l1A);
      const l2B = deriveBridgedL1PolicyId(l1B);
      await store.transaction("write", async (tx) => {
        await tx.query(
          `INSERT INTO ${BRIDGED_POLICIES_TABLE} (l2_policy_id, l1_policy_id, first_admitted_slot) VALUES (?, ?, ?)`,
          [l2A, l1A, 100],
        );
        await tx.query(
          `INSERT INTO ${BRIDGED_POLICIES_TABLE} (l2_policy_id, l1_policy_id, first_admitted_slot) VALUES (?, ?, ?)`,
          [l2B, l1B, 101],
        );
      });

      const reader = createFollowerL1EventsReader({
        store,
        network: "Preprod",
        forcedOrderPolicyId: "f0".repeat(28),
        projection: { queryWithdrawalProjection: () => undefined },
      });
      expect(await reader.bridgedPolicies([])).toEqual({});
      expect(await reader.bridgedPolicies([l2A])).toEqual({ [l2A]: l1A });
      expect(await reader.bridgedPolicies([l2B, l2A, l2B])).toEqual({
        [l2B]: l1B,
        [l2A]: l1A,
      });
      expect(await reader.bridgedPolicies(["cc".repeat(28)])).toEqual({});
    } finally {
      await store.close();
    }
  });
});
