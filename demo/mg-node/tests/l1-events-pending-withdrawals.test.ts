import { openSqliteFactStore } from "@al-ft/midgard-l1-follower";
import { EVENTS_TABLE, eventSchema } from "@al-ft/midgard-l1-follower/events";
import { signedWithdrawal } from "@al-ft/midgard-sdk/test-support/signed-withdrawal";
import { expect, it } from "vitest";

import { createFollowerL1EventsReader } from "../src/projection/l1-events.js";

it("leaves out an output only for a withdrawal that would pay it out", async () => {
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
  await store.start();
  try {
    const own = signedWithdrawal({ txId: "a1".repeat(32) });
    // Anybody can sign an order that names somebody else's output.
    const hostile = signedWithdrawal({
      txId: "a2".repeat(32),
      signer: 0x77,
      holder: 0x31,
    });
    const settled = signedWithdrawal({ txId: "a3".repeat(32) });
    const add = (index: number, payload: string, retiredSlot: number | null) =>
      store.transaction("write", (tx) =>
        tx.query(
          `INSERT INTO ${EVENTS_TABLE} (kind, event_key, event_id, inclusion_time, facts_cbor, payload_cbor, original_assets_cbor, admission_tx_hash, admission_output_index, admission_tx_index, admitted_block_hash, admitted_height, admitted_slot, retired_slot) VALUES ('withdrawal', ?, ?, 0, x'', ?, x'', ?, 0, 0, x'', 0, 0, ?)`,
          [
            Buffer.from([index]),
            Buffer.from([index]),
            Buffer.from(payload, "hex"),
            Buffer.alloc(32, index),
            retiredSlot,
          ],
        ),
      );
    // The event datum: its id, then the withdrawal information.
    const payloadOf = ({ order }: typeof own) =>
      `d8799fd8799f00${order.eventInfoCbor}ffff`;
    await add(1, payloadOf(own), null);
    await add(2, payloadOf(hostile), null);
    await add(3, payloadOf(settled), 5);
    await add(4, "ff", null);

    const pending = await createFollowerL1EventsReader({
      store,
      network: "Preprod",
    }).pendingWithdrawals();
    const excludes = (withdrawal: typeof own, output = withdrawal.output) =>
      pending.excludes(withdrawal.order.ledgerOutRef.toString("hex"), output);
    expect([own, hostile, settled].map((order) => excludes(order))).toEqual([
      true,
      false,
      false,
    ]);
    // An L1 rollback can put another output at the same outref.
    expect(excludes(own, signedWithdrawal({ signer: 0x77 }).output)).toBe(
      false,
    );
    expect(excludes(own)).toBe(true);
  } finally {
    await store.close();
  }
});
