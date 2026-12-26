import { replacePlutusConstrFieldCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import { openSqliteFactStore } from "@al-ft/midgard-l1-follower";
import { EVENTS_TABLE, eventSchema } from "@al-ft/midgard-l1-follower/events";
import { WithdrawalValidity } from "@al-ft/midgard-sdk/core";
import { signedWithdrawal } from "@al-ft/midgard-sdk/test-support/signed-withdrawal";
import { Data } from "@lucid-evolution/lucid";
import { expect, it } from "vitest";

import { createFollowerL1EventsReader } from "../src/projection/l1-events.js";
import type { ProjectedWithdrawalRow } from "../src/projection/types.js";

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
    const refused = signedWithdrawal({ txId: "a4".repeat(32) });
    const undecided = signedWithdrawal({ txId: "a5".repeat(32) });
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
    await add(4, payloadOf(refused), null);
    await add(5, "ff", null);
    await add(6, payloadOf(undecided), null);

    // A block has decided `own` and `refused`; L1 still holds both orders.
    const verdicts = new Map([
      [1, own.order.eventInfoCbor],
      [
        4,
        replacePlutusConstrFieldCbor(
          refused.order.eventInfoCbor,
          [2],
          Data.to("NonExistentWithdrawalUtxo", WithdrawalValidity),
        ),
      ],
    ]);
    const pending = await createFollowerL1EventsReader({
      store,
      network: "Preprod",
      forcedOrderPolicyId: "f0".repeat(28),
      projection: {
        queryWithdrawalProjection: (eventId) => {
          const withdrawalInfoCborHex = verdicts.get(eventId[0]!);
          return withdrawalInfoCborHex === undefined
            ? undefined
            : ({ withdrawalInfoCborHex } as ProjectedWithdrawalRow);
        },
      },
    }).pendingWithdrawals();
    const excludes = ({ order, output }: typeof own) =>
      pending.excludes(order.ledgerOutRef.toString("hex"), output);
    expect(
      [own, undecided, hostile, settled, refused].map((order) =>
        excludes(order),
      ),
    ).toEqual([true, true, false, false, false]);
  } finally {
    await store.close();
  }
});
