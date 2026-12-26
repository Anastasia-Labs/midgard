import type { DerivationContext } from "@al-ft/midgard-l1-follower";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";
import { expect, it } from "vitest";

import { closeUnreferencedDepartures } from "../../src/l1-follower/projection.departed-headers.js";
import { WATCHER_DEPARTED_HEADERS_TABLE } from "../../src/l1-follower/tables.js";

it("retains the confirmed tip after one merge drains two nodes whose attested versions have no link", async () => {
  const first = Buffer.alloc(28, 1);
  const tip = Buffer.alloc(28, 2);
  const confirmed = {
    ...SDK.makeGenesisConfirmedState(0n),
    headerHash: tip.toString("hex"),
    prevHeaderHash: first.toString("hex"),
    protocolVersion: 1n,
  };
  const datum = SDK.nodeViewToLinkedListDatum({
    key: "Empty",
    next: "Empty",
    data: Data.castTo(confirmed, SDK.ConfirmedState),
  });
  const closed: Buffer[] = [];
  await closeUnreferencedDepartures({
    block: { point: { slot: 42 } },
    tx: {
      query: async (sql: string, params: unknown[]) => {
        if (sql.startsWith("UPDATE")) {
          closed.push(params[1] as Buffer);
          return [];
        }
        if (sql.includes(WATCHER_DEPARTED_HEADERS_TABLE)) {
          return [first, tip].map((header_hash) => ({
            header_hash,
            kind: "merged",
            from_slot: 42,
            departure_tx_index: 2,
            next_header_hash: null,
          }));
        }
        return sql.includes("'root'")
          ? [
              {
                kind: "root",
                datum_cbor: Buffer.from(
                  Data.to(datum, SDK.LinkedListDatum),
                  "hex",
                ),
              },
            ]
          : [];
      },
    },
  } as unknown as DerivationContext);
  expect(closed).toEqual([first]);
});
