import { expect, it } from "vitest";

import { assertLibp2pDaRetentionDays } from "../src/config.parse-libp2p-da-committee-peers.js";

it("binds a longer configured retention of 120 days and refuses an above-floor shorter window", () => {
  expect(
    assertLibp2pDaRetentionDays({
      runtimeRetentionDays: 120,
      manifestRetentionDays: 120,
    }),
  ).toBe(120);
  for (const runtimeRetentionDays of [15, 119, 121])
    expect(() =>
      assertLibp2pDaRetentionDays({
        runtimeRetentionDays,
        manifestRetentionDays: 120,
      }),
    ).toThrow();
});
