import { describe, expect, it } from "vitest";

import { resolveSequencerDaPublisher } from "../src/da/da-backend.js";

describe("DA publisher for a derived contract bundle", () => {
  it("publishes under the bundle's DA scheme", async () => {
    const lucid = {} as never;
    const daVerifier = { withdrawalScriptHash: "55".repeat(28) } as never;

    for (const daScheme of ["committee-v1", "celestia-v1"] as const) {
      const publisher = await resolveSequencerDaPublisher({
        contracts: { daScheme, daVerifier },
        deploymentIdentity: { kind: "derived" },
        lucid,
      });
      expect(publisher.scheme).toBe(daScheme);
    }
  });
});
