import { describe, it } from "vitest";

import { retainRedeemerBreadth } from "./data-breadth-boundary.test.js";

describe("canonical V1 Cardano Data breadth boundaries", () => {
  it(
    "retains maximum constructor breadth through genuine Cardano redeemers and the Midgard schema projection",
    retainRedeemerBreadth(["constructor"]),
    600_000,
  );
});
