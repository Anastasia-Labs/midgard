import { describe, it } from "vitest";

import { retainRedeemerBreadth } from "./helpers/data-breadth-boundary-suite.js";

describe("canonical V1 Cardano Data breadth boundaries", () => {
  it(
    "retains maximum list breadth through genuine Cardano redeemers and the Midgard schema projection",
    retainRedeemerBreadth(["list"]),
    600_000,
  );
});
