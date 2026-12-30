import { describe, it } from "vitest";

import {
  registerBreadthCorpus,
  retainRedeemerBreadth,
} from "./helpers/data-breadth-boundary-suite.js";

if (process.env.MIDGARD_BOUNDARY_CORPUS_JSONL !== undefined) {
  registerBreadthCorpus();
} else {
  describe("canonical V1 Cardano Data breadth boundaries", () => {
    it(
      "retains maximum map breadth through genuine Cardano redeemers and the Midgard schema projection",
      retainRedeemerBreadth(["map"]),
      600_000,
    );
  });
}
