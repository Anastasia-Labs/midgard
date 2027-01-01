import { describe, expect, it } from "vitest";

import { buildOpenLoopPlacementProof } from "../src/commands/stress-open-loop.js";

describe("open-loop placement proof", () => {
  it("treats the tooling CLI as a load generator outside the node process", () => {
    const proof = buildOpenLoopPlacementProof({
      argv: [
        "/usr/bin/node",
        "/repo/demo/midgard-node-tools/dist/index.js",
        "e2e-stress-l2-throughput",
        "--load-model",
        "open-loop-upper-bound",
      ],
    });
    expect(proof.insideMidgardNodeProcess).toBe(false);
    expect(proof.validForUpperBoundClaim).toBe(true);
    expect(proof.notes).toEqual([]);
  });

  it("flags the operator binary itself as the node process", () => {
    for (const argv of [
      ["/usr/bin/node", "/repo/demo/mg-sequencer/dist/index.js", "listen"],
      ["/usr/bin/node", "/repo/demo/mg-sequencer/dist/index.js", "utxos"],
      ["/usr/bin/node", "C:\\repo\\demo\\mg-sequencer\\dist\\index.js", "x"],
      ["/usr/bin/node", "./dist/index.js", "listen"],
    ]) {
      const proof = buildOpenLoopPlacementProof({ argv });
      expect(proof.insideMidgardNodeProcess).toBe(true);
      expect(proof.validForUpperBoundClaim).toBe(false);
      expect(proof.notes).toContain("load_generator_inside_node_process");
    }
  });
});
