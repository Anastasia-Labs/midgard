import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import { expect, it } from "vitest";

import {
  buildNodes,
  type CandidateStatus,
  cascadeRejectDescendants,
} from "../src/phase-b/candidate-graph.js";
import type { RejectedTx } from "../src/types.js";
import { makePhaseBCandidate, outRefFromByte } from "./validation-fixtures.js";

it("reaches the last referencer when a rejected producer has a block-wide fan-out", () => {
  const count = MIDGARD_CONSENSUS_LIMITS.maxL2TransactionCount;
  const [root, producer, leaf] = buildNodes(
    [1, 2, 3].map((n) => makePhaseBCandidate({ spent: [outRefFromByte(n)] })),
  );
  root.children.add(1);
  for (let i = 2; i < count; i++) producer.children.add(i);
  // All but the final referencer were rejected through another parent.
  // Their candidate data is never read, so reuse one leaf for those slots.
  const nodes = Array<typeof leaf>(count).fill(leaf);
  nodes[0] = root;
  nodes[1] = producer;
  const status = Array<CandidateStatus>(count).fill("rejected");
  status[1] = "pending";
  status[count - 1] = "pending";
  const rejected: RejectedTx[] = [];

  cascadeRejectDescendants(nodes, 0, status, rejected);

  expect(rejected.map(({ txId }) => txId)).toEqual([
    producer.candidate.ledgerTx.txId,
    leaf.candidate.ledgerTx.txId,
  ]);
  expect(status[count - 1]).toBe("rejected");
});
