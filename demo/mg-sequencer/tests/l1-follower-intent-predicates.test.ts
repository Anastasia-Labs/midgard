/**
 * The node's family predicates over the follower's projections,
 * each in both polarities, on the node database:
 *
 * - merge: the header it names is the queue's head, and it spends the head
 *   and the root;
 * - dispute_defense: every input is still a live fact.
 *
 * The commit predicate is in `l1-follower-intent-predicates-commit.test.ts`,
 * the operator-set transitions in
 * `l1-follower-intent-predicates-operators.test.ts`, and the reference-script
 * and stake-registration families in
 * `l1-follower-intent-predicates-wallet.test.ts`.
 */
import type { FactStore } from "@al-ft/midgard-l1-follower";
import { afterEach, beforeAll, describe, expect, it } from "vitest";

import { openPredicateScenario } from "./helpers/intent-predicates-scenario.js";
import {
  loadOperatorSetChainFixture,
  type OperatorSetChainFixture,
} from "./helpers/operator-set-chain.js";

const opened: FactStore[] = [];
let fixture: OperatorSetChainFixture;
beforeAll(async () => {
  fixture = await loadOperatorSetChainFixture();
}, 120_000);
afterEach(async () => {
  await Promise.all(opened.splice(0).map((store) => store.close()));
});

const open = () => openPredicateScenario(fixture, opened);

describe("the node's family predicates over the follower's projections", () => {
  it("merge: wanted while its header is the head and it spends the head and the root", async () => {
    const s = await open();
    const header = Buffer.from(s.firstHash, "hex");
    const merge = await s.record(
      "merge",
      `merge:head=${s.firstHash}`,
      s.spend([s.root, s.head]),
      header,
    );
    expect(await s.verdict(merge)).toBe(true);
    const other = await s.record(
      "merge",
      "merge:head=other",
      s.spend([s.root, s.head], { nonce: s.nonce() }),
      Buffer.alloc(28, 0xee),
    );
    expect(await s.verdict(other)).toBe(false);
    const headOnly = await s.record(
      "merge",
      `merge:head=${s.firstHash}:head-only`,
      s.spend([s.head]),
      header,
    );
    expect(await s.verdict(headOnly)).toBe(false);
  });

  it("dispute_defense: wanted while every input is live", async () => {
    const s = await open();
    const defense = await s.record(
      "dispute_defense",
      "dispute_defense:case:step",
      s.spend([s.spare(0)]),
      null,
    );
    expect(await s.verdict(defense)).toBe(true);
    // Another transaction spends the defense input.
    await s.driver.forward([s.spend([s.spare(0)], { nonce: s.nonce() })]);
    expect(await s.verdict(defense)).toBe(false);
  });
});
