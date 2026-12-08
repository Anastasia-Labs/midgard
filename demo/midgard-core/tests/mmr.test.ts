import { describe, expect, it } from "vitest";

import {
  buildEventBlockProof,
  buildEventBlockProofs,
  buildMmrAppendWitnessWithRoot,
  computeMmrRoot,
  EMPTY_MERKLE_TREE_ROOT,
  eventBlockProofToJson,
  headerNeedsMmrEntry,
  MMR_EMPTY_ROOT,
  mmrAppendRoot,
  mmrVerifyEventBlockProof,
  parseEventBlockProofJson,
} from "../src/mmr.js";

const makeHex32 = (seed: number): string =>
  seed.toString(16).padStart(2, "0").repeat(32);

describe("bagged MMR (midgard/common/mmr parity)", () => {
  it("gates MMR entries solely on withdrawals_root and forced_transactions_root", () => {
    const r = makeHex32(0xaa);
    expect(
      headerNeedsMmrEntry(EMPTY_MERKLE_TREE_ROOT, EMPTY_MERKLE_TREE_ROOT),
    ).toBe(false);
    expect(headerNeedsMmrEntry(r, EMPTY_MERKLE_TREE_ROOT)).toBe(true);
    expect(headerNeedsMmrEntry(EMPTY_MERKLE_TREE_ROOT, r)).toBe(true);
    expect(headerNeedsMmrEntry(r, r)).toBe(true);
  });

  it("matches incremental mmrAppendRoot against full computeMmrRoot and verifies every leaf from 1..33", () => {
    let root = MMR_EMPTY_ROOT;
    const leaves: {
      readonly withdrawalsRoot: string;
      readonly forcedTransactionsRoot: string;
    }[] = [];

    for (let i = 0; i < 33; i += 1) {
      const entry = {
        withdrawalsRoot: makeHex32((i + 1) & 0xff),
        forcedTransactionsRoot: makeHex32((i + 0x80) & 0xff),
      };
      const { witness, currentRoot } = buildMmrAppendWitnessWithRoot(leaves);
      expect(currentRoot).toBe(root);
      const nextRoot = mmrAppendRoot(
        BigInt(i),
        root,
        entry.withdrawalsRoot,
        entry.forcedTransactionsRoot,
        witness,
      );
      leaves.push(entry);
      expect(nextRoot).toBe(computeMmrRoot(leaves));
      root = nextRoot;

      // Verify every existing leaf in a single batch pass at powers of 2 and boundaries.
      if (i < 10 || i === 15 || i === 16 || i === 31 || i === 32) {
        const allIndices = leaves.map((_, idx) => idx);
        const batch = buildEventBlockProofs(leaves, allIndices);
        expect(batch.mmrRoot).toBe(root);
        for (const idx of allIndices) {
          const proof = batch.proofs.get(idx)!;
          expect(mmrVerifyEventBlockProof(root, proof)).toBe(true);
          expect(
            parseEventBlockProofJson(eventBlockProofToJson(proof)),
          ).toEqual(proof);
        }
      }
    }
  });

  it("rejects forged roots, swapped/non-canonical path bits, and bad append witnesses", () => {
    const leaves = [
      { withdrawalsRoot: makeHex32(1), forcedTransactionsRoot: makeHex32(2) },
      { withdrawalsRoot: makeHex32(3), forcedTransactionsRoot: makeHex32(4) },
      { withdrawalsRoot: makeHex32(5), forcedTransactionsRoot: makeHex32(6) },
    ];
    // Cross-language golden roots pinned identically in onchain/aiken/lib/midgard/common/mmr.test.ak
    expect(computeMmrRoot(leaves.slice(0, 1))).toBe(
      "4044d5a8f5a841a835b682f3ea3066bdc14737a90497ec8289b0b012eb2f5af7",
    );
    expect(computeMmrRoot(leaves.slice(0, 2))).toBe(
      "2d9808ff505d272ea43d874e0208991443f0d1c31f3d1e1866cfcb7da81aeaa8",
    );
    const root = computeMmrRoot(leaves);
    expect(root).toBe(
      "55b8559c8bd1b20986422d13301f00d9fc2e03025ef86e057968627cd70dd22a",
    );
    const proof = buildEventBlockProof(leaves, 0);
    expect(mmrVerifyEventBlockProof(root, proof)).toBe(true);
    expect(
      mmrVerifyEventBlockProof(root, {
        ...proof,
        pathBits: proof.pathBits ^ 1n,
      }),
    ).toBe(false);
    // Reject non-canonical high bits matching Aiken `expect path_bits == 0`.
    expect(
      mmrVerifyEventBlockProof(root, {
        ...proof,
        pathBits: proof.pathBits + 2n,
      }),
    ).toBe(false);
    expect(
      mmrVerifyEventBlockProof(root, {
        ...proof,
        withdrawalsRoot: makeHex32(0xff),
      }),
    ).toBe(false);
    expect(mmrVerifyEventBlockProof(makeHex32(0xee), proof)).toBe(false);

    const { witness } = buildMmrAppendWitnessWithRoot(leaves);
    expect(() =>
      mmrAppendRoot(BigInt(leaves.length), root, makeHex32(7), makeHex32(8), {
        ...witness,
        tailBag: makeHex32(0xfe),
      }),
    ).toThrow(/does not match oldMmrRoot/u);
  });
});
