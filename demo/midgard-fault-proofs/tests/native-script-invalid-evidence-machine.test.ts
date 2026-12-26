import {
  buildMidgardBoundedItem,
  encodeMidgardAddressWitnessItem,
  encodeMidgardNativeScript,
  encodeMidgardVersionedScript,
  type MidgardNativeScript,
} from "@al-ft/midgard-core";
import { missingSignatureVkeyHash } from "@al-ft/midgard-sdk/fraud-proof";
import { describe, expect, it } from "vitest";

import {
  INITIAL_NATIVE_EVALUATION_POSITION,
  nativeEvaluationStateFields,
  nativeScriptInvalidEvaluatePage,
  nativeScriptInvalidEvaluatePositionOf,
} from "../src/native-script-invalid/evidence-machine.native-script-invalid-eval.js";
import {
  assertNativeScriptInvalidDirectRoute,
  measureMidgardNativeScriptShape,
  NATIVE_SCRIPT_INVALID_NODE_BATCH,
  nativeScriptInvalidSignerScanState,
  nativeScriptInvalidSignerSet,
  nativeScriptInvalidUsesDirectRoute,
  resolveNativeScriptInvalidSignerCheckpoint,
} from "../src/native-script-invalid/evidence-machine.native-script-invalid-signer-set.js";
import {
  MAX_STEP05_REDEEMER_BYTES,
  selectNativeScriptInvalidStep05Page,
} from "../src/native-script-invalid/submit-step-05.js";

const witnessItem = (verificationKey: Uint8Array): Buffer =>
  encodeMidgardAddressWitnessItem({
    verificationKey,
    signature: Buffer.alloc(64, 0x55),
  });

const sortedWitnessItems = (count: number): readonly Buffer[] =>
  Array.from({ length: count }, (_, index) => {
    const key = Buffer.alloc(32);
    key.writeUInt32BE(index, 28);
    return {
      key,
      hash: Buffer.from(missingSignatureVkeyHash(key.toString("hex")), "hex"),
    };
  })
    .sort((left, right) => Buffer.compare(left.hash, right.hash))
    .map(({ key }) => witnessItem(key));

const boundedScript = (script: MidgardNativeScript, itemIndex = 0) =>
  buildMidgardBoundedItem({
    fieldIndex: 6,
    itemIndex,
    bytes: encodeMidgardVersionedScript({
      language: "NativeCardano",
      nativeScript: script,
      scriptBytes: encodeMidgardNativeScript(script),
    }),
  });

describe("native-script-invalid staged evidence machine", () => {
  it("advances the exact field-7 signer checkpoint and frontier in batches", () => {
    const items = sortedWitnessItems(318);
    const totalLength = 3 + items.length * 103;
    const first = nativeScriptInvalidSignerScanState({
      txId: "11".repeat(32),
      addressWitnessItems: items,
      totalLength,
    });
    expect(first.nextItemIndex).toBe(16);
    expect(first.checkpointBytes).toHaveLength(106);
    expect(first.checkpointHash).toHaveLength(64);
    expect(first.signerCount).toBe(16n);
    expect(first.complete).toBe(false);

    const second = nativeScriptInvalidSignerScanState({
      txId: "11".repeat(32),
      addressWitnessItems: items,
      totalLength,
      committedCheckpointHash: first.checkpointHash,
    });
    expect(second.nextItemIndex).toBe(32);
    expect(second.signerCount).toBe(32n);
    expect(second.checkpointHash).not.toBe(first.checkpointHash);
  });

  it("builds exact membership and ordered nonmembership proof shapes with empty redundant peaks", () => {
    const signerSet = nativeScriptInvalidSignerSet(sortedWitnessItems(4));
    expect(signerSet.frontier.peaks.length).toBeGreaterThan(0);
    const member = signerSet.hashes[1]!;
    const memberProof = signerSet.proofFor(member);
    expect(memberProof).toHaveProperty("SignerMembershipProof");
    expect(
      typeof memberProof === "object" && "SignerMembershipProof" in memberProof
        ? memberProof.SignerMembershipProof.peaks
        : null,
    ).toEqual([]);
    const belowProof = signerSet.proofFor(Buffer.alloc(28, 0));
    expect(belowProof).toHaveProperty("SignerBelowFirstProof");
    expect(
      typeof belowProof === "object" && "SignerBelowFirstProof" in belowProof
        ? belowProof.SignerBelowFirstProof.peaks
        : null,
    ).toEqual([]);
    const aboveProof = signerSet.proofFor(Buffer.alloc(28, 0xff));
    expect(aboveProof).toHaveProperty("SignerAboveLastProof");
    expect(
      typeof aboveProof === "object" && "SignerAboveLastProof" in aboveProof
        ? aboveProof.SignerAboveLastProof.peaks
        : null,
    ).toEqual([]);
    const betweenHash = Buffer.from(signerSet.hashes[0]!);
    betweenHash[27] = (betweenHash[27]! + 1) & 0xff;
    const betweenProof = signerSet.proofFor(betweenHash);
    if (
      typeof betweenProof === "object" &&
      "SignerBetweenProof" in betweenProof
    ) {
      expect(betweenProof.SignerBetweenProof.peaks).toEqual([]);
    }
    const empty = nativeScriptInvalidSignerSet([]);
    expect(empty.proofFor(Buffer.alloc(28, 0x77))).toEqual({
      EmptySignerSetProof: { peaks: [] },
    });
  });

  it.each([0, 1, 5, 16])(
    "resolves terminal step-03 checkpoints and finalizes step-04 with 0-item budget when witness count is %i (<= 16)",
    (count) => {
      const txId = "22".repeat(32);
      const items = sortedWitnessItems(count);
      const totalLength = 1 + count * 103;
      const started = nativeScriptInvalidSignerScanState({
        txId,
        addressWitnessItems: items,
        totalLength,
        batchSize: 16,
      });
      expect(started.nextItemIndex).toBe(count);
      expect(started.complete).toBe(true);
      expect(started.signerCount).toBe(BigInt(count));

      const resolved = resolveNativeScriptInvalidSignerCheckpoint({
        txId,
        itemCount: count,
        totalLength,
        committedHash: started.checkpointHash,
      });
      expect(resolved?.nextItemIndex).toBe(count);
      expect(resolved?.checkpointHash).toBe(started.checkpointHash);

      const finalized = nativeScriptInvalidSignerScanState({
        txId,
        addressWitnessItems: items,
        totalLength,
        committedCheckpointHash: started.checkpointHash,
        batchSize: 0,
      });
      expect(finalized.complete).toBe(true);
      expect(finalized.nextItemIndex).toBe(count);
      expect(finalized.signerCount).toBe(BigInt(count));
      expect(finalized.checkpointHash).toBe(started.checkpointHash);

      // Zero batchSize remains forbidden before completion.
      expect(() =>
        nativeScriptInvalidSignerScanState({
          txId,
          addressWitnessItems: items,
          totalLength,
          batchSize: 0,
        }),
      ).toThrow(/signer batch size must be 1..16/u);
    },
  );

  it("resumes paged BoundedItem evaluation from committed datum state and reaches the verdict", () => {
    const signerSet = nativeScriptInvalidSignerSet([]);
    const script: MidgardNativeScript = {
      type: "all",
      scripts: Array.from({ length: 31 }, (_, index) => ({
        type: "sig" as const,
        keyHash: Buffer.alloc(28, index + 1),
      })),
    };
    const context = {
      item: boundedScript(script),
      signerSet,
      validityIntervalStart: 0n,
      validityIntervalEnd: 100n,
    };
    const first = nativeScriptInvalidEvaluatePage(
      context,
      INITIAL_NATIVE_EVALUATION_POSITION,
      NATIVE_SCRIPT_INVALID_NODE_BATCH,
    );
    expect(first.satisfied).toBeNull();
    expect(first.page.chunks.length).toBeGreaterThan(0);
    expect(first.page.signers.length).toBeGreaterThan(0);

    let step = first;
    while (step.satisfied === null) {
      step = nativeScriptInvalidEvaluatePage(
        context,
        step.next,
        NATIVE_SCRIPT_INVALID_NODE_BATCH,
      );
    }
    expect(step.satisfied).toBe(false);
    expect(step.next.frames).toEqual([]);

    const reconstructed = nativeScriptInvalidEvaluatePositionOf(
      context,
      nativeEvaluationStateFields(first.next),
    );
    expect(nativeEvaluationStateFields(reconstructed)).toEqual(
      nativeEvaluationStateFields(first.next),
    );
  });

  it("pins the direct and independently governed staged frontiers", () => {
    expect(
      nativeScriptInvalidUsesDirectRoute({
        signerCount: 28,
        scriptBytes: 1_024,
      }),
    ).toBe(true);
    expect(
      nativeScriptInvalidUsesDirectRoute({
        signerCount: 29,
        scriptBytes: 1_024,
      }),
    ).toBe(false);

    // Deeply nested <= 1,024 B script (depth 17 > 16) routes to StartStaged.
    let deep17: MidgardNativeScript = { type: "before", slot: 1n };
    for (let i = 0; i < 16; i += 1) {
      deep17 = { type: "all", scripts: [deep17] };
    }
    const deep17Bytes = encodeMidgardNativeScript(deep17).length;
    const deep17Shape = measureMidgardNativeScriptShape(deep17);
    expect(deep17Bytes).toBeLessThanOrEqual(1_024);
    expect(deep17Shape).toEqual({ depth: 17, nodeCount: 17 });
    expect(
      nativeScriptInvalidUsesDirectRoute({
        signerCount: 1,
        scriptBytes: deep17Bytes,
        scriptDepth: deep17Shape.depth,
        scriptNodeCount: deep17Shape.nodeCount,
      }),
    ).toBe(false);

    // High-node <= 1,024 B script (33 nodes > 32) routes to StartStaged.
    const wide33: MidgardNativeScript = {
      type: "all",
      scripts: Array.from({ length: 32 }, (_, index) => ({
        type: "before" as const,
        slot: BigInt(index),
      })),
    };
    const wide33Bytes = encodeMidgardNativeScript(wide33).length;
    const wide33Shape = measureMidgardNativeScriptShape(wide33);
    expect(wide33Bytes).toBeLessThanOrEqual(1_024);
    expect(wide33Shape).toEqual({ depth: 2, nodeCount: 33 });
    expect(
      nativeScriptInvalidUsesDirectRoute({
        signerCount: 1,
        scriptBytes: wide33Bytes,
        scriptDepth: wide33Shape.depth,
        scriptNodeCount: wide33Shape.nodeCount,
      }),
    ).toBe(false);

    // Within both depth (<= 16) and node (<= 32) limits stays direct.
    let deep16: MidgardNativeScript = { type: "before", slot: 1n };
    for (let i = 0; i < 15; i += 1) {
      deep16 = { type: "all", scripts: [deep16] };
    }
    const deep16Shape = measureMidgardNativeScriptShape(deep16);
    expect(deep16Shape).toEqual({ depth: 16, nodeCount: 16 });
    expect(
      nativeScriptInvalidUsesDirectRoute({
        signerCount: 28,
        scriptBytes: encodeMidgardNativeScript(deep16).length,
        scriptDepth: deep16Shape.depth,
        scriptNodeCount: deep16Shape.nodeCount,
      }),
    ).toBe(true);
  });

  it("rejects a forced direct builder above the 28-signer frontier", () => {
    expect(() => assertNativeScriptInvalidDirectRoute(28)).not.toThrow();
    expect(() => assertNativeScriptInvalidDirectRoute(29)).toThrow(
      /direct signer limit is 28; use the staged route/u,
    );
  });

  it("rejects mutated evaluation state before producing a resumed page", () => {
    const signerSet = nativeScriptInvalidSignerSet([]);
    const context = {
      item: boundedScript({
        type: "all",
        scripts: Array.from({ length: 31 }, () => ({
          type: "sig" as const,
          keyHash: Buffer.alloc(28, 0x22),
        })),
      }),
      signerSet,
      validityIntervalStart: 0n,
      validityIntervalEnd: 0n,
    };
    const first = nativeScriptInvalidEvaluatePage(
      context,
      INITIAL_NATIVE_EVALUATION_POSITION,
      NATIVE_SCRIPT_INVALID_NODE_BATCH,
    );
    const fields = nativeEvaluationStateFields(first.next);
    expect(() =>
      nativeScriptInvalidEvaluatePositionOf(context, {
        ...fields,
        stack_root: "ff".repeat(32),
      }),
    ).toThrow(/no walk step holds the thread's state/u);
  });

  it("reports a satisfied-script negative instead of an invalidity verdict", () => {
    const transition = nativeScriptInvalidEvaluatePage(
      {
        item: boundedScript({ type: "all", scripts: [] }),
        signerSet: nativeScriptInvalidSignerSet([]),
        validityIntervalStart: 0n,
        validityIntervalEnd: 100n,
      },
      INITIAL_NATIVE_EVALUATION_POSITION,
      NATIVE_SCRIPT_INVALID_NODE_BATCH,
    );
    expect(transition.satisfied).toBe(true);
  });

  it("bounds wide and deep evaluator frontiers across paged batches", () => {
    const signerSet = nativeScriptInvalidSignerSet([]);
    const walk = (script: MidgardNativeScript) => {
      const context = {
        item: boundedScript(script),
        signerSet,
        validityIntervalStart: 0n,
        validityIntervalEnd: 100n,
      };
      let step = nativeScriptInvalidEvaluatePage(
        context,
        INITIAL_NATIVE_EVALUATION_POSITION,
        NATIVE_SCRIPT_INVALID_NODE_BATCH,
      );
      let batches = 1;
      while (step.satisfied === null) {
        step = nativeScriptInvalidEvaluatePage(
          context,
          step.next,
          NATIVE_SCRIPT_INVALID_NODE_BATCH,
        );
        batches += 1;
      }
      return { satisfied: step.satisfied, batches };
    };
    const wide = walk({
      type: "all",
      scripts: Array.from({ length: 31 }, (_, index) => ({
        type: "sig" as const,
        keyHash: Buffer.alloc(28, index + 1),
      })),
    });
    expect(wide.satisfied).toBe(false);
    expect(wide.batches).toBe(4);

    let deep: MidgardNativeScript = {
      type: "sig",
      keyHash: Buffer.alloc(28, 0x77),
    };
    for (let depth = 0; depth < 15; depth += 1) {
      deep = { type: "all", scripts: [deep] };
    }
    const deepest = walk(deep);
    expect(deepest.satisfied).toBe(false);
    expect(deepest.batches).toBe(2);
  });

  it("dynamically shrinks step-05 nodeBudget on a 318-signer multi-chunk worst-case page", () => {
    const signerSet = nativeScriptInvalidSignerSet(sortedWitnessItems(318));
    // Construct hashes strictly between consecutive signers so every signature
    // leaf emits a SignerBetweenProof with two 9-sibling paths.
    const betweenHashes = Array.from(
      { length: Math.floor(signerSet.hashes.length / 2) },
      (_, index) => {
        const lower = Buffer.from(signerSet.hashes[index * 2]!);
        const upper = signerSet.hashes[index * 2 + 1]!;
        for (let byte = 27; byte >= 0; byte -= 1) {
          if (lower[byte]! < 0xff) {
            lower[byte] = lower[byte]! + 1;
            break;
          }
          lower[byte] = 0;
        }
        return Buffer.compare(lower, upper) < 0
          ? lower
          : Buffer.from(signerSet.hashes[index * 2]!);
      },
    );
    const script: MidgardNativeScript = {
      type: "any",
      scripts: betweenHashes.map((keyHash) => ({
        type: "sig" as const,
        keyHash,
      })),
    };
    const context = {
      item: boundedScript(script),
      signerSet,
      validityIntervalStart: 0n,
      validityIntervalEnd: 100n,
    };
    // Walk through the entire multi-chunk script under MAX_STEP05_REDEEMER_BYTES
    // (empty redundant `peaks: []` keeps 16-node worst-case pages compact) and
    // verify `selectNativeScriptInvalidStep05Page` halves `nodeBudget` whenever
    // a page exceeds its byte cap.
    let position = INITIAL_NATIVE_EVALUATION_POSITION;
    let pages = 0;
    let satisfied: boolean | null = null;
    while (satisfied === null) {
      const selected = selectNativeScriptInvalidStep05Page({
        context,
        position,
        nodeBudget: NATIVE_SCRIPT_INVALID_NODE_BATCH,
      });
      expect(selected.redeemerBytes).toBeLessThanOrEqual(
        MAX_STEP05_REDEEMER_BYTES,
      );
      pages += 1;
      position = selected.transition.next;
      satisfied = selected.transition.satisfied;
    }
    expect(pages).toBeGreaterThan(1);
    expect(satisfied).toBe(false);

    // Force a tight cap (above the single 4 KB chunk floor) and an oversized
    // initial budget to exercise dynamic halving.
    const shrunkTight = selectNativeScriptInvalidStep05Page({
      context,
      position: INITIAL_NATIVE_EVALUATION_POSITION,
      nodeBudget: NATIVE_SCRIPT_INVALID_NODE_BATCH,
      maxRedeemerBytes: 6_000,
    });
    expect(shrunkTight.budget).toBeLessThan(NATIVE_SCRIPT_INVALID_NODE_BATCH);
    expect(shrunkTight.redeemerBytes).toBeLessThanOrEqual(6_000);

    const shrunkLargeBatch = selectNativeScriptInvalidStep05Page({
      context,
      position: INITIAL_NATIVE_EVALUATION_POSITION,
      nodeBudget: 32,
      maxRedeemerBytes: MAX_STEP05_REDEEMER_BYTES,
    });
    expect(shrunkLargeBatch.budget).toBeLessThan(32);
    expect(shrunkLargeBatch.redeemerBytes).toBeLessThanOrEqual(
      MAX_STEP05_REDEEMER_BYTES,
    );
  });
});
