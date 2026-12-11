import {
  unwrapDaPayload,
  wrapDaPayload,
} from "@al-ft/midgard-core/da-payload-envelope";
import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import { detectTransitionTraceFaults } from "../src/transition-trace/detect.detect-single-ledger-transitions.js";
import { buildCountedRoot } from "../src/transition-trace/phas.js";
import { reconstructDaPayload } from "../src/transition-trace/reconstruct.reconstruct-da-payload.js";
import { deriveTransitionTraceReplayEvidence } from "../src/transition-trace/replay.js";
import { corpus } from "./cardano-capability-retained-da.reconstruct-authenticated-canonical-transaction-from-field-chunks.js";
import { buildStrictRetainedDaPairFixture } from "./helpers/cardano-capability-retained-da.js";
import { memoryLedger } from "./support/fixture-ledger.js";
import { buildL2ReplayBlock } from "./transition-trace-challenger.build-l2-replay-fixture.js";

type Block = {
  readonly payloadEnvelopeCbor: Buffer;
  readonly header: SDK.Header;
  readonly headerHash: string;
};

/** Today's payload body of `block`, which these tests change. */
const payloadOf = async (block: Block): Promise<SDKDa.DaPayload> =>
  SDKDa.decodeDaPayload(
    Buffer.from(
      (
        await unwrapDaPayload(block.payloadEnvelopeCbor, {
          maxPayloadBytes: DA_TRANSPORT_LIMITS.maxPayloadBytes,
        })
      ).innerBytes,
    ),
  );

type ValidationTracePair = Pick<
  SDK.Header,
  "validationTracesRoot" | "validationTraceCount"
>;

const pinnedPair: ValidationTracePair = {
  validationTracesRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
  validationTraceCount: 0n,
};

const recommit = async (
  block: Block,
  { fields }: { readonly fields: Partial<SDK.Header> },
): Promise<Block & { readonly payload: SDKDa.DaPayload }> => {
  const header: SDK.Header = { ...block.header, ...fields };
  const headerHash = await Effect.runPromise(SDK.hashBlockHeader(header));
  const before = await payloadOf(block);
  const payload: SDKDa.DaPayload = {
    ...before,
    block_body: {
      ...before.block_body,
      header_hash: headerHash,
      header,
    },
  };
  return {
    payload,
    payloadEnvelopeCbor: await wrapDaPayload(SDKDa.encodeDaPayload(payload), {
      mode: "identity",
    }),
    header,
    headerHash,
  };
};

const reconstruct = (block: Block) =>
  reconstructDaPayload({
    payloadEnvelopeCbor: block.payloadEnvelopeCbor,
    expectedHeaderHash: block.headerHash,
    committedHeader: block.header,
  });

const retainedBlock = async (): Promise<Block> => {
  const boundary = corpus.entries.find(
    ({ label }) => label === "maximum-list-redeemer-breadth",
  )!;
  return await buildStrictRetainedDaPairFixture({
    canonicalTransactionCbor: Buffer.from(boundary.canonicalCborHex, "hex"),
  });
};

const builtPair = async (block: Block): Promise<ValidationTracePair> => {
  const members = (await payloadOf(block)).block_body.validation_traces;
  const built = await buildCountedRoot(
    SDK.ROOT_DOMAINS.validationTraces,
    members.map(([key, value]) => ({
      key: Buffer.from(key, "hex"),
      value: Buffer.from(value, "hex"),
    })),
  );
  return {
    validationTracesRoot: built.root,
    validationTraceCount: built.count,
  };
};

describe("validation-trace pair pinned to the empty tree", () => {
  it("accepts an honest pinned block whose body carries members", async () => {
    const block = await retainedBlock();
    expect(block.header.validationTracesRoot).toBe(SDK.EMPTY_MERKLE_TREE_ROOT);
    expect(block.header.validationTraceCount).toBe(0n);
    expect(
      block.header.forcedTransactionCount + block.header.l2TransactionCount,
    ).toBeGreaterThan(0n);
    const built = await builtPair(block);
    expect(built.validationTraceCount).toBe(2n);

    const reconstruction = await reconstruct(block);
    expect(reconstruction.roots.validationTracesRoot).toBe(
      SDK.EMPTY_MERKLE_TREE_ROOT,
    );
    expect(reconstruction.counts.validationTraceCount).toBe(0n);
    expect(await detectTransitionTraceFaults(reconstruction)).toEqual([]);
  });

  it.each([
    ["the built root and count", "built", "built", "rootMismatch"],
    ["the built root with a zero count", "built", "zero", "rootMismatch"],
    ["the empty root with the built count", "empty", "built", "countMismatch"],
  ] as const)(
    "refuses a header committing %s",
    async (_label, root, count, code) => {
      const honest = await retainedBlock();
      const built = await builtPair(honest);
      const block = await recommit(honest, {
        fields: {
          validationTracesRoot:
            root === "built"
              ? built.validationTracesRoot
              : SDK.EMPTY_MERKLE_TREE_ROOT,
          validationTraceCount:
            count === "built" ? built.validationTraceCount : 0n,
        },
      });
      await expect(reconstruct(block)).rejects.toMatchObject({ code });
    },
  );

  it("still reports a pinned header whose l2_transaction_count differs from its source root", async () => {
    const honest = await retainedBlock();
    const block = await recommit(honest, {
      fields: { l2TransactionCount: honest.header.l2TransactionCount + 1n },
    });
    const detections = await detectTransitionTraceFaults(
      await reconstruct(block),
    );
    expect(detections.map(({ kind }) => kind)).toContain("countFault");
  });

  it("replays an honest pinned block with a transaction to no fault", async () => {
    const { block, predecessorEntries } = await buildL2ReplayBlock({
      matchingCommittedRoot: true,
    });
    const pinned = await recommit(block, { fields: pinnedPair });
    expect(pinned.payload.block_body.validation_traces).toHaveLength(1);
    expect(pinned.payload.block_body.transactions).toHaveLength(1);

    const current = await reconstruct(pinned);
    const predecessor = await memoryLedger(
      predecessorEntries,
      current.header.prevUtxosRoot,
    );
    const evidence = await deriveTransitionTraceReplayEvidence({
      current,
      predecessor: predecessor,
      deposits: [],
      network: "Custom",
      depositPolicyId: "34".repeat(28),
    });
    expect(evidence.l2TransactionTransitions).toHaveLength(1);
    expect(await detectTransitionTraceFaults(current, evidence)).toEqual([]);

    const unpinned = await recommit(block, { fields: await builtPair(block) });
    await expect(reconstruct(unpinned)).rejects.toMatchObject({
      code: "rootMismatch",
    });
  });
});
