import { fileURLToPath } from "node:url";

import {
  computeBinarySha256,
  encodeScratchRootRequest,
  NATIVE_MPF_EMPTY_ROOT,
  NATIVE_MPF_OWNER_DEFAULT_CAPS,
  NATIVE_MPF_OWNER_NODE_CACHE_BYTES,
  type NativeChildRpc,
  requestScratchRoot,
  startNativeChild,
} from "@al-ft/midgard-mpf-native";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { afterAll, beforeAll, describe, expect, it, vi } from "vitest";

import { type BlobCheckResult, NO_STEP_INDEX } from "../src/da/blob-check.js";
import {
  BlockCheckRefusal,
  checkBlock,
  type ScratchRootBuilder,
} from "../src/da/block-check.js";
import {
  blobOf,
  blockOverPayload,
  checkBlobs,
  cutBlobs,
  encodeHeader,
  expectBlockRefusal,
  payloadEntries,
} from "./helpers.da-blocks.js";
import { payloadWithEverySource } from "./helpers.da-blocks.transfers.js";
import { makePayloadFixture } from "./helpers.js";

/** The owner binary the test run builds before this suite; a missing one
 * fails the suite. */
const OWNER_BINARY_PATH = fileURLToPath(
  new URL(
    "../../midgard-mpf-native/native/target/release/architecture-g-owner",
    import.meta.url,
  ),
);

const ENTRIES_PER_BLOB = 3;

/** A frame cap below the every-kind block's largest request and above the
 * one-transaction block's, so one child refuses the first and builds the
 * second. */
const SMALL_FRAME_CAP_BYTES = 1_024;

const KEY_BYTES = 4;

let ownerSha256: string;
let rpc: NativeChildRpc;
let buildRoot: ScratchRootBuilder;
let block: Awaited<ReturnType<typeof blockOverPayload>>;

/** A child of the owner binary with today's caps, apart from `options`. */
const startOwner = async (
  options: {
    readonly maxFrameBytes?: number;
    readonly onChildSpawnForTests?: (pid: number) => void;
  } = {},
): Promise<NativeChildRpc> =>
  startNativeChild({
    options: {
      binaryPath: OWNER_BINARY_PATH,
      binarySha256: ownerSha256,
      maxFrameBytes: NATIVE_MPF_OWNER_DEFAULT_CAPS.maxFrameBytes,
      requestTimeoutMs: NATIVE_MPF_OWNER_DEFAULT_CAPS.requestTimeoutMs,
      nodeCacheBytes: NATIVE_MPF_OWNER_NODE_CACHE_BYTES,
      ...options,
    },
    root: NATIVE_MPF_EMPTY_ROOT,
  });

const builderOf =
  (child: NativeChildRpc): ScratchRootBuilder =>
  (payload) =>
    requestScratchRoot(child, payload);

/** A blob result whose only leaves are `count` withdrawals with distinct
 * keys from `firstKey` on. */
const withdrawalsOnly = (firstKey: number, count: number): BlobCheckResult => {
  const noLeaf = encodeScratchRootRequest([]);
  const entries = Array.from({ length: count }, (_, index) => {
    const key = Buffer.alloc(KEY_BYTES);
    key.writeUInt32BE(firstKey + index);
    return { key, value: Buffer.alloc(0) };
  });
  return {
    requests: {
      transactions: noLeaf,
      withdrawals: encodeScratchRootRequest(entries),
      deposits: noLeaf,
      forced_transactions: noLeaf,
      transition_trace: noLeaf,
      event_to_step: noLeaf,
    },
    canonicalTransactionBytes: 0,
    ledgerOperations: 0,
    largestStepIndex: NO_STEP_INDEX,
  };
};

beforeAll(async () => {
  ownerSha256 = await computeBinarySha256(OWNER_BINARY_PATH);
  rpc = await startOwner();
  buildRoot = builderOf(rpc);
  block = await blockOverPayload(
    await payloadWithEverySource(),
    ENTRIES_PER_BLOB,
  );
});

afterAll(async () => {
  await rpc.close();
});

describe("checkBlock with the native owner as its root builder", () => {
  it("passes a block holding every kind of entry", async () => {
    await expect(
      checkBlock(block.headerBytes, block.results, buildRoot),
    ).resolves.toBe(SDKStateQueue.stateQueueHeaderHash(block.header));
  });

  it("passes a block with no entry", async () => {
    const fixture = await makePayloadFixture(1);
    const header: SDK.Header = {
      ...fixture.header,
      transactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
      withdrawalsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
      depositsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
      forcedTransactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
      transitionTraceRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
      eventToStepRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    };
    const results = await checkBlobs(await cutBlobs([], ENTRIES_PER_BLOB));
    const builder = vi.fn(buildRoot);
    await expect(
      checkBlock(encodeHeader(header), results, builder),
    ).resolves.toBe(SDKStateQueue.stateQueueHeaderHash(header));
    await expectBlockRefusal(
      checkBlock(
        encodeHeader({ ...header, depositsRoot: "ab".repeat(32) }),
        results,
        builder,
      ),
      "root_mismatch",
    );
    expect(builder).not.toHaveBeenCalled();
  });

  it.each(["transaction", "transitionStep"] as const)(
    "refuses a block whose %s key is repeated in another blob, and builds the next block",
    async (kind) => {
      const fixture = await makePayloadFixture(3);
      const entries = payloadEntries(fixture.payload.block_body);
      const repeated = entries.find((entry) => entry.kind === kind)!;
      const results = await checkBlobs([
        ...(await cutBlobs(entries, ENTRIES_PER_BLOB)),
        await blobOf([repeated]),
      ]);
      await expectBlockRefusal(
        checkBlock(encodeHeader(fixture.header), results, buildRoot),
        "root_not_buildable",
      );
      await expect(
        checkBlock(block.headerBytes, block.results, buildRoot),
      ).resolves.toBe(SDKStateQueue.stateQueueHeaderHash(block.header));
    },
  );

  it("refuses a block whose joined request holds more entries than the owner takes", async () => {
    // Each blob's request is within the cap; only the join is over it.
    const half = NATIVE_MPF_OWNER_DEFAULT_CAPS.maxOps / 2;
    await expectBlockRefusal(
      checkBlock(
        block.headerBytes,
        [withdrawalsOnly(0, half), withdrawalsOnly(half, half + 1)],
        buildRoot,
      ),
      "root_not_buildable",
    );
  });

  it("refuses a block whose request is over the frame cap, and builds the next block", async () => {
    const small = await startOwner({ maxFrameBytes: SMALL_FRAME_CAP_BYTES });
    try {
      await expectBlockRefusal(
        checkBlock(block.headerBytes, block.results, builderOf(small)),
        "root_not_buildable",
      );
      const next = await blockOverPayload(
        (await makePayloadFixture(1)).payload,
        ENTRIES_PER_BLOB,
      );
      await expect(
        checkBlock(next.headerBytes, next.results, builderOf(small)),
      ).resolves.toBe(SDKStateQueue.stateQueueHeaderHash(next.header));
    } finally {
      await small.close();
    }
  });

  it("passes on, not as a refusal, the failure of a builder whose child was killed", async () => {
    let pid: number | undefined;
    const killed = await startOwner({
      onChildSpawnForTests: (spawned) => {
        pid = spawned;
      },
    });
    process.kill(pid!, "SIGKILL");
    await vi.waitFor(() => {
      expect(killed.isClosed).toBe(true);
    });
    const failure = await checkBlock(
      block.headerBytes,
      block.results,
      builderOf(killed),
    ).then(
      () => undefined,
      (error: unknown) => error,
    );
    expect(failure).toBeInstanceOf(Error);
    expect(failure).not.toBeInstanceOf(BlockCheckRefusal);
  });
});
