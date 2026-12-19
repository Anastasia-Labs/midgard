import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import { encodeScratchRootRequest } from "@al-ft/midgard-mpf-native";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { Data as LucidData } from "@lucid-evolution/lucid";
import { beforeAll, describe, expect, it } from "vitest";

import {
  type BlobCheckResult,
  DA_LEAF_ROOTS,
  type DaLeafRoot,
  NO_STEP_INDEX,
} from "../src/da/blob-check.js";
import { checkBlock } from "../src/da/block-check.js";
import {
  blockOverPayload,
  checkBlobs,
  cutBlobs,
  definiteFields,
  encodeHeader,
  expectBlockRefusal,
  jsTrieRoot,
  payloadEntries,
  withBody,
} from "./helpers.da-blocks.js";
import { payloadWithEverySource } from "./helpers.da-blocks.transfers.js";
import { makePayloadFixture } from "./helpers.js";

const HEADER_ROOT_FIELDS = {
  transactions: "transactionsRoot",
  withdrawals: "withdrawalsRoot",
  deposits: "depositsRoot",
  forced_transactions: "forcedTransactionsRoot",
  transition_trace: "transitionTraceRoot",
  event_to_step: "eventToStepRoot",
} as const satisfies Record<DaLeafRoot, keyof SDK.Header>;

const NO_LEAF = encodeScratchRootRequest([]);

/** A blob result with no leaf that adds only to the block's sums. */
const sumsOnly = (
  canonicalTransactionBytes: number,
  ledgerOperations: number,
): BlobCheckResult => ({
  requests: {
    transactions: NO_LEAF,
    withdrawals: NO_LEAF,
    deposits: NO_LEAF,
    forced_transactions: NO_LEAF,
    transition_trace: NO_LEAF,
    event_to_step: NO_LEAF,
  },
  canonicalTransactionBytes,
  ledgerOperations,
  largestStepIndex: NO_STEP_INDEX,
});

let block: Awaited<ReturnType<typeof blockOverPayload>>;
let headerHash: string;
let transactionBytes: number;
let ledgerOperations: number;

beforeAll(async () => {
  block = await blockOverPayload(await payloadWithEverySource(), 3);
  headerHash = SDKStateQueue.stateQueueHeaderHash(block.header);
  transactionBytes = block.results.reduce(
    (sum, result) => sum + result.canonicalTransactionBytes,
    0,
  );
  ledgerOperations = block.results.reduce(
    (sum, result) => sum + result.ledgerOperations,
    0,
  );
});

describe("checkBlock", () => {
  it("passes a block cut from today's payload fixture and returns its header hash", async () => {
    const fixture = await makePayloadFixture(6);
    const blobs = await cutBlobs(payloadEntries(fixture.payload.block_body), 4);
    expect(blobs.length).toBeGreaterThan(1);
    await expect(
      checkBlock(
        encodeHeader(fixture.header),
        await checkBlobs(blobs),
        jsTrieRoot,
      ),
    ).resolves.toBe(fixture.headerHash);
  });

  it("passes a block holding every kind of entry, its six roots the header's", async () => {
    expect(block.blobs.length).toBeGreaterThan(1);
    for (const field of Object.values(HEADER_ROOT_FIELDS)) {
      expect(block.header[field]).not.toBe(SDK.EMPTY_MERKLE_TREE_ROOT);
    }
    await expect(
      checkBlock(block.headerBytes, block.results, jsTrieRoot),
    ).resolves.toBe(headerHash);
  });

  it.each([
    ["re-encoded with definite lists", definiteFields],
    ["followed by a byte", (hex: string) => `${hex}00`],
  ])("refuses header bytes %s", async (_, encode) => {
    await expectBlockRefusal(
      checkBlock(
        Buffer.from(encode(block.headerBytes.toString("hex")), "hex"),
        block.results,
        jsTrieRoot,
      ),
      "header_not_canonical",
    );
  });

  it.each(DA_LEAF_ROOTS)(
    "refuses a header whose %s root is not the blobs'",
    async (root) => {
      const header = {
        ...block.header,
        [HEADER_ROOT_FIELDS[root]]: "ab".repeat(32),
      };
      await expectBlockRefusal(
        checkBlock(encodeHeader(header), block.results, jsTrieRoot),
        "root_mismatch",
      );
    },
  );

  it("passes a block at the canonical transaction byte limit and refuses one byte over", async () => {
    const room =
      MIDGARD_CONSENSUS_LIMITS.maxCanonicalTransactionBytesPerBlock -
      transactionBytes;
    await expect(
      checkBlock(
        block.headerBytes,
        [...block.results, sumsOnly(room, 0)],
        jsTrieRoot,
      ),
    ).resolves.toBe(headerHash);
    await expectBlockRefusal(
      checkBlock(
        block.headerBytes,
        [...block.results, sumsOnly(room + 1, 0)],
        jsTrieRoot,
      ),
      "transaction_bytes_over_limit",
    );
  });

  it("passes a block at the ledger operation limit and refuses one over", async () => {
    const room =
      MIDGARD_CONSENSUS_LIMITS.maxLedgerOperationCount - ledgerOperations;
    await expect(
      checkBlock(
        block.headerBytes,
        [...block.results, sumsOnly(0, room)],
        jsTrieRoot,
      ),
    ).resolves.toBe(headerHash);
    await expectBlockRefusal(
      checkBlock(
        block.headerBytes,
        [...block.results, sumsOnly(0, room + 1)],
        jsTrieRoot,
      ),
      "ledger_operations_over_limit",
    );
  });

  it("refuses step indexes with a gap", async () => {
    const fixture = await makePayloadFixture(3);
    const LAST_STEP = 2n;
    const transitionTrace = fixture.payload.block_body.transition_trace.map(
      ([key, value]): [string, string] => {
        const step = LucidData.from(value, SDK.TransitionStep);
        if (step.step_index !== LAST_STEP) return [key, value];
        const moved = { ...step, step_index: LAST_STEP + 1n };
        return [
          LucidData.to(moved.step_index),
          LucidData.to(moved, SDK.TransitionStep),
        ];
      },
    );
    const gapped = await blockOverPayload(
      withBody(fixture.payload, { transition_trace: transitionTrace }),
      4,
    );
    await expectBlockRefusal(
      checkBlock(gapped.headerBytes, gapped.results, jsTrieRoot),
      "step_indexes_not_dense",
    );
  });
});
