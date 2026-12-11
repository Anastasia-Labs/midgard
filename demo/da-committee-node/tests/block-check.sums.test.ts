import { describe, expect, it, vi } from "vitest";

import { checkBlock } from "../src/da/block-check.js";
import {
  blockOverPayload,
  expectBlockRefusal,
  jsTrieRoot,
} from "./helpers.da-blocks.js";
import { payloadWithEverySource } from "./helpers.da-blocks.transfers.js";

const limits = vi.hoisted(() => ({
  bytes: Number.POSITIVE_INFINITY,
  operations: Number.POSITIVE_INFINITY,
}));

// The two block limits read through `limits`; every other limit is today's.
vi.mock("@al-ft/midgard-core/consensus-profile", async (importOriginal) => {
  const actual =
    await importOriginal<
      typeof import("@al-ft/midgard-core/consensus-profile")
    >();
  const replaced = { ...actual.MIDGARD_CONSENSUS_LIMITS };
  Object.defineProperties(replaced, {
    maxCanonicalTransactionBytesPerBlock: { get: () => limits.bytes },
    maxLedgerOperationCount: { get: () => limits.operations },
  });
  return { ...actual, MIDGARD_CONSENSUS_LIMITS: replaced };
});

describe("checkBlob's sums", () => {
  it("bound canonical transaction bytes and ledger operations across blobs", async () => {
    const payload = await payloadWithEverySource();
    const { results, headerBytes } = await blockOverPayload(payload, 3);
    const bytes = results.reduce(
      (sum, result) => sum + result.canonicalTransactionBytes,
      0,
    );
    const operations = results.reduce(
      (sum, result) => sum + result.ledgerOperations,
      0,
    );
    const check = () => checkBlock(headerBytes, results, jsTrieRoot);

    Object.assign(limits, { bytes, operations });
    await expect(check()).resolves.toMatch(/^[a-f0-9]{56}$/u);
    Object.assign(limits, { bytes: bytes - 1, operations });
    await expectBlockRefusal(check(), "transaction_bytes_over_limit");
    Object.assign(limits, { bytes, operations: operations - 1 });
    await expectBlockRefusal(check(), "ledger_operations_over_limit");
  });
});
