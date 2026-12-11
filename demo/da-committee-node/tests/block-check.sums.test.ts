/**
 * The block sums of `checkBlob` are today's: today's payload check accepts a
 * block's body at limits equal to the sums its blobs return, and refuses it
 * at either limit one below its sum.
 */
import { describe, expect, it, vi } from "vitest";

import { DaPayloadValidationError } from "../src/da/payload.da-payload-validation-error.js";
import { validateDaPayloadConsensus } from "../src/da/payload.validate-da-payload-consensus.js";
import { blockOverPayload } from "./helpers.da-blocks.js";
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

const refusalCode = (
  check: () => void,
): DaPayloadValidationError["code"] | undefined => {
  try {
    check();
    return undefined;
  } catch (error) {
    if (error instanceof DaPayloadValidationError) return error.code;
    throw error;
  }
};

describe("checkBlob's sums", () => {
  it("are the canonical transaction bytes and ledger operations today's check sums", async () => {
    const payload = await payloadWithEverySource();
    const { results } = await blockOverPayload(payload, 3);
    const bytes = results.reduce(
      (sum, result) => sum + result.canonicalTransactionBytes,
      0,
    );
    const operations = results.reduce(
      (sum, result) => sum + result.ledgerOperations,
      0,
    );
    const check = () => validateDaPayloadConsensus(payload.block_body);

    Object.assign(limits, { bytes, operations });
    expect(refusalCode(check)).toBeUndefined();
    Object.assign(limits, { bytes: bytes - 1, operations });
    expect(refusalCode(check)).toBe("consensus_bound");
    Object.assign(limits, { bytes, operations: operations - 1 });
    expect(refusalCode(check)).toBe("consensus_bound");
  });
});
