import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import {
  joinScratchRootRequests,
  NativeMpfRequestRefused,
} from "@al-ft/midgard-mpf-native";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Data as LucidData } from "@lucid-evolution/lucid";
import { blake2b } from "@noble/hashes/blake2.js";
import { Effect } from "effect";

import {
  type BlobCheckResult,
  DA_LEAF_ROOTS,
  type DaLeafRoot,
  NO_STEP_INDEX,
} from "./blob-check.js";

/** A header hash is the blake2b-224 of the header's bytes. */
const HEADER_HASH_BYTES = 28;

/** Builds the trie root of one BuildScratchRoot request, as
 * `(payload) => requestScratchRoot(rpc, payload)` does. It rejects with
 * `NativeMpfRequestRefused` a request it will not build: one that repeats a
 * key, holds more entries than the owner takes, or is over the frame cap.
 * Any other rejection is the builder's own failure. */
export type ScratchRootBuilder = (payload: Uint8Array) => Promise<string>;

export type BlockCheckReasonCode =
  | "header_not_canonical"
  | "root_not_buildable"
  | "root_mismatch"
  | "transaction_bytes_over_limit"
  | "ledger_operations_over_limit"
  | "step_indexes_not_dense";

/** A block breaks a per-header rule. */
export class BlockCheckRefusal extends Error {
  readonly reasonCode: BlockCheckReasonCode;

  constructor(reasonCode: BlockCheckReasonCode, message: string) {
    super(message);
    this.name = "BlockCheckRefusal";
    this.reasonCode = reasonCode;
  }
}

/** The domain each root is counted under and the header field holding it. */
const COMMITTED_ROOTS: Readonly<
  Record<
    DaLeafRoot,
    {
      readonly domain: SDK.RootDomain;
      readonly field:
        | "transactionsRoot"
        | "withdrawalsRoot"
        | "depositsRoot"
        | "forcedTransactionsRoot"
        | "transitionTraceRoot"
        | "eventToStepRoot";
    }
  >
> = {
  transactions: {
    domain: SDK.ROOT_DOMAINS.transactionsV1,
    field: "transactionsRoot",
  },
  withdrawals: {
    domain: SDK.ROOT_DOMAINS.withdrawals,
    field: "withdrawalsRoot",
  },
  deposits: { domain: SDK.ROOT_DOMAINS.deposits, field: "depositsRoot" },
  forced_transactions: {
    domain: SDK.ROOT_DOMAINS.forcedTransactionsV1,
    field: "forcedTransactionsRoot",
  },
  transition_trace: {
    domain: SDK.ROOT_DOMAINS.transitionTrace,
    field: "transitionTraceRoot",
  },
  event_to_step: {
    domain: SDK.ROOT_DOMAINS.eventToStep,
    field: "eventToStepRoot",
  },
};

/** The header `hex` encodes, when it is that header's exact encoding. */
const decodeCanonicalHeader = (hex: string): SDK.Header => {
  let header: SDK.Header | undefined;
  try {
    header = LucidData.from(hex, SDK.Header);
  } catch {
    header = undefined;
  }
  if (header === undefined || LucidData.to(header, SDK.Header) !== hex) {
    throw new BlockCheckRefusal(
      "header_not_canonical",
      "header bytes are not a header's canonical encoding",
    );
  }
  return header;
};

/** The request's entry count, which opens it. */
const requestCount = (request: Buffer): number => request.readUInt32LE(0);

/**
 * The per-header rules of a committee member, over the results `checkBlob`
 * returned for every blob the block's manifest lists. Returns the header
 * hash to sign for. A root `buildRoot` will not build refuses the block with
 * `root_not_buildable`: a key repeated within the root, across blobs or
 * inside one, more entries than the builder takes, or a request over its
 * frame cap. Any other rejection from `buildRoot` is the member's own failure
 * and passes through.
 */
export const checkBlock = async (
  headerBytes: Uint8Array,
  blobs: readonly BlobCheckResult[],
  buildRoot: ScratchRootBuilder,
): Promise<string> => {
  const header = decodeCanonicalHeader(
    Buffer.from(
      headerBytes.buffer,
      headerBytes.byteOffset,
      headerBytes.byteLength,
    ).toString("hex"),
  );
  let canonicalTransactionBytes = 0;
  let ledgerOperations = 0;
  let largestStepIndex = NO_STEP_INDEX;
  for (const blob of blobs) {
    canonicalTransactionBytes += blob.canonicalTransactionBytes;
    ledgerOperations += blob.ledgerOperations;
    if (blob.largestStepIndex > largestStepIndex) {
      largestStepIndex = blob.largestStepIndex;
    }
  }
  const limits = MIDGARD_CONSENSUS_LIMITS;
  if (canonicalTransactionBytes > limits.maxCanonicalTransactionBytesPerBlock) {
    throw new BlockCheckRefusal(
      "transaction_bytes_over_limit",
      `canonical transaction bytes ${canonicalTransactionBytes.toString()} exceed ${limits.maxCanonicalTransactionBytesPerBlock.toString()}`,
    );
  }
  if (ledgerOperations > limits.maxLedgerOperationCount) {
    throw new BlockCheckRefusal(
      "ledger_operations_over_limit",
      `ledger operations ${ledgerOperations.toString()} exceed ${limits.maxLedgerOperationCount.toString()}`,
    );
  }
  const joinRoot = (root: DaLeafRoot) =>
    joinScratchRootRequests(blobs.map(({ requests }) => requests[root]));
  const transitionTrace = joinRoot("transition_trace");
  // The indexes are exactly 0 to count - 1 when the largest is below the
  // count. Each step's key is the canonical encoding of its index and every
  // index is at least zero (both per blob), and no key repeats (the builder
  // refuses a repeat). So the count steps carry count distinct indexes, all
  // in 0 to largest; with largest below count they fill 0 to count - 1.
  const stepCount = requestCount(transitionTrace);
  if (largestStepIndex >= BigInt(stepCount)) {
    throw new BlockCheckRefusal(
      "step_indexes_not_dense",
      `step index ${largestStepIndex.toString()} is not below the step count ${stepCount.toString()}`,
    );
  }
  const roots = await Promise.all(
    DA_LEAF_ROOTS.map(async (root) => {
      const request =
        root === "transition_trace" ? transitionTrace : joinRoot(root);
      const { domain, field } = COMMITTED_ROOTS[root];
      const count = requestCount(request);
      // The counted root of the empty trie is the SDK's empty root for
      // every domain. Compare it with the header without an owner RPC.
      if (count === 0) {
        return {
          root,
          built: SDK.EMPTY_MERKLE_TREE_ROOT,
          committed: header[field],
        };
      }
      const phasRoot = await buildRoot(request).catch((error: unknown) => {
        if (!(error instanceof NativeMpfRequestRefused)) throw error;
        throw new BlockCheckRefusal(
          "root_not_buildable",
          `${root} root is not buildable: ${error.message}`,
        );
      });
      const built = await Effect.runPromise(
        SDK.commitCountedRootProgram({
          domain,
          phasRoot,
          count: BigInt(count),
        }),
      );
      return { root, built, committed: header[field] };
    }),
  );
  for (const { root, built, committed } of roots) {
    if (built !== committed) {
      throw new BlockCheckRefusal(
        "root_mismatch",
        `${root} root ${built} is not the header's ${committed}`,
      );
    }
  }
  return Buffer.from(
    blake2b(headerBytes, { dkLen: HEADER_HASH_BYTES }),
  ).toString("hex");
};
