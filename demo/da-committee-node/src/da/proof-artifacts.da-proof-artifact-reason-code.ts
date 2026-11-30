import { Trie } from "@aiken-lang/merkle-patricia-forestry";
import { encodeCbor } from "@al-ft/midgard-core/codec/cbor";
import {
  computeDaSha256Hash,
  type DaProofBundleByHeaderResponse,
} from "@al-ft/midgard-core/da-transport";
import * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKDa from "@al-ft/midgard-sdk/da";
import { Data as LucidData } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import type { CommitteeStore } from "../store.js";
import { hexToBytes } from "../utils/hex.js";
import { type DaPayloadCountSet, type DaPayloadRootSet } from "./payload.js";

export type DataSchema = Parameters<typeof LucidData.Nullable>[0];

export type DaProofArtifactReasonCode =
  | "committed_header_count_mismatch"
  | "committed_header_missing"
  | "committed_header_root_mismatch"
  | "deployment_fingerprint_mismatch"
  | "event_key_malformed"
  | "event_to_step_not_found"
  | "payload_header_hash_mismatch"
  | "payload_root_derivation_failed"
  | "proof_bundle_too_large_for_inline_response"
  | "record_deployment_fingerprint_mismatch"
  | "record_header_hash_mismatch"
  | "stored_payload_bytes_malformed"
  | "stored_payload_hash_malformed"
  | "stored_payload_hash_mismatch"
  | "stored_payload_malformed"
  | "stored_payload_not_found"
  | "stored_payload_not_verified"
  | "stored_root_summary_malformed"
  | "stored_root_summary_mismatch"
  | "stored_root_summary_missing"
  | "trace_step_not_found"
  | "witness_construction_failed";

export type DaProofArtifactDerivation<TResponse> = {
  readonly response: TResponse;
  readonly reasonCode: DaProofArtifactReasonCode | null;
};

export type DaProofArtifactStore = Pick<
  CommitteeStore,
  "getDaPayload" | "getStateQueueHeader"
>;

export type DaProofArtifactDeriverOptions = {
  readonly deploymentFingerprint: string | Uint8Array;
  readonly store: DaProofArtifactStore;
};

export type DecodedRootEntry<K, V> = {
  readonly key: K;
  readonly value: V;
  readonly keyBytes: Buffer;
  readonly valueBytes: Buffer;
};

type KeyValuePhasEntry = {
  readonly key: Buffer;
  readonly value: Buffer;
};

export type KeyValuePhasRoot = {
  readonly root: string;
  readonly count: bigint;
  readonly entries: readonly KeyValuePhasEntry[];
};

export type CountedRoot = KeyValuePhasRoot & {
  readonly domain: SDK.RootDomain;
  readonly phasRoot: string;
  readonly trie?: Trie;
};

export type ProofRootSetInput = DaPayloadRootSet;

export type ProofCountSetInput = DaPayloadCountSet;

export type TraceProofReconstruction = {
  readonly headerHash: Buffer;
  readonly payloadHash: Buffer;
  readonly rootSummary: DaPayloadRootSet;
  readonly countSummary: DaPayloadCountSet;
  readonly transitionTrace: ReadonlyMap<
    bigint,
    DecodedRootEntry<bigint, SDK.TransitionStep>
  >;
  readonly eventToStep: ReadonlyMap<
    string,
    DecodedRootEntry<SDK.EventKey, SDK.EventToStepValue>
  >;
  readonly rootData: {
    readonly transitionTrace: CountedRoot;
    readonly eventToStep: CountedRoot;
  };
};

export type VerifiedPayloadResolution =
  | { readonly kind: "missing" }
  | {
      readonly kind: "rejected";
      readonly reasonCode: DaProofArtifactReasonCode;
    }
  | {
      readonly kind: "found";
      readonly reconstruction: TraceProofReconstruction;
    };

const MIDGARD_EMPTY_ROOT = SDK.EMPTY_MERKLE_TREE_ROOT;

export const NON_MEMBERSHIP_DUMMY_VALUE = Buffer.alloc(0);

export const PROOF_BUNDLE_VERSION = 1n;

export const rejectedProofBundleResponse = (
  headerHash: Buffer,
  reasonCode: DaProofArtifactReasonCode,
): DaProofBundleByHeaderResponse => ({
  status: "rejected",
  headerHash,
  proofBundleHash: null,
  proofBundleBytes: null,
  chunkManifest: null,
  reasonCode,
});

export const encodeProofBundle = (bundle: {
  readonly headerHash: Buffer;
  readonly payloadHash: Buffer;
  readonly rootSummary: DaPayloadRootSet;
  readonly countSummary: DaPayloadCountSet;
}): Buffer =>
  encodeCbor([
    PROOF_BUNDLE_VERSION,
    bundle.headerHash,
    bundle.payloadHash,
    rootSummaryHash(bundle.rootSummary),
    rootSummaryValues(bundle.rootSummary),
    countSummaryValues(bundle.countSummary),
  ]);

const rootSummaryHash = (rootSummary: DaPayloadRootSet): Buffer =>
  computeDaSha256Hash(Buffer.concat(rootSummaryValues(rootSummary)));

const rootSummaryValues = (
  rootSummary: DaPayloadRootSet,
): readonly Buffer[] => [
  hexToBytes(rootSummary.utxosRoot, "utxos root", 32),
  hexToBytes(rootSummary.withdrawalsRoot, "withdrawals root", 32),
  hexToBytes(
    rootSummary.forcedTransactionsRoot,
    "forced transactions root",
    32,
  ),
  hexToBytes(rootSummary.transactionsRoot, "transactions root", 32),
  hexToBytes(rootSummary.depositsRoot, "deposits root", 32),
  hexToBytes(rootSummary.transitionTraceRoot, "transition trace root", 32),
  hexToBytes(rootSummary.eventToStepRoot, "event to step root", 32),
  hexToBytes(rootSummary.validationTracesRoot, "validation traces root", 32),
];

const countSummaryValues = (
  countSummary: DaPayloadCountSet,
): readonly bigint[] => [
  countSummary.withdrawalCount,
  countSummary.forcedTransactionCount,
  countSummary.l2TransactionCount,
  countSummary.depositCount,
  countSummary.totalEventCount,
  countSummary.transitionStepCount,
  countSummary.validationTraceCount,
];

export const decodeCanonicalEventKey = (bytes: Buffer): SDK.EventKey | null => {
  const eventKeyHex = bytes.toString("hex");
  try {
    const eventKey = LucidData.from(
      eventKeyHex,
      SDK.EventKeySchema as never,
    ) as SDK.EventKey;
    return LucidData.to(eventKey as never, SDK.EventKeySchema as never) ===
      eventKeyHex
      ? eventKey
      : null;
  } catch {
    return null;
  }
};

export const decodeTypedEntries = <K, V>({
  fieldName,
  entries,
  keySchema,
  valueSchema,
}: {
  readonly fieldName: string;
  readonly entries: readonly SDKDa.DaPayloadEntry[];
  readonly keySchema: DataSchema;
  readonly valueSchema: DataSchema;
}): readonly DecodedRootEntry<K, V>[] =>
  entries.map(([keyHex, valueHex], index) => {
    const keyBytes = entryBuffer(keyHex, `${fieldName}[${index}].key`);
    const valueBytes = entryBuffer(valueHex, `${fieldName}[${index}].value`);
    return {
      key: decodeData<K>(keyHex, keySchema),
      value: decodeData<V>(valueHex, valueSchema),
      keyBytes,
      valueBytes,
    };
  });

export const rawEntries = (
  fieldName: string,
  entries: readonly SDKDa.DaPayloadEntry[],
): readonly KeyValuePhasEntry[] =>
  canonicalizeKeyValuePhasEntries(
    entries.map(([key, value], index) => ({
      key: entryBuffer(key, `${fieldName}[${index}].key`),
      value: entryBuffer(value, `${fieldName}[${index}].value`),
    })),
  );

const entryBuffer = (value: string, fieldName: string): Buffer =>
  hexToBytes(value, fieldName);

export const decodeData = <A>(hex: string, schema: DataSchema): A =>
  LucidData.from(hex, schema as never) as A;

export const eventKeyFingerprint = (eventKey: SDK.EventKey): string =>
  LucidData.to(eventKey as never, SDK.EventKeySchema as never);

const canonicalizeKeyValuePhasEntries = (
  entries: readonly KeyValuePhasEntry[],
): readonly KeyValuePhasEntry[] => {
  const sorted = [...entries].sort((left, right) =>
    Buffer.compare(left.key, right.key),
  );
  for (let i = 1; i < sorted.length; i += 1) {
    if (sorted[i - 1]!.key.equals(sorted[i]!.key)) {
      throw new Error(`duplicate PHAS key ${sorted[i]!.key.toString("hex")}`);
    }
  }
  return sorted;
};

export const normalizeRoot = (root: Uint8Array | null | undefined): string => {
  if (root === null || root === undefined) {
    return MIDGARD_EMPTY_ROOT;
  }
  const hex = Buffer.from(root).toString("hex");
  return hex === "00".repeat(32) ? MIDGARD_EMPTY_ROOT : hex;
};

export const trieFromEntries = async (
  entries: readonly KeyValuePhasEntry[],
): Promise<Trie> =>
  await Trie.fromList(
    entries.map((entry) => ({
      key: Buffer.from(entry.key),
      value: Buffer.from(entry.value),
    })),
  );

export const buildCountedRoot = async (
  domain: SDK.RootDomain,
  entries: readonly KeyValuePhasEntry[],
): Promise<CountedRoot> => {
  const trie =
    entries.length === 0 ? undefined : await trieFromEntries(entries);
  const phasRoot =
    trie === undefined ? MIDGARD_EMPTY_ROOT : normalizeRoot(trie.hash);
  const count = BigInt(entries.length);
  const root = await Effect.runPromise(
    SDK.commitCountedRootProgram({
      domain,
      phasRoot,
      count,
    }),
  );
  return {
    root,
    phasRoot,
    count,
    entries,
    domain,
    ...(trie === undefined ? {} : { trie }),
  };
};
