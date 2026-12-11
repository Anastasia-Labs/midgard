/**
 * A miskeyed transactions-root leaf can be proven from an explicit opening
 * of the counted root. A normal DA entry carries only the transaction bytes,
 * so a different leaf or key is never recoverable by decoding that entry.
 */
import { mkdir, writeFile } from "node:fs/promises";
import { join } from "node:path";

import { DaWireError } from "@al-ft/midgard-core/da-blob";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";

import { stringifyJson } from "./json-file.js";
import {
  buildTrieView,
  requireProof,
} from "./prepare-double-spend.resolve-double-spend-pair.js";
import {
  commitCountedRoot,
  keyValuePhasRootWithCount,
} from "./transition-trace/phas.js";

export const DA_HASH_PREIMAGE_EVIDENCE_SCHEMA_VERSION =
  "midgard-da-hash-preimage-evidence-v1" as const;

export type DaHashPreimageRejectionCode =
  | "malformed_da_payload"
  | "non_canonical_da_payload"
  | "transactions_root_mismatch"
  | "no_violating_leaf"
  | "leaf_not_committed";

/** Deterministic, value-free rejection; `detail` carries only public data. */
export class DaHashPreimageRejection extends Error {
  readonly code: DaHashPreimageRejectionCode;

  constructor(code: DaHashPreimageRejectionCode, detail: string) {
    super(`${code}: ${detail}`);
    this.name = "DaHashPreimageRejectionV1";
    this.code = code;
  }
}

/** One committed `transactions_root` leaf, classified by the da-hash-preimage rule. */
export type CommittedTransactionsLeaf = {
  readonly index: number;
  readonly committedTxId: string;
  readonly committedLeafValueCbor: string;
  readonly verdict: SDKFraudProof.DaHashPreimageVerdict;
  readonly embeddedTxId: string | null;
  readonly derivedTxId: string | null;
  readonly committedLeafByteCount: number;
  readonly isViolation: boolean;
};

/** Prover arguments for `fraud_proofs/da_hash_preimage/step_01`. */
export type PreparedDaHashPreimageInclusionJson = {
  readonly committedTxId: string;
  readonly committedLeafValueCbor: string;
  /** Raw transactions MPF root the membership proof opens. */
  readonly transactionsPhasRoot: string;
  readonly txMembershipProofCbor: string;
};

/** Exactly the step-02 state the on-chain step-01 validator will derive. */
export type PreparedDaHashPreimageStateJson = {
  readonly verdict: SDKFraudProof.DaHashPreimageVerdict;
};

export type PreparedDaHashPreimageOutput = {
  readonly schemaVersion: typeof DA_HASH_PREIMAGE_EVIDENCE_SCHEMA_VERSION;
  readonly violationId: typeof SDKFraudProof.DA_HASH_PREIMAGE_VIOLATION_ID;
  readonly headerHash: string;
  readonly l2TransactionCount: number;
  /** Raw MPF root opened by the leaf membership proof. */
  readonly transactionsPhasRoot: string;
  /** Counted, domain-separated root the header commits. */
  readonly committedTransactionsRoot: string;
  readonly leaves: readonly CommittedTransactionsLeaf[];
  readonly violation: CommittedTransactionsLeaf;
  readonly txInclusion: PreparedDaHashPreimageInclusionJson;
  readonly step02State: PreparedDaHashPreimageStateJson;
  readonly files?: {
    readonly txInclusionPath: string;
    readonly planPath: string;
  };
};

const hexOf = (value: string, label: string): Buffer => {
  const normalized = value.toLowerCase();
  if (!/^(?:[0-9a-f]{2})*$/u.test(normalized)) {
    throw new DaHashPreimageRejection(
      "malformed_da_payload",
      `${label} is not even-length hexadecimal`,
    );
  }
  return Buffer.from(normalized, "hex");
};

/**
 * Classifies every committed leaf of an already-authenticated transactions
 * root. Pure and total: it never decodes a leaf value.
 */
export const classifyCommittedTransactionsLeaves = (
  entries: readonly (readonly [string, string])[],
): readonly CommittedTransactionsLeaf[] =>
  entries.map(([keyHex, valueHex], index) => {
    const key = hexOf(keyHex, `transactions[${index.toString()}].key`);
    const value = hexOf(valueHex, `transactions[${index.toString()}].value`);
    const evidence = SDKFraudProof.daHashPreimageEvidenceFromCommittedLeaf({
      committedTxId: key.toString("hex"),
      committedLeafValue: value,
    });
    return {
      index,
      committedTxId: evidence.committedTxId,
      committedLeafValueCbor: evidence.committedLeafValueCbor,
      verdict: evidence.verdict,
      embeddedTxId: evidence.embeddedTxId,
      derivedTxId: evidence.derivedTxId,
      committedLeafByteCount: value.length,
      isViolation: evidence.isViolation,
    };
  });

export type PrepareDaHashPreimageFromCommittedLeavesOptions = {
  readonly headerHash: string;
  readonly committedTransactionsRoot: string;
  readonly l2TransactionCount: bigint;
  readonly entries: readonly (readonly [string, string])[];
  /** Pin a specific committed key; otherwise the first violating leaf is used. */
  readonly committedTxId?: string;
  readonly outputDir?: string;
};

/**
 * Core builder: authenticates the raw committed leaves against the header's
 * counted `transactions_root`, then emits the membership proof and the exact
 * step-02 state for one violating leaf.
 */
export const prepareDaHashPreimageFromCommittedLeaves = async ({
  headerHash,
  committedTransactionsRoot,
  l2TransactionCount,
  entries,
  committedTxId,
  outputDir,
}: PrepareDaHashPreimageFromCommittedLeavesOptions): Promise<PreparedDaHashPreimageOutput> => {
  const phasEntries = entries.map(([keyHex, valueHex], index) => ({
    key: hexOf(keyHex, `transactions[${index.toString()}].key`),
    value: hexOf(valueHex, `transactions[${index.toString()}].value`),
  }));
  const phas = await keyValuePhasRootWithCount(phasEntries);
  const countedRoot = await commitCountedRoot({
    domain: SDK.ROOT_DOMAINS.transactionsV1,
    phasRoot: phas.root,
    count: phas.count,
  });
  if (
    countedRoot !== committedTransactionsRoot.toLowerCase() ||
    phas.count !== l2TransactionCount
  ) {
    throw new DaHashPreimageRejection(
      "transactions_root_mismatch",
      `header_transactions_root=${committedTransactionsRoot.toLowerCase()} derived=${countedRoot} header_count=${l2TransactionCount.toString()} derived_count=${phas.count.toString()}`,
    );
  }

  const leaves = classifyCommittedTransactionsLeaves(entries);
  const violation =
    committedTxId === undefined
      ? leaves.find((leaf) => leaf.isViolation)
      : leaves.find(
          (leaf) => leaf.committedTxId === committedTxId.toLowerCase(),
        );
  if (violation === undefined) {
    throw new DaHashPreimageRejection(
      committedTxId === undefined ? "no_violating_leaf" : "leaf_not_committed",
      `header_hash=${headerHash} leaf_count=${leaves.length.toString()}`,
    );
  }
  if (!violation.isViolation) {
    throw new DaHashPreimageRejection(
      "no_violating_leaf",
      `committed_tx_id=${violation.committedTxId} derives its own key; a valid block cannot be challenged`,
    );
  }

  const trie = await buildTrieView(phasEntries);
  const key = Buffer.from(violation.committedTxId, "hex");
  const txInclusion: PreparedDaHashPreimageInclusionJson = {
    committedTxId: violation.committedTxId,
    committedLeafValueCbor: violation.committedLeafValueCbor,
    transactionsPhasRoot: phas.root,
    txMembershipProofCbor: requireProof(trie, key, "committed leaf"),
  };
  const output: PreparedDaHashPreimageOutput = {
    schemaVersion: DA_HASH_PREIMAGE_EVIDENCE_SCHEMA_VERSION,
    violationId: SDKFraudProof.DA_HASH_PREIMAGE_VIOLATION_ID,
    headerHash: headerHash.toLowerCase(),
    l2TransactionCount: Number(l2TransactionCount),
    transactionsPhasRoot: phas.root,
    committedTransactionsRoot: countedRoot,
    leaves,
    violation,
    txInclusion,
    step02State: {
      verdict: violation.verdict,
    },
  };
  if (outputDir === undefined) {
    return output;
  }
  await mkdir(outputDir, { recursive: true });
  const paths = {
    txInclusionPath: join(outputDir, "tx-inclusion.json"),
    planPath: join(outputDir, "plan.json"),
  };
  await Promise.all([
    writeFile(paths.txInclusionPath, stringifyJson(output.txInclusion)),
    writeFile(
      paths.planPath,
      stringifyJson({
        schemaVersion: output.schemaVersion,
        violationId: output.violationId,
        headerHash: output.headerHash,
        transactionsPhasRoot: output.transactionsPhasRoot,
        committedTransactionsRoot: output.committedTransactionsRoot,
        l2TransactionCount: output.l2TransactionCount,
        violation: output.violation,
        step02State: output.step02State,
      }),
    ),
  ]);
  return { ...output, files: paths };
};

export type DaHashPreimageBlockEvidence = {
  readonly grade: SDKFraudProof.EvidenceGrade;
  readonly provenance: {
    readonly l1: SDKFraudProof.EvidenceProvenance;
    readonly da: SDKFraudProof.EvidenceProvenance;
  };
  readonly headerHash: string;
  readonly payloadEnvelopeSha256: string;
  readonly payloadSha256: string;
  readonly l1ChainPoint: {
    readonly blockHash: string;
    readonly slot: bigint;
  };
  readonly committedTransactionsRoot: string;
  readonly l2TransactionCount: bigint;
  readonly entries: readonly (readonly [string, string])[];
};

/**
 * Read the leaves derived from public DA for the raw field proof families.
 * Each family must authenticate those leaves against the committed root.
 */
export const daHashPreimageBlockEvidenceFromVerifiedPayload = async ({
  observation,
  payloadEnvelopeCbor,
  daProvenance,
  minimumConfirmationDepth,
}: {
  readonly observation: SDKFraudProof.AuthenticatedStateQueueHeaderObservation;
  readonly payloadEnvelopeCbor: Uint8Array;
  readonly daProvenance: SDKFraudProof.EvidenceProvenance;
  readonly minimumConfirmationDepth?: number;
}): Promise<DaHashPreimageBlockEvidence> => {
  const admittedObservation =
    await SDKFraudProof.admitAuthenticatedStateQueueHeaderObservation({
      observation,
      ...(minimumConfirmationDepth === undefined
        ? {}
        : { minimumConfirmationDepth }),
    });
  const admittedDa = SDKFraudProof.assertSecurityGradeEvidence(daProvenance);
  if (admittedDa.trustClass !== "public_or_permissionless_da") {
    throw new SDKFraudProof.CanonicalEvidenceRejection(
      "da_evidence_wrong_trust_class",
      `expected=public_or_permissionless_da actual=${admittedDa.trustClass}`,
    );
  }

  let view: SDKDa.DaBlockView;
  let payloadSha256: string;
  try {
    view = await SDKDa.decodeDaBlockView(payloadEnvelopeCbor);
    payloadSha256 = await SDKDa.daBlockPayloadSha256(payloadEnvelopeCbor);
  } catch (cause) {
    throw new DaHashPreimageRejection(
      cause instanceof DaWireError
        ? "non_canonical_da_payload"
        : "malformed_da_payload",
      `failed to decode the DA payload: ${String(cause)}`,
    );
  }

  return {
    grade: SDKFraudProof.combineEvidenceGrade([
      admittedObservation.provenance,
      admittedDa,
    ]),
    provenance: { l1: admittedObservation.provenance, da: admittedDa },
    headerHash: admittedObservation.headerHash,
    payloadEnvelopeSha256: payloadSha256,
    payloadSha256,
    l1ChainPoint: admittedObservation.chainPoint,
    committedTransactionsRoot: admittedObservation.header.transactionsRoot,
    l2TransactionCount: admittedObservation.header.l2TransactionCount,
    entries: view.transactions.map(
      ([keyHex, valueHex]) => [keyHex, valueHex] as const,
    ),
  };
};
