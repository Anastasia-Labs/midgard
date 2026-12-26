import {
  deriveMidgardNativeTxWitnessSetCompact,
  encodeMidgardNativeTxCompact,
  encodeMidgardNativeTxWitnessSetCompact,
} from "@al-ft/midgard-core";
import { decodeCanonicalTransactionLeaf } from "@al-ft/midgard-sdk/core";
import { COMMITTED_FIELD_SHAPE_VIOLATION_ID } from "@al-ft/midgard-sdk/fraud-proof";

import {
  prepareCommittedFieldShapeFromCanonicalTx,
  type PreparedCommittedFieldShape,
} from "../committed-field-shape/prepare-committed-field-shape.js";
import { requireTransactionsRootMatch } from "../prepare-double-spend.prepare-double-spend-from-transactions.js";
import {
  nativeTxFromCoreCompact,
  parseSubmitStep01TxInclusion,
} from "../step-support.js";
import {
  type KeyValuePhasEntry,
  keyValuePhasProofCbor,
  keyValuePhasRootWithCount,
} from "../transition-trace/phas.js";
import type { CanonicalBlockClassification } from "./classification.js";
import { type WorkflowJsonObject } from "./identity.js";
import {
  canonicalHex,
  EVEN_HEX,
  HEX_28,
  HEX_32,
} from "./native-index-artifact.js";

export const COMMITTED_FIELD_SHAPE_ARTIFACT =
  "midgard-production-committed-field-shape-artifact-v1" as const;

type ArtifactTransaction = Readonly<{
  nodeTxId: string;
  txCbor: string;
  l2TransactionSourceCbor: string;
}>;

type CommittedFieldShapeSource = {
  readonly headerHash: string;
  readonly committedTransactionsRoot: string;
  readonly transactionsPhasRoot: string;
  readonly selectedTransactionIndex: number;
  readonly selectedFieldIndex: number;
  readonly transactions: readonly ArtifactTransaction[];
};

export type CommittedFieldShapeArtifact = WorkflowJsonObject &
  CommittedFieldShapeSource & {
    readonly schemaVersion: typeof COMMITTED_FIELD_SHAPE_ARTIFACT;
    readonly l2TransactionCount: number;
    readonly txMembershipProofCbor: string;
  };

export const record = (
  value: unknown,
  label: string,
): Readonly<Record<string, unknown>> => {
  if (
    typeof value !== "object" ||
    value === null ||
    Array.isArray(value) ||
    Object.getPrototypeOf(value) !== Object.prototype
  ) {
    throw new Error(`${label} must be a plain object`);
  }
  return value as Readonly<Record<string, unknown>>;
};

const exactKeys = (
  value: Readonly<Record<string, unknown>>,
  expected: readonly string[],
  label: string,
): void => {
  const actual = Object.keys(value).sort();
  const canonical = [...expected].sort();
  if (
    actual.length !== canonical.length ||
    actual.some((key, index) => key !== canonical[index])
  ) {
    throw new Error(`${label} has unknown or missing fields`);
  }
};

const natural = (value: unknown, label: string): number => {
  if (!Number.isSafeInteger(value) || (value as number) < 0) {
    throw new Error(`${label} is not a non-negative safe integer`);
  }
  return value as number;
};

export const artifactFields = [
  "schemaVersion",
  "headerHash",
  "committedTransactionsRoot",
  "l2TransactionCount",
  "transactionsPhasRoot",
  "selectedTransactionIndex",
  "selectedFieldIndex",
  "txMembershipProofCbor",
  "transactions",
] as const;

const parseArtifact = (value: unknown): CommittedFieldShapeArtifact => {
  const artifact = record(value, "committed-field-shape artifact");
  exactKeys(artifact, artifactFields, "committed-field-shape artifact");
  if (artifact.schemaVersion !== COMMITTED_FIELD_SHAPE_ARTIFACT) {
    throw new Error("committed-field-shape artifact version changed");
  }
  if (
    !Array.isArray(artifact.transactions) ||
    artifact.transactions.length === 0
  ) {
    throw new Error("committed-field-shape artifact has no transactions");
  }
  const transactions = Object.freeze(
    artifact.transactions.map((value, index) => {
      const transaction = record(
        value,
        `committed-field-shape transaction ${index.toString()}`,
      );
      exactKeys(
        transaction,
        ["nodeTxId", "txCbor", "l2TransactionSourceCbor"],
        `committed-field-shape transaction ${index.toString()}`,
      );
      return Object.freeze({
        nodeTxId: canonicalHex(
          transaction.nodeTxId,
          HEX_32,
          `transaction ${index.toString()} id`,
        ),
        txCbor: canonicalHex(
          transaction.txCbor,
          EVEN_HEX,
          `transaction ${index.toString()} CBOR`,
        ),
        l2TransactionSourceCbor: canonicalHex(
          transaction.l2TransactionSourceCbor,
          EVEN_HEX,
          `transaction ${index.toString()} source CBOR`,
        ),
      });
    }),
  );
  const l2TransactionCount = natural(
    artifact.l2TransactionCount,
    "committed-field-shape transaction count",
  );
  if (l2TransactionCount !== transactions.length) {
    throw new Error(
      "committed-field-shape artifact transaction count differs from its leaves",
    );
  }
  return Object.freeze({
    schemaVersion: COMMITTED_FIELD_SHAPE_ARTIFACT,
    headerHash: canonicalHex(
      artifact.headerHash,
      HEX_28,
      "committed-field-shape header",
    ),
    committedTransactionsRoot: canonicalHex(
      artifact.committedTransactionsRoot,
      HEX_32,
      "committed transactions root",
    ),
    l2TransactionCount,
    transactionsPhasRoot: canonicalHex(
      artifact.transactionsPhasRoot,
      HEX_32,
      "transactions PHAS root",
    ),
    selectedTransactionIndex: natural(
      artifact.selectedTransactionIndex,
      "selected transaction index",
    ),
    selectedFieldIndex: natural(
      artifact.selectedFieldIndex,
      "selected field index",
    ),
    txMembershipProofCbor: canonicalHex(
      artifact.txMembershipProofCbor,
      EVEN_HEX,
      "transaction membership proof",
    ),
    transactions,
  });
};

type AdmittedCommittedFieldShapeArtifact = Readonly<{
  artifact: CommittedFieldShapeArtifact;
  prepared: PreparedCommittedFieldShape;
  txInclusion: ReturnType<typeof parseSubmitStep01TxInclusion>;
  /** Compact witness set the §8.6 certificate policy binds for every field. */
  witnessSetCompactCbor: string;
}>;

// A malformed spend or reference item can be the very defect being proved.
// Authenticate every canonical source leaf without interpreting it as a TxOutRef.
const openSource = async (source: CommittedFieldShapeSource) => {
  const leaves: KeyValuePhasEntry[] = [];
  let selected: ReturnType<typeof decodeCanonicalTransactionLeaf> | undefined;
  for (const [index, transaction] of source.transactions.entries()) {
    const leaf = decodeCanonicalTransactionLeaf(
      Buffer.from(transaction.txCbor, "hex"),
    );
    if (
      leaf.key.toString("hex") !== transaction.nodeTxId ||
      leaf.value.toString("hex") !== transaction.l2TransactionSourceCbor
    ) {
      throw new Error(
        "committed-field-shape source differs from canonical bytes",
      );
    }
    leaves.push({ key: leaf.key, value: leaf.value });
    if (index === source.selectedTransactionIndex) selected = leaf;
  }
  if (selected === undefined) {
    throw new Error("committed-field-shape selected transaction is absent");
  }
  const root = await keyValuePhasRootWithCount(leaves);
  if (root.root !== source.transactionsPhasRoot) {
    throw new Error(
      "committed-field-shape artifact transactions PHAS root changed",
    );
  }
  await requireTransactionsRootMatch({
    sourceRoot: root.root,
    expectedTransactionsRoot: source.committedTransactionsRoot,
    count: root.count,
  });
  const proof = await keyValuePhasProofCbor(root, selected.key, selected.value);
  const canonical = selected.tx;
  const nodeTxId = selected.key.toString("hex");
  const prepared = prepareCommittedFieldShapeFromCanonicalTx({
    tx: canonical,
    fieldIndex: source.selectedFieldIndex,
  });
  if (prepared.evidence.badTxId !== nodeTxId) {
    throw new Error(
      "committed-field-shape selected transaction id changed on re-derivation",
    );
  }
  const txInclusion = parseSubmitStep01TxInclusion({
    nativeTxId: nodeTxId,
    nativeTx: nativeTxFromCoreCompact(canonical.compact),
    nativeTxCompactCbor: encodeMidgardNativeTxCompact(
      canonical.compact,
    ).toString("hex"),
    l2TransactionSourceCbor: selected.value.toString("hex"),
    transactionsPhasRoot: root.root,
    txMembershipProofCbor: proof.toString("hex"),
  });
  return {
    prepared,
    txInclusion,
    witnessSetCompactCbor: encodeMidgardNativeTxWitnessSetCompact(
      deriveMidgardNativeTxWitnessSetCompact(canonical.witnessSet),
    ).toString("hex"),
  };
};

export const createCommittedFieldShapeArtifact = async (
  source: CommittedFieldShapeSource,
): Promise<CommittedFieldShapeArtifact> => {
  const { txInclusion } = await openSource(source);
  return parseArtifact({
    ...source,
    schemaVersion: COMMITTED_FIELD_SHAPE_ARTIFACT,
    l2TransactionCount: source.transactions.length,
    txMembershipProofCbor: txInclusion.txMembershipProofCbor,
  });
};

/** Strictly reopens every source leaf and reproduces the selected proof. */
export const admitCommittedFieldShapeArtifact = async (
  value: unknown,
): Promise<AdmittedCommittedFieldShapeArtifact> => {
  const artifact = parseArtifact(value);
  const opening = await openSource(artifact);
  if (
    opening.txInclusion.txMembershipProofCbor !== artifact.txMembershipProofCbor
  ) {
    throw new Error(
      "committed-field-shape transaction proof differs from leaf re-derivation",
    );
  }
  return Object.freeze({ artifact, ...opening });
};

export const fieldIndexFromClassification = ({
  classification,
  transactionIndex,
  nodeTxId,
}: {
  readonly classification: Extract<
    CanonicalBlockClassification,
    { readonly decision: "fault_detected" }
  > & { readonly category: "committedFieldShape" };
  readonly transactionIndex: number;
  readonly nodeTxId: string;
}): number => {
  if (
    classification.selected.violationId !==
      COMMITTED_FIELD_SHAPE_VIOLATION_ID ||
    classification.selected.position !== BigInt(transactionIndex)
  ) {
    throw new Error(
      "committed-field-shape classification does not bind its transaction position",
    );
  }
  const prefix = `${COMMITTED_FIELD_SHAPE_VIOLATION_ID}:${transactionIndex.toString()}:${nodeTxId}:`;
  if (!classification.selected.detectionId.startsWith(prefix)) {
    throw new Error(
      "committed-field-shape classification does not bind its canonical transaction",
    );
  }
  const suffix = classification.selected.detectionId.slice(prefix.length);
  if (!/^(?:0|[1-9][0-9]*)$/u.test(suffix)) {
    throw new Error(
      "committed-field-shape classification has a malformed field index",
    );
  }
  return Number(suffix);
};
