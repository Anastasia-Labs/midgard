import { setImmediate } from "node:timers/promises";

import {
  deriveMidgardNativeTxFaultEvidenceMaterial,
  type MidgardNativeTxFaultEvidenceMaterial,
} from "@al-ft/midgard-core";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { Data } from "@lucid-evolution/lucid";

import type { LedgerScratch } from "../ledger-store/scratch.js";
import { daHashPreimageBlockEvidenceFromVerifiedPayload } from "../prepare-da-hash-preimage.js";
import { requireTransactionsRootMatch } from "../prepare-double-spend.prepare-double-spend-from-transactions.js";
import { keyValuePhasRootWithCount } from "../transition-trace/phas.js";

export type AuthenticatedRawTransaction = Readonly<{
  index: number;
  nodeTxId: string;
  l2TransactionSourceCbor: string;
  fullTransactionCbor: string;
  material: MidgardNativeTxFaultEvidenceMaterial;
}>;

export type AcceptedTransactionEvidence = Readonly<{
  headerHash: string;
  committedTransactionsRoot: string;
  l2TransactionCount: bigint;
  transactionsPhasRoot: string;
  payloadEnvelopeSha256: string;
  payloadSha256: string;
  transactions: readonly AuthenticatedRawTransaction[];
}>;

export type AcceptedTransactionSource = Parameters<
  typeof daHashPreimageBlockEvidenceFromVerifiedPayload
>[0];

/** Authenticate the raw fields before canonical decoding. Both early routes
 * read the same preimages and neither requires a membership proof here. */
export const acceptedTransactionEvidence = async (
  input: AcceptedTransactionSource,
  scratch?: LedgerScratch,
): Promise<AcceptedTransactionEvidence> => {
  const raw = await daHashPreimageBlockEvidenceFromVerifiedPayload(input);
  const view = await SDKDa.decodeDaBlockView(input.payloadEnvelopeCbor);
  const entries = raw.entries.map(([key, value]) => ({
    key: Buffer.from(key, "hex"),
    value: Buffer.from(value, "hex"),
  }));
  const trie = await keyValuePhasRootWithCount(entries, scratch);
  await requireTransactionsRootMatch({
    sourceRoot: trie.root,
    expectedTransactionsRoot: raw.committedTransactionsRoot,
    count: raw.l2TransactionCount,
  });
  const preimages = new Map(view.transaction_preimages);
  if (preimages.size !== view.transaction_preimages.length)
    throw new Error("accepted transaction preimages are duplicated");
  const transactions: AuthenticatedRawTransaction[] = [];
  let lastYieldMs = performance.now();
  for (const [index, [key, sourceCbor]] of raw.entries.entries()) {
    if (performance.now() - lastYieldMs >= 8) {
      await setImmediate();
      lastYieldMs = performance.now();
    }
    const fullTransactionCbor = preimages.get(key);
    if (fullTransactionCbor === undefined)
      throw new Error(`accepted transaction preimage omitted ${key}`);
    const source = Data.from(sourceCbor, SDK.L2TransactionSource);
    if (Data.to(source, SDK.L2TransactionSource) !== sourceCbor)
      throw new Error("accepted transaction source is not canonical");
    const material = deriveMidgardNativeTxFaultEvidenceMaterial(
      Buffer.from(fullTransactionCbor, "hex"),
    );
    if (
      source.tx_id !== key ||
      material.transactionId.toString("hex") !== key ||
      source.source.compact_cbor !==
        material.proofSource.compactCbor.toString("hex") ||
      source.source.witness_set_compact_cbor !==
        material.proofSource.witnessSetCompactCbor.toString("hex") ||
      source.source.field_preimage_lengths_cbor !==
        material.proofSource.fieldPreimageLengthsCbor.toString("hex")
    )
      throw new Error(
        `accepted transaction ${key} differs from committed source`,
      );
    transactions.push(
      Object.freeze({
        index,
        nodeTxId: key,
        l2TransactionSourceCbor: sourceCbor,
        fullTransactionCbor,
        material,
      }),
    );
  }
  if (preimages.size !== transactions.length)
    throw new Error("accepted block has uncommitted transaction preimages");
  return Object.freeze({
    headerHash: raw.headerHash,
    committedTransactionsRoot: raw.committedTransactionsRoot,
    l2TransactionCount: raw.l2TransactionCount,
    transactionsPhasRoot: trie.root,
    payloadEnvelopeSha256: raw.payloadEnvelopeSha256,
    payloadSha256: raw.payloadSha256,
    transactions: Object.freeze(transactions),
  });
};
