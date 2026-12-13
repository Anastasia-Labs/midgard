import { setImmediate } from "node:timers/promises";

import {
  deriveMidgardNativeTxFaultEvidenceMaterial,
  type MidgardNativeTxFaultEvidenceMaterial,
} from "@al-ft/midgard-core";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";

import type { LedgerScratch } from "../ledger-store/scratch.js";
import { daHashPreimageBlockEvidenceFromVerifiedPayload } from "../prepare-da-hash-preimage.js";
import { requireTransactionsRootMatch } from "../prepare-double-spend.prepare-double-spend-from-transactions.js";
import { keyValuePhasRootWithCount } from "../transition-trace/phas.js";
import type { TransactionOpening } from "../transition-trace/transaction-opening.js";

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
  opening?: TransactionOpening,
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
  // Raw admission checks the declared count. Reconstruction commits the
  // actual one so a false declaration still follows the original route.
  if (trie.count === raw.l2TransactionCount)
    opening?.roots.set(view, {
      ...trie,
      domain: SDK.ROOT_DOMAINS.transactionsV1,
      phasRoot: trie.root,
      root: raw.committedTransactionsRoot,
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
    // A retained projection produced this very leaf and its preimage from
    // the same DA entry. Standalone raw callers have no such opening.
    let material = opening?.material.get(view.transactions[index]!);
    if (!material) {
      material = deriveMidgardNativeTxFaultEvidenceMaterial(
        Buffer.from(fullTransactionCbor, "hex"),
      );
      if (
        material.transactionId.toString("hex") !== key ||
        SDK.encodeL2TransactionSource(
          material.transactionId,
          material.proofSource,
        ).toString("hex") !== sourceCbor
      )
        throw new Error(
          `accepted transaction ${key} differs from committed source`,
        );
    }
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
