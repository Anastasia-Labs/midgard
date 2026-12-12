import { Store, Trie } from "@aiken-lang/merkle-patricia-forestry";
import {
  computeMidgardNativeTxId,
  deriveMidgardNativeTxWitnessSetCompact,
  encodeMidgardNativeTxCompact,
  encodeMidgardNativeTxWitnessSetCompact,
} from "@al-ft/midgard-core";
import { Proof } from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";

import { nativeTxFromCoreCompact } from "../../src/step-support.js";
import {
  l2TransactionSourceCbor,
  type makeNativeTx,
} from "./emulator/native-tx.js";

type NativeTx = ReturnType<typeof makeNativeTx>;

export const witnessSetCborOf = (nativeTx: NativeTx): string =>
  encodeMidgardNativeTxWitnessSetCompact(
    deriveMidgardNativeTxWitnessSetCompact(nativeTx.witnessSet),
  ).toString("hex");

/** Commits every transaction in one transactions trie and proves each of them. */
export const committedInclusions = async (nativeTxs: readonly NativeTx[]) => {
  const store = new Store(undefined);
  await store.ready();
  const trie = new Trie(store);
  const entries = nativeTxs.map((nativeTx) => {
    const nativeTxId = computeMidgardNativeTxId(nativeTx).toString("hex");
    return {
      nativeTx,
      nativeTxId,
      key: Buffer.from(nativeTxId, "hex"),
      sourceCbor: l2TransactionSourceCbor(nativeTx),
    };
  });
  for (const { key, sourceCbor } of entries) {
    await trie.insert(key, Buffer.from(sourceCbor, "hex"));
  }
  const transactionsRoot = Buffer.from(trie.hash).toString("hex");
  const inclusions = [];
  for (const { nativeTx, nativeTxId, key, sourceCbor } of entries) {
    const proofCbor = (await trie.prove(key)).toCBOR().toString("hex");
    inclusions.push({
      nativeTxId,
      nativeTx: nativeTxFromCoreCompact(nativeTx.compact),
      nativeTxCompactCbor: encodeMidgardNativeTxCompact(
        nativeTx.compact,
      ).toString("hex"),
      l2TransactionSourceCbor: sourceCbor,
      transactionsPhasRoot: transactionsRoot,
      txMembershipProof: Data.from(proofCbor, Proof),
      txMembershipProofCbor: proofCbor,
    });
  }
  return { transactionsRoot, inclusions };
};

export type Inclusion = Awaited<
  ReturnType<typeof committedInclusions>
>["inclusions"][number];
