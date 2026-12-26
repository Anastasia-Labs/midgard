import { Trie } from "#merkle-patricia-forestry";

export type KeyValuePhasEntry = Readonly<{
  key: Buffer;
  value: Buffer;
}>;

export type BuiltPhasMembershipProof = Readonly<{
  phasRoot: string;
  count: bigint;
  proofCborHex: string;
}>;

/**
 * Builds an in-memory MPF (PHAS) membership proof for `(targetKey, targetValue)`
 * over `entries` without relying on any external node or database.
 */
export const buildPhasMembershipProof = async (
  entries: readonly KeyValuePhasEntry[],
  targetKey: Buffer,
  targetValue: Buffer,
): Promise<BuiltPhasMembershipProof> => {
  if (entries.length === 0) {
    throw new Error("Cannot build a PHAS membership proof for an empty tree.");
  }
  const seenKeys = new Set<string>();
  let present = false;
  for (const entry of entries) {
    const keyHex = entry.key.toString("hex");
    if (seenKeys.has(keyHex)) {
      throw new Error(`Cannot build PHAS root with duplicate key ${keyHex}`);
    }
    seenKeys.add(keyHex);
    if (!present && entry.key.equals(targetKey)) {
      if (entry.value.equals(targetValue)) present = true;
    }
  }
  if (!present) {
    throw new Error(
      `Cannot build a PHAS membership proof for absent key/value ${targetKey.toString("hex")}.`,
    );
  }
  // `Trie.fromList` hashes keys with blake2b-256 and never mutates input buffers.
  const trie = await Trie.fromList(entries as { key: Buffer; value: Buffer }[]);
  if (trie.hash === null || trie.hash === undefined) {
    throw new Error("Non-empty PHAS trie produced an empty root hash.");
  }
  const proof = await trie.prove(targetKey);
  return {
    phasRoot: Buffer.from(trie.hash).toString("hex"),
    count: BigInt(entries.length),
    proofCborHex: proof.toCBOR().toString("hex"),
  };
};
