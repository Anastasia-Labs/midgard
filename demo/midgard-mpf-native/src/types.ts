/** A trie node hash, 64 lowercase hex digits. */
export type NodeHash = string;

/** A leaf in the trie library's serialised shape: `key` and `value` are hex. */
export type StoredLeaf = {
  readonly __kind: "Leaf";
  readonly prefix: string;
  readonly key: string;
  readonly value: string;
};

/** A branch in the trie library's serialised shape: 16 child hashes or `null`. */
export type StoredBranch = {
  readonly __kind: "Branch";
  readonly prefix: string;
  readonly children: readonly (NodeHash | null)[];
  readonly size: number;
};

export type StoredNode = StoredLeaf | StoredBranch;

export type DecodedPromotionRecord = {
  readonly hashHex: NodeHash;
  readonly stored: StoredNode;
};

export type NativeMpfEventOp =
  | {
      readonly type: "insert";
      readonly key: Uint8Array;
      readonly value: Uint8Array;
    }
  | { readonly type: "delete"; readonly key: Uint8Array };
