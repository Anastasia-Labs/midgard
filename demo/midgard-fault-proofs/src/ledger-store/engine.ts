/**
 * The vendored trie library over a ledger's node source.
 *
 * Every trie operation gets its own `LedgerTrieStore` and its own root trie
 * object: the library edits trie objects in place, a non-membership proof
 * inserts and deletes while it builds, so nothing mutable is shared between
 * operations. Reads go to the operation's own writes first and then to the
 * ledger's node source; writes stay in the operation. The library's delete
 * hook and root marker are ignored: nodes are removed only by the store's
 * reference counting, and a ledger is addressed by its root hash alone.
 *
 * The library's retained-write and hydration store flags are left unset, so
 * the library runs exactly its upstream algorithm.
 */
import { setImmediate } from "node:timers/promises";

import { Store, Trie } from "@aiken-lang/merkle-patricia-forestry";
import { midgardBlake2b } from "@al-ft/midgard-core/codec/hash";
import type { NativeMpfEventOp } from "@al-ft/midgard-mpf-native";
import { EMPTY_MERKLE_TREE_ROOT } from "@al-ft/midgard-sdk/core";
import { createCanonicalMidgardLedgerDescriptorResolver } from "@al-ft/midgard-validation/ledger-output-descriptor";

import { type LedgerEntry, ledgerEntryLeaf } from "../ledger-at.js";
import { LedgerEntryNotCanonical, LedgerNodeMissing } from "./errors.js";
import type { NodeHash, OutRefHex, StoredNode } from "./storage.js";

/** The root of the ledger with no entries. */
export const EMPTY_LEDGER_ROOT: string = EMPTY_MERKLE_TREE_ROOT;

/** The library's hash of an empty trie. */
const NULL_ROOT_HEX = "00".repeat(32);

export type NodeReader = (hash: NodeHash) => Promise<StoredNode | undefined>;

/**
 * The trie path of `key`, one hex digit per nibble: the blake2b-256 digest
 * of the key, as the library derives it (`intoPath` in its `lib/helpers.js`).
 * A node's `prefix` is a run of these digits.
 */
export const keyPath = (key: Uint8Array): string =>
  Buffer.from(midgardBlake2b(key, { dkLen: 32 })).toString("hex");

type Deserialise = (hash: Buffer, blob: unknown, store: Store) => Promise<Trie>;

/** The library's own node decoder (private in its typings). */
const deserialiseNode = (Trie as unknown as { deserialise: Deserialise })
  .deserialise;

type Serialisable = { serialise(): unknown };

/** A node as the library serialised it, with empty children as `null`. */
const storedNode = (serialised: unknown): StoredNode => {
  const node = serialised as StoredNode;
  if (node.__kind === "Leaf")
    return {
      __kind: "Leaf",
      prefix: node.prefix,
      key: node.key,
      value: node.value,
    };
  return {
    __kind: "Branch",
    prefix: node.prefix,
    children: node.children.map((child) => child ?? null),
    size: node.size,
  };
};

export class LedgerTrieStore extends Store {
  /** Nodes this operation wrote, by hash. */
  readonly writes = new Map<NodeHash, StoredNode>();

  constructor(private readonly read: NodeReader) {
    super(undefined);
  }

  override async ready(): Promise<void> {}

  override async batch<T>(callback: () => Promise<T>): Promise<T> {
    return await callback();
  }

  override async get(key: Buffer, deserialise: Deserialise): Promise<Trie> {
    const hash = Buffer.from(key).toString("hex");
    const node = this.writes.get(hash) ?? (await this.read(hash));
    if (node === undefined) throw new LedgerNodeMissing(hash);
    return await deserialise(key, node, this);
  }

  override async put(key: Buffer | string, value: Serialisable): Promise<void> {
    // The string key is the library's root marker.
    if (typeof key === "string") return;
    this.writes.set(key.toString("hex"), storedNode(value.serialise()));
  }

  override async del(): Promise<void> {}
}

/** A fresh, unshared trie object for `root`. */
export const loadTrie = async (
  store: LedgerTrieStore,
  root: string,
): Promise<Trie> => {
  if (root === EMPTY_LEDGER_ROOT) return new Trie(store);
  const trie = await store.get(Buffer.from(root, "hex"), deserialiseNode);
  trie.isRoot = true;
  return trie;
};

/** The ledger root of `trie`: the library's null hash is the empty root. */
export const rootOf = (trie: Trie): string => {
  const hash = trie.hash as Buffer | null;
  if (hash === null) return EMPTY_LEDGER_ROOT;
  const hex = Buffer.from(hash).toString("hex");
  return hex === NULL_ROOT_HEX ? EMPTY_LEDGER_ROOT : hex;
};

/** `entry` and its trie leaf; refused with `LedgerEntryNotCanonical` when it has none. */
export const storedEntryLeaf = (
  entry: LedgerEntry,
  resolve?: ReturnType<typeof createCanonicalMidgardLedgerDescriptorResolver>,
): { entry: LedgerEntry; leaf: Buffer } => {
  try {
    return ledgerEntryLeaf(entry, "ledger store", resolve);
  } catch (cause) {
    throw new LedgerEntryNotCanonical(Buffer.from(entry.outRef), cause);
  }
};

/** Yield during descriptor construction, retaining one resolver and one
 * parallel native apply for the entire run. */
export const encodeStepOps = async (
  steps: readonly (readonly (
    | { readonly type: "delete"; readonly outRef: Buffer }
    | ({ readonly type: "insert" } & LedgerEntry)
  )[])[],
): Promise<{
  readonly eventOps: NativeMpfEventOp[][];
  readonly outputs: Map<OutRefHex, Buffer>;
  readonly canonical: boolean;
}> => {
  let canonical = true;
  let lastYieldMs = performance.now();
  const resolve = createCanonicalMidgardLedgerDescriptorResolver();
  const eventOps: NativeMpfEventOp[][] = [];
  const outputs = new Map<OutRefHex, Buffer>();
  for (const mutations of steps) {
    const ops: NativeMpfEventOp[] = [];
    for (const mutation of mutations) {
      if (performance.now() - lastYieldMs >= 8) {
        await setImmediate();
        lastYieldMs = performance.now();
      }
      if (mutation.type === "delete") {
        ops.push({ type: "delete", key: mutation.outRef });
        continue;
      }
      const { entry, leaf } = storedEntryLeaf(mutation, resolve);
      if (entry.descriptor !== undefined) canonical = false;
      ops.push({ type: "insert", key: mutation.outRef, value: leaf });
      outputs.set(mutation.outRef.toString("hex"), entry.output);
    }
    eventOps.push(ops);
  }
  return { eventOps, outputs, canonical };
};

/** Look up a batch in one trie, sharing reads of common path prefixes. */
export const heldInTrie = async (
  root: NodeHash,
  readNode: NodeReader,
  uniqueEntries: readonly [OutRefHex, Buffer][],
): Promise<OutRefHex[]> => {
  const inflight = new Map<NodeHash, Promise<StoredNode | undefined>>();
  const readNodeDedup = (hash: NodeHash): Promise<StoredNode | undefined> => {
    let pending = inflight.get(hash);
    if (pending === undefined) {
      pending = readNode(hash);
      inflight.set(hash, pending);
    }
    return pending;
  };
  const store = new LedgerTrieStore(readNodeDedup);
  const trie = await loadTrie(store, root);
  const leaves = await Promise.all(
    uniqueEntries.map(([, key]) => trie.get(key)),
  );
  const held: OutRefHex[] = [];
  for (let index = 0; index < uniqueEntries.length; index += 1) {
    if (leaves[index] !== undefined) held.push(uniqueEntries[index]![0]);
  }
  return held;
};
