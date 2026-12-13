/**
 * An immutable ledger value: a root plus where its nodes and outputs come
 * from. `apply` returns a new value and leaves this one valid; its new nodes
 * and outputs stay in memory (an overlay) until `LedgerStore.persist`.
 */
import {
  NATIVE_MPF_OWNER_DEFAULT_CAPS,
  NativeMpfClosureIncomplete,
  type NativeMpfEventOp,
  NativeMpfMutationRefused,
} from "@al-ft/midgard-mpf-native";

import { type LedgerEntry } from "../ledger-at.js";
import {
  EMPTY_LEDGER_ROOT,
  encodeStepOps,
  heldInTrie,
  keyPath,
  LedgerTrieStore,
  loadTrie,
  rootOf,
  storedEntryLeaf,
} from "./engine.js";
import {
  LedgerMutationRefused,
  LedgerNodeMissing,
  LedgerOutputMissing,
} from "./errors.js";
import {
  type Overlay,
  overlayNode,
  overlayOutput,
  overlayOver,
} from "./overlay.js";
import type { NodeHash, OutRefHex, StoredLeaf, StoredNode } from "./storage.js";

export { type Overlay, overlayNode, overlayOutput, storedEntryLeaf };

/** One edit: delete a held out-ref, or insert an entry not held. */
export type LedgerMutation =
  | { readonly type: "delete"; readonly outRef: Buffer }
  | ({ readonly type: "insert" } & LedgerEntry);

/** One out-ref read from a ledger. */
export type LedgerRead = {
  /** The output CBOR; `undefined` when the ledger does not hold the out-ref. */
  readonly output?: Buffer;
  /**
   * The MPF proof CBOR against the ledger's root, as the on-chain verifier
   * reads it: membership when the out-ref is held, non-membership when it is
   * not.
   */
  proof(): Promise<Buffer>;
};

export interface Ledger {
  readonly root: string;
  /** Membership alone, without loading the SQL output bytes or building proofs. */
  held?(outRefs: readonly OutRefHex[]): Promise<readonly OutRefHex[]>;
  /** Reads `outRefs`, keyed by out-ref hex. */
  read(outRefs: readonly Buffer[]): Promise<ReadonlyMap<OutRefHex, LedgerRead>>;
  /**
   * The ledger after `mutations`, in order. Refuses with
   * `LedgerMutationRefused` on a delete of an absent out-ref or an insert over
   * a present one, and with `LedgerEntryNotCanonical` on an insert of an
   * entry with no trie leaf. Cost is proportional to the mutated keys.
   */
  apply(mutations: readonly LedgerMutation[]): Promise<Ledger>;
  /**
   * Applies a sequence of per-step mutation lists in order, returning the final
   * ledger and every intermediate post-step root. Uses a batched native
   * `ApplyEvents` RPC when backed by `NativeMpfBatchEngine`.
   */
  applySteps?(
    steps: readonly (readonly LedgerMutation[])[],
  ): Promise<{ readonly ledger: Ledger; readonly roots: readonly string[] }>;
  /**
   * Every entry, in trie path order (not out-ref order). With `after`, only
   * the entries whose trie path comes after the path of the out-ref `after`,
   * in the same order; `after` need not be held, and is never yielded. The
   * iteration descends to that path first, so the subtrees wholly before it
   * are not read.
   */
  entries(options?: { readonly after?: Buffer }): AsyncIterable<{
    readonly outRef: Buffer;
    readonly output: Buffer;
  }>;
}

/** Where a ledger's nodes and outputs come from below its overlay. */
export type LedgerSource = {
  readonly node: (hash: NodeHash) => Promise<StoredNode | undefined>;
  /** Optional batched node lookup; falls back to `node` per hash when omitted. */
  readonly nodes?: (
    hashes: readonly NodeHash[],
  ) => Promise<(StoredNode | undefined)[]>;
  readonly outputs: (
    outRefs: readonly OutRefHex[],
  ) => Promise<(Buffer | undefined)[]>;
  /** One byte per key (0 absent, 1 held) at a persisted root. */
  readonly readMembership?: (
    root: NodeHash,
    keys: readonly Buffer[],
  ) => Promise<Uint8Array>;
  /** Optional native witness proof generator for persisted roots. */
  readonly proveWitness?: (
    root: NodeHash,
    key: Buffer,
    mode: "auto" | "membership" | "non-membership",
  ) => Promise<Buffer | undefined>;
};

type NodeBatchReader = (
  hashes: readonly NodeHash[],
) => Promise<(StoredNode | undefined)[]>;

/** Optional native MPF batch engine that runs `Ledger.apply` off the JS event loop. */
export type LedgerApplyEngine = Readonly<{
  apply(
    baseRoot: NodeHash,
    ops: readonly NativeMpfEventOp[],
    readNodes: NodeBatchReader,
  ): Promise<{
    readonly root: NodeHash;
    readonly nodes: ReadonlyMap<NodeHash, StoredNode>;
  }>;
  applyEvents?(
    baseRoot: NodeHash,
    events: readonly (readonly NativeMpfEventOp[])[],
    readNodes: NodeBatchReader,
  ): Promise<{
    readonly root: NodeHash;
    readonly roots: readonly NodeHash[];
    readonly nodes: ReadonlyMap<NodeHash, StoredNode>;
  }>;
}>;

export type LedgerStoreOptions = {
  /** Optional native Rust MPF engine (`createNativeMpfBatchEngine`) for fast off-loop `apply` and `admit`. */
  readonly engine?: LedgerApplyEngine;
};

const ENTRY_BATCH = 256;

export class LedgerValue implements Ledger {
  constructor(
    readonly root: string,
    /** The store that may persist this ledger; `undefined` for none. */
    readonly owner: object | undefined,
    public overlay: Overlay | undefined,
    readonly source: LedgerSource,
    readonly engine?: LedgerApplyEngine,
  ) {}

  public beforeAccess(): Promise<void> {
    return Promise.resolve();
  }

  /** A node of this ledger's lineage: overlay first, then the source. */
  readonly readNode = async (
    hash: NodeHash,
  ): Promise<StoredNode | undefined> => {
    await this.beforeAccess();
    return overlayNode(this.overlay, hash) ?? (await this.source.node(hash));
  };

  /** Batched node lookup across this ledger's lineage: overlay first, then source. */
  readonly readNodes = async (
    hashes: readonly NodeHash[],
  ): Promise<(StoredNode | undefined)[]> => {
    await this.beforeAccess();
    const found = hashes.map((hash) => overlayNode(this.overlay, hash));
    const missing = hashes.filter((_, index) => found[index] === undefined);
    if (missing.length === 0) return found;
    const fetched =
      this.source.nodes !== undefined
        ? await this.source.nodes(missing)
        : await Promise.all(missing.map((hash) => this.source.node(hash)));
    let next = 0;
    return found.map((node) => node ?? fetched[next++]);
  };

  /** The owner stores nodes before SQL publishes the replay's outputs. */
  protected get outputOverlay(): Overlay | undefined {
    return this.overlay;
  }

  /** Outputs of this ledger's lineage: overlay first, then the source. */
  readonly readOutputs = async (
    outRefs: readonly OutRefHex[],
  ): Promise<(Buffer | undefined)[]> => {
    await this.beforeAccess();
    const found = outRefs.map((outRef) =>
      overlayOutput(this.outputOverlay, outRef),
    );
    const missing = outRefs.filter((_, index) => found[index] === undefined);
    if (missing.length === 0) return found;
    const fetched = await this.source.outputs(missing);
    let next = 0;
    return found.map((output) => output ?? fetched[next++]);
  };

  private readonly trie = async () => {
    const store = new LedgerTrieStore(this.readNode);
    return { store, trie: await loadTrie(store, this.root) };
  };

  /** Resolve distinct keys at this root without allocating proof closures.
   * A key absent at this root is omitted, even if a retained sibling has
   * its bytes. A missing value for a held key is a storage error. */
  async resolve(uniqueEntries: readonly [OutRefHex, Buffer][]) {
    const held = await this.heldKeys(uniqueEntries);
    const outputs = await this.readOutputs(held);
    const byOutRef = new Map<OutRefHex, Buffer>();
    held.forEach((outRef, index) => {
      const output = outputs[index];
      if (output === undefined) throw new LedgerOutputMissing(outRef);
      byOutRef.set(outRef, output);
    });
    return byOutRef;
  }

  async read(
    outRefs: readonly Buffer[],
  ): Promise<ReadonlyMap<OutRefHex, LedgerRead>> {
    const uniqueByHex = new Map<OutRefHex, Buffer>();
    for (const outRef of outRefs) {
      const hex = outRef.toString("hex");
      if (!uniqueByHex.has(hex)) uniqueByHex.set(hex, Buffer.from(outRef));
    }
    const byOutRef = await this.resolve([...uniqueByHex]);
    const result = new Map<OutRefHex, LedgerRead>();
    for (const [outRef, key] of uniqueByHex) {
      const output = byOutRef.get(outRef);
      result.set(outRef, {
        ...(output === undefined ? {} : { output }),
        proof: async () => {
          await this.beforeAccess();
          if (
            this.overlay === undefined &&
            this.source.proveWitness !== undefined
          ) {
            const native = await this.source.proveWitness(
              this.root,
              key,
              output === undefined ? "non-membership" : "membership",
            );
            if (native !== undefined) return native;
          }
          const fresh = await this.trie();
          const proof = await fresh.trie.prove(key, output === undefined);
          return Buffer.from(proof.toCBOR());
        },
      });
    }
    return result;
  }

  held(outRefs: readonly OutRefHex[]): Promise<readonly OutRefHex[]> {
    return this.heldKeys(outRefs.map((hex) => [hex, Buffer.from(hex, "hex")]));
  }

  private async heldKeys(
    uniqueEntries: readonly [OutRefHex, Buffer][],
  ): Promise<OutRefHex[]> {
    // A staged ledger may acquire an overlay during access.
    const source = this.source;
    if (source.readMembership) await this.beforeAccess();
    if (!this.overlay && source.readMembership) {
      // A rebase can ask about the combined outputs of several blocks.
      const held: OutRefHex[] = [];
      const limit = NATIVE_MPF_OWNER_DEFAULT_CAPS.maxOps;
      for (let i = 0; i < uniqueEntries.length; i += limit) {
        const chunk =
          uniqueEntries.length <= limit
            ? uniqueEntries
            : uniqueEntries.slice(i, i + limit);
        const flags = await source.readMembership(
          this.root,
          chunk.map(([, key]) => key),
        );
        for (let j = 0; j < chunk.length; j++) {
          if (flags[j] === 1) held.push(chunk[j]![0]);
        }
      }
      return held;
    }
    return heldInTrie(this.root, this.readNode, uniqueEntries);
  }

  protected async findRefusedIndex(
    mutations: readonly LedgerMutation[],
    keyHex: string,
  ): Promise<number> {
    const keyBuf = Buffer.from(keyHex, "hex");
    const { trie } = await this.trie();
    let held = (await trie.get(keyBuf)) !== undefined;
    for (const [index, mutation] of mutations.entries()) {
      if (mutation.outRef.toString("hex") !== keyHex) continue;
      if (mutation.type === "delete") {
        if (!held) return index;
        held = false;
      } else {
        if (held) return index;
        held = true;
      }
    }
    return 0;
  }

  private withOverlay(
    root: NodeHash,
    nodes: ReadonlyMap<NodeHash, StoredNode>,
    outputs: ReadonlyMap<OutRefHex, Buffer>,
  ): LedgerValue {
    return new LedgerValue(
      root,
      this.owner,
      overlayOver(this.overlay, nodes, outputs),
      this.source,
      this.engine,
    );
  }

  protected async mapNativeApplyError(
    error: unknown,
    mutations: readonly LedgerMutation[],
  ): Promise<never> {
    if (error instanceof NativeMpfMutationRefused) {
      throw new LedgerMutationRefused(
        error.reason,
        Buffer.from(error.keyHex, "hex"),
        await this.findRefusedIndex(mutations, error.keyHex),
      );
    }
    if (error instanceof NativeMpfClosureIncomplete)
      throw new LedgerNodeMissing(error.missing[0] ?? this.root);
    throw error;
  }

  async applySteps(
    steps: readonly (readonly LedgerMutation[])[],
  ): Promise<{ readonly ledger: Ledger; readonly roots: readonly string[] }> {
    if (steps.length === 0) return { ledger: this, roots: [] };
    if (this.engine?.applyEvents !== undefined) {
      const { eventOps, outputs } = await encodeStepOps(steps);
      try {
        const result = await this.engine.applyEvents(
          this.root,
          eventOps,
          this.readNodes,
        );
        return {
          ledger: this.withOverlay(result.root, result.nodes, outputs),
          roots: result.roots,
        };
      } catch (error) {
        return await this.mapNativeApplyError(error, steps.flat());
      }
    }
    let current: Ledger | undefined;
    const roots: string[] = [];
    for (const mutations of steps) {
      const base = current ?? this;
      current = mutations.length === 0 ? base : await base.apply(mutations);
      roots.push(current.root);
    }
    return { ledger: current ?? this, roots };
  }

  async apply(mutations: readonly LedgerMutation[]): Promise<Ledger> {
    if (this.engine !== undefined) {
      if (mutations.length === 0) return this;
      const { eventOps, outputs } = await encodeStepOps([mutations]);
      try {
        const result = await this.engine.apply(
          this.root,
          eventOps[0]!,
          this.readNodes,
        );
        return this.withOverlay(result.root, result.nodes, outputs);
      } catch (error) {
        return await this.mapNativeApplyError(error, mutations);
      }
    }
    const { store, trie } = await this.trie();
    const outputs = new Map<OutRefHex, Buffer>();
    for (const [index, mutation] of mutations.entries()) {
      const key = Buffer.from(mutation.outRef);
      const present = (await trie.get(key)) !== undefined;
      if (mutation.type === "delete") {
        if (!present) throw new LedgerMutationRefused("absent", key, index);
        await trie.delete(key);
        continue;
      }
      if (present) throw new LedgerMutationRefused("present", key, index);
      const { entry, leaf } = storedEntryLeaf({
        outRef: key,
        output: mutation.output,
        descriptor: mutation.descriptor,
      });
      await trie.insert(key, leaf);
      outputs.set(key.toString("hex"), Buffer.from(entry.output));
    }
    return this.withOverlay(rootOf(trie), store.writes, outputs);
  }

  /**
   * The subtrees that hold exactly the entries whose path comes after
   * `path`, as a stack with the first of them on top. Descends from the root
   * along `path`: at a branch on it, the children after `path`'s next nibble
   * are kept and the child at that nibble is descended into. A node whose
   * prefix leaves `path` holds paths that are all before it or all after it,
   * so it is kept whole or dropped, and the descent ends there.
   */
  private async subtreesAfter(path: string): Promise<NodeHash[]> {
    const pending: NodeHash[] = [];
    let hash: NodeHash = this.root;
    let cursor = 0;
    for (;;) {
      const node = await this.readNode(hash);
      if (node === undefined) throw new LedgerNodeMissing(hash);
      const along = path.slice(cursor, cursor + node.prefix.length);
      if (node.prefix !== along) {
        if (node.prefix > along) pending.push(hash);
        return pending;
      }
      // A leaf whose prefix runs along `path` is the entry at `path`.
      if (node.__kind === "Leaf") return pending;
      cursor += node.prefix.length;
      const nibble = Number.parseInt(path[cursor]!, 16);
      for (let index = node.children.length - 1; index > nibble; index -= 1) {
        const child = node.children[index];
        if (child !== null && child !== undefined) pending.push(child);
      }
      const next = node.children[nibble];
      if (next === null || next === undefined) return pending;
      hash = next;
      cursor += 1;
    }
  }

  async *entries(options: { readonly after?: Buffer } = {}): AsyncIterable<{
    readonly outRef: Buffer;
    readonly output: Buffer;
  }> {
    if (this.root === EMPTY_LEDGER_ROOT) return;
    const pending: (NodeHash | StoredLeaf)[] =
      options.after === undefined
        ? [this.root]
        : await this.subtreesAfter(keyPath(options.after));
    let leaves: OutRefHex[] = [];
    const flush = async function* (
      ledger: LedgerValue,
      batch: readonly OutRefHex[],
    ) {
      const outputs = await ledger.readOutputs(batch);
      for (const [index, outRef] of batch.entries()) {
        const output = outputs[index];
        if (output === undefined) throw new LedgerOutputMissing(outRef);
        yield { outRef: Buffer.from(outRef, "hex"), output };
      }
    };
    while (pending.length > 0) {
      // Expand one page in stack order. Only emit leaves above every
      // unresolved subtree so a resumed snapshot keeps the same trie order.
      const page = pending.splice(-ENTRY_BATCH);
      const nodes = await this.readNodes(
        page.filter((item) => typeof item === "string"),
      );
      let cursor = 0;
      for (const item of page) {
        if (typeof item !== "string") {
          pending.push(item);
          continue;
        }
        const node = nodes[cursor++];
        if (node === undefined) throw new LedgerNodeMissing(item);
        if (node.__kind === "Leaf") pending.push(node);
        else {
          for (let index = node.children.length - 1; index >= 0; index -= 1) {
            const child = node.children[index];
            if (child !== null && child !== undefined) pending.push(child);
          }
        }
      }
      while (pending.length > 0) {
        const leaf = pending[pending.length - 1]!;
        if (typeof leaf === "string") break;
        pending.pop();
        leaves.push(leaf.key);
        if (leaves.length === ENTRY_BATCH) {
          yield* flush(this, leaves);
          leaves = [];
        }
      }
    }
    if (leaves.length > 0) yield* flush(this, leaves);
  }
}
