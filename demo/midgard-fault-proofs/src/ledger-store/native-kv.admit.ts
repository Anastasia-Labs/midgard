import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

import type { NativeKvClient } from "@al-ft/midgard-mpf-native";

import type { LedgerEntry } from "../ledger-at.js";
import { EMPTY_LEDGER_ROOT } from "./engine.js";
import { LedgerNodeMissing, LedgerOutputMissing } from "./errors.js";
import type { LedgerApplyEngine } from "./ledger.js";
import type {
  LedgerStorage,
  NodeHash,
  OutRefHex,
  StoredNode,
} from "./storage.js";
import { createLedgerStore } from "./store.js";

const READ_BATCH = 1024;

export const collectUnheldReachable = async (
  root: NodeHash,
  readStoredNodes: (
    hashes: readonly NodeHash[],
  ) => Promise<(StoredNode | undefined)[]>,
  readStoredOutputs: (
    outRefs: readonly OutRefHex[],
  ) => Promise<(Buffer | undefined)[]>,
  unheldNode: (hash: NodeHash) => StoredNode | undefined,
  unheldOutput: (outRef: OutRefHex) => Buffer | undefined,
  manageOutputs: boolean,
): Promise<{
  readonly nodes: Map<NodeHash, StoredNode>;
  readonly utxos: [Buffer, Buffer][];
}> => {
  const nodes = new Map<NodeHash, StoredNode>();
  const checked = new Set<NodeHash>();
  const newLeaves: OutRefHex[] = [];
  let level: NodeHash[] = root === EMPTY_LEDGER_ROOT ? [] : [root];
  while (level.length > 0) {
    const unread = [...new Set(level)]
      .filter((h) => !checked.has(h) && !nodes.has(h))
      .sort();
    for (let i = 0; i < unread.length; i += READ_BATCH) {
      const slice = unread.slice(i, i + READ_BATCH);
      const found = await readStoredNodes(slice);
      for (let j = 0; j < slice.length; j += 1) {
        if (found[j] !== undefined) checked.add(slice[j]!);
      }
    }
    const next: NodeHash[] = [];
    for (const hash of unread) {
      if (checked.has(hash) || nodes.has(hash)) continue;
      const node = unheldNode(hash);
      if (node === undefined) throw new LedgerNodeMissing(hash);
      nodes.set(hash, node);
      if (node.__kind === "Leaf") {
        newLeaves.push(node.key);
      } else {
        for (const child of node.children) {
          if (child !== null) next.push(child);
        }
      }
    }
    level = next;
  }
  const utxos: [Buffer, Buffer][] = [];
  const uniqueLeaves = [...new Set(newLeaves)];
  if (uniqueLeaves.length > 0) {
    const missingOutputs: OutRefHex[] = [];
    for (let i = 0; i < uniqueLeaves.length; i += READ_BATCH) {
      const slice = uniqueLeaves.slice(i, i + READ_BATCH);
      const stored = await readStoredOutputs(slice);
      for (let j = 0; j < slice.length; j += 1) {
        if (stored[j] === undefined) missingOutputs.push(slice[j]!);
      }
    }
    for (const outRef of missingOutputs) {
      const output = unheldOutput(outRef);
      if (output === undefined) throw new LedgerOutputMissing(outRef);
      if (manageOutputs) utxos.push([Buffer.from(outRef, "hex"), output]);
    }
  }
  return { nodes, utxos };
};

// Walk the verified trie in postorder. A page may refer only to nodes in
// that page or earlier pages. The final page alone can publish the root.
const copySnapshot = async (
  kv: NativeKvClient,
  source: LedgerStorage,
  root: NodeHash,
  moveMarker: boolean,
  manageOutputs: boolean,
) => {
  let nodes = new Map<NodeHash, StoredNode>();
  const flush = async (staging: boolean) => {
    const keys: OutRefHex[] = [];
    if (manageOutputs) {
      for (const node of nodes.values()) {
        if (node.__kind === "Leaf") keys.push(node.key);
      }
    }
    // An unchanged leaf keeps its original epoch. Rewriting its output
    // alone would give that output a newer epoch and prevent reclamation.
    const held = await kv.getUtxos(keys.map((key) => Buffer.from(key, "hex")));
    const missing = keys.filter((_, i) => held[i] === undefined);
    const outputs = await source.readOutputs(missing);
    const utxos = missing.map((key, i) => {
      const value = outputs[i];
      if (value === undefined) throw new LedgerOutputMissing(key);
      return [Buffer.from(key, "hex"), value] as const;
    });
    await kv.adoptRoot({
      root,
      nodes,
      utxos,
      staging,
      moveMarker: !staging && moveMarker,
    });
    nodes = new Map();
  };
  const visit = async (hash: NodeHash): Promise<void> => {
    const [node] = await source.readNodes([hash]);
    if (node === undefined) throw new LedgerNodeMissing(hash);
    if (node.__kind === "Branch") {
      for (const child of node.children) if (child !== null) await visit(child);
    }
    if (nodes.size === READ_BATCH) await flush(true);
    nodes.set(hash, node);
  };
  await visit(root);
  await flush(false);
};

export const admitSnapshot = async (args: {
  readonly kv: NativeKvClient;
  readonly engine: LedgerApplyEngine;
  readonly entries: Iterable<LedgerEntry> | AsyncIterable<LedgerEntry>;
  readonly expectedRoot: string;
  readonly durableRoot: NodeHash;
  readonly moveMarker: boolean;
  readonly manageOutputs: boolean;
}): Promise<void> => {
  // Use the ledger store's bounded admission and duplicate checks. No bytes
  // from an unchecked snapshot enter the live owner's output table.
  const { openSqliteLedgerStorage } = await import("./sqlite.js");
  const dir = await mkdtemp(join(tmpdir(), "midgard-snapshot-"));
  try {
    const scratch = openSqliteLedgerStorage(join(dir, "ledger.sqlite"));
    try {
      const { root } = await createLedgerStore(scratch, {
        engine: args.engine,
      }).admit(args.entries, args.expectedRoot);
      if (root === EMPTY_LEDGER_ROOT || (await args.kv.hasRoot(root))) {
        if (args.moveMarker && args.durableRoot !== root)
          await args.kv.adoptRoot({ root, nodes: new Map(), moveMarker: true });
        return;
      }
      await copySnapshot(
        args.kv,
        scratch,
        root,
        args.moveMarker,
        args.manageOutputs,
      );
    } finally {
      scratch.close();
    }
  } finally {
    await rm(dir, { recursive: true, force: true });
  }
};
