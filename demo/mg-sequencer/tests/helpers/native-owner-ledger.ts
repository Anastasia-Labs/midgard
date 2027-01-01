/**
 * The native owner's Rust binary KV ledger in tests: hand-built leaves,
 * seeding through `NativeKvClient`, and inspecting retained roots and exact
 * node closure.
 */
import { EMPTY_LEDGER_ROOT } from "@al-ft/midgard-fault-proofs/ledger-store";
import {
  encodeNativeMpfEventLog,
  NATIVE_MPF_EMPTY_ROOT,
  NativeKvClient,
  type NativeMpfEventOp,
} from "@al-ft/midgard-mpf-native";
import { expect } from "vitest";

import type {
  NativeMpfOwnerServiceOptions,
  StoredNode,
} from "../../src/services/mpf-native-owner/service.normalize-owner-options.js";
import {
  type LedgerOutputReader,
  openNativeOwnerLedger,
} from "../../src/services/mpf-native-owner/service.open-ledger.js";
import { ProductionNativeMpfOwnerService } from "../../src/services/mpf-native-owner/service.production-native-mpf-owner-service.js";
import { createEventFlatDigest } from "../../src/workers/utils/mpf-event-flat-digest.js";
import {
  nativeOwnerBinaryPath,
  nativeOwnerBinarySha256,
} from "./native-owner-binary.js";

/** An output reader for owner tests, none of which reads an output. */
export const refuseOutputs: LedgerOutputReader = () =>
  Promise.reject(new Error("This test reads no ledger outputs"));

/** Needs `prepareEventFlatDigest` first. */
export const digest = (...parts: readonly Uint8Array[]): Buffer => {
  const state = createEventFlatDigest();
  for (const part of parts) state.update(part);
  return state.digest();
};

export const nibbles = (value: Uint8Array): string =>
  [...digest(value)]
    .flatMap((byte) => [byte >> 4, byte & 15])
    .map((value) => value.toString(16))
    .join("");

const packedNibbles = (value: string): Buffer =>
  Buffer.from(
    Array.from({ length: value.length / 2 }, (_, index) =>
      Number.parseInt(value.slice(index * 2, index * 2 + 2), 16),
    ),
  );

/** The root of the trie holding `key` alone. */
export const leafRoot = (key: Buffer, value: Buffer): string =>
  digest(
    Buffer.from([0xff]),
    packedNibbles(nibbles(key)),
    digest(value),
  ).toString("hex");

/**
 * Seeds `root` with `nodes` into the Rust KV store at `dbPath`, moving the
 * durable root marker to it.
 */
export const seedOwnerLedger = async (
  dbPath: string,
  root: string,
  nodes: ReadonlyMap<string, StoredNode> = new Map(),
): Promise<void> => {
  const client = await NativeKvClient.open({
    dbPath,
    binaryPath: nativeOwnerBinaryPath,
    binarySha256: nativeOwnerBinarySha256(),
    nodeCacheBytes: 16 * 1024 * 1024,
  });
  try {
    if (root === NATIVE_MPF_EMPTY_ROOT && nodes.size === 0) {
      await client.setRoot(NATIVE_MPF_EMPTY_ROOT);
    } else {
      await client.adoptRoot({ root, nodes, moveMarker: true });
    }
  } finally {
    await client.close();
  }
};

/** Seeds `ops` into a fresh Rust KV store at `dbPath` and returns its promoted root. */
export const seedKvLedgerOps = async (
  dbPath: string,
  ops: readonly NativeMpfEventOp[],
): Promise<string> => {
  const client = await NativeKvClient.open({
    dbPath,
    binaryPath: nativeOwnerBinaryPath,
    binarySha256: nativeOwnerBinarySha256(),
    nodeCacheBytes: 8 * 1024 * 1024,
    initialRoot: NATIVE_MPF_EMPTY_ROOT,
  });
  try {
    if (ops.length === 0) return NATIVE_MPF_EMPTY_ROOT;
    const handle = await client.fork(NATIVE_MPF_EMPTY_ROOT);
    await client.applyEvents(
      handle,
      encodeNativeMpfEventLog(NATIVE_MPF_EMPTY_ROOT, [ops]),
    );
    return (await client.promoteEpoch(handle)).candidateRoot;
  } finally {
    await client.close();
  }
};

/** Seeds the trie holding `key` alone and answers its root. */
export const seedLeafLedger = async (
  dbPath: string,
  key: Buffer,
  value: Buffer,
): Promise<string> => {
  const root = leafRoot(key, value);
  const leaf: StoredNode = {
    __kind: "Leaf",
    prefix: nibbles(key),
    key: key.toString("hex"),
    value: value.toString("hex"),
  };
  await seedOwnerLedger(dbPath, root, new Map([[root, leaf]]));
  return root;
};

/**
 * Reads the Rust KV store's durable marker, retained roots, total live node
 * count, and every node reachable from retained roots.
 */
export const ledgerStoreRecords = async (
  dbPath: string,
  roots: readonly string[] = [],
) => {
  const client = await NativeKvClient.open({
    dbPath,
    binaryPath: nativeOwnerBinaryPath,
    binarySha256: nativeOwnerBinarySha256(),
    nodeCacheBytes: 16 * 1024 * 1024,
  });
  try {
    const stats = await client.storeStats();
    const marker = String(stats.durableRoot ?? "");
    const retained = new Set(await client.listRetainedRoots());
    const nodes = new Map<string, StoredNode>();
    let level: string[] = [...new Set([marker, ...retained])].filter(
      (r) => r.length === 64 && r !== EMPTY_LEDGER_ROOT,
    );
    while (level.length > 0) {
      const unread = [...new Set(level)].filter((h) => !nodes.has(h));
      if (unread.length === 0) break;
      const fetched = await client.readNodes(unread);
      const next: string[] = [];
      for (let i = 0; i < unread.length; i += 1) {
        const hash = unread[i]!;
        const node = fetched[i];
        if (node === undefined) continue;
        nodes.set(hash, node);
        if (node.__kind === "Branch") {
          for (const child of node.children) {
            if (child !== null && !nodes.has(child)) next.push(child);
          }
        }
      }
      level = next;
    }
    const opened = new Map<string, boolean>();
    for (const root of [marker, ...roots]) {
      opened.set(root, await client.hasRoot(root));
    }
    return {
      marker,
      nodes,
      retained,
      opened,
      nodeCount: stats.nodeCount,
    };
  } finally {
    await client.close();
  }
};

type LedgerStoreRecords = Awaited<ReturnType<typeof ledgerStoreRecords>>;

/** The node keys under `root`; a node missing from the store fails. */
export const reachableNodes = (
  records: LedgerStoreRecords,
  root: string,
): Set<string> => {
  const reached = new Set<string>();
  const visit = (hash: string): void => {
    if (hash === EMPTY_LEDGER_ROOT || reached.has(hash)) return;
    const node = records.nodes.get(hash);
    expect(node, `node ${hash} under ${root}`).toBeDefined();
    reached.add(hash);
    if (node?.__kind === "Branch")
      for (const child of node.children) if (child !== null) visit(child);
  };
  visit(root);
  return reached;
};

/** The hex keys of the leaves under `root`. */
export const leafKeys = (records: LedgerStoreRecords, root: string) =>
  new Set(
    [...reachableNodes(records, root)].flatMap((hash) => {
      const node = records.nodes.get(hash)!;
      return node.__kind === "Leaf" ? [node.key] : [];
    }),
  );

/**
 * The marker's root is retained and opens, and every node reachable under the
 * marker is held with no missing links.
 */
export const expectCountedLedger = (records: LedgerStoreRecords): void => {
  if (records.marker !== EMPTY_LEDGER_ROOT) {
    expect(records.retained).toContain(records.marker);
  }
  expect(records.opened.get(records.marker)).toBe(true);
  const reached = reachableNodes(records, records.marker);
  expect(records.nodeCount).toBeGreaterThanOrEqual(reached.size);
};

/**
 * Opens the ledger at `dbPath`, reading outputs through `readOutputs`,
 * and hands it to a new owner service.
 */
export const createOwnerService = async (
  dbPath: string,
  options: NativeMpfOwnerServiceOptions,
  readOutputs: LedgerOutputReader = refuseOutputs,
): Promise<ProductionNativeMpfOwnerService> =>
  ProductionNativeMpfOwnerService.create(
    await openNativeOwnerLedger(dbPath, readOutputs),
    options,
  );
