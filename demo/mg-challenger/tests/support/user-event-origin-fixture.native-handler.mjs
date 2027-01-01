// The node behind the synthetic user-event origin fixture's fake node
// transport. It serves the fixture's block registry, reading the control files
// the fixture rewrites atomically:
//
// - A stream opened with a single credit is an exact-point query: it delivers
//   the successor of its intersection on the node's chain and logs the query.
//   The node's chain is the branch through the newest registered block.
// - Any other stream follows the registry from its intersection up to the tip.
// - Control commands roll every open stream back, or end the node.
// - Once a canonical branch is selected, points off it are not found.
// - `utxo_by_address` and `utxo_by_txin` answer from the fixture's ledger
//   file: the outputs the initialization frames left unspent, folded
//   through the blocks from the anchor to the acquired point; `chain_point`
//   and `chain_block_no` name the acquired block.
// - The mempool listing is empty.
import { createHash } from "node:crypto";
import {
  appendFileSync,
  readFileSync,
  renameSync,
  statSync,
  writeFileSync,
} from "node:fs";

// The producer replaces these files atomically. Poll metadata every tick, but
// parse growing block registries only when their file identity changes.
const cachedJson = (path, index) => {
  let identity;
  let value;
  return () => {
    const stat = statSync(path, { bigint: true });
    const next = [
      stat.dev,
      stat.ino,
      stat.size,
      stat.mtimeNs,
      stat.ctimeNs,
    ].join(":");
    if (next !== identity) {
      const parsed = JSON.parse(readFileSync(path, "utf8"));
      value = index === undefined ? parsed : index(parsed);
      identity = next;
    }
    return value;
  };
};

const indexBlocks = (blocks) => {
  const byHash = new Map();
  const byParent = new Map();
  const registeredHashes = new Set();
  for (const block of blocks) {
    byHash.set(block.point.blockHash, block);
    registeredHashes.add(block.point.blockHash);
    registeredHashes.add(block.parentPoint.blockHash);
    const parentKey = `${block.parentPoint.blockHash}:${block.parentPoint.slot}`;
    if (!byParent.has(parentKey)) byParent.set(parentKey, block);
  }
  return { blocks, byHash, byParent, registeredHashes };
};

const toTip = (tip) => ({
  point: { slot: BigInt(tip.slot), hash: tip.blockHash },
  blockNo: BigInt(tip.blockNo),
});

export default (options) => {
  const readControl = cachedJson(options.controlPath);
  const readRegistry = cachedJson(options.registryPath, indexBlocks);
  const baseDepth = BigInt(options.nativeTipBaseDepth);
  const baseSlots = BigInt(Math.max(600, options.nativeTipBaseDepth));
  const registered = (point) =>
    point === "origin" || readRegistry().registeredHashes.has(point.hash);
  const childOf = (registry, point) =>
    point === "origin"
      ? registry.blocks[0]
      : registry.byParent.get(`${point.hash}:${BigInt(point.slot).toString()}`);
  // The successor on the node's chain: the branch through the newest block.
  const successorOf = (point) => {
    const { blocks, byHash } = readRegistry();
    for (let cursor = blocks.at(-1); cursor !== undefined; ) {
      const parent = cursor.parentPoint;
      if (parent.blockHash === point.hash) return cursor;
      cursor = byHash.get(parent.blockHash);
    }
    return blocks.findLast(
      (block) => block.parentPoint.blockHash === point.hash,
    );
  };
  const exactTip = (target) => {
    const query = Number(readFileSync(options.counterPath, "utf8")) + 1;
    writeFileSync(options.counterPath, String(query));
    const tip = {
      kind: "point",
      blockHash: createHash("sha256")
        .update(`synthetic-tip-${query}`)
        .digest("hex"),
      blockNo: String(BigInt(target.point.blockNo) + baseDepth + BigInt(query)),
      slot: String(BigInt(target.point.slot) + baseSlots + BigInt(query)),
    };
    const next = `${options.tipPath}.next${process.pid}`;
    writeFileSync(next, JSON.stringify(tip));
    renameSync(next, options.tipPath);
    return tip;
  };
  const forwardOf = (block, tip) => ({
    point: { slot: BigInt(block.point.slot), hash: block.point.blockHash },
    blockNo: BigInt(block.point.blockNo),
    blockType: 7,
    prevHash: block.parentPoint.blockHash,
    tip: toTip(tip),
    block: Buffer.from(block.nativeBlock.rawBlockCbor, "hex"),
  });
  const sleep = (ms) => new Promise((resolve) => setTimeout(resolve, ms));
  const readLedger = cachedJson(options.ledgerPath);
  // CBOR heads: a definite map, a two-item array, a 32-byte string, a uint.
  const head = (major, value) => {
    const n = BigInt(value);
    const m = major << 5;
    if (n < 24n) return Buffer.of(m | Number(n));
    if (n < 0x100n) return Buffer.of(m | 24, Number(n));
    if (n < 0x10000n) {
      const b = Buffer.alloc(3);
      b[0] = m | 25;
      b.writeUInt16BE(Number(n), 1);
      return b;
    }
    if (n < 0x100000000n) {
      const b = Buffer.alloc(5);
      b[0] = m | 26;
      b.writeUInt32BE(Number(n), 1);
      return b;
    }
    const b = Buffer.alloc(9);
    b[0] = m | 27;
    b.writeBigUInt64BE(n, 1);
    return b;
  };
  // `chain_point` and `chain_block_no` at the acquired block.
  const chainAt = (acquired, query) => {
    const { at } = blockAt(acquired);
    if (at === undefined) return notOnChain;
    return Uint8Array.from(
      query === "chain_point"
        ? Buffer.concat([
            head(4, 2),
            head(0, at.point.slot),
            head(2, 32),
            Buffer.from(at.point.blockHash, "hex"),
          ])
        : Buffer.concat([head(4, 2), head(0, 1), head(0, at.point.blockNo)]),
    );
  };
  const notOnChain = {
    error: {
      code: "acquire_point_not_on_chain",
      message: "the point is not on the node's chain",
    },
  };
  // The acquired block: the control file's tip (else the newest block) for
  // the node's tip, else the block at the acquired point.
  const blockAt = (acquired) => {
    const { blocks, byHash } = readRegistry();
    const at =
      acquired === "tip"
        ? (byHash.get(readControl().tip.blockHash) ?? blocks.at(-1))
        : byHash.get(acquired.hash);
    return { at, byHash };
  };
  const utxosAt = (acquired, keep) => {
    const ledger = readLedger();
    const { at, byHash } = blockAt(acquired);
    if (at === undefined) return notOnChain;
    const path = [];
    for (let cursor = at; cursor !== undefined; ) {
      path.unshift(cursor.point.blockHash);
      cursor = byHash.get(cursor.parentPoint.blockHash);
    }
    const live = new Map(
      ledger.preOrigin.map((output) => [output.outRef, output]),
    );
    for (const hash of path) {
      const entry = ledger.blocks[hash];
      if (entry === undefined) continue;
      for (const outRef of entry.spent) live.delete(outRef);
      for (const output of entry.created) live.set(output.outRef, output);
    }
    const entries = [...live.values()].filter(keep);
    return Uint8Array.from(
      Buffer.concat([
        head(5, entries.length),
        ...entries.flatMap((output) => {
          const [txHash, index] = output.outRef.split("#");
          return [
            Buffer.of(0x82),
            head(2, 32),
            Buffer.from(txHash, "hex"),
            head(0, index),
            Buffer.from(output.cbor, "hex"),
          ];
        }),
      ]),
    );
  };

  return {
    // The node's `protocol_params` answer, when the fixture configures one,
    // and its `chain_point`, `chain_block_no`, `utxo_by_address` and
    // `utxo_by_txin` answers at the acquired point.
    ledgerQuery: (query, acquired) =>
      query.query === "chain_point" || query.query === "chain_block_no"
        ? chainAt(acquired, query.query)
        : query.query === "utxo_by_address"
          ? utxosAt(acquired, (output) =>
              query.addresses.some(
                (address) =>
                  Buffer.from(address).toString("hex") === output.address,
              ),
            )
          : query.query === "utxo_by_txin"
            ? utxosAt(acquired, (output) =>
                query.txIns.some(
                  ([txId, index]) =>
                    `${Buffer.from(txId).toString("hex")}#${index.toString()}` ===
                    output.outRef,
                ),
              )
            : query.query === "protocol_params" &&
                options.protocolParametersHex !== undefined
              ? Uint8Array.from(
                  Buffer.from(options.protocolParametersHex, "hex"),
                )
              : query.query === "system_start" &&
                  options.systemStartHex !== undefined
                ? Uint8Array.from(Buffer.from(options.systemStartHex, "hex"))
                : query.query === "era_history" &&
                    options.eraHistoryHex !== undefined
                  ? Uint8Array.from(Buffer.from(options.eraHistoryHex, "hex"))
                  : undefined,
    // The node's mempool: empty, since a submission lands in a block
    // before it resolves.
    txs: () => [],
    openStream: async ({ points, window }, stream) => {
      const exact = window === 1;
      let closed = false;
      stream.onClose(() => {
        closed = true;
      });
      // A held exact-point query waits before it intersects.
      while (exact && readControl().exactQueriesHeld === true) {
        if (readControl().closed || closed) return await new Promise(() => {});
        await sleep(10);
      }
      const initial = readControl();
      const fallbackTip = { kind: "point", ...initial.tip };
      const intersection = initial.canonicalBranchSelected
        ? points.find(registered)
        : exact
          ? points[0]
          : (points.find(registered) ?? points[0]);
      const target =
        exact && intersection !== undefined && intersection !== "origin"
          ? successorOf(intersection)
          : undefined;
      if (intersection === undefined || (exact && target === undefined))
        return { notFound: toTip(fallbackTip) };
      let fixedTip;
      if (initial.mode === "query_counter")
        fixedTip = exact
          ? exactTip(target)
          : (() => {
              try {
                return JSON.parse(readFileSync(options.tipPath, "utf8"));
              } catch {
                return fallbackTip;
              }
            })();
      const tipAt = (control) =>
        control.mode === "controlled"
          ? { kind: "point", ...control.tip }
          : fixedTip;
      const tip = tipAt(initial);
      if (exact) {
        appendFileSync(
          options.queryLogPath,
          `${JSON.stringify({
            target: {
              blockHash: target.point.blockHash,
              blockNo: target.point.blockNo,
              slot: target.point.slot,
            },
            tip: {
              blockHash: tip.blockHash,
              blockNo: tip.blockNo,
              slot: tip.slot,
            },
          })}\n`,
        );
        stream.rollForward(forwardOf(target, tip));
      }
      let position = intersection;
      let commandCursor = initial.commands.length;
      const maxQueued = Math.max(window * 2, 128);
      const pump = () => {
        if (closed) return clearInterval(timer);
        const control = readControl();
        if (control.closed) {
          clearInterval(timer);
          return stream.fail("node_connection_lost", "the fixture closed");
        }
        if (exact && !control.canonicalBranchSelected) return;
        const now = tipAt(control);
        while (commandCursor < control.commands.length) {
          const command = control.commands[commandCursor++];
          if (command.kind === "exit") {
            process.stderr.write("Synthetic native stream exit requested\n");
            process.exit(command.exitCode);
          }
          position =
            command.point === "origin"
              ? "origin"
              : {
                  slot: BigInt(command.point.slot),
                  hash: command.point.blockHash,
                };
          stream.rollBackward({ point: position, tip: toTip(now) });
        }
        if (exact) return;
        const registry = readRegistry();
        const nowBlockNo = BigInt(now.blockNo);
        const nowSlot = BigInt(now.slot);
        while (stream.queued < maxQueued) {
          const next = childOf(registry, position);
          if (
            next === undefined ||
            BigInt(next.point.blockNo) > nowBlockNo ||
            BigInt(next.point.slot) > nowSlot
          )
            break;
          stream.rollForward(forwardOf(next, now));
          position = {
            slot: BigInt(next.point.slot),
            hash: next.point.blockHash,
          };
        }
      };
      const timer = setInterval(pump, 5);
      setImmediate(pump);
      return { intersection, tip: toTip(tip) };
    },
  };
};
