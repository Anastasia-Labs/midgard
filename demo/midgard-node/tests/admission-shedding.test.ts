/**
 * Load shedding over real HTTP: past 80 % of either pending-pool bound an
 * anonymous `/submit` gets 503 with `Retry-After`, admitted and refused
 * alike while the database refuses every connection, and a peer's
 * `/peer/txs` is still admitted up to the full bound.
 */

import { createHash } from "node:crypto";

import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import { Emulator, generateSeedPhrase, Lucid } from "@lucid-evolution/lucid";
import { afterEach, beforeAll, describe, expect, it } from "vitest";

import {
  buildLoadTx,
  LOAD_GENESIS_OUTPUT_LOVELACE,
  loadOutRef,
  makeLoadKey,
} from "../scripts/submit-ingress-load.tx.mjs";
import { checkSubmittedTransaction } from "../src/commands/http/transaction-admission.js";
import { PEER_TXS_PATH } from "../src/l2-peer/protocol.js";
import { makeDatabaseUnreachable } from "./helpers/l2-peer-database.js";
import {
  operatorFromSeed,
  type PeerNode,
  signedPeerPost,
  startShardNode,
  submitTx,
} from "./helpers/l2-peer-node.js";

const sender = operatorFromSeed(generateSeedPhrase());
const receiver = operatorFromSeed(generateSeedPhrase());

let lucid: Awaited<ReturnType<typeof Lucid>>;
const nodes: PeerNode[] = [];

beforeAll(async () => {
  lucid = await Lucid(new Emulator([]), "Custom");
  // `pooledBytes` checks signatures on this thread.
  await ledgerEd25519SignatureReady();
});

afterEach(async () => {
  for (const node of nodes.splice(0)) await node.close();
});

const startReceiver = async (bounds: {
  readonly PENDING_POOL_MAX_TXS: number;
  readonly PENDING_POOL_MAX_BYTES: number;
}) => {
  const node = await startShardNode({
    operator: receiver,
    activeOperators: [sender.keyHash, receiver.keyHash],
    lucid,
    config: bounds,
  });
  nodes.push(node);
  return node;
};

/** A signed tx spending an outref of its own; admission reads no ledger. */
const loadTx = (node: PeerNode, label: string) => {
  const key = makeLoadKey(label, 0);
  return buildLoadTx({
    inputs: [
      {
        key,
        lovelace: LOAD_GENESIS_OUTPUT_LOVELACE,
        outRef: loadOutRef(createHash("sha256").update(label).digest(), 0),
      },
    ],
    outputAddresses: [key.addressBytes, key.addressBytes],
    minFeeA: node.config.MIN_FEE_A,
    minFeeB: node.config.MIN_FEE_B,
  });
};

/** The bytes `tx` holds in the pending pool: its own and those of the
 * Phase A candidate the node's check gives it. */
const pooledBytes = (node: PeerNode, tx: { readonly txCbor: Uint8Array }) => {
  const check = checkSubmittedTransaction(
    tx.txCbor,
    Number.MAX_SAFE_INTEGER,
    {
      expectedNetworkId: node.config.NETWORK === "Mainnet" ? 1n : 0n,
      minFeeA: node.config.MIN_FEE_A,
      minFeeB: node.config.MIN_FEE_B,
      // The txs have no validity interval, so no slot mapping reads them.
      slotConfig: { ...NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod },
    },
    Date.now(),
  );
  if (!check.ok) throw new Error(JSON.stringify(check.body));
  return (
    check.normalized.txCanonicalCbor.length + check.normalized.candidate.length
  );
};

const offer = (node: PeerNode, tx: { readonly txCbor: Uint8Array }) =>
  signedPeerPost(node.url, PEER_TXS_PATH, [tx.txCbor], sender.signer);

const sourceById = async (node: PeerNode) =>
  new Map(
    (await node.admissions()).map((row) => [
      row.tx_id.toString("hex"),
      row.submit_source,
    ]),
  );

describe("admission load shedding", () => {
  it("sheds anonymous submits past 80 % of the row bound with no database, and admits peers", async () => {
    const node = await startReceiver({
      PENDING_POOL_MAX_TXS: 20,
      PENDING_POOL_MAX_BYTES: 1_000_000,
    });
    // 16 of 20 txs are the anonymous share.
    const anonymous = Array.from({ length: 16 }, (_, index) =>
      loadTx(node, `shed-anonymous-${index.toString()}`),
    );
    const shedTx = loadTx(node, "shed-anonymous-over");
    const peer = loadTx(node, "shed-peer");

    // Neither answer needs the database.
    const reconnect = await makeDatabaseUnreachable(node.config.POSTGRES_DB);
    try {
      for (const tx of anonymous)
        expect((await submitTx(node.url, tx.txCbor)).status).toBe(202);
      const shed = await submitTx(node.url, shedTx.txCbor);
      expect(shed.status).toBe(503);
      expect(shed.headers.get("retry-after")).toBe("5");
      expect(JSON.parse(shed.body.toString())).toEqual({
        error: "Submission admission backlog is full",
        backlog: "16",
        maxBacklog: "16",
      });
    } finally {
      await reconnect();
    }
    // The anonymous share is full: a peer tx is still admitted.
    const admitted = await offer(node, peer);
    expect(admitted.status).toBe(200);
    expect(JSON.parse(admitted.body.toString())).toEqual({
      admitted: 1,
      duplicates: 0,
      refused: 0,
    });

    // The pool holds the admitted txs; the shed one never.
    expect(await sourceById(node)).toEqual(
      new Map([
        ...anonymous.map((tx) => [tx.txId.toString("hex"), "native"] as const),
        [peer.txId.toString("hex"), "peer"],
      ]),
    );
  });

  it("sheds anonymous submits past 80 % of the byte bound and admits peers to the full bound", async () => {
    const node = await startReceiver({
      PENDING_POOL_MAX_TXS: 1_000,
      PENDING_POOL_MAX_BYTES: 10_000,
    });
    const txs = Array.from({ length: 64 }, (_, index) =>
      loadTx(node, `shed-bytes-${index.toString()}`),
    );
    // A tx takes its own bytes and its Phase A candidate's of the bound.
    const txBytes = pooledBytes(node, txs[0]!);
    expect(txs.every((tx) => pooledBytes(node, tx) === txBytes)).toBe(true);
    // The anonymous share is 8,000 bytes; peers may fill all 10,000.
    const anonymousFit = Math.floor(8_000 / txBytes);
    const allFit = Math.floor(10_000 / txBytes);
    expect(allFit).toBeGreaterThan(anonymousFit);
    expect(allFit).toBeLessThan(txs.length);

    for (const tx of txs.slice(0, anonymousFit))
      expect((await submitTx(node.url, tx.txCbor)).status).toBe(202);
    const shed = await submitTx(node.url, txs[anonymousFit]!.txCbor);
    expect(shed.status).toBe(503);
    expect(shed.headers.get("retry-after")).toBe("5");
    expect(JSON.parse(shed.body.toString())).toEqual({
      error: "Submission admission byte backlog is full",
      backlogBytes: (anonymousFit * txBytes).toString(),
      maxBacklogBytes: "8000",
    });
    for (const tx of txs.slice(anonymousFit, allFit))
      expect(JSON.parse((await offer(node, tx)).body.toString())).toEqual({
        admitted: 1,
        duplicates: 0,
        refused: 0,
      });

    // A full byte bound refuses peers too.
    const full = await offer(node, txs[allFit]!);
    expect(full.status).toBe(503);
    expect(full.headers.get("retry-after")).toBe("5");
  });
});
