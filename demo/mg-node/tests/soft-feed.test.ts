import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { zstdCompressSync } from "node:zlib";

import {
  decodeMidgardUtxo,
  LucidMidgard,
  MidgardNodeProvider,
  outRefToCbor,
} from "@al-ft/lucid-midgard";
import { encodeMidgardTxOutput } from "@al-ft/midgard-core/codec";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import {
  decodeSoftFeedBatchCbor,
  signAndEncodeSoftFeedBatchCbor,
  signPreEncodedSoftFeedBatch,
  signSoftFeedHead,
  SOFT_FEED_MAX_UNCOMPRESSED_PAYLOAD_BYTES,
  SOFT_FEED_SEQUENCE_RANGE,
  SoftFeedContentEncoding,
  softFeedGossipTopic,
  type SoftFeedSigner,
} from "@al-ft/midgard-core/soft-feed";
import {
  ALICE_ADDR_BYTES,
  buildTestBlock,
  queuedFrom,
} from "@al-ft/midgard-replica/tests/test-block-builder";
import * as SDK from "@al-ft/midgard-sdk/core";
import { describe, expect, it } from "vitest";

import { startMgNodeRuntime } from "../src/runtime.js";
import { MgNodeSoftOverlay } from "../src/soft-feed/overlay.js";
import { startMgNodeSoftFeedSubscriber } from "../src/soft-feed/subscriber.js";
import {
  ALICE_ADDR,
  BOB_ADDR,
  BOB_ADDR_BYTES,
  HUB_ORACLE_POLICY_ID,
  MutableTestChainSource,
} from "./support/chain-fixture.js";
import {
  CONFIRMED_GENESIS,
  dropsFor,
  makeOperatorSigner,
  makeOutRef,
  PLUTUS_V3_ALWAYS_SUCCEEDS,
  PLUTUS_V3_SCRIPT_ADDR_BYTES,
  readySoftHead,
  SOFT_FEED_PROTOCOL_INFO as PROTOCOL_INFO,
  softHead,
  startTestSoftFeedPublisherNode,
  waitFor,
} from "./support/soft-feed-fixture.js";

describe("mg-node signed libp2p soft-confirmation feed & ephemeral overlay (#1006)", () => {
  it("applies signed GossipSub batches for sub-second reads/evaluate, rejects invalid batches, and discards cleanly on landing, reorg, and shift rotation", async () => {
    const op1 = makeOperatorSigner();
    const op2 = makeOperatorSigner();
    let activeOpKey: string | undefined = op1.operatorKeyHash;

    const depTx = "d1".repeat(32);
    const depRef = makeOutRef(depTx, 0);
    const b1 = await buildTestBlock({
      prevHeaderHash: SDK.GENESIS_HEADER_HASH,
      preLedger: new Map(),
      endTime: 10_000n,
      actions: [
        {
          kind: "deposit",
          outRef: depRef,
          txHashHex: depTx,
          outputIndex: 0,
          addressBytes: ALICE_ADDR_BYTES,
        },
      ],
    });
    const b2 = await buildTestBlock({
      prevHeaderHash: b1.headerHash,
      preLedger: b1.postLedger,
      endTime: 20_000n,
      actions: [
        { kind: "tx", spend: [depRef], recipientBytes: BOB_ADDR_BYTES },
      ],
    });
    const b2Fork = await buildTestBlock({
      prevHeaderHash: b1.headerHash,
      preLedger: b1.postLedger,
      endTime: 21_000n,
      actions: [],
    });

    const chain = new MutableTestChainSource();
    chain.addBlock(b1);
    chain.addBlock(b2);
    chain.addBlock(b2Fork);
    chain.setCanonical({
      tipHeight: 100,
      tipSlot: 1_000,
      confirmed: CONFIRMED_GENESIS,
      queue: [queuedFrom(b1, "landed", 990, 99)],
    });

    const topic = softFeedGossipTopic(HUB_ORACLE_POLICY_ID);
    const publisherNode = await startTestSoftFeedPublisherNode(topic);
    const pubAddr = publisherNode.getMultiaddrs()[0]!.toString();

    const dataDir = mkdtempSync(join(tmpdir(), "mg-node-soft-feed-"));
    const runtime = await startMgNodeRuntime({
      dataDir,
      source: chain.source(),
      l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
      protocolInfo: PROTOCOL_INFO,
      http: { port: 0 },
      p2p: {
        deploymentFingerprint: HUB_ORACLE_POLICY_ID,
        listenMultiaddrs: ["/ip4/127.0.0.1/tcp/0"],
      },
      softFeed: {
        enabled: true,
        peers: [pubAddr],
        activeOperatorKey: async () => activeOpKey,
      },
    });

    try {
      // Single shared libp2p host multiplexes DA/snapshots AND soft-feed GossipSub.
      expect(runtime.peerServer!.peerId).toBe(
        runtime.softFeedSubscriber!.peerId,
      );
      await runtime.sync();
      const baseUrl = `http://127.0.0.1:${runtime.httpAddress!.port}`;
      // Wait for GossipSub mesh subscription propagation
      await waitFor(
        () => publisherNode.services.pubsub.getSubscribers(topic).length >= 1,
      );

      const softTx1Id = Buffer.from("e1".repeat(32), "hex");
      const softTx1Cbor = Buffer.from("a10080", "hex");
      const bobSoftOutRef = makeOutRef(softTx1Id.toString("hex"), 0);
      const scriptSoftOutRef = makeOutRef(softTx1Id.toString("hex"), 1);
      const bobSoftOutput = encodeMidgardTxOutput({
        address: BOB_ADDR_BYTES,
        value: { lovelace: 4_000_000n, assets: new Map() },
      });
      const scriptSoftOutput = encodeMidgardTxOutput({
        address: PLUTUS_V3_SCRIPT_ADDR_BYTES,
        value: { lovelace: 4_500_000n, assets: new Map() },
      });

      const header = (parent: string, seq: bigint, ageMs = 0) => ({
        hubOraclePolicyId: Buffer.from(HUB_ORACLE_POLICY_ID, "hex"),
        parentHeaderHash: Buffer.from(parent, "hex"),
        seq,
        publishedAtMs: BigInt(Date.now() - ageMs),
      });
      const signBatchCbor = (
        signer: SoftFeedSigner,
        parentHex: string,
        seq: bigint,
        txs: Parameters<typeof signAndEncodeSoftFeedBatchCbor>[0]["txs"],
      ) =>
        signAndEncodeSoftFeedBatchCbor(
          { ...header(parentHex, seq), txs },
          signer,
        );
      const signBatch = (...args: Parameters<typeof signBatchCbor>) =>
        decodeSoftFeedBatchCbor(signBatchCbor(...args));

      const batch1Cbor = signBatchCbor(op1.signer, b1.headerHash, 1n, [
        {
          txId: softTx1Id,
          txCbor: softTx1Cbor,
          spentOutRefs: [depRef],
          producedOutputs: [
            { outRef: bobSoftOutRef, outputCbor: bobSoftOutput },
            { outRef: scriptSoftOutRef, outputCbor: scriptSoftOutput },
          ],
        },
      ]);
      const batch1 = decodeSoftFeedBatchCbor(batch1Cbor);
      await publisherNode.services.pubsub.publish(topic, batch1Cbor);
      await waitFor(() => runtime.softOverlay!.active);

      const softUrl = `${baseUrl}/utxos?address=${encodeURIComponent(BOB_ADDR)}&head=soft`;
      expect(await softHead(softUrl)).toBe("behind");
      const overlay = runtime.softOverlay!;
      const announce = (seq: bigint, ageMs = 0) =>
        publisherNode.services.pubsub.publish(
          topic,
          signSoftFeedHead(
            header(b1.headerHash, seq, ageMs),
            "live",
            op1.signer,
          ),
        );
      await announce(1n);
      await waitFor(() => overlay.status().current);
      expect(await softHead(softUrl)).toBe("current");
      const getUtxos = async (addr: string, q = "") => {
        const res = await fetch(
          `${baseUrl}/utxos?address=${encodeURIComponent(addr)}${q}`,
        );
        expect(res.status).toBe(200);
        return (await res.json()) as {
          utxos: { outref: string }[];
          headLevel: string;
        };
      };
      const bobSoftJson = await getUtxos(BOB_ADDR);
      expect(bobSoftJson.headLevel).toBe("soft");
      expect(bobSoftJson.utxos.map((u) => u.outref)).toEqual([
        bobSoftOutRef.toString("hex"),
      ]);

      // Alice's spent depRef is hidden at soft head, but still visible at ?head=landed
      expect((await getUtxos(ALICE_ADDR, "&head=soft")).utxos).toHaveLength(0);
      const aliceLandedJson = await getUtxos(ALICE_ADDR, "&head=landed");
      expect(aliceLandedJson.headLevel).toBe("landed");
      expect(aliceLandedJson.utxos.map((u) => u.outref)).toEqual([
        depRef.toString("hex"),
      ]);

      const getOutput = (ref: Buffer) =>
        fetch(`${baseUrl}/utxo?txOutRef=${ref.toString("hex")}`);
      expect((await getOutput(bobSoftOutRef)).status).toBe(200);
      expect((await getOutput(depRef)).status).toBe(404);
      const byOutRefs = await fetch(`${baseUrl}/utxos?by-outrefs`, {
        method: "POST",
        headers: { "content-type": "application/json" },
        body: JSON.stringify([`${softTx1Id.toString("hex")}#0`, `${depTx}#0`]),
      });
      const byOutRefsJson = (await byOutRefs.json()) as {
        utxos: { outref: string }[];
        headLevel: string;
      };
      expect(byOutRefsJson.headLevel).toBe("soft");
      expect(byOutRefsJson.utxos.map((u) => u.outref)).toEqual([
        bobSoftOutRef.toString("hex"),
      ]);

      // GET /tx & /tx-status report soft-accepted tx; ?head=landed returns 404
      const txSoft = await fetch(
        `${baseUrl}/tx?tx_hash=${softTx1Id.toString("hex")}`,
      );
      expect(txSoft.status).toBe(200);
      expect(await txSoft.json()).toMatchObject({
        tx: softTx1Cbor.toString("hex"),
        headerHash: null,
        parentHeaderHash: b1.headerHash,
        headLevel: "soft",
      });
      const statusUrl = `${baseUrl}/tx-status?tx_hash=${softTx1Id.toString("hex")}`;
      const statusSoft = await fetch(statusUrl);
      expect(statusSoft.status).toBe(200);
      expect(await statusSoft.json()).toMatchObject({
        txId: softTx1Id.toString("hex"),
        status: "accepted",
        headLevel: "soft",
        confirmedLedgerFinalized: false,
      });
      expect((await fetch(`${statusUrl}&head=landed`)).status).toBe(404);

      // Local /tx/evaluate sees soft-produced PlutusV3 UTxO without additionalUtxos
      const provider = await MidgardNodeProvider.create({ endpoint: baseUrl });
      const lucid = await LucidMidgard.new(provider, {
        network: "Preprod",
        networkId: 0,
      });
      const softScriptUtxo = decodeMidgardUtxo({
        outRef: { txHash: softTx1Id.toString("hex"), outputIndex: 1 },
        outRefCbor: outRefToCbor({
          txHash: softTx1Id.toString("hex"),
          outputIndex: 1,
        }),
        outputCbor: scriptSoftOutput,
      });
      const draftTx = await lucid
        .newTx()
        .attach.Script({
          kind: "plutus-v3",
          language: "PlutusV3",
          script: PLUTUS_V3_ALWAYS_SUCCEEDS,
        })
        .collectFrom([softScriptUtxo], {
          data: Buffer.from([0x80]),
          exUnits: { mem: 1n, steps: 1n },
        })
        .pay.ToAddress(BOB_ADDR, { lovelace: 4_200_000n })
        .complete({ changeAddress: BOB_ADDR, fee: 300_000n });
      const evalRes = await fetch(`${baseUrl}/tx/evaluate?head=soft`, {
        method: "POST",
        headers: { "content-type": "application/json" },
        body: JSON.stringify({ txCbor: draftTx.toCBOR() }),
      });
      expect(evalRes.status).toBe(200);
      const evalJson = (await evalRes.json()) as {
        redeemers: { tag: number; index: string }[];
      };
      expect(evalJson.redeemers).toHaveLength(1);

      const ctx = (
        landedTipHeaderHash = b1.headerHash,
        activeOperatorKey = op1.operatorKeyHash,
      ) => ({
        hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
        landedTipHeaderHash,
        activeOperatorKey,
      });
      const apply = (b: typeof batch1, c = ctx()) => overlay.applyBatch(b, c);
      const wrongOp = signBatch(op2.signer, b1.headerHash, 2n, batch1.txs);
      expect(apply(batch1)).toMatchObject({ reason: "non_monotonic_seq" });
      expect(apply(wrongOp)).toMatchObject({ reason: "not_active_operator" });
      const corrupted = { ...batch1, signature: Buffer.alloc(64, 0xff) };
      expect(apply(corrupted)).toMatchObject({
        reason: "invalid_signature_or_deployment",
      });
      expect(apply(batch1, ctx(b2.headerHash))).toMatchObject({
        reason: "parent_header_mismatch",
      });

      // A head signed outside the gossip window is dropped unread.
      await announce(9n, 61_000);
      await waitFor(() => dropsFor(overlay, "timestamp_too_old") === 1);
      expect(overlay.status().current).toBe(true);
      // A missing tail must not look current, but the view is still served.
      await announce(2n);
      await waitFor(() => !overlay.status().current);
      expect((await getUtxos(BOB_ADDR, "&head=soft")).utxos).toHaveLength(1);
      expect(await readySoftHead(baseUrl)).toMatchObject({ current: false });
      expect((await getUtxos(ALICE_ADDR, "&head=landed")).utxos).toHaveLength(
        1,
      );

      // An empty replacement removes Bob's output and restores Alice's.
      await announce(SOFT_FEED_SEQUENCE_RANGE);
      await waitFor(() => overlay.status().current);
      expect((await getUtxos(BOB_ADDR, "&head=soft")).utxos).toHaveLength(0);
      expect((await getUtxos(ALICE_ADDR)).utxos).toHaveLength(1);
      expect(apply(batch1).accepted).toBe(false);
      await publisherNode.services.pubsub.publish(
        topic,
        signBatchCbor(
          op1.signer,
          b1.headerHash,
          SOFT_FEED_SEQUENCE_RANGE + 1n,
          batch1.txs,
        ),
      );
      await waitFor(() => overlay.active);
      await publisherNode.stop();
      expect((await getUtxos(BOB_ADDR, "&head=soft")).utxos).toHaveLength(1);

      // Rotation, landing and rollback invalidate the operator's view.
      activeOpKey = op2.operatorKeyHash;
      await runtime.sync();
      expect(overlay.active).toBe(false);

      expect(
        apply(
          signBatch(op2.signer, b1.headerHash, 1n, batch1.txs),
          ctx(b1.headerHash, op2.operatorKeyHash),
        ).accepted,
      ).toBe(true);
      chain.setCanonical({
        tipHeight: 110,
        tipSlot: 1_100,
        confirmed: CONFIRMED_GENESIS,
        queue: [
          queuedFrom(b1, "safe", 990, 99),
          queuedFrom(b2, "landed", 1_090, 109),
        ],
      });
      await runtime.sync();
      expect(overlay.active).toBe(false);

      expect(
        apply(
          signBatch(op2.signer, b2.headerHash, 1n, [
            {
              txId: Buffer.from("e2".repeat(32), "hex"),
              txCbor: softTx1Cbor,
              spentOutRefs: [],
              producedOutputs: [],
            },
          ]),
          ctx(b2.headerHash, op2.operatorKeyHash),
        ).accepted,
      ).toBe(true);
      chain.setCanonical({
        tipHeight: 115,
        tipSlot: 1_150,
        confirmed: CONFIRMED_GENESIS,
        queue: [
          queuedFrom(b1, "safe", 990, 99),
          queuedFrom(b2Fork, "landed", 1_140, 114),
        ],
      });
      await runtime.sync();
      expect(overlay.active).toBe(false);
    } finally {
      await runtime.close();
      await publisherNode.stop();
      rmSync(dataDir, { recursive: true, force: true });
    }
  }, 30_000);

  it("serves ?head=soft from the landed tip when started with no soft-feed options", async () => {
    const dataDir = mkdtempSync(join(tmpdir(), "mg-node-default-soft-"));
    const runtime = await startMgNodeRuntime({
      dataDir,
      source: new MutableTestChainSource().source(),
      l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
      protocolInfo: PROTOCOL_INFO,
      http: { port: 0 },
    });
    try {
      const utxos = await fetch(
        `http://127.0.0.1:${runtime.httpAddress!.port}/utxos?address=${encodeURIComponent(ALICE_ADDR)}&head=soft`,
      );
      expect(utxos.status).toBe(200);
    } finally {
      await runtime.close();
      rmSync(dataDir, { recursive: true, force: true });
    }
  });

  it("rejects ?head=soft with 409 when the soft feed is disabled", async () => {
    const dataDir = mkdtempSync(join(tmpdir(), "mg-node-no-soft-"));
    const runtime = await startMgNodeRuntime({
      dataDir,
      source: new MutableTestChainSource().source(),
      l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
      protocolInfo: PROTOCOL_INFO,
      http: { port: 0 },
      softFeed: { enabled: false },
    });
    try {
      const base = `http://127.0.0.1:${runtime.httpAddress!.port}`;
      const utxos = await fetch(
        `${base}/utxos?address=${encodeURIComponent(ALICE_ADDR)}&head=soft`,
      );
      expect(utxos.status).toBe(409);
      const evaluation = await fetch(`${base}/tx/evaluate?head=soft`, {
        method: "POST",
      });
      expect(evaluation.status).toBe(409);
    } finally {
      await runtime.close();
      rmSync(dataDir, { recursive: true, force: true });
    }
  });

  it("drops pre-sync zstd bombs BEFORE decompression when activeOperatorKey or landedTipHeaderHash is undefined", async () => {
    const attacker = makeOperatorSigner();
    const topic = softFeedGossipTopic(HUB_ORACLE_POLICY_ID);
    const publisherNode = await startTestSoftFeedPublisherNode(topic);
    const pubAddr = publisherNode.getMultiaddrs()[0]!.toString();
    let opKey: string | undefined;
    let tipHash: string | undefined;
    const overlay = new MgNodeSoftOverlay();
    const subscriber = await startMgNodeSoftFeedSubscriber({
      hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
      peers: [pubAddr],
      overlay,
      landedTipHeaderHash: () => tipHash,
      activeOperatorKeySync: () => opKey,
      heartbeatIntervalMs: 100,
    });
    try {
      await waitFor(
        () => publisherNode.services.pubsub.getSubscribers(topic).length >= 1,
      );
      const bomb = zstdCompressSync(
        Buffer.alloc(
          SOFT_FEED_MAX_UNCOMPRESSED_PAYLOAD_BYTES + 2 * 1024 * 1024,
        ),
      );
      const mkBomb = (seq: bigint) =>
        signPreEncodedSoftFeedBatch(
          {
            hubOraclePolicyId: Buffer.from(HUB_ORACLE_POLICY_ID, "hex"),
            parentHeaderHash: Buffer.alloc(28, 0x11),
            seq,
            publishedAtMs: BigInt(Date.now()),
          },
          {
            contentEncoding: SoftFeedContentEncoding.zstd,
            txsPayloadBytes: bomb,
            uncompressedBytes: SOFT_FEED_MAX_UNCOMPRESSED_PAYLOAD_BYTES + 1,
          },
          attacker.signer,
        ).wire;

      // Case 1: activeOperatorKey === undefined -> drops before zstd runs.
      await publisherNode.services.pubsub.publish(topic, mkBomb(1n));
      await waitFor(() => subscriber.stats().droppedMessages >= 1);
      expect(subscriber.stats().totalUncompressedBytes).toBe(0);
      expect(subscriber.stats().droppedByReason["not_active_operator"]).toBe(1);
      expect(
        subscriber.stats().droppedByReason["decompression_limit_exceeded"],
      ).toBeUndefined();

      // Case 2: activeOperatorKey known, landedTipHeaderHash === undefined -> drops before zstd runs.
      opKey = attacker.operatorKeyHash;
      await publisherNode.services.pubsub.publish(topic, mkBomb(2n));
      await waitFor(() => subscriber.stats().droppedMessages >= 2);
      expect(subscriber.stats().totalUncompressedBytes).toBe(0);
      expect(subscriber.stats().droppedByReason["parent_header_mismatch"]).toBe(
        1,
      );
      expect(
        subscriber.stats().droppedByReason["decompression_limit_exceeded"],
      ).toBeUndefined();
    } finally {
      await subscriber.close();
      await publisherNode.stop();
    }
  }, 20_000);
});
