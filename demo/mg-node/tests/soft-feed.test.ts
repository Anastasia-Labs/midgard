import { generateKeyPairSync, sign } from "node:crypto";
import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import {
  decodeMidgardUtxo,
  LucidMidgard,
  MidgardNodeProvider,
  outRefToCbor,
} from "@al-ft/lucid-midgard";
import {
  computeHash28,
  encodeMidgardSpendInputItem,
  encodeMidgardTxOutput,
  hashMidgardVersionedScript,
} from "@al-ft/midgard-core/codec";
import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import {
  encodeSoftFeedBatchCbor,
  signSoftFeedBatch,
  SOFT_FEED_MAX_MESSAGE_BYTES,
  softFeedGossipTopic,
  type SoftFeedSigner,
} from "@al-ft/midgard-core/soft-feed";
import { EMPTY_LEDGER_ROOT } from "@al-ft/midgard-fault-proofs/ledger-store";
import * as SDK from "@al-ft/midgard-sdk/core";
import { noise } from "@chainsafe/libp2p-noise";
import { yamux } from "@chainsafe/libp2p-yamux";
import { gossipsub, StrictSign } from "@libp2p/gossipsub";
import { identify } from "@libp2p/identify";
import { tcp } from "@libp2p/tcp";
import { CML } from "@lucid-evolution/lucid";
import { createLibp2p } from "libp2p";
import { describe, expect, it } from "vitest";

import { startMgNodeRuntime } from "../src/runtime.js";
import type { SoftFeedApplyResult } from "../src/soft-feed/overlay.js";
import {
  ALICE_ADDR,
  ALICE_ADDR_BYTES,
  BOB_ADDR,
  BOB_ADDR_BYTES,
  buildTestBlock,
  HUB_ORACLE_POLICY_ID,
  MutableTestChainSource,
  queuedFrom,
} from "./support/chain-fixture.js";

const PLUTUS_V3_ALWAYS_SUCCEEDS = Buffer.from("450101002499", "hex");
const PLUTUS_V3_SCRIPT_HASH = hashMidgardVersionedScript({
  language: "PlutusV3",
  scriptBytes: PLUTUS_V3_ALWAYS_SUCCEEDS,
});
const PLUTUS_V3_SCRIPT_ADDR_BYTES = Buffer.from(
  CML.EnterpriseAddress.new(
    0,
    CML.Credential.new_script(CML.ScriptHash.from_hex(PLUTUS_V3_SCRIPT_HASH)),
  )
    .to_address()
    .to_raw_bytes(),
);

const makeOperatorSigner = (): Readonly<{
  signer: SoftFeedSigner;
  operatorKeyHash: string;
}> => {
  const { publicKey, privateKey } = generateKeyPairSync("ed25519");
  const spki = publicKey.export({ format: "der", type: "spki" });
  const rawPub = Buffer.from(spki.subarray(spki.length - 32));
  const operatorKeyHash = computeHash28(rawPub).toString("hex");
  return {
    operatorKeyHash,
    signer: {
      verificationKeyHex: rawPub.toString("hex"),
      sign: (msg) => Buffer.from(sign(null, msg, privateKey)).toString("hex"),
    },
  };
};

const makeOutRef = (txHashHex: string, outputIndex = 0): Buffer =>
  encodeMidgardSpendInputItem({
    txId: Buffer.from(txHashHex, "hex"),
    outputIndex,
  });

const waitFor = async (predicate: () => boolean, timeoutMs = 5_000) => {
  const deadline = Date.now() + timeoutMs;
  while (!predicate()) {
    if (Date.now() > deadline) throw new Error("Timed out waiting");
    await new Promise((resolve) => setTimeout(resolve, 25));
  }
};

const PROTOCOL_INFO = {
  hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
  network: "Preprod" as const,
  minFeeA: 44n,
  minFeeB: 155_381n,
  maxSubmitTxCborBytes: MIDGARD_CONSENSUS_LIMITS.maxTxCanonicalCborBytes,
  currentSlot: () => 1_000,
};

const CONFIRMED_GENESIS = {
  headerHash: SDK.GENESIS_HEADER_HASH,
  utxosRoot: EMPTY_LEDGER_ROOT,
  endTimeMs: 0n,
  isFinal: true,
};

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
        {
          kind: "tx",
          spend: [depRef],
          recipientBytes: BOB_ADDR_BYTES,
        },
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
    const publisherNode = await createLibp2p({
      addresses: { listen: ["/ip4/127.0.0.1/tcp/0"] },
      transports: [tcp()],
      connectionEncrypters: [noise()],
      streamMuxers: [yamux({ maxMessageSize: SOFT_FEED_MAX_MESSAGE_BYTES })],
      services: {
        identify: identify(),
        pubsub: gossipsub({
          globalSignaturePolicy: StrictSign,
          allowPublishToZeroTopicPeers: true,
          allowedTopics: new Set([topic]),
          maxInboundDataLength: SOFT_FEED_MAX_MESSAGE_BYTES,
        }),
      },
    });
    await publisherNode.start();
    publisherNode.services.pubsub.subscribe(topic);
    const pubAddr = publisherNode.getMultiaddrs()[0]!.toString();

    const dataDir = mkdtempSync(join(tmpdir(), "mg-node-soft-feed-"));
    const results: SoftFeedApplyResult[] = [];
    const runtime = await startMgNodeRuntime({
      dataDir,
      source: chain.source(),
      l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
      protocolInfo: PROTOCOL_INFO,
      http: { port: 0 },
      softFeed: {
        enabled: true,
        peers: [pubAddr],
        activeOperatorKey: async () => activeOpKey,
        onBatchResult: (res) => results.push(res),
      },
    });

    try {
      await runtime.sync();
      const baseUrl = `http://127.0.0.1:${runtime.httpAddress!.port}`;
      // Wait for GossipSub mesh subscription propagation
      await waitFor(
        () => publisherNode.services.pubsub.getSubscribers(topic).length >= 1,
      );

      // Soft tx #1: spends Alice's depRef, creates a Bob output + PlutusV3 script output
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

      const batch1 = signSoftFeedBatch(
        {
          hubOraclePolicyId: Buffer.from(HUB_ORACLE_POLICY_ID, "hex"),
          parentHeaderHash: Buffer.from(b1.headerHash, "hex"),
          seq: 1n,
          publishedAtMs: BigInt(Date.now()),
          txs: [
            {
              txId: softTx1Id,
              txCbor: softTx1Cbor,
              spentOutRefs: [depRef],
              producedOutputs: [
                { outRef: bobSoftOutRef, outputCbor: bobSoftOutput },
                { outRef: scriptSoftOutRef, outputCbor: scriptSoftOutput },
              ],
            },
          ],
        },
        op1.signer,
      );
      await publisherNode.services.pubsub.publish(
        topic,
        encodeSoftFeedBatchCbor(batch1),
      );
      await waitFor(() => runtime.softOverlay!.active);

      // 1. Default & ?head=soft reads reflect soft delta immediately
      const bobSoftRes = await fetch(
        `${baseUrl}/utxos?address=${encodeURIComponent(BOB_ADDR)}`,
      );
      expect(bobSoftRes.status).toBe(200);
      const bobSoftJson = (await bobSoftRes.json()) as {
        utxos: { outref: string }[];
        headLevel: string;
      };
      expect(bobSoftJson.headLevel).toBe("soft");
      expect(bobSoftJson.utxos.map((u) => u.outref)).toEqual([
        bobSoftOutRef.toString("hex"),
      ]);

      // Alice's spent depRef is hidden at soft head, but still visible at ?head=landed
      const aliceSoftRes = await fetch(
        `${baseUrl}/utxos?address=${encodeURIComponent(ALICE_ADDR)}&head=soft`,
      );
      expect(
        ((await aliceSoftRes.json()) as { utxos: unknown[] }).utxos,
      ).toHaveLength(0);
      const aliceLandedRes = await fetch(
        `${baseUrl}/utxos?address=${encodeURIComponent(ALICE_ADDR)}&head=landed`,
      );
      const aliceLandedJson = (await aliceLandedRes.json()) as {
        utxos: { outref: string }[];
        headLevel: string;
      };
      expect(aliceLandedJson.headLevel).toBe("landed");
      expect(aliceLandedJson.utxos.map((u) => u.outref)).toEqual([
        depRef.toString("hex"),
      ]);

      // GET /utxo & POST /utxos?by-outrefs reflect soft state
      const singleSoft = await fetch(
        `${baseUrl}/utxo?txOutRef=${bobSoftOutRef.toString("hex")}`,
      );
      expect(singleSoft.status).toBe(200);
      const singleSpent = await fetch(
        `${baseUrl}/utxo?txOutRef=${depRef.toString("hex")}`,
      );
      expect(singleSpent.status).toBe(404);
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
      const statusSoft = await fetch(
        `${baseUrl}/tx-status?tx_hash=${softTx1Id.toString("hex")}`,
      );
      expect(statusSoft.status).toBe(200);
      expect(await statusSoft.json()).toMatchObject({
        txId: softTx1Id.toString("hex"),
        status: "accepted",
        headLevel: "soft",
        confirmedLedgerFinalized: false,
      });
      const statusLanded = await fetch(
        `${baseUrl}/tx-status?tx_hash=${softTx1Id.toString("hex")}&head=landed`,
      );
      expect(statusLanded.status).toBe(404);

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

      // 2. Security rejections: non-monotonic seq, non-active operator, wrong parent, bad sig
      const ctx = (
        landedTipHeaderHash = b1.headerHash,
        activeOperatorKey = op1.operatorKeyHash,
      ) => ({
        hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
        landedTipHeaderHash,
        activeOperatorKey,
      });
      const signBatch = (
        signer: SoftFeedSigner,
        parentHex: string,
        seq: bigint,
        txs = batch1.txs,
      ) =>
        signSoftFeedBatch(
          {
            hubOraclePolicyId: Buffer.from(HUB_ORACLE_POLICY_ID, "hex"),
            parentHeaderHash: Buffer.from(parentHex, "hex"),
            seq,
            publishedAtMs: BigInt(Date.now()),
            txs,
          },
          signer,
        );

      expect(runtime.softOverlay!.applyBatch(batch1, ctx())).toEqual({
        accepted: false,
        reason: "non_monotonic_seq",
      });
      const wrongOpBatch = signBatch(op2.signer, b1.headerHash, 2n);
      expect(runtime.softOverlay!.applyBatch(wrongOpBatch, ctx())).toEqual({
        accepted: false,
        reason: "not_active_operator",
      });
      expect(
        runtime.softOverlay!.applyBatch(
          { ...wrongOpBatch, signature: Buffer.alloc(64, 0xff) },
          ctx(b1.headerHash, op2.operatorKeyHash),
        ),
      ).toEqual({ accepted: false, reason: "invalid_signature_or_deployment" });
      expect(
        runtime.softOverlay!.applyBatch(batch1, ctx(b2.headerHash)),
      ).toEqual({ accepted: false, reason: "parent_header_mismatch" });

      // 3. Operator shift rotation, L1 block landing, and L1 reorg each discard overlay
      activeOpKey = op2.operatorKeyHash;
      await runtime.sync();
      expect(runtime.softOverlay!.active).toBe(false);

      expect(
        runtime.softOverlay!.applyBatch(
          signBatch(op2.signer, b1.headerHash, 1n),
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
      expect(runtime.softOverlay!.active).toBe(false);

      expect(
        runtime.softOverlay!.applyBatch(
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
      expect(runtime.softOverlay!.active).toBe(false);
      expect(results.some((r) => r.accepted)).toBe(true);
    } finally {
      await runtime.close();
      await publisherNode.stop();
      rmSync(dataDir, { recursive: true, force: true });
    }
  }, 30_000);

  it("rejects ?head=soft with 409 when --soft-feed is disabled", async () => {
    const chain = new MutableTestChainSource();
    const dataDir = mkdtempSync(join(tmpdir(), "mg-node-no-soft-"));
    const runtime = await startMgNodeRuntime({
      dataDir,
      source: chain.source(),
      l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
      protocolInfo: PROTOCOL_INFO,
      http: { port: 0 },
    });
    try {
      const baseUrl = `http://127.0.0.1:${runtime.httpAddress!.port}`;
      const res = await fetch(
        `${baseUrl}/utxos?address=${encodeURIComponent(ALICE_ADDR)}&head=soft`,
      );
      expect(res.status).toBe(409);
      const evalRes = await fetch(`${baseUrl}/tx/evaluate?head=soft`, {
        method: "POST",
        headers: { "content-type": "application/json" },
        body: JSON.stringify({ txCbor: "00" }),
      });
      expect(evalRes.status).toBe(409);
    } finally {
      await runtime.close();
      rmSync(dataDir, { recursive: true, force: true });
    }
  });
});
