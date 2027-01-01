import { generateKeyPairSync, sign } from "node:crypto";

import {
  computeHash28,
  hashMidgardVersionedScript,
} from "@al-ft/midgard-core/codec";
import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import {
  signSoftFeedRejections,
  SOFT_FEED_GOSSIP_MAX_INBOUND_BYTES,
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

import { HUB_ORACLE_POLICY_ID } from "./chain-fixture.js";

// (program 1.1.0 (lam context (con unit ()))): valid PlutusV3 always-succeeds script.
export const PLUTUS_V3_ALWAYS_SUCCEEDS = Buffer.from("450101002499", "hex");
const PLUTUS_V3_SCRIPT_HASH = hashMidgardVersionedScript({
  language: "PlutusV3",
  scriptBytes: PLUTUS_V3_ALWAYS_SUCCEEDS,
});
export const PLUTUS_V3_SCRIPT_ADDR_BYTES = Buffer.from(
  CML.EnterpriseAddress.new(
    0,
    CML.Credential.new_script(CML.ScriptHash.from_hex(PLUTUS_V3_SCRIPT_HASH)),
  )
    .to_address()
    .to_raw_bytes(),
);

export const makeOperatorSigner = (): Readonly<{
  signer: SoftFeedSigner;
  operatorKeyHash: string;
}> => {
  const { publicKey, privateKey } = generateKeyPairSync("ed25519");
  const spki = publicKey.export({ format: "der", type: "spki" });
  const rawPub = Buffer.from(spki.subarray(spki.length - 32));
  return {
    operatorKeyHash: computeHash28(rawPub).toString("hex"),
    signer: {
      verificationKeyHex: rawPub.toString("hex"),
      sign: (msg) => Buffer.from(sign(null, msg, privateKey)).toString("hex"),
    },
  };
};

export { makeOutRef } from "./chain-fixture.js";

/** The state a successful read reports for the soft head it was served. */
export const softHead = async (url: string): Promise<string | undefined> => {
  const res = await fetch(url);
  if (res.status !== 200) throw new Error(`HTTP ${res.status.toString()}`);
  return res.headers.get("x-midgard-soft-head")?.split(";")[0];
};

/** What a node that is in rotation reports for its soft head. */
export const readySoftHead = async (baseUrl: string): Promise<unknown> => {
  const res = await fetch(`${baseUrl}/readyz`);
  if (res.status !== 200) throw new Error(`HTTP ${res.status.toString()}`);
  return ((await res.json()) as { softHead?: unknown }).softHead;
};

export const dropsFor = (
  overlay: { stats(): { rejectedByReason: Readonly<Record<string, number>> } },
  reason: string,
): number => overlay.stats().rejectedByReason[reason] ?? 0;

export const waitFor = async (
  predicate: () => boolean,
  timeoutMs = 5_000,
): Promise<void> => {
  const deadline = Date.now() + timeoutMs;
  while (!predicate()) {
    if (Date.now() > deadline) throw new Error("Timed out waiting");
    await new Promise((resolve) => setTimeout(resolve, 25));
  }
};

export const makeTxId = (index: number): Buffer => {
  const buf = Buffer.alloc(32);
  buf.writeUInt32BE(index + 1, 0);
  buf.fill(0x5a, 4, 28);
  buf.writeUInt32BE((index * 2654435761) >>> 0, 28);
  return buf;
};

export const SOFT_FEED_PROTOCOL_INFO = {
  hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
  network: "Preprod" as const,
  protocolParams: async () => ({
    l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
    minFeeA: 44n,
    minFeeB: 155_381n,
  }),
  maxSubmitTxCborBytes: MIDGARD_CONSENSUS_LIMITS.maxTxCanonicalCborBytes,
};

export const CONFIRMED_GENESIS = {
  headerHash: SDK.GENESIS_HEADER_HASH,
  utxosRoot: EMPTY_LEDGER_ROOT,
  endTimeMs: 0n,
  isFinal: true,
};

export const createTestSoftFeedPublisher = (topic: string, listen: string[]) =>
  createLibp2p({
    addresses: { listen },
    transports: [tcp()],
    connectionEncrypters: [noise()],
    streamMuxers: [
      yamux({ maxMessageSize: SOFT_FEED_GOSSIP_MAX_INBOUND_BYTES }),
    ],
    services: {
      identify: identify(),
      pubsub: gossipsub({
        globalSignaturePolicy: StrictSign,
        allowPublishToZeroTopicPeers: true,
        allowedTopics: new Set([topic]),
        maxInboundDataLength: SOFT_FEED_GOSSIP_MAX_INBOUND_BYTES,
        floodPublish: true,
        emitSelf: false,
        heartbeatInterval: 100,
      }),
    },
  });

export const startTestSoftFeedPublisherNode = async (topic: string) => {
  const node = await createTestSoftFeedPublisher(topic, [
    "/ip4/127.0.0.1/tcp/0",
  ]);
  await node.start();
  node.services.pubsub.subscribe(topic);
  return node;
};

/** The operator's signed refusal of `txIds`, on the parent `parentHex`. */
export const refusalNotice = (
  signer: SoftFeedSigner,
  parentHex: string,
  txIds: readonly Buffer[],
): Uint8Array =>
  signSoftFeedRejections(
    {
      hubOraclePolicyId: Buffer.from(HUB_ORACLE_POLICY_ID, "hex"),
      parentHeaderHash: Buffer.from(parentHex, "hex"),
      publishedAtMs: BigInt(Date.now()),
    },
    txIds.map((txId) => ({
      txId,
      code: "E_INPUT_NOT_FOUND",
      detail: "input spent",
    })),
    signer,
  );
