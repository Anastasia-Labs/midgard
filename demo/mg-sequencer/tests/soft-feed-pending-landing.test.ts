import { generateKeyPairSync, sign } from "node:crypto";

import { computeHash28 } from "@al-ft/midgard-core/codec";
import {
  decodeSoftFeedEnvelope,
  SOFT_FEED_SEQUENCE_RANGE,
  SoftFeedReplay,
  verifyAndDecodeSoftFeedMessage,
} from "@al-ft/midgard-core/soft-feed";
import { describe, expect, it, onTestFinished, vi } from "vitest";

import type { DaLocalSigner } from "../src/da/local-signers.js";
import type { AcceptedTx } from "../src/database/mempool-accept.js";
import { startPendingSoftFeed } from "../src/soft-feed/pending.js";

const POLICY_ID = "5e".repeat(28);
const PARENT_1 = "11".repeat(28);
const PARENT_2 = "22".repeat(28);

const makeSigner = (): DaLocalSigner => {
  const { publicKey, privateKey } = generateKeyPairSync("ed25519");
  const spki = publicKey.export({ format: "der", type: "spki" });
  const rawPub = Buffer.from(spki.subarray(spki.length - 32));
  return {
    role: "operator",
    verificationKeyHex: rawPub.toString("hex"),
    keyHashHex: computeHash28(rawPub).toString("hex"),
    sign: (msg) => Buffer.from(sign(null, msg, privateKey)).toString("hex"),
  };
};

const accepted = (byte: number) =>
  [
    {
      submitSource: "native",
      tx: {
        txId: Buffer.alloc(32, byte),
        txCbor: Buffer.from([0xa1, 0x00, 0x80]),
        spent: [Buffer.alloc(38, byte)],
        produced: [
          { outref: Buffer.alloc(38, byte + 1), output: Buffer.from([0xa0]) },
        ],
      },
    },
  ] as unknown as readonly AcceptedTx[];

describe("pending soft feed across a landing", () => {
  it("publishes a transaction admitted during a clean landing without restarting the stream", async () => {
    const signer = makeSigner();
    const replay = new SoftFeedReplay();
    const seen: {
      parent: string;
      seq: bigint;
      head?: string;
      txIds?: string[];
      rejected?: string[];
    }[] = [];
    let poolReads = 0;
    const feed = await startPendingSoftFeed({
      hubOraclePolicyId: POLICY_ID,
      signer,
      relayPeers: [],
      replay,
      readPage: async () => {
        poolReads++;
        return { txs: [], lastCursor: undefined };
      },
      readRejections: async () => [
        { txId: Buffer.alloc(32, 8), code: "E_COMMIT", detail: null },
      ],
      publish: async (_, wire) => {
        const parent =
          decodeSoftFeedEnvelope(wire).parentHeaderHash.toString("hex");
        const message = await verifyAndDecodeSoftFeedMessage(wire, {
          expectedHubOraclePolicyId: POLICY_ID,
          expectedActiveOperatorKey: signer.keyHashHex,
          expectedParentHeaderHash: parent,
        });
        if (!message.ok) throw new Error(message.reason);
        seen.push(
          "head" in message
            ? { parent, seq: message.envelope.seq, head: message.head }
            : "rejections" in message
              ? {
                  parent,
                  seq: message.envelope.seq,
                  rejected: message.rejections.map(
                    ({ txId, code }) => `${txId.toString("hex")}:${code}`,
                  ),
                }
              : {
                  parent,
                  seq: message.batch.seq,
                  txIds: message.batch.txs.map((tx) => tx.txId.toString("hex")),
                },
        );
      },
      onError: (context, error) => {
        throw new Error(context, { cause: error });
      },
    });
    onTestFinished(async () => {
      await feed.close();
      replay.close();
    });
    const batchOn = (parent: string) =>
      seen.find((m) => m.parent === parent && m.txIds !== undefined);

    feed.rebase(PARENT_1);
    await vi.waitFor(() =>
      expect(seen.some((m) => m.head === "live")).toBe(true),
    );
    feed.accepted(accepted(1));
    await vi.waitFor(() => expect(batchOn(PARENT_1)).toBeDefined());
    const range = batchOn(PARENT_1)!.seq / SOFT_FEED_SEQUENCE_RANGE;
    const readsBeforeLanding = poolReads;

    // The first transaction lands, and another is admitted before the feed
    // has switched to the new parent.
    feed.rebase(PARENT_2, 1);
    feed.accepted(accepted(3));

    await vi.waitFor(() => expect(batchOn(PARENT_2)).toBeDefined());
    expect(batchOn(PARENT_2)).toEqual({
      parent: PARENT_2,
      seq: range * SOFT_FEED_SEQUENCE_RANGE + 1n,
      txIds: [Buffer.alloc(32, 3).toString("hex")],
    });
    expect(poolReads).toBe(readsBeforeLanding);

    // Admission's refusals and those on record go out signed on the new parent.
    feed.rejected([
      { txId: Buffer.alloc(32, 9), code: "E_ADMISSION", detail: "no input" },
    ]);
    await vi.waitFor(() =>
      expect(
        seen
          .filter(({ parent }) => parent === PARENT_2)
          .flatMap(({ rejected = [] }) => rejected),
      ).toEqual(
        expect.arrayContaining([
          `${"08".repeat(32)}:E_COMMIT`,
          `${"09".repeat(32)}:E_ADMISSION`,
        ]),
      ),
    );
    expect(seen.filter((m) => m.head === "rebuilding")).toHaveLength(1);
  });
});
