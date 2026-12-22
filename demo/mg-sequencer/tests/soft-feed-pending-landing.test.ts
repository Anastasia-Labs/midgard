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

type Seen = {
  parent: string;
  seq: bigint;
  head?: string;
  txIds?: string[];
  rejected?: string[];
};

/** A feed whose pool holds nothing, and every message it signs. */
const openFeed = async () => {
  const signer = makeSigner();
  const replay = new SoftFeedReplay();
  const seen: Seen[] = [];
  const pool = { reads: 0 };
  const feed = await startPendingSoftFeed({
    hubOraclePolicyId: POLICY_ID,
    signer,
    relayPeers: [],
    replay,
    readPage: async () => {
      pool.reads++;
      return { txs: [], lastCursor: undefined };
    },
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
  return {
    feed,
    seen,
    pool,
    rejected: () => seen.flatMap(({ rejected = [] }) => rejected),
  };
};

const refusals = (code: string, count: number) =>
  Array.from({ length: count }, (_, i) => {
    const txId = Buffer.alloc(32, code);
    txId.writeUInt32BE(i);
    return { txId, code, detail: null };
  });
const named = (entries: ReturnType<typeof refusals>) =>
  entries.map(({ txId, code }) => `${txId.toString("hex")}:${code}`);

describe("pending soft feed", () => {
  it("announces every transaction a commit or a rebuild dropped, after its acceptance and during a flood of admission refusals", async () => {
    const { feed, seen, rejected } = await openFeed();
    const flood = refusals("E_FLOOD", 5_000);
    const [admitted] = accepted(1);
    const commit = [
      ...refusals("E_COMMIT", 2_500),
      { txId: admitted!.tx.txId, code: "E_COMMIT", detail: null },
    ];
    const rebuild = refusals("E_REBASE", 1_500);
    feed.rebase(PARENT_1);
    await vi.waitFor(() =>
      expect(seen.some((m) => m.head === "live")).toBe(true),
    );
    feed.accepted([admitted!]);
    feed.rejected(flood);
    feed.rebuild(commit);
    feed.rebase(PARENT_2, { dropped: rebuild });

    // Every dropped transaction once, and one notice of the flood.
    const dropped = named([...commit, ...rebuild]);
    await vi.waitFor(
      () => {
        const announced = rejected();
        const names = new Set(announced);
        expect({
          missing: dropped.filter((name) => !names.has(name)).length,
          announced: announced.length,
        }).toEqual({ missing: 0, announced: dropped.length + 1_024 });
      },
      { timeout: 5_000 },
    );
    // A subscriber lets the later of an acceptance and a refusal stand.
    const [refusal] = named(commit.slice(-1));
    expect(
      seen.flatMap(({ txIds, rejected: refused }) =>
        txIds ? ["accepted"] : refused?.includes(refusal!) ? ["refused"] : [],
      ),
    ).toEqual(["accepted", "refused"]);
  });

  it("publishes a transaction admitted during a clean landing without restarting the stream", async () => {
    const { feed, seen, pool } = await openFeed();
    const batchOn = (parent: string) =>
      seen.find((m) => m.parent === parent && m.txIds !== undefined);

    feed.rebase(PARENT_1);
    await vi.waitFor(() =>
      expect(seen.some((m) => m.head === "live")).toBe(true),
    );
    feed.accepted(accepted(1));
    await vi.waitFor(() => expect(batchOn(PARENT_1)).toBeDefined());
    const range = batchOn(PARENT_1)!.seq / SOFT_FEED_SEQUENCE_RANGE;
    const readsBeforeLanding = pool.reads;

    // The first transaction lands, and another is admitted before the feed
    // has switched to the new parent.
    feed.rebase(PARENT_2, { ownPrefix: 1 });
    feed.accepted(accepted(3));

    await vi.waitFor(() => expect(batchOn(PARENT_2)).toBeDefined());
    expect(batchOn(PARENT_2)).toEqual({
      parent: PARENT_2,
      seq: range * SOFT_FEED_SEQUENCE_RANGE + 1n,
      txIds: [Buffer.alloc(32, 3).toString("hex")],
    });
    expect(pool.reads).toBe(readsBeforeLanding);
    expect(seen.filter((m) => m.head === "rebuilding")).toHaveLength(1);
  });
});
