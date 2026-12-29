import { randomBytes } from "node:crypto";
import { existsSync, rmSync } from "node:fs";

import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
import { DaBlobGossipTopic, daBlobId } from "@al-ft/midgard-core/da-blob";
import { afterEach, beforeAll, describe, expect, it, vi } from "vitest";

import { DA_LEAF_ROOTS } from "../src/da/blob-check.js";
import type { DaParamsVerdict } from "../src/member/committee-member.js";
import { blockOverPayload, encodeHeader } from "./helpers.da-blocks.js";
import { payloadWithEverySource } from "./helpers.da-blocks.transfers.js";
import { makePayloadFixture } from "./helpers.js";
import {
  attestationsOf,
  blockOf,
  closeBuilder,
  COMMITMENT,
  type CountingBlobStore,
  expectValid,
  newSeat,
  publishBlock,
  reachable,
  type RunningMember,
  startMember,
  type TestBlock,
  untilAttested,
} from "./helpers/committee-members.js";
import {
  expectStored,
  pendingPath,
  Stop,
  StoppingBlobStore,
  storePath,
} from "./helpers/held-blocks.js";
import { notify, topic, until } from "./helpers/member-network-waits.js";
import {
  hex,
  newPeer,
  type Peer,
  registryOf,
} from "./helpers/member-networks.js";
import { startTestProducer } from "./helpers/test-producer.js";

/** A member on real libp2p with its own database, check workers and
 * builder takes longer than a unit test on a loaded machine. */
const MEMBER_TEST_TIMEOUT_MS = 60_000;

/** Large enough that a fixture's members fit in one blob. */
const ONE_BLOB = 1_000;

/** Small enough that the every-source payload spans several blobs. */
const ENTRIES_PER_BLOB = 3;

/** More blocks than the every-source payload has blobs, so that the first
 * reads of every block at once would pass one block's files. */
const SAME_BLOBS_BLOCKS = 8;

/** Each start of a seat uses a fresh producer connection. */
const PRODUCERS_PER_SEAT = 2;

let stops: (() => Promise<unknown>)[] = [];

afterEach(async () => {
  const stopping = stops.reverse();
  stops = [];
  for (const stop of stopping) {
    await stop();
  }
});

beforeAll(() => ledgerEd25519SignatureReady());

/** A seat, a way to start a member on it that a producer not used before
 * then reaches, so that no connection outlives a member's stop, and a way to
 * connect a peer to the running member. */
const oneSeat = async (...otherMembers: Peer[]) => {
  const seat = await newSeat(await newPeer(), 0);
  stops.push(() => closeBuilder(seat.builder));
  const producerPeers = await Promise.all(
    Array.from({ length: PRODUCERS_PER_SEAT }, () => newPeer()),
  );
  const registry = registryOf([seat.peer, ...otherMembers], producerPeers);
  let used = 0;
  const connect = async (running: RunningMember, peer: Peer) => {
    const producer = await startTestProducer(peer);
    stops.push(() => producer.stop());
    await producer.connect([reachable(running)]);
    return producer;
  };
  const start = async (options: Parameters<typeof startMember>[2] = {}) => {
    const running = await startMember(seat, registry, options);
    stops.push(() => running.member.stop());
    return {
      ...running,
      producer: await connect(running, producerPeers[used++]!),
    };
  };
  return { seat, start, connect };
};

/** A way to place the header over `payload`, cut every `entriesPerBlob`
 * entries, at a slot, over its blobs or others. */
const headerOver = async (
  payload: Parameters<typeof blockOverPayload>[0],
  entriesPerBlob: number,
) => {
  const { header, blobs } = await blockOverPayload(payload, entriesPerBlob);
  return (blockSlot: bigint, over: readonly Buffer[] = blobs): TestBlock =>
    blockOf(
      encodeHeader({ ...header, endTime: blockSlot * 1000n + 999n }),
      over,
    );
};

/** `headerOver` the one blob of a fixture of `transactions`. */
const oneBlobHeader = async (transactions = 1) =>
  headerOver((await makePayloadFixture(transactions)).payload, ONE_BLOB);

describe("a committee member", () => {
  it(
    "stopped between a hold's row and its move, moves the files at start and answers the manifest with the stored signature",
    async () => {
      const { seat, start } = await oneSeat();
      const block = (await oneBlobHeader())(2_000n);
      const stopped = await start({
        blobs: new StoppingBlobStore(seat.root, { movesBeforeStop: 0 }),
      });
      await publishBlock(stopped.producer, [stopped], block);
      await until(() => stopped.failures.length > 0);
      expect(stopped.failures[0]).toBeInstanceOf(Stop);
      expect(attestationsOf(stopped.producer, block.headerHash)).toEqual([]);
      const row = await stopped.held.lookup(block.headerHash);
      expect(row?.signature).toBeInstanceOf(Buffer);

      const restarted = await start();
      expectStored(
        seat.root,
        block.blobs.map((bytes) => ({ id: daBlobId(bytes), bytes })),
      );
      await restarted.producer.manifest(block.header, block.blobs);

      const [attestation] = await untilAttested(restarted.producer, block, 1);
      expect(row!.signature!.equals(attestation!.signature)).toBe(true);
      expectValid([seat], block, [attestation!]);
      expect(seat.signs()).toBe(1);
      expect(restarted.failures).toEqual([]);
    },
    MEMBER_TEST_TIMEOUT_MS,
  );

  it(
    "holds a complete block back while the DA parameters do not match, and signs it once they match",
    async () => {
      const { seat, start } = await oneSeat();
      const block = (await oneBlobHeader())(2_000n);
      let verdict: DaParamsVerdict = { kind: "mismatch", reason: "test" };
      let asked = 0;
      const running = await start({
        daParamsVerdict: () => {
          asked += 1;
          notify();
          return verdict;
        },
      });

      await publishBlock(running.producer, [running], block);
      await until(() => asked === 1);
      expect(await running.held.lookup(block.headerHash)).toBeUndefined();
      expect(seat.signs()).toBe(0);

      verdict = { kind: "match" };
      running.member.onMatch();

      expectValid(
        [seat],
        block,
        await untilAttested(running.producer, block, 1),
      );
      expect(asked).toBe(1);
    },
    MEMBER_TEST_TIMEOUT_MS,
  );

  it(
    "drops a rejected and a collecting block at or below the prune boundary, and stops naming their blobs",
    async () => {
      const { seat, start } = await oneSeat();
      const running = await start();
      const { held, member, producer } = running;
      const at = await oneBlobHeader();
      const [good] = at(0n).blobs;
      // Not a blob: it fails its checks.
      const bad = randomBytes(1_024);
      const [missing, later, marker, secondMarker] = Array.from(
        { length: 4 },
        () => randomBytes(1_024),
      );
      const rejected = at(1_500n, [bad]);
      const collecting = at(1_501n, [good!, missing!]);
      const kept = at(2_500n, [later!]);
      const lookups = (block: TestBlock) =>
        held.lookups.get(hex(block.headerHash)) ?? 0;

      producer.hold([bad, good!]);
      producer.announce([reachable(running)], [bad, good!]);
      for (const block of [rejected, collecting, kept]) {
        await producer.manifest(block.header, block.blobs);
      }
      await until(
        () =>
          held.unheld.includes(hex(daBlobId(bad))) &&
          (running.blobs as CountingBlobStore).written.has(
            hex(daBlobId(good!)),
          ),
      );
      expect(existsSync(pendingPath(seat.root, daBlobId(bad)))).toBe(false);

      // A manifest sent again while its block is rejected opens nothing.
      // Manifests from one producer arrive in order, and each is looked up
      // as it arrives.
      const first = at(2_600n, [marker!]);
      await producer.manifest(rejected.header, rejected.blobs);
      await producer.manifest(first.header, first.blobs);
      await until(() => lookups(first) === 1);
      expect(lookups(rejected)).toBe(1);

      member.prunedThrough(2_000n);

      expect(await member.readManifest(collecting.headerHash)).toBeUndefined();
      expect(await member.readManifest(kept.headerHash)).toBeDefined();
      expect(member.isNamed(daBlobId(missing!))).toBe(false);
      expect(member.isNamed(daBlobId(later!))).toBe(true);
      const second = at(2_601n, [secondMarker!]);
      await producer.manifest(rejected.header, rejected.blobs);
      await producer.manifest(second.header, second.blobs);
      await until(() => lookups(second) === 1);
      expect(lookups(rejected)).toBe(2);
      expect(running.failures).toEqual([]);
    },
    MEMBER_TEST_TIMEOUT_MS,
  );

  it(
    "wants again a blob of a held block whose file is gone when a later manifest names it, and signs that block",
    async () => {
      const { seat, start } = await oneSeat();
      const running = await start();
      const { producer } = running;
      const at = await oneBlobHeader();
      const held = at(2_000n);
      await publishBlock(producer, [running], held);
      await untilAttested(producer, held, 1);
      const id = daBlobId(held.blobs[0]!);
      expect(producer.served.get(hex(id))).toBe(1);

      // A delayed offer includes the signed blob alongside a fresh one.
      const fresh = randomBytes(256);
      const freshId = daBlobId(fresh);
      await producer.offer([...held.blobs, fresh]);
      await vi.waitFor(() =>
        expect(running.member.isNamed(freshId)).toBe(true),
      );
      expect(running.member.isNamed(id)).toBe(false);

      // The file goes though a row still names it.
      rmSync(storePath(seat.root, id));
      const rebuilt = at(2_001n);
      await publishBlock(producer, [running], rebuilt);

      expectValid([seat], rebuilt, await untilAttested(producer, rebuilt, 1));
      expect(producer.served.get(hex(id))).toBe(2);
      expect(running.failures).toEqual([]);
    },
    MEMBER_TEST_TIMEOUT_MS,
  );

  it(
    "has one block's blob files in memory and one block's trie requests in flight at most, when many manifests name the same held blobs",
    async () => {
      const { seat, start } = await oneSeat();
      const running = await start();
      const { held, member, producer } = running;
      const at = await headerOver(
        await payloadWithEverySource(),
        ENTRIES_PER_BLOB,
      );
      const first = at(2_000n);
      expect(first.blobs.length).toBeLessThan(SAME_BLOBS_BLOCKS);
      await publishBlock(producer, [running], first);
      await untilAttested(producer, first, 1);
      const later = Array.from({ length: SAME_BLOBS_BLOCKS }, (_, index) =>
        at(2_001n + BigInt(index)),
      );
      let manifests = 0;
      member.network!.node.services.pubsub.addEventListener(
        "message",
        (event) => {
          if (event.detail.topic === topic(DaBlobGossipTopic.blockManifests)) {
            manifests += 1;
            notify();
          }
        },
      );
      stops.push(() => {
        held.lookupGate.open();
        seat.builder.gate.open();
        return Promise.resolve();
      });

      // Every block is in memory before the first opening goes on, and no
      // trie request is answered before the last opening began: only the
      // member keeps the blocks' steps apart.
      held.lookupGate.shut();
      seat.builder.gate.shut();
      for (const block of later) {
        await producer.manifest(block.header, block.blobs);
      }
      await until(() => manifests === later.length);
      held.lookupGate.open();
      await until(
        () =>
          held.lookups.get(hex(later.at(-1)!.headerHash)) === 1 &&
          seat.builder.open() > 0,
      );
      seat.builder.gate.open();

      for (const block of later) {
        expectValid([seat], block, await untilAttested(producer, block, 1));
      }
      expect((running.blobs as CountingBlobStore).mostInMemory).toBe(
        first.blobs.length,
      );
      expect(seat.builder.mostOpen()).toBe(DA_LEAF_ROOTS.length);
      expect(seat.signs()).toBe(later.length + 1);
      expect(running.failures).toEqual([]);
    },
    MEMBER_TEST_TIMEOUT_MS,
  );

  it(
    "still tells a new connection of a held block's blobs after that block's manifest arrives again",
    async () => {
      const returningMember = await newPeer();
      const { start, connect } = await oneSeat(returningMember);
      const running = await start();
      const { held, producer } = running;
      const again = (await oneBlobHeader())(2_000n);
      const kept = (await oneBlobHeader(2))(2_001n);
      const ids = [again, kept].map((block) => hex(daBlobId(block.blobs[0]!)));
      for (const block of [again, kept]) {
        await publishBlock(producer, [running], block);
        await untilAttested(producer, block, 1);
      }

      // The row is found, and the block leaves memory again.
      await producer.manifest(again.header, again.blobs);
      await untilAttested(producer, again, 2);
      await until(() => held.unheld.includes(ids[0]!));
      const later = await connect(running, returningMember);
      const told = () => later.haves.flat().map(hex);
      await until(() => told().includes(ids[1]!));

      expect(told()).toEqual(ids);
      expect(running.failures).toEqual([]);
    },
    MEMBER_TEST_TIMEOUT_MS,
  );
});

describe("a committee member's faults", () => {
  it(
    "stops with the error of a per-header check that fails other than by refusing",
    async () => {
      const { seat, start } = await oneSeat();
      const running = await start();
      const broke = new Error("the builder broke");
      // Only the first request fails, so the builder still shuts down.
      vi.spyOn(seat.builder.rpc, "request").mockRejectedValueOnce(broke);
      const block = (await oneBlobHeader())(2_000n);

      await publishBlock(running.producer, [running], block);
      await until(() => running.failures.length > 0);

      expect(running.failures).toHaveLength(1);
      expect(running.failures[0]).toBe(broke);
      expect(running.member.network!.node.status).toBe("stopped");
      expect(attestationsOf(running.producer, block.headerHash)).toEqual([]);
    },
    MEMBER_TEST_TIMEOUT_MS,
  );

  it(
    "stops when its builder exits",
    async () => {
      const { seat, start } = await oneSeat();
      const running = await start();

      process.kill(seat.builder.pid, "SIGKILL");
      await until(() => running.failures.length > 0);

      expect(running.failures[0]!.message).toMatch(/Native MPF owner exited/);
      expect(running.member.network!.node.status).toBe("stopped");
    },
    MEMBER_TEST_TIMEOUT_MS,
  );

  it(
    "stops when a check worker fails a job",
    async () => {
      const { start } = await oneSeat();
      const running = await start({
        commitment: {
          ...COMMITMENT,
          responseGeometry: {
            ...COMMITMENT.responseGeometry,
            chunkByteLength: 0,
          },
        },
      });
      const block = (await oneBlobHeader())(2_000n);

      await publishBlock(running.producer, [running], block);
      await until(() => running.failures.length > 0);

      expect(running.failures[0]!.message).toMatch(
        /chunkByteLength must be a positive/,
      );
      expect(running.member.network!.node.status).toBe("stopped");
      expect(attestationsOf(running.producer, block.headerHash)).toEqual([]);
    },
    MEMBER_TEST_TIMEOUT_MS,
  );
});
