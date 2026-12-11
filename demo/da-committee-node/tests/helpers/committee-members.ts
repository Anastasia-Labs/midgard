// Committee members on loopback, each with its own database, blob root,
// signer and native builder, and blocks for a test producer to publish.
import { fileURLToPath } from "node:url";

import { buildDaCommitmentV1 } from "@al-ft/midgard-core/da-commitment";
import { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import {
  computeBinarySha256,
  NATIVE_MPF_EMPTY_ROOT,
  NATIVE_MPF_OWNER_DEFAULT_CAPS,
  NATIVE_MPF_OWNER_NODE_CACHE_BYTES,
  type NativeChildRpc,
  startNativeChild,
} from "@al-ft/midgard-mpf-native";
import type * as SDKDa from "@al-ft/midgard-sdk/da";
import { blake2b } from "@noble/hashes/blake2.js";
import { expect } from "vitest";

import type { DaPeerRegistry } from "../../src/da/libp2p/DaPeerRegistry.js";
import {
  CommitteeMember,
  type CommitteeMemberOptions,
} from "../../src/member/committee-member.js";
import type { DaAvailabilityCommitmentAuthority } from "../../src/peer/signatures.js";
import {
  type DaSigner,
  loadDaSigner,
  verifyDaSignatureWitness,
} from "../../src/signer.js";
import { HeldBlocks } from "../../src/store/held-blocks.js";
import { blockOverPayload, encodeHeader } from "../helpers.da-blocks.js";
import { blobRoot, openHeldBlocksDatabase, testPool } from "./held-blocks.js";
import {
  FINGERPRINT,
  handClock,
  notify,
  until,
} from "./member-network-waits.js";
import { hex, newPeer, type Peer, registryOf } from "./member-networks.js";
import {
  type ReceivedAttestation,
  startTestProducer,
  type TestProducer,
} from "./test-producer.js";

/** The deployment identity and response geometry every test member
 * commits under. */
export const COMMITMENT: DaAvailabilityCommitmentAuthority = {
  deploymentIdentity: "cd".repeat(28),
  responseGeometry: {
    chunkByteLength: 14_020,
    trancheByteLength: 4 * 1024 * 1024,
    maxTrancheCount: 16,
  },
};

/** The owner binary the test run builds before this suite. */
const OWNER_BINARY_PATH = fileURLToPath(
  new URL(
    "../../../midgard-mpf-native/native/target/release/architecture-g-owner",
    import.meta.url,
  ),
);

let ownerSha256: Promise<string> | undefined;

const count = (counts: Map<string, number>, id: Uint8Array): void => {
  counts.set(hex(id), (counts.get(hex(id)) ?? 0) + 1);
};

/** Holds back the callers of `pass` while it is shut. */
export class Gate {
  #passed: Promise<void> = Promise.resolve();
  #open: () => void = () => undefined;

  shut(): void {
    this.#passed = new Promise((resolve) => {
      this.#open = resolve;
    });
  }

  open(): void {
    this.#open();
  }

  pass(): Promise<void> {
    return this.#passed;
  }
}

/** A native builder child that counts the requests it answered and the
 * most it had open at once. Its gate holds requests back before they are
 * sent. */
export type TestBuilder = {
  readonly rpc: NativeChildRpc;
  readonly pid: number;
  readonly answered: () => number;
  readonly open: () => number;
  readonly mostOpen: () => number;
  readonly gate: Gate;
};

export const startTestBuilder = async (): Promise<TestBuilder> => {
  ownerSha256 ??= computeBinarySha256(OWNER_BINARY_PATH);
  let pid = 0;
  const rpc = await startNativeChild({
    options: {
      binaryPath: OWNER_BINARY_PATH,
      binarySha256: await ownerSha256,
      maxFrameBytes: NATIVE_MPF_OWNER_DEFAULT_CAPS.maxFrameBytes,
      requestTimeoutMs: NATIVE_MPF_OWNER_DEFAULT_CAPS.requestTimeoutMs,
      nodeCacheBytes: NATIVE_MPF_OWNER_NODE_CACHE_BYTES,
      onChildSpawnForTests: (spawned) => {
        pid = spawned;
      },
    },
    root: NATIVE_MPF_EMPTY_ROOT,
  });
  let answered = 0;
  let open = 0;
  let mostOpen = 0;
  const gate = new Gate();
  const request = rpc.request.bind(rpc);
  rpc.request = async (...args) => {
    open += 1;
    mostOpen = Math.max(mostOpen, open);
    notify();
    try {
      await gate.pass();
      const frame = await request(...args);
      answered += 1;
      return frame;
    } finally {
      open -= 1;
      notify();
    }
  };
  return {
    rpc,
    pid,
    answered: () => answered,
    open: () => open,
    mostOpen: () => mostOpen,
    gate,
  };
};

/** The child answers a shutdown and exits at once, and Node may report the
 * exit before it reads the answer: `close` then rejects with this message,
 * though the child shut down. */
const EXITED_ON_SHUTDOWN = /^Native MPF owner exited: code=0,/;

/** Closes the builder; a child that exits cleanly on the shutdown it was
 * sent has closed. */
export const closeBuilder = (builder: TestBuilder): Promise<void> =>
  builder.rpc.close().catch((error: unknown) => {
    if (!(error instanceof Error && EXITED_ON_SHUTDOWN.test(error.message))) {
      throw error;
    }
  });

/** What a member keeps across a restart: its key, signer, database, blob
 * root and builder. */
export type Seat = {
  readonly peer: Peer;
  readonly signerIndex: number;
  readonly signer: DaSigner;
  /** How many signatures the signer made. */
  readonly signs: () => number;
  readonly url: string;
  readonly root: string;
  readonly builder: TestBuilder;
};

let nextSignerSeed = 1;

/** A seat with its own database and blob root, or with `place`'s. */
export const newSeat = async (
  peer: Peer,
  signerIndex: number,
  place?: { readonly url: string; readonly root: string },
): Promise<Seat> => {
  const signer = await loadDaSigner(
    `hex:${(nextSignerSeed++).toString(16).padStart(64, "0")}`,
  );
  let signs = 0;
  return {
    peer,
    signerIndex,
    signer: {
      ...signer,
      sign: (message) => {
        signs += 1;
        return signer.sign(message);
      },
    },
    signs: () => signs,
    url: place?.url ?? (await openHeldBlocksDatabase()),
    root: place?.root ?? (await blobRoot()),
    builder: await startTestBuilder(),
  };
};

/** A blob store that counts the blobs written to `pending/` and the reads
 * that found a blob's file, and the most blob files in memory at once:
 * being read, or read and not yet transferred to a check worker. */
export class CountingBlobStore extends DaBlobStore {
  readonly written = new Map<string, number>();
  readonly found = new Map<string, number>();
  #reading = 0;
  #read: Buffer[] = [];
  #mostInMemory = 0;

  get mostInMemory(): number {
    return this.#mostInMemory;
  }

  override async read(blobId: Uint8Array): Promise<Buffer | undefined> {
    this.#reading += 1;
    // A transferred buffer is empty here.
    this.#read = this.#read.filter((bytes) => bytes.byteLength > 0);
    this.#mostInMemory = Math.max(
      this.#mostInMemory,
      this.#reading + this.#read.length,
    );
    try {
      const bytes = await super.read(blobId);
      if (bytes !== undefined) {
        this.#read.push(bytes);
        count(this.found, blobId);
        notify();
      }
      return bytes;
    } finally {
      this.#reading -= 1;
    }
  }

  override async writePending(
    blobId: Uint8Array,
    bytes: Uint8Array,
  ): Promise<void> {
    await super.writePending(blobId, bytes);
    count(this.written, blobId);
    notify();
  }
}

/** Held blocks that count lookups per header hash, record the blobs each
 * finished `deleteUnheld` was given and each hold's result. A lookup's
 * answer waits for its gate. */
export class CountingHeldBlocks extends HeldBlocks {
  readonly lookups = new Map<string, number>();
  readonly unheld: string[] = [];
  readonly holds: { headerHash: string; kind: string }[] = [];
  readonly lookupGate = new Gate();

  override async hold(
    ...args: Parameters<HeldBlocks["hold"]>
  ): ReturnType<HeldBlocks["hold"]> {
    const result = await super.hold(...args);
    this.holds.push({ headerHash: hex(args[0].headerHash), kind: result.kind });
    notify();
    return result;
  }

  override async lookup(
    headerHash: Uint8Array,
  ): ReturnType<HeldBlocks["lookup"]> {
    count(this.lookups, headerHash);
    notify();
    const held = await super.lookup(headerHash);
    await this.lookupGate.pass();
    return held;
  }

  override async deleteUnheld(
    blobIds: readonly Uint8Array[],
    isNamed: (blobId: Buffer) => boolean,
  ): ReturnType<HeldBlocks["deleteUnheld"]> {
    const deleted = await super.deleteUnheld(blobIds, isNamed);
    this.unheld.push(...blobIds.map(hex));
    notify();
    return deleted;
  }
}

/** A member that counts the `blob-by-id` reads it serves, per blob. */
export class CountingMember extends CommitteeMember {
  readonly served = new Map<string, number>();

  override readBlob(blobId: Uint8Array): Promise<Buffer | undefined> {
    count(this.served, blobId);
    return super.readBlob(blobId);
  }
}

export type RunningMember = {
  readonly seat: Seat;
  readonly member: CountingMember;
  readonly held: CountingHeldBlocks;
  readonly blobs: DaBlobStore;
  readonly clock: ReturnType<typeof handClock>;
  /** What `onFailure` was called with. */
  readonly failures: Error[];
};

/** Starts a member on `seat` with a clock the test never moves. */
export const startMember = async (
  seat: Seat,
  registry: DaPeerRegistry,
  options: Partial<
    Pick<
      CommitteeMemberOptions,
      "blobs" | "builder" | "commitment" | "daParamsVerdict" | "alsoNamed"
    >
  > = {},
): Promise<RunningMember> => {
  const blobs = options.blobs ?? new CountingBlobStore(seat.root);
  const held = new CountingHeldBlocks(testPool(seat.url), blobs);
  const clock = handClock();
  const failures: Error[] = [];
  const member = new CountingMember({
    network: {
      privateKey: seat.peer.privateKey,
      registry,
      listenMultiaddrs: [`/ip4/127.0.0.1/tcp/${seat.peer.port.toString()}`],
      announceMultiaddrs: [seat.peer.address],
      clock: clock.clock,
    },
    deploymentFingerprint: FINGERPRINT,
    held,
    signer: seat.signer,
    signerIndex: seat.signerIndex,
    commitment: COMMITMENT,
    builder: seat.builder.rpc,
    inManifestWindow: () => true,
    daParamsVerdict: () => ({ kind: "match" }),
    onFailure: (error) => {
      failures.push(error);
      notify();
    },
    ...options,
    blobs,
  });
  await member.start();
  return { seat, member, held, blobs, clock, failures };
};

/** How the producer reaches a running member. */
export const reachable = ({ seat, member }: RunningMember) => ({
  peer: seat.peer,
  node: member.network!.node,
});

export type TestCommittee = {
  readonly seats: readonly Seat[];
  readonly members: readonly RunningMember[];
  readonly producer: TestProducer;
  /** Serves and announces every blob of `block` to every member, offers
   * `offered`, then publishes the block's manifest. */
  publish(block: TestBlock, offered?: readonly Buffer[]): Promise<void>;
  stop(): Promise<void>;
};

/**
 * Starts `size` members, highest signer index first so that each one's
 * dials find the others listening, and connects a producer to each as it
 * starts. libp2p refuses a sixth inbound connection from one host within a
 * second, and every peer here dials from 127.0.0.1: the producer's dial is a
 * member's first, so only a dial between members can be refused.
 * The producer floods what it publishes to every member it knows is
 * subscribed, and each member floods its attestation to the producer, so no
 * wait on the members' connections or mesh.
 */
export const startTestCommittee = async (
  size: number,
): Promise<TestCommittee> => {
  const peers: Peer[] = [];
  for (let index = 0; index < size; index += 1) {
    peers.push(await newPeer());
  }
  const producerPeer = await newPeer();
  const registry = registryOf(peers, [producerPeer]);
  const seats: Seat[] = [];
  for (const [index, peer] of peers.entries()) {
    seats.push(await newSeat(peer, index));
  }
  const producer = await startTestProducer(producerPeer);
  const members: RunningMember[] = [];
  for (const seat of [...seats].reverse()) {
    const member = await startMember(seat, registry);
    members.unshift(member);
    await producer.connect([reachable(member)]);
  }
  return {
    seats,
    members,
    producer,
    publish: (block, offered = []) =>
      publishBlock(producer, members, block, offered),
    stop: async () => {
      await producer.stop();
      await Promise.all(members.map(({ member }) => member.stop()));
      await Promise.all(seats.map(({ builder }) => closeBuilder(builder)));
    },
  };
};

export const publishBlock = async (
  producer: TestProducer,
  members: readonly RunningMember[],
  block: TestBlock,
  offered: readonly Buffer[] = [],
): Promise<void> => {
  producer.hold(block.blobs);
  producer.announce(members.map(reachable), block.blobs);
  if (offered.length > 0) {
    await producer.offer(offered);
  }
  await producer.manifest(block.header, block.blobs);
};

export type TestBlock = {
  readonly header: Buffer;
  readonly headerHash: Buffer;
  readonly blobs: readonly Buffer[];
};

export const blockOf = (
  header: Buffer,
  blobs: readonly Buffer[],
): TestBlock => ({
  header,
  headerHash: Buffer.from(blake2b(header, { dkLen: 28 })),
  blobs,
});

/** A block over `payload`'s members at `blockSlot`, cut every
 * `entriesPerBlob` entries. */
export const blockOverPayloadAt = async (
  payload: SDKDa.DaPayload,
  entriesPerBlob: number,
  blockSlot: bigint,
): Promise<TestBlock> => {
  const { header, blobs } = await blockOverPayload(payload, entriesPerBlob);
  return blockOf(encodeHeader({ ...header, blockSlot }), blobs);
};

/** The attestations the producer received for a header hash. */
export const attestationsOf = (
  producer: TestProducer,
  headerHash: Uint8Array,
): ReceivedAttestation[] =>
  producer.attestations.filter((attestation) =>
    Buffer.from(attestation.headerHash).equals(headerHash),
  );

/** Resolves with the attestations for `block` once there are `count`. */
export const untilAttested = async (
  producer: TestProducer,
  block: TestBlock,
  count: number,
): Promise<ReceivedAttestation[]> => {
  await until(() => attestationsOf(producer, block.headerHash).length >= count);
  return attestationsOf(producer, block.headerHash);
};

/** The attestations come from distinct seats, and each verifies under its
 * seat's key over the commitment the producer computes for `block`. */
export const expectValid = (
  seats: readonly Seat[],
  block: TestBlock,
  attestations: readonly ReceivedAttestation[],
): void => {
  const { commitment } = buildDaCommitmentV1({
    deploymentIdentity: COMMITMENT.deploymentIdentity,
    headerHash: hex(block.headerHash),
    blobs: block.blobs,
    geometry: COMMITMENT.responseGeometry,
  });
  expect(new Set(attestations.map((a) => a.signerIndex)).size).toBe(
    attestations.length,
  );
  for (const attestation of attestations) {
    const seat = seats.find((s) => s.signerIndex === attestation.signerIndex);
    expect(
      verifyDaSignatureWitness({
        publicKeyHex: seat!.signer.publicKeyHex,
        availabilityCommitment: commitment,
        witnessHex: hex(
          Buffer.concat([
            Buffer.from([attestation.signerIndex]),
            attestation.signature,
          ]),
        ),
      }),
    ).toBe(true);
  }
};
