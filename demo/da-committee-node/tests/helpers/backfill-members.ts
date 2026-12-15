// A committee member on a follower's database, with its landing comparison
// and backfill, and blocks that land on that follower's chain.
import { randomBytes } from "node:crypto";

import { daBlobId } from "@al-ft/midgard-core/da-blob";
import { buildDaCommitmentV1 } from "@al-ft/midgard-core/da-commitment";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { Data as LucidData } from "@lucid-evolution/lucid";
import { expect, onTestFinished } from "vitest";

import type { DaPeerRegistry } from "../../src/da/libp2p/DaPeerRegistry.js";
import { LandingComparison } from "../../src/l1/landing.js";
import { Backfill, type BackfillOptions } from "../../src/member/backfill.js";
import type { CommitteeMember } from "../../src/member/committee-member.js";
import type { MemberNetwork } from "../../src/net/member-network.js";
import { AT_TIP, openLandingChain } from "../l1-follower/landing-chain.js";
import {
  nodeDatum,
  queueOutput,
  SIM_K,
  simHeader,
} from "../l1-follower/queue-sim-traffic.js";
import {
  closeBuilder,
  COMMITMENT,
  type CountingBlobStore,
  newSeat,
  type RunningMember,
  type Seat,
  startMember,
  type TestBlock,
} from "./committee-members.js";
import type { TestBlob } from "./held-blocks.js";
import { until } from "./member-network-waits.js";
import { hex, type Peer } from "./member-networks.js";

export type LandingChain = Awaited<ReturnType<typeof openLandingChain>>;

/** A block that lands: its header as the queue and a manifest carry it, its
 * blobs, and the commitment the member must hold it with. */
export type LandingBlock = {
  readonly header: SDK.Header;
  readonly headerBytes: Buffer;
  readonly headerHash: Buffer;
  readonly blobs: readonly Buffer[];
  /** The commitment's CBOR. */
  readonly commitment: Buffer;
  /** `commitment_hash_v1`, lowercase hex: the node row's `da_commitment`. */
  readonly daCommitment: string;
};

export const landingBlockOf = (
  header: SDK.Header,
  blobs: readonly Buffer[],
): LandingBlock => {
  const headerHash = SDKStateQueue.stateQueueHeaderHash(header);
  const built = buildDaCommitmentV1({
    deploymentIdentity: COMMITMENT.deploymentIdentity,
    headerHash,
    blobs,
    geometry: COMMITMENT.responseGeometry,
  });
  return {
    header,
    headerBytes: SDK.encodeHeaderCbor(header),
    headerHash: Buffer.from(headerHash, "hex"),
    blobs,
    commitment: built.cbor,
    daCommitment: built.hash.toString("hex"),
  };
};

/** Blobs as the held-blocks helpers take them. */
export const testBlobsOf = (blobs: readonly Buffer[]): TestBlob[] =>
  blobs.map((bytes) => ({ id: daBlobId(bytes), bytes }));

/** The header numbered `nonce`, whose `block_slot` is `nonce`. */
export const headerAt = (nonce: number): SDK.Header =>
  simHeader(nonce, "00".repeat(28), 1_600_000_000_000 + nonce);

/** A block of `count` random blobs of `size` bytes under the header
 * numbered `nonce`. Backfill checks no blob's contents: the commitment that
 * landed is the check. */
export const randomLandingBlock = (
  nonce: number,
  count = 1,
  size = 4_096,
): LandingBlock =>
  landingBlockOf(
    headerAt(nonce),
    Array.from({ length: count }, () => randomBytes(size)),
  );

/** A member test block, as it lands. */
export const landingOf = (block: TestBlock): LandingBlock =>
  landingBlockOf(LucidData.from(hex(block.header), SDK.Header), [
    ...block.blobs,
  ]);

/** The node output that lands `block`. */
export const nodeOf = (block: LandingBlock) =>
  queueOutput(
    `${SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX}${hex(block.headerHash)}`,
    nodeDatum(block.header, block.daCommitment, null),
  );

/** Moves the follower's prune boundary past every row landed so far. */
export const finalize = async (chain: LandingChain): Promise<void> => {
  for (let block = 0; block <= SIM_K; block += 1) {
    await chain.forward([]);
  }
  await chain.prune();
};

export type BackfillMember = Omit<RunningMember, "blobs"> & {
  readonly blobs: CountingBlobStore;
  readonly landing: LandingComparison;
  readonly backfill: Backfill;
  /** The member's tick: the comparison's step, then backfill's. */
  tick(): Promise<void>;
  /** Stops the member, then backfill. */
  stop(): Promise<void>;
};

/** A seat on the chain's database and blob root; its builder is closed
 * after the test. */
export const seatOn = async (
  chain: LandingChain,
  peer: Peer,
  signerIndex = 0,
): Promise<Seat> => {
  const seat = await newSeat(peer, signerIndex, {
    url: chain.url,
    root: chain.blobs.root,
  });
  onTestFinished(() => closeBuilder(seat.builder));
  return seat;
};

/**
 * Starts a member on `seat`, whose database is `chain`'s, with a landing
 * comparison over the chain's follower and backfill. Starting it again on
 * the same seat is a restart. Stopped after the test.
 */
export const startBackfillMember = async (
  seat: Seat,
  registry: DaPeerRegistry,
  chain: LandingChain,
  options: Omit<NonNullable<Parameters<typeof startMember>[2]>, "blobs"> = {},
  /** What backfill gets of the member's network and member, to watch what
   * it asks of them. */
  seen: {
    readonly network?: (network: MemberNetwork) => BackfillOptions["network"];
    readonly member?: (member: CommitteeMember) => BackfillOptions["member"];
  } = {},
): Promise<BackfillMember> => {
  // The member starts before backfill, which needs its network.
  const late: { backfill?: Backfill } = {};
  const running = await startMember(seat, registry, {
    ...options,
    alsoNamed: (blobId) => late.backfill?.isNamed(blobId) ?? false,
  });
  const landing = new LandingComparison(chain.reads);
  const network = running.member.network!;
  const started = new Backfill({
    landing,
    held: running.held,
    blobs: running.blobs,
    network: seen.network?.(network) ?? network,
    member: seen.member?.(running.member) ?? running.member,
    commitment: COMMITMENT,
  });
  late.backfill = started;
  const stop = async () => {
    await running.member.stop();
    await started.stop();
  };
  onTestFinished(stop);
  return {
    ...running,
    // `startMember` counts with this store unless it is given another.
    blobs: running.blobs as CountingBlobStore,
    landing,
    backfill: started,
    tick: async () => {
      await landing.step(AT_TIP);
      await started.step();
    },
    stop,
  };
};

/** Whether `block`'s header is on the member's wanted list. */
export const isWanted = (
  member: BackfillMember,
  block: LandingBlock,
): boolean =>
  member.landing
    .oldestWanted(Number.POSITIVE_INFINITY)
    .some((wanted) => wanted.headerHash === hex(block.headerHash));

/** Resolves once a hold of `block` returned and its header left the wanted
 * list; expects the row to carry the commitment that landed. */
export const untilHeld = async (
  member: BackfillMember,
  block: LandingBlock,
): Promise<void> => {
  await until(
    () =>
      member.held.holds.some(
        (hold) =>
          hold.headerHash === hex(block.headerHash) &&
          (hold.kind === "held" || hold.kind === "already_held"),
      ) && !isWanted(member, block),
  );
  const held = await member.held.lookup(block.headerHash);
  expect(held?.commitment.equals(block.commitment)).toBe(true);
};
