import { DA_PEER_REMEMBERED_BLOB_IDS } from "@al-ft/midgard-core/da-blob";
import {
  type DaBlobRef,
  type decodeDaBlockProposal,
} from "@al-ft/midgard-core/da-messages";
import type { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import { requestScratchRoot } from "@al-ft/midgard-mpf-native";
import { blake2b } from "@noble/hashes/blake2.js";

import { BlockCheckRefusal, checkBlock } from "../da/block-check.js";
import type { DaParamsVerdict } from "../l1/da-params-verdict.js";
import {
  type MemberNetwork,
  startMemberNetwork,
} from "../net/member-network.js";
import { signDaAttestation } from "../signer.js";
import { heldBlockManifest } from "../store/held-block-manifest.js";
import { BlobAccounting } from "./accounting.js";
import { builtCheckWorkerEntry, CheckPool } from "./check-pool.js";
import {
  asError,
  type Commitment,
  type CommitteeMemberOptions,
  hex,
  type MemberNetworkSettings,
  type MemberRejections,
  resolveHeldBlockSignature,
} from "./committee-member.options.js";
import type { AccountedBlock } from "./producer-account.js";

export type {
  CommitteeMemberOptions,
  DaParamsVerdict,
  MemberNetworkSettings,
  MemberRejections,
};

/** A header hash is the blake2b-224 of the header's bytes. */
const HEADER_HASH_BYTES = 28;

/**
 * A committee member from a blob arriving to its attestation. It owns the
 * network, the check workers and the account of what it has not signed for;
 * it owns no timer and reads no clock. A fault of its own (a check or a
 * builder that fails other than by refusing, a store that throws) stops it
 * and is reported to `onFailure`.
 */
export class CommitteeMember {
  readonly #options: CommitteeMemberOptions;
  readonly #accounting: BlobAccounting;
  /** Blob ids a new connection is told of, oldest first. */
  readonly #announced = new Map<string, Buffer>();
  /** Commitments of the blocks waiting for the DA parameters. */
  readonly #commitments = new WeakMap<AccountedBlock, Commitment>();
  /** The header hash of the last attestation seen from each signer index. */
  readonly #lastAttestations = new Map<number, Buffer>();
  #rejections: MemberRejections = { count: 0, lastReason: undefined };
  #signedBlocks = 0;
  readonly #tasks = new Set<Promise<void>>();
  /** The end of the last block step queued. */
  #turns: Promise<void> = Promise.resolve();
  #pool: CheckPool | undefined;
  #network: MemberNetwork | undefined;
  #stopping: Promise<void> | undefined;

  constructor(options: CommitteeMemberOptions) {
    this.#options = options;
    this.#accounting = new BlobAccounting({
      want: (blobId, order) => {
        this.#network!.want(blobId, order);
      },
      unwant: (blobId) => {
        this.#network!.unwant(blobId);
      },
      complete: (block) => {
        this.#inTurn(() => this.#complete(block));
      },
      release: (blobIds) => {
        this.#run(this.#release(blobIds));
      },
      rejected: (_block, reason) => {
        this.#rejections = {
          count: this.#rejections.count + 1,
          lastReason: reason,
        };
      },
    });
  }

  /** The member's libp2p network, once started. */
  get network(): MemberNetwork | undefined {
    return this.#network;
  }

  /** Finishes what a stop left in `pending/`, then starts the check
   * workers and the network. Memory starts empty. */
  async start(): Promise<void> {
    const options = this.#options;
    await options.held.recoverPending();
    try {
      this.#pool = new CheckPool(
        options.checkWorkerEntry ?? builtCheckWorkerEntry(),
        (error) => {
          this.#fail(error);
        },
      );
      options.builder.setFailureHandler((error) => {
        this.#fail(error);
      });
      this.#network = await startMemberNetwork({
        ...options.network,
        deploymentFingerprint: options.deploymentFingerprint,
        inManifestWindow: (time) => options.manifestSlot(time) !== undefined,
        heldBlobIds: () => [...this.#announced.values()],
        readBlob: (blobId) => this.readBlob(blobId),
        readManifest: (headerHash) => this.readManifest(headerHash),
        onBlob: (blobId, blob) => {
          this.#onBlob(blobId, blob);
        },
        onOffer: (offer, producer) => {
          // Gossip can deliver an offer after its block was signed. Avoid
          // fetching another pending copy. A manifest still checks the file
          // even if the announcement outlived it.
          this.#accounting.offer(
            producer,
            offer.blobs.filter(
              ({ blobId }) => !this.#announced.has(hex(blobId)),
            ),
          );
        },
        onManifest: (manifest, producer) => {
          this.#onManifest(manifest, producer);
        },
        onAttestation: (attestation) => {
          this.#lastAttestations.set(
            attestation.signerIndex,
            Buffer.from(attestation.headerHash),
          );
        },
      });
    } catch (error) {
      await this.stop();
      throw error;
    }
  }

  /** Stops the network and the check workers, and waits for the work in
   * flight to end. */
  stop(): Promise<void> {
    this.#stopping ??= (async () => {
      await this.#network?.stop();
      await this.#pool?.close();
      await Promise.allSettled([...this.#tasks]);
    })();
    return this.#stopping;
  }

  /** Whether the member keeps the blob's file, for the deleting rule: an
   * offer or a block in memory names it, until that block's hold has
   * returned, or it is an unsigned blob the member holds, or `alsoNamed`
   * names it. A bad blob is not named. */
  readonly isNamed = (blobId: Uint8Array): boolean =>
    this.#accounting.isNamed(blobId) ||
    (this.#options.alsoNamed?.(blobId) ?? false);

  /** The header hash of the last attestation seen on the topic from each
   * signer index. */
  get lastAttestations(): ReadonlyMap<number, Buffer> {
    return this.#lastAttestations;
  }

  get rejections(): MemberRejections {
    return this.#rejections;
  }

  /** The blocks the member stored with its signature since it started. */
  get signedBlocks(): number {
    return this.#signedBlocks;
  }

  /** Queues `step` after the block steps queued before it, with the check
   * workers' commitment builder; a step that throws stops the member as
   * its own faults do. Backfill's commitments and holds run here, so one
   * block's files at most are in memory. */
  runBlockStep(
    step: (pool: Pick<CheckPool, "commitment">) => Promise<void>,
  ): void {
    this.#inTurn(() => step(this.#pool!));
  }

  /** The DA parameters match again: the blocks waiting for that are held
   * and signed, oldest manifest first. */
  readonly onMatch = (): void => {
    for (const block of this.#accounting.resume()) {
      this.#inTurn(() => this.#hold(block, this.#commitments.get(block)!));
    }
  };

  /** The follower's prune boundary moved: blocks at or below it can no
   * longer land and leave memory. */
  prunedThrough(boundary: bigint): void {
    this.#accounting.prunedThrough(boundary);
  }

  /** A blob from `pending/` or the store, matching its id. */
  readBlob(blobId: Uint8Array): Promise<Buffer | undefined> {
    return this.#options.blobs.read(blobId);
  }

  /** The manifest of a block in memory as it was received, or one rebuilt
   * from a held block's row. Not a rejected block's. */
  async readManifest(headerHash: Uint8Array): Promise<Buffer | undefined> {
    const block = this.#accounting.block(headerHash);
    if (block !== undefined && block.state !== "rejected") {
      return Buffer.from(block.manifest);
    }
    const held = await this.#options.held.lookup(headerHash);
    return held === undefined
      ? undefined
      : heldBlockManifest(this.#options.deploymentFingerprint, held);
  }

  #onManifest(
    manifest: ReturnType<typeof decodeDaBlockProposal>,
    producer: string,
  ): void {
    const headerHash = Buffer.from(
      blake2b(manifest.header, { dkLen: HEADER_HASH_BYTES }),
    );
    const blockSlot = this.#options.manifestSlot(manifest.blockTimeMs);
    if (blockSlot === undefined) {
      return;
    }
    if (this.#accounting.block(headerHash) !== undefined) {
      this.#accounting.updateBlockTime(
        headerHash,
        manifest.manifestBytes,
        manifest.blockTimeMs,
        blockSlot,
      );
      return;
    }
    const block = this.#accounting.open(producer, {
      headerHash,
      header: manifest.header,
      blockSlot,
      blobs: manifest.blobs,
      manifest: manifest.manifestBytes,
      blockTimeMs: manifest.blockTimeMs,
    });
    if (block !== undefined) {
      this.#inTurn(() => this.#open(block));
    }
  }

  /** A held block's stored signature is published again (or re-signed if an
   * unlanded block is retried with a new `blockTimeMs`); otherwise the block
   * collects, starting from the blob files the member has, and the step ends
   * with their checks. */
  async #open(block: AccountedBlock): Promise<void> {
    const { held, blobs } = this.#options;
    const row = await held.lookup(block.headerHash);
    if (block.state !== "opening") {
      return;
    }
    if (row !== undefined) {
      this.#accounting.drop(block);
      const resolved = await resolveHeldBlockSignature(
        this.#options,
        block,
        row,
      );
      if (resolved.resigned) this.#signedBlocks += 1;
      if (this.#stopping === undefined && resolved.signature !== null) {
        await this.#publish(block.headerHash, resolved.signature);
      }
      return;
    }
    // A file gone since (retention unlinks one no row and no block names)
    // is a blob the member does not hold: it is wanted from peers.
    const files: (DaBlobRef & { bytes: Buffer })[] = [];
    for (const blobId of this.#accounting.unheldOf(block)) {
      const bytes = await blobs.read(blobId);
      if (bytes !== undefined) {
        files.push({ blobId, byteLength: bytes.length, bytes });
      }
    }
    if (this.#stopping !== undefined) {
      return;
    }
    await Promise.all(
      this.#accounting
        .collect(block, files)
        .map(({ blobId, bytes }) => this.#check(blobId, bytes)),
    );
  }

  #onBlob(blobId: Buffer, blob: Buffer): void {
    if (!this.#accounting.arrived(blobId, blob.length)) {
      this.#network!.checked(blobId);
      return;
    }
    this.#run(
      (async () => {
        await this.#options.blobs.writePending(blobId, blob);
        if (this.#stopping !== undefined) {
          return;
        }
        this.#announce(blobId);
        this.#network!.written(blobId);
        await this.#check(blobId, blob);
        this.#network!.checked(blobId);
      })(),
    );
  }

  /** Runs the per-blob checks on a worker. `bytes` go to the worker. */
  async #check(blobId: Uint8Array, bytes: Uint8Array): Promise<void> {
    const leaves = await this.#pool!.checkBlob(bytes);
    if (this.#stopping === undefined) {
      this.#accounting.checked(blobId, leaves);
    }
  }

  /** The native trie builder uses the checked leaves while a worker builds
   * the commitment from the files. Wait for both before releasing the turn,
   * even on a refused header. Only a successful pair can reach the signer. */
  async #complete(block: AccountedBlock): Promise<void> {
    const [roots, made] = await Promise.allSettled([
      checkBlock(block.header, this.#accounting.leavesOf(block), (payload) =>
        requestScratchRoot(this.#options.builder, payload),
      ),
      this.#buildCommitment(block),
    ]);
    if (made.status === "rejected") throw made.reason;
    if (roots.status === "rejected") {
      const error: unknown = roots.reason;
      if (!(error instanceof BlockCheckRefusal)) throw error;
      this.#rejections = {
        count: this.#rejections.count + 1,
        lastReason: error.reasonCode,
      };
      this.#accounting.reject(block);
      return;
    }
    if (this.#stopping !== undefined || made.value === undefined) return;
    if (this.#options.daParamsVerdict().kind !== "match") {
      this.#commitments.set(block, made.value);
      this.#accounting.wait(block);
      return;
    }
    await this.#hold(block, made.value);
  }

  async #buildCommitment(
    block: AccountedBlock,
  ): Promise<Commitment | undefined> {
    const { blobs, commitment } = this.#options;
    const files = await Promise.all(
      block.blobs.map((ref) => this.#file(blobs, ref)),
    );
    if (this.#stopping !== undefined) return undefined;
    return this.#pool!.commitment({
      deploymentIdentity: commitment.deploymentIdentity,
      headerHash: hex(block.headerHash),
      blobs: files,
      geometry: commitment.responseGeometry,
    });
  }

  /** A complete block's blob file. Its blocks name it until they leave, so
   * the deleting rule keeps it: a file missing here is a fault. */
  async #file(blobs: DaBlobStore, ref: DaBlobRef): Promise<Buffer> {
    const bytes = await blobs.read(ref.blobId);
    if (bytes === undefined) {
      throw new Error(`blob ${hex(ref.blobId)} of a complete block is gone`);
    }
    return bytes;
  }

  async #hold(block: AccountedBlock, made: Commitment): Promise<void> {
    const { held, signer, signerIndex } = this.#options;
    const result = await held.hold(
      {
        headerHash: block.headerHash,
        header: block.header,
        commitment: made.cbor,
        blockSlot: block.blockSlot,
        blobs: block.blobs,
      },
      {
        kind: "sign",
        blockTimeMs: block.blockTimeMs,
        sign: () =>
          Promise.resolve(
            // The witness is the signer index byte, then the signature.
            Buffer.from(
              signDaAttestation({
                signer,
                signerIndex,
                availabilityCommitment: made.commitment,
                blockTimeMs: block.blockTimeMs,
              }),
              "hex",
            ).subarray(1),
          ),
      },
    );
    if (result.kind === "held") this.#signedBlocks += 1;
    if (this.#stopping !== undefined) {
      return;
    }
    if (result.kind === "held" || result.kind === "already_held") {
      this.#accounting.held(block);
      for (const ref of block.blobs) {
        this.#announce(ref.blobId);
      }
      if (result.signature !== null) {
        await this.#publish(block.headerHash, result.signature);
      }
    } else {
      this.#accounting.drop(block);
    }
  }

  /** The released blobs' files go by the deleting rule, and new connections
   * are no longer told of those deleted. */
  async #release(blobIds: readonly Buffer[]): Promise<void> {
    const deleted = await this.#options.held.deleteUnheld(
      blobIds,
      this.isNamed,
    );
    for (const blobId of deleted) {
      this.#announced.delete(hex(blobId));
    }
  }

  async #publish(headerHash: Buffer, signature: Buffer): Promise<void> {
    await this.#network!.publishAttestation({
      headerHash,
      signerIndex: this.#options.signerIndex,
      signature,
    });
  }

  /** Remembers a held blob for new connections, newest last, as many as a
   * peer remembers. */
  #announce(blobId: Uint8Array): void {
    const key = hex(blobId);
    this.#announced.delete(key);
    this.#announced.set(key, Buffer.from(blobId));
    if (this.#announced.size > DA_PEER_REMEMBERED_BLOB_IDS) {
      const [oldest] = this.#announced.keys();
      this.#announced.delete(oldest!);
    }
  }

  /**
   * Runs a block's step once the steps queued before it have ended: its
   * opening, with the checks of the blobs it takes from files, or its
   * completion, from the per-header check to the hold. So the files of one
   * block at most are in memory, and its trie requests alone are in flight,
   * however many blocks name the same blobs. A block waiting for blobs from
   * the network holds no step.
   */
  #inTurn(step: () => Promise<void>): void {
    const turn = this.#turns.then(() =>
      this.#stopping === undefined ? step() : undefined,
    );
    this.#turns = turn.catch(() => undefined);
    this.#run(turn);
  }

  #run(work: Promise<unknown>): void {
    const task: Promise<void> = work
      .then(
        () => undefined,
        (error: unknown) => {
          this.#fail(asError(error));
        },
      )
      .finally(() => {
        this.#tasks.delete(task);
      });
    this.#tasks.add(task);
  }

  #fail(error: Error): void {
    if (this.#stopping !== undefined) {
      return;
    }
    void this.stop().then(() => {
      this.#options.onFailure(error);
    });
  }
}
