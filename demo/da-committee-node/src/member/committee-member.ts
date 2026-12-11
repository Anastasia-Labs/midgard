import { DA_PEER_REMEMBERED_BLOB_IDS } from "@al-ft/midgard-core/da-blob";
import type { DaCommitmentV1 } from "@al-ft/midgard-core/da-commitment";
import {
  type DaBlobRef,
  type DaBlockManifest,
  encodeDaBlockManifest,
} from "@al-ft/midgard-core/da-messages";
import type { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import {
  type NativeChildRpc,
  requestScratchRoot,
} from "@al-ft/midgard-mpf-native";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Data as LucidData } from "@lucid-evolution/lucid";
import { blake2b } from "@noble/hashes/blake2.js";

import { BlockCheckRefusal, checkBlock } from "../da/block-check.js";
import {
  type MemberBlobOptions,
  type MemberGossipOptions,
  type MemberNetwork,
  type MemberNetworkOptions,
  startMemberNetwork,
} from "../net/member-network.js";
import type { DaAvailabilityCommitmentAuthority } from "../peer/signatures.js";
import { type DaSigner, signDaAttestation } from "../signer.js";
import type { HeldBlocks } from "../store/held-blocks.js";
import { BlobAccounting } from "./accounting.js";
import { builtCheckWorkerEntry, CheckPool } from "./check-pool.js";
import type { AccountedBlock } from "./producer-account.js";

/** A header hash is the blake2b-224 of the header's bytes. */
const HEADER_HASH_BYTES = 28;

/** Whether the DA parameters on L1 are the ones the member signs under. */
export type DaParamsVerdict =
  | { readonly kind: "match" }
  | { readonly kind: "mismatch"; readonly reason: string }
  | { readonly kind: "unread"; readonly reason: string };

/** The member's libp2p node: its key, the registry, its addresses and,
 * for the network's own timer only, a clock. */
export type MemberNetworkSettings = Omit<
  MemberNetworkOptions,
  keyof MemberGossipOptions | keyof MemberBlobOptions | "deploymentFingerprint"
>;

export interface CommitteeMemberOptions {
  readonly network: MemberNetworkSettings;
  readonly deploymentFingerprint: string;
  readonly held: HeldBlocks;
  readonly blobs: DaBlobStore;
  readonly signer: DaSigner;
  readonly signerIndex: number;
  /** The deployment identity and response geometry of the commitment. */
  readonly commitment: DaAvailabilityCommitmentAuthority;
  /** The native trie builder for the per-header check. The member sets its
   * failure handler; the caller closes it. */
  readonly builder: NativeChildRpc;
  /** Whether the manifest window holds a header. */
  readonly inManifestWindow: (header: Uint8Array) => boolean;
  readonly daParamsVerdict: () => DaParamsVerdict;
  /** Called once, after the member stopped on a fault of its own. */
  readonly onFailure: (error: Error) => void;
  /** The check worker's entry; the package's built one by default. */
  readonly checkWorkerEntry?: URL;
}

type Commitment = {
  readonly commitment: DaCommitmentV1;
  readonly cbor: Buffer;
};

const hex = (bytes: Uint8Array): string => Buffer.from(bytes).toString("hex");

const asError = (error: unknown): Error =>
  error instanceof Error ? error : new Error(String(error));

/** The header's `block_slot`, or `undefined` for bytes that are no
 * header. */
const blockSlotOf = (header: Uint8Array): bigint | undefined => {
  try {
    return LucidData.from(hex(header), SDK.Header).blockSlot;
  } catch {
    return undefined;
  }
};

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
        inManifestWindow: options.inManifestWindow,
        heldBlobIds: () => [...this.#announced.values()],
        readBlob: (blobId) => this.readBlob(blobId),
        readManifest: (headerHash) => this.readManifest(headerHash),
        onBlob: (blobId, blob) => {
          this.#onBlob(blobId, blob);
        },
        onOffer: (offer, producer) => {
          this.#accounting.offer(producer, offer.blobs);
        },
        onManifest: (manifest, bytes, producer) => {
          this.#onManifest(manifest, bytes, producer);
        },
        onAttestation: () => undefined,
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
   * returned, or it is an unsigned blob the member holds. A bad blob is not
   * named. */
  readonly isNamed = (blobId: Uint8Array): boolean =>
    this.#accounting.isNamed(blobId);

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
      : encodeDaBlockManifest({
          deploymentFingerprint: Buffer.from(
            this.#options.deploymentFingerprint,
            "hex",
          ),
          header: held.header,
          blobs: held.blobs,
        });
  }

  #onManifest(
    manifest: DaBlockManifest,
    bytes: Uint8Array,
    producer: string,
  ): void {
    const headerHash = Buffer.from(
      blake2b(manifest.header, { dkLen: HEADER_HASH_BYTES }),
    );
    if (this.#accounting.block(headerHash) !== undefined) {
      return;
    }
    const blockSlot = blockSlotOf(manifest.header);
    if (blockSlot === undefined) {
      return;
    }
    const block = this.#accounting.open(producer, {
      headerHash,
      header: manifest.header,
      blockSlot,
      blobs: manifest.blobs,
      manifest: bytes,
    });
    if (block !== undefined) {
      this.#inTurn(() => this.#open(block));
    }
  }

  /** A held block's stored signature is published again; otherwise the
   * block collects, starting from the blob files the member has, and the
   * step ends with their checks. */
  async #open(block: AccountedBlock): Promise<void> {
    const { held, blobs } = this.#options;
    const row = await held.lookup(block.headerHash);
    if (block.state !== "opening") {
      return;
    }
    if (row !== undefined) {
      this.#accounting.drop(block);
      if (row.signature !== null) {
        await this.#publish(block.headerHash, row.signature);
      }
      return;
    }
    // A file gone since (retention unlinks one no row and no block names)
    // is a blob the member does not hold: it is wanted from peers.
    const files = new Map<string, Buffer>();
    for (const blobId of this.#accounting.unheldOf(block)) {
      const bytes = await blobs.read(blobId);
      if (bytes !== undefined) {
        files.set(hex(blobId), bytes);
      }
    }
    if (this.#stopping !== undefined) {
      return;
    }
    const onFile = [...files].map(([key, bytes]) => ({
      blobId: Buffer.from(key, "hex"),
      byteLength: bytes.length,
    }));
    await Promise.all(
      this.#accounting
        .collect(block, onFile)
        .map((ref) => this.#check(ref.blobId, files.get(hex(ref.blobId))!)),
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

  /** Every blob of the block passed: the per-header check, the commitment
   * over the files in manifest order, then the hold once the DA parameters
   * match. */
  async #complete(block: AccountedBlock): Promise<void> {
    const { builder, blobs, commitment } = this.#options;
    try {
      await checkBlock(
        block.header,
        this.#accounting.leavesOf(block),
        (payload) => requestScratchRoot(builder, payload),
      );
    } catch (error) {
      if (!(error instanceof BlockCheckRefusal)) {
        throw error;
      }
      this.#accounting.reject(block);
      return;
    }
    const files = await Promise.all(
      block.blobs.map((ref) => this.#file(blobs, ref)),
    );
    if (this.#stopping !== undefined) {
      return;
    }
    const made = await this.#pool!.commitment({
      deploymentIdentity: commitment.deploymentIdentity,
      headerHash: hex(block.headerHash),
      blobs: files,
      geometry: commitment.responseGeometry,
    });
    if (this.#stopping !== undefined) {
      return;
    }
    if (this.#options.daParamsVerdict().kind !== "match") {
      this.#commitments.set(block, made);
      this.#accounting.wait(block);
      return;
    }
    await this.#hold(block, made);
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
        sign: () =>
          Promise.resolve(
            // The witness is the signer index byte, then the signature.
            Buffer.from(
              signDaAttestation({
                signer,
                signerIndex,
                availabilityCommitment: made.commitment,
              }),
              "hex",
            ).subarray(1),
          ),
      },
    );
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
