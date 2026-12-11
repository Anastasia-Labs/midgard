import { midgardBlake2b256 } from "@al-ft/midgard-core/codec/hash";
import {
  DA_BACKFILL_MAX_IN_FLIGHT,
  DA_WANTED_HEADERS_MAX,
} from "@al-ft/midgard-core/da-blob";

import type { QueueRowState } from "../l1/landing.js";
import type { ManifestRequestResult } from "../net/member-network.js";
import type { Attempt, BackfillOptions, Fetch } from "./backfill.state.js";
import type { CheckPool } from "./check-pool.js";
import { blockSlotOf, hex } from "./committee-member.options.js";

export type { BackfillOptions };

/**
 * Backfill fetches and holds the blocks that landed and that the member does
 * not hold with the landed commitment: the landing comparison's wanted list.
 * It owns no timer and reads no clock. Each `step`, on the member's tick
 * after the comparison's, works on the oldest wanted headers whose queue row
 * is unspent, `DA_BACKFILL_MAX_IN_FLIGHT` at most; a header with no row
 * leaves the list, one whose rows are all spent waits on it.
 *
 * A header with no manifest in use asks one connected peer for it, the next
 * in a fixed order on each step. The blobs of the manifest with no file are
 * wanted; each that arrives is written to `pending/`. Once each has a file,
 * the commitment over them in manifest order is built on the member's chain
 * of block steps and, if its hash is the row's `da_commitment`, the block is
 * held. A manifest fails when a blob's length is not the one it says, its
 * commitment does not match, or no peer is left to ask for one of its
 * blobs; slow is not failed. A header the member holds under another
 * commitment is replaced once its row is final.
 *
 * Backfill names every blob of the manifests it took, until the hold returns
 * or another manifest or the end of the fetch replaces it; then the files of
 * the blobs nothing else names are deleted.
 */
export class Backfill {
  readonly #options: BackfillOptions;
  readonly #fetches = new Map<string, Fetch>();
  /** How many of the manifests taken name each blob, by id in hex. */
  readonly #named = new Map<string, number>();
  readonly #tasks = new Set<Promise<void>>();
  #failure: Error | undefined;
  #stopped = false;

  constructor(options: BackfillOptions) {
    this.#options = options;
    options.network.receiveLanded({
      onBlob: (blobId, blob) => {
        this.#arrived(blobId, blob);
      },
      onFile: (blobId) => {
        this.#present(hex(blobId));
      },
      onOutOfPeers: (blobId) => {
        this.#outOfPeers(hex(blobId));
      },
    });
  }

  /** Whether backfill keeps the blob's file. */
  readonly isNamed = (blobId: Uint8Array): boolean =>
    this.#named.has(hex(blobId));

  /** One step. The caller runs one at a time. It throws what failed in the
   * work an earlier step started, a store that threw. */
  async step(): Promise<void> {
    if (this.#failure !== undefined) {
      throw this.#failure;
    }
    const { landing } = this.#options;
    const worked = new Set<string>();
    for (const { headerHash } of landing.oldestWanted(DA_WANTED_HEADERS_MAX)) {
      if (worked.size >= DA_BACKFILL_MAX_IN_FLIGHT || this.#stopped) {
        break;
      }
      const row = await landing.queueRow(headerHash);
      if (row.kind === "none") {
        landing.removeWanted(headerHash);
      } else if (row.kind === "unspent") {
        worked.add(headerHash);
        await this.#work(headerHash, row);
      }
    }
    for (const fetch of [...this.#fetches.values()]) {
      if (!worked.has(fetch.key)) {
        this.#end(fetch);
      }
    }
  }

  /** Takes no more answers, and waits for the work in flight. */
  async stop(): Promise<void> {
    this.#stopped = true;
    while (this.#tasks.size > 0) {
      await Promise.allSettled([...this.#tasks]);
    }
  }

  async #work(
    key: string,
    row: Extract<QueueRowState, { kind: "unspent" }>,
  ): Promise<void> {
    let fetch = this.#fetches.get(key);
    if (fetch !== undefined && !fetch.daCommitment.equals(row.daCommitment)) {
      this.#end(fetch);
      fetch = undefined;
    }
    if (fetch === undefined) {
      fetch = {
        headerHash: Buffer.from(key, "hex"),
        key,
        daCommitment: row.daCommitment,
        replace: false,
        lastPeer: undefined,
        attempt: undefined,
        lies: [],
        ended: false,
      };
      this.#fetches.set(key, fetch);
    }
    if (fetch.attempt !== undefined && fetch.attempt.failed === undefined) {
      return;
    }
    const standing = await this.#options.held.lookup(fetch.headerHash);
    if (fetch.ended) {
      return;
    }
    fetch.replace = standing !== undefined;
    if (standing !== undefined) {
      if (midgardBlake2b256([standing.commitment]).equals(fetch.daCommitment)) {
        this.#options.landing.removeWanted(key);
        this.#end(fetch);
        return;
      }
      if (!row.final) {
        return;
      }
    }
    this.#askNext(fetch);
  }

  /** Asks the first connected peer after the one asked last, in the fixed
   * order, that has a free place. */
  #askNext(fetch: Fetch): void {
    const { network } = this.#options;
    const peers = network.connectedPeers();
    const last = fetch.lastPeer;
    const first =
      last === undefined
        ? 0
        : Math.max(
            0,
            peers.findIndex((peer) => peer > last),
          );
    for (let offset = 0; offset < peers.length; offset += 1) {
      const peer = peers[(first + offset) % peers.length]!;
      const answer = network.requestManifest(peer, fetch.headerHash);
      if (answer !== undefined) {
        fetch.lastPeer = peer;
        this.#run(
          answer.then((result) => {
            this.#answered(fetch, result);
          }),
        );
        return;
      }
    }
  }

  /** A manifest answer. One that comes while a manifest is in use is not
   * needed; one that did not find a manifest has failed, and the next peer
   * is asked on the next step. */
  #answered(fetch: Fetch, result: ManifestRequestResult): void {
    const current = fetch.attempt;
    if (
      fetch.ended ||
      this.#stopped ||
      result.status !== "found" ||
      (current !== undefined && current.failed === undefined)
    ) {
      return;
    }
    if (current?.bytes.equals(result.bytes)) {
      if (current.failed === "out_of_peers") {
        current.failed = undefined;
        for (const key of current.missing) {
          this.#options.network.tryAgain(Buffer.from(key, "hex"));
        }
      }
      return;
    }
    const blockSlot = blockSlotOf(result.manifest.header);
    if (
      blockSlot === undefined ||
      fetch.lies.some((lie) => lie.equals(result.bytes))
    ) {
      return;
    }
    const { blobs } = result.manifest;
    const attempt: Attempt = {
      bytes: result.bytes,
      header: Buffer.from(result.manifest.header),
      blockSlot,
      blobs,
      lengths: new Map(blobs.map((ref) => [hex(ref.blobId), ref.byteLength])),
      missing: new Set(blobs.map((ref) => hex(ref.blobId))),
      failed: undefined,
      committing: false,
    };
    // Named before anything is read, so no delete takes a file it finds.
    for (const key of attempt.lengths.keys()) {
      this.#named.set(key, (this.#named.get(key) ?? 0) + 1);
    }
    fetch.attempt = attempt;
    if (current !== undefined && !current.committing) {
      this.#release(current);
    }
    this.#run(this.#collect(fetch, attempt));
  }

  /** Finds the blobs that have a file, one at a time, and wants the
   * others. */
  async #collect(fetch: Fetch, attempt: Attempt): Promise<void> {
    for (const ref of attempt.blobs) {
      if (fetch.attempt !== attempt || attempt.failed === "lie") {
        return;
      }
      const bytes = await this.#options.blobs.read(ref.blobId);
      if (bytes === undefined) {
        this.#options.network.wantLanded(ref.blobId);
      } else if (bytes.length !== ref.byteLength) {
        this.#lie(fetch, attempt);
      } else {
        this.#present(hex(ref.blobId));
      }
    }
  }

  /** A whole copy of a blob backfill wanted. A manifest that says another
   * length for it has failed. */
  #arrived(blobId: Buffer, blob: Buffer): void {
    const key = hex(blobId);
    let fits = false;
    for (const fetch of this.#fetches.values()) {
      const attempt = fetch.attempt;
      if (attempt === undefined || !this.#wants(attempt, key)) {
        continue;
      }
      if (attempt.lengths.get(key) === blob.length) {
        fits = true;
      } else {
        this.#lie(fetch, attempt);
      }
    }
    const { network, blobs, held, member } = this.#options;
    if (!fits || this.#stopped) {
      network.landedDropped(blobId);
      return;
    }
    this.#run(
      (async () => {
        // The member may have written the blob since it was found missing;
        // a file it may be reading is not written over.
        if ((await blobs.read(blobId)) === undefined) {
          await blobs.writePending(blobId, blob);
        }
        network.landedWritten(blobId);
        if (this.isNamed(blobId)) {
          this.#present(key);
        } else {
          await held.deleteUnheld([blobId], member.isNamed);
        }
      })(),
    );
  }

  /** A blob has a file: each manifest that has a file for every blob is
   * committed to. */
  #present(key: string): void {
    for (const fetch of this.#fetches.values()) {
      const attempt = fetch.attempt;
      if (
        attempt !== undefined &&
        attempt.failed !== "lie" &&
        attempt.missing.delete(key) &&
        attempt.missing.size === 0
      ) {
        this.#commit(fetch, attempt);
      }
    }
  }

  #outOfPeers(key: string): void {
    for (const { attempt } of this.#fetches.values()) {
      if (
        attempt !== undefined &&
        attempt.failed === undefined &&
        attempt.missing.has(key)
      ) {
        attempt.failed = "out_of_peers";
      }
    }
  }

  /** Queues the commitment and the hold on the member's chain of block
   * steps. A manifest the fetch stopped using meanwhile, or whose fetch
   * ended, is let go of once the step has ended, and only then. */
  #commit(fetch: Fetch, attempt: Attempt): void {
    attempt.failed = undefined;
    attempt.committing = true;
    this.#options.member.runBlockStep(async (pool) => {
      try {
        await this.#hold(fetch, attempt, pool);
      } finally {
        attempt.committing = false;
        if (fetch.ended || fetch.attempt !== attempt) {
          this.#release(attempt);
        }
      }
    });
  }

  /** Builds the commitment over the files in manifest order and holds the
   * block if it is the one that landed. */
  async #hold(
    fetch: Fetch,
    attempt: Attempt,
    pool: Pick<CheckPool, "commitment">,
  ): Promise<void> {
    if (fetch.attempt !== attempt || fetch.ended || this.#stopped) {
      return;
    }
    const { member, blobs, held, landing, commitment, network } = this.#options;
    const files: Buffer[] = [];
    for (const ref of attempt.blobs) {
      const bytes = await blobs.read(ref.blobId);
      if (bytes === undefined) {
        // The member is writing its own copy over it: wanted again, and
        // committed to once the member has written it.
        attempt.missing.add(hex(ref.blobId));
        network.wantLanded(ref.blobId);
        return;
      }
      files.push(bytes);
    }
    const made = await pool.commitment({
      deploymentIdentity: commitment.deploymentIdentity,
      headerHash: fetch.key,
      blobs: files,
      geometry: commitment.responseGeometry,
    });
    if (!midgardBlake2b256([made.cbor]).equals(fetch.daCommitment)) {
      this.#lie(fetch, attempt);
      return;
    }
    if (fetch.replace) {
      await held.delete(fetch.headerHash, member.isNamed);
    }
    const result = await held.hold(
      {
        headerHash: fetch.headerHash,
        header: attempt.header,
        commitment: made.cbor,
        blockSlot: attempt.blockSlot,
        blobs: attempt.blobs,
      },
      { kind: "landed" },
    );
    if (result.kind === "other_commitment") {
      // The member signed another commitment for the header meanwhile: this
      // one waits until its row is final.
      fetch.attempt = undefined;
      return;
    }
    // A fetch that ended meanwhile leaves the list to the next step, which
    // finds the hold.
    if (!fetch.ended) {
      landing.removeWanted(fetch.key);
      this.#end(fetch);
    }
  }

  #lie(fetch: Fetch, attempt: Attempt): void {
    attempt.failed = "lie";
    fetch.lies.push(attempt.bytes);
    this.#unwantMissing(attempt);
  }

  #end(fetch: Fetch): void {
    fetch.ended = true;
    this.#fetches.delete(fetch.key);
    if (fetch.attempt !== undefined && !fetch.attempt.committing) {
      this.#release(fetch.attempt);
    }
  }

  /** A manifest no longer in use: its blobs are no longer wanted or named
   * for it, and the files of those nothing else names are deleted. */
  #release(attempt: Attempt): void {
    this.#unwantMissing(attempt);
    const unnamed: Buffer[] = [];
    for (const key of attempt.lengths.keys()) {
      const count = this.#named.get(key)! - 1;
      if (count === 0) {
        this.#named.delete(key);
        unnamed.push(Buffer.from(key, "hex"));
      } else {
        this.#named.set(key, count);
      }
    }
    if (unnamed.length > 0) {
      const { held, member } = this.#options;
      this.#run(held.deleteUnheld(unnamed, member.isNamed));
    }
  }

  /** Stops wanting the missing blobs of `attempt` that no other manifest in
   * use wants. */
  #unwantMissing(attempt: Attempt): void {
    for (const key of attempt.missing) {
      const elsewhere = [...this.#fetches.values()].some(
        (fetch) =>
          fetch.attempt !== undefined &&
          fetch.attempt !== attempt &&
          this.#wants(fetch.attempt, key),
      );
      if (!elsewhere) {
        this.#options.network.unwantLanded(Buffer.from(key, "hex"));
      }
    }
  }

  #wants(attempt: Attempt, key: string): boolean {
    return attempt.failed !== "lie" && attempt.missing.has(key);
  }

  #run(work: Promise<unknown>): void {
    const task: Promise<void> = work
      .then(
        () => undefined,
        (error: unknown) => {
          this.#failure ??=
            error instanceof Error ? error : new Error(String(error));
        },
      )
      .finally(() => {
        this.#tasks.delete(task);
      });
    this.#tasks.add(task);
  }
}
