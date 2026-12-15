import { midgardBlake2b256 } from "@al-ft/midgard-core/codec/hash";
import {
  DA_BACKFILL_MAX_IN_FLIGHT,
  DA_WANTED_HEADERS_MAX,
} from "@al-ft/midgard-core/da-blob";

import type { ManifestRequestResult } from "../net/member-network.js";
import type {
  Attempt,
  BackfillOptions,
  Fetch,
  ManifestHistory,
} from "./backfill.state.js";
import type { CheckPool } from "./check-pool.js";
import { blockSlotOf, hex } from "./committee-member.options.js";

export type { BackfillOptions };

const needsManifest = ({ attempt }: Fetch) =>
  attempt === undefined || attempt.failed !== undefined;

/**
 * Backfill admits wanted headers oldest first, up to `DA_BACKFILL_MAX_IN_FLIGHT`.
 * Each hold frees a place immediately. A poll retries failed headers at
 * the next peer, drops headers with no row and skips spent ones.
 *
 * Backfill names the manifest's blobs until the hold ends or the manifest
 * is replaced or abandoned. Files no longer named are deleted. A conflicting
 * signed commitment is replaced only after the landed row is final.
 */
export class Backfill {
  readonly #options: BackfillOptions;
  readonly #fetches = new Map<string, Fetch>();
  /** How many of the manifests taken name each blob, by id in hex. */
  readonly #named = new Map<string, number>();
  readonly #tasks = new Set<Promise<void>>();
  readonly #waiting = new Set<Fetch>();
  readonly #pending = new Map<string, ManifestHistory | undefined>();
  #scan = Promise.resolve();
  #committing: Attempt | undefined;
  #failure: Error | undefined;
  #stopped = false;

  constructor(options: BackfillOptions) {
    this.#options = options;
    options.network.receiveLanded({
      onRequestPlace: () => this.#drain(),
      onBlob: (blobId, blob) => this.#arrived(blobId, blob),
      onFile: (blobId) => this.#present(hex(blobId)),
      onOutOfPeers: (blobId) => this.#outOfPeers(hex(blobId)),
    });
  }

  /** Whether backfill keeps the blob's file. */
  readonly isNamed = (blobId: Uint8Array): boolean =>
    this.#named.has(hex(blobId));

  /** Poll for new headers and retry failures. Serialize the poll with refills
   * so they share one cursor and one limit, even across queue-row reads. */
  step(): Promise<void> {
    return this.#schedule(true);
  }

  #schedule(poll: boolean): Promise<void> {
    this.#scan = this.#scan.then(() => this.#fill(poll));
    return this.#scan;
  }

  async #fill(poll: boolean): Promise<void> {
    if (this.#failure !== undefined) throw this.#failure;
    if (poll) {
      const { landing } = this.#options;
      for (const { headerHash: key } of landing.oldestWanted(
        DA_WANTED_HEADERS_MAX,
      )) {
        if (!this.#fetches.has(key) && !this.#pending.has(key))
          this.#pending.set(key, undefined);
      }
      this.#waiting.clear();
      for (const fetch of [...this.#fetches.values()]) {
        if (fetch.ended || this.#stopped) continue;
        // A full window of failures must not starve later headers. Keep
        // slow transfers in place and put retries behind untried headers.
        if (
          this.#pending.size > 0 &&
          fetch.lastPeer !== undefined &&
          fetch.awaiting === 0 &&
          needsManifest(fetch)
        ) {
          const { key, daCommitment, lastPeer, lies } = fetch;
          this.#end(fetch);
          this.#pending.set(key, { daCommitment, lastPeer, lies });
        } else {
          await this.#work(fetch.key);
        }
      }
    } else {
      this.#drain();
    }
    for (const [key, prior] of this.#pending) {
      if (this.#stopped || this.#fetches.size >= DA_BACKFILL_MAX_IN_FLIGHT)
        break;
      this.#pending.delete(key);
      await this.#work(key, prior);
    }
  }

  /** Takes no more answers, and waits for the work in flight. */
  async stop(): Promise<void> {
    this.#stopped = true;
    while (this.#tasks.size > 0) {
      await Promise.allSettled([...this.#tasks]);
    }
  }

  async #work(key: string, prior?: ManifestHistory): Promise<void> {
    let fetch = this.#fetches.get(key);
    const { landing, held } = this.#options;
    const row = await landing.queueRow(key);
    if (fetch?.ended || this.#stopped) return;
    if (row.kind !== "unspent") {
      if (row.kind === "none") landing.removeWanted(key);
      if (fetch) this.#end(fetch);
      return;
    }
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
        lastPeer: prior?.lastPeer,
        awaiting: 0,
        attempt: undefined,
        lies: prior?.daCommitment.equals(row.daCommitment)
          ? prior.lies
          : new Map(),
        ended: false,
      };
      this.#fetches.set(key, fetch);
    }
    if (!needsManifest(fetch)) return;
    const standing = await held.lookup(fetch.headerHash);
    if (fetch.ended || this.#stopped || !needsManifest(fetch)) return;
    fetch.replace = standing !== undefined;
    if (standing !== undefined) {
      if (midgardBlake2b256([standing.commitment]).equals(fetch.daCommitment)) {
        landing.removeWanted(key);
        this.#end(fetch);
        return;
      }
      if (!row.final) {
        this.#end(fetch);
        return;
      }
    }
    this.#waiting.add(fetch);
    this.#drain();
  }

  /** Unsent requests can take a newly free peer place. A request that
   * actually went out, even one answered not_found, waits for a poll. */
  #drain(): void {
    if (this.#stopped) return;
    for (const fetch of this.#waiting) {
      if (!this.#askNext(fetch)) break;
      this.#waiting.delete(fetch);
    }
  }

  /** Asks the first connected peer after the one asked last, in the fixed
   * order, that has a free place. */
  #askNext(fetch: Fetch): boolean {
    const { network } = this.#options;
    const peers = network.connectedPeers();
    const last = fetch.lastPeer ?? "";
    const first = Math.max(
      0,
      peers.findIndex((peer) => peer > last),
    );
    for (let offset = 0; offset < peers.length; offset += 1) {
      const peer = peers[(first + offset) % peers.length]!;
      const answer = network.requestManifest(peer, fetch.headerHash);
      if (answer !== undefined) {
        fetch.lastPeer = peer;
        fetch.awaiting += 1;
        this.#run(
          answer.then((result) => {
            fetch.awaiting -= 1;
            this.#answered(fetch, peer, result);
            this.#drain();
          }),
        );
        return true;
      }
    }
    return false;
  }

  /** Ignore late answers while a manifest is in use. */
  #answered(fetch: Fetch, peer: string, result: ManifestRequestResult): void {
    const current = fetch.attempt;
    if (
      fetch.ended ||
      this.#stopped ||
      result.status !== "found" ||
      (current !== undefined && current.failed === undefined)
    ) {
      return;
    }
    const digest = hex(midgardBlake2b256([result.bytes]));
    if (current?.digest === digest) {
      if (current.failed === "out_of_peers") {
        this.#waiting.delete(fetch);
        current.failed = undefined;
        for (const key of current.missing) {
          this.#options.network.tryAgain(Buffer.from(key, "hex"));
        }
      }
      return;
    }
    const blockSlot = blockSlotOf(result.manifest.header);
    if (blockSlot === undefined || [...fetch.lies.values()].includes(digest)) {
      return;
    }
    const { blobs } = result.manifest;
    const attempt: Attempt = {
      peer,
      digest,
      header: Buffer.from(result.manifest.header),
      blockSlot,
      blobs,
      lengths: new Map(blobs.map((ref) => [hex(ref.blobId), ref.byteLength])),
      missing: new Set(blobs.map((ref) => hex(ref.blobId))),
      failed: undefined,
    };
    // Named before anything is read, so no delete takes a file it finds.
    for (const key of attempt.lengths.keys()) {
      this.#named.set(key, (this.#named.get(key) ?? 0) + 1);
    }
    this.#waiting.delete(fetch);
    fetch.attempt = attempt;
    if (current !== undefined && current !== this.#committing) {
      this.#release(current);
    }
    this.#run(this.#collect(fetch, attempt));
  }

  /** Finds the blobs that have a file, one at a time, and wants the
   * others. */
  async #collect(fetch: Fetch, attempt: Attempt): Promise<void> {
    for (const ref of attempt.blobs) {
      const bytes = await this.#options.blobs.read(ref.blobId);
      if (
        fetch.ended ||
        fetch.attempt !== attempt ||
        attempt.failed === "lie" ||
        this.#stopped
      ) {
        return;
      }
      if (bytes === undefined) {
        this.#options.network.wantLanded(ref.blobId);
      } else if (bytes.length !== ref.byteLength) {
        this.#lie(fetch, attempt);
        return;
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
        attempt.failed = undefined;
        this.#commit();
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

  /** Only one recovery step on the member's queue at a time. Live signing
   * queued during a hold goes ahead of the next hold. */
  #commit(): void {
    if (this.#committing !== undefined || this.#stopped) return;
    const fetch = [...this.#fetches.values()].find(
      ({ attempt }) =>
        attempt !== undefined &&
        attempt.failed === undefined &&
        attempt.missing.size === 0,
    );
    const attempt = fetch?.attempt;
    if (!fetch || !attempt) return;
    this.#committing = attempt;
    this.#options.member.runBlockStep(async (pool) => {
      try {
        await this.#hold(fetch, attempt, pool);
      } finally {
        this.#committing = undefined;
        if (fetch.ended || fetch.attempt !== attempt) {
          this.#release(attempt);
        }
      }
      this.#commit();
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
      this.#run(this.#schedule(false));
    }
  }

  #lie(fetch: Fetch, attempt: Attempt): void {
    attempt.failed = "lie";
    fetch.lies.set(attempt.peer, attempt.digest);
    this.#unwantMissing(attempt);
  }

  #end(fetch: Fetch): void {
    fetch.ended = true;
    this.#fetches.delete(fetch.key);
    this.#waiting.delete(fetch);
    if (fetch.attempt !== undefined && fetch.attempt !== this.#committing) {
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
