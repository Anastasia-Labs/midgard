import { randomUUID } from "node:crypto";
import { mkdirSync, unlinkSync } from "node:fs";
import {
  access,
  mkdir,
  open,
  readdir,
  readFile,
  rename,
  rm,
} from "node:fs/promises";
import { dirname, join } from "node:path";

import { daBlobId } from "@al-ft/midgard-core/da-blob";

const PENDING = "pending";
const BLOB_ID_NAME = /^[0-9a-f]{64}$/;

const isMissing = (error: unknown): boolean =>
  (error as NodeJS.ErrnoException | undefined)?.code === "ENOENT";

// Files have known paths and may already be gone. unlink avoids the
// extra metadata checks of general-purpose removal under the signing lock.
const unlinkIfPresent = (path: string): void => {
  try {
    unlinkSync(path);
  } catch (error) {
    if (!isMissing(error)) throw error;
  }
};

const exists = (path: string): Promise<boolean> =>
  access(path).then(
    () => true,
    () => false,
  );

/** Blob files under one root. A received blob is written to
 * `pending/<id>`; once a block row names it, it moves to
 * `<first two id bytes>/<id>`. Every read hashes the bytes against the id, so
 * a torn or altered file is simply not held. Opening a store creates the root
 * and `pending/`. */
export class DaBlobStore {
  readonly #root: string;
  readonly #pendingDir: string;

  constructor(root: string) {
    this.#root = root;
    this.#pendingDir = join(root, PENDING);
    mkdirSync(this.#pendingDir, { recursive: true });
  }

  #pendingPath(blobId: Uint8Array): string {
    return join(this.#pendingDir, Buffer.from(blobId).toString("hex"));
  }

  #storePath(blobId: Uint8Array): string {
    const name = Buffer.from(blobId).toString("hex");
    return join(this.#root, name.slice(0, 4), name);
  }

  /** A backfill and a new block can receive the same blob concurrently.
   * Publish a synced file by rename so a duplicate write cannot truncate
   * the copy a hold is moving into the store. The caller checked the id. */
  async writePending(blobId: Uint8Array, bytes: Uint8Array): Promise<void> {
    const path = this.#pendingPath(blobId);
    const temporary = `${path}.${randomUUID()}`;
    const handle = await open(temporary, "wx");
    try {
      try {
        await handle.writeFile(bytes);
        await handle.sync();
      } finally {
        await handle.close();
      }
      await rename(temporary, path);
    } catch (error) {
      await rm(temporary, { force: true });
      throw error;
    }
  }

  /** Fsyncs the `pending/` directory, making the names of the files written
   * to it durable. */
  async syncPending(): Promise<void> {
    const handle = await open(this.#pendingDir, "r");
    try {
      await handle.sync();
    } finally {
      await handle.close();
    }
  }

  /** Renames `pending/<id>` into the store. A blob already moved is not an
   * error, also when another move of the same blob renamed it while this one
   * made its directory; a blob in neither place is. */
  async move(blobId: Uint8Array): Promise<void> {
    const from = this.#pendingPath(blobId);
    const to = this.#storePath(blobId);
    try {
      await rename(from, to);
    } catch (error) {
      if (!isMissing(error)) {
        throw error;
      }
      if (await exists(to)) {
        return;
      }
      await mkdir(dirname(to), { recursive: true });
      try {
        await rename(from, to);
      } catch (again) {
        if (!isMissing(again) || !(await exists(to))) {
          throw again;
        }
      }
    }
  }

  /** The blob's bytes from `pending/` or the store, or `undefined` when
   * neither holds a file whose bytes hash to the id. `pending/` is read
   * first: a move only goes from there to the store, so a read that runs
   * while the blob moves still finds it. */
  async read(blobId: Uint8Array): Promise<Buffer | undefined> {
    for (const path of [this.#pendingPath(blobId), this.#storePath(blobId)]) {
      const bytes = await readFile(path).catch(() => undefined);
      if (bytes !== undefined && daBlobId(bytes).equals(blobId)) {
        return bytes;
      }
    }
    return undefined;
  }

  /** Deletes the blob from the store and from `pending/`; a missing file is
   * not an error. Synchronous, so a caller can decide which blobs to delete
   * and delete them without another task writing one in between. */
  removeSync(blobId: Uint8Array): void {
    this.removeStoredSync(blobId);
    this.removePendingSync(blobId);
  }

  /** Forgetting an offer must not unlink a sealed block's copy of the same bytes. */
  removePendingSync(blobId: Uint8Array): void {
    unlinkIfPresent(this.#pendingPath(blobId));
  }

  /** Retention only owns the sealed copy. There may be a fresh offer in flight. */
  removeStoredSync(blobId: Uint8Array): void {
    unlinkIfPresent(this.#storePath(blobId));
  }

  /** Ids of the files in `pending/` whose names are blob ids. */
  async listPending(): Promise<Buffer[]> {
    const names = await this.#pendingNames();
    return names
      .filter((name) => BLOB_ID_NAME.test(name))
      .map((name) => Buffer.from(name, "hex"));
  }

  /** Deletes the files in `pending/` whose names are not blob ids. */
  async removePendingStrays(): Promise<void> {
    const names = await this.#pendingNames();
    await Promise.all(
      names
        .filter((name) => !BLOB_ID_NAME.test(name))
        .map((name) => rm(join(this.#pendingDir, name), { force: true })),
    );
  }

  #pendingNames(): Promise<string[]> {
    return readdir(this.#pendingDir);
  }
}
