import { rmSync } from "node:fs";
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

const exists = (path: string): Promise<boolean> =>
  access(path).then(
    () => true,
    () => false,
  );

/** Blob files under one root. A received blob is written to
 * `pending/<id>`; once a block row names it, it moves to
 * `<first two id bytes>/<id>`. Every read hashes the bytes against the id, so
 * a torn or altered file is simply not held. */
export class DaBlobStore {
  readonly #root: string;

  constructor(root: string) {
    this.#root = root;
  }

  #pendingDir(): string {
    return join(this.#root, PENDING);
  }

  #pendingPath(blobId: Uint8Array): string {
    return join(this.#pendingDir(), Buffer.from(blobId).toString("hex"));
  }

  #storePath(blobId: Uint8Array): string {
    const name = Buffer.from(blobId).toString("hex");
    return join(this.#root, name.slice(0, 4), name);
  }

  /** Writes and fsyncs `pending/<id>`. The bytes are not hashed here; the
   * caller has checked them. */
  async writePending(blobId: Uint8Array, bytes: Uint8Array): Promise<void> {
    const path = this.#pendingPath(blobId);
    const handle = await open(path, "w").catch(async (error: unknown) => {
      if (!isMissing(error)) {
        throw error;
      }
      await mkdir(dirname(path), { recursive: true });
      return open(path, "w");
    });
    try {
      await handle.writeFile(bytes);
      await handle.sync();
    } finally {
      await handle.close();
    }
  }

  /** Fsyncs the `pending/` directory, making the names of the files written
   * to it durable. */
  async syncPending(): Promise<void> {
    const handle = await open(this.#pendingDir(), "r");
    try {
      await handle.sync();
    } finally {
      await handle.close();
    }
  }

  /** Renames `pending/<id>` into the store. A blob already moved is not an
   * error; a blob in neither place is. */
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
      await rename(from, to);
    }
  }

  /** The blob's bytes from the store or from `pending/`, or `undefined` when
   * neither holds a file whose bytes hash to the id. */
  async read(blobId: Uint8Array): Promise<Buffer | undefined> {
    for (const path of [this.#storePath(blobId), this.#pendingPath(blobId)]) {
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
    rmSync(this.#storePath(blobId), { force: true });
    rmSync(this.#pendingPath(blobId), { force: true });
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
        .map((name) => rm(join(this.#pendingDir(), name), { force: true })),
    );
  }

  async #pendingNames(): Promise<string[]> {
    try {
      return await readdir(this.#pendingDir());
    } catch (error) {
      if (isMissing(error)) {
        return [];
      }
      throw error;
    }
  }
}
