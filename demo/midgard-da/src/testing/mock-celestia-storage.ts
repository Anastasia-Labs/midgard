import {
  closeSync,
  constants as fsConstants,
  existsSync,
  fstatSync,
  mkdirSync,
  openSync,
  readFileSync,
  readSync,
  writeSync,
} from "node:fs";
import { join } from "node:path";

import { sharesForBlob } from "../engine/celestia-commitment.js";
import type { DecodedSubmitBlob } from "./mock-celestia-validation.js";

export type StoredBlobMetadata = {
  readonly height: bigint;
  readonly index: number;
  readonly namespaceBase64: string;
  readonly shareVersion: 0 | 1;
  readonly commitmentBase64: string;
  readonly signerBase64?: string;
  readonly byteLength: number;
};

type MemoryBlobEntry = {
  readonly meta: StoredBlobMetadata;
  readonly data: Buffer;
};

type FileBlobEntry = {
  readonly meta: StoredBlobMetadata;
  readonly offset: number;
};

export type StoredBlobEntry = MemoryBlobEntry | FileBlobEntry;

type PersistedBlobEntry = {
  readonly index: number;
  readonly namespaceBase64: string;
  readonly shareVersion: 0 | 1;
  readonly commitmentBase64: string;
  readonly signerBase64?: string;
  readonly offset: number;
  readonly byteLength: number;
};

type PersistedHeightLine = {
  readonly height: string;
  readonly blobs: readonly PersistedBlobEntry[];
};

const PAYLOADS_FILENAME = "blobs.bin";
const INDEX_FILENAME = "index.jsonl";

const isFileEntry = (entry: StoredBlobEntry): entry is FileBlobEntry =>
  "offset" in entry;

/**
 * Storage engine for `MockCelestiaServer`.
 * - In-memory by default (`dataDir === undefined`).
 * - When `dataDir` is set, raw blob payloads live in an append-only `blobs.bin`
 *   file (only metadata + file offsets stay in RAM) and committed heights are
 *   journaled to `index.jsonl`, so restarts preserve previously committed blobs.
 */
export class MockCelestiaBlobStore {
  private readonly dataDir?: string;
  private readonly initialHeight: bigint;
  private readonly heights = new Map<bigint, StoredBlobEntry[]>();
  private payloadsFd: number | null = null;
  private indexFd: number | null = null;
  private nextOffset = 0;

  private _headHeight: bigint;
  private _blobCount = 0;
  private _totalBytes = 0;
  private _submitCount = 0;

  constructor(options: {
    readonly initialHeight: bigint;
    readonly dataDir?: string;
  }) {
    this.initialHeight = options.initialHeight;
    this._headHeight = options.initialHeight;
    this.dataDir = options.dataDir;
  }

  get headHeight(): bigint {
    return this._headHeight;
  }

  get blobCount(): number {
    return this._blobCount;
  }

  get totalBytes(): number {
    return this._totalBytes;
  }

  get submitCount(): number {
    return this._submitCount;
  }

  open(): void {
    if (this.dataDir === undefined || this.payloadsFd !== null) return;
    mkdirSync(this.dataDir, { recursive: true });
    const payloadsPath = join(this.dataDir, PAYLOADS_FILENAME);
    const indexPath = join(this.dataDir, INDEX_FILENAME);
    this.payloadsFd = openSync(
      payloadsPath,
      fsConstants.O_RDWR | fsConstants.O_CREAT,
      0o600,
    );
    const fileSize = fstatSync(this.payloadsFd).size;
    this.nextOffset = fileSize;
    if (existsSync(indexPath)) {
      this.replayIndex(indexPath, fileSize);
    }
    this.indexFd = openSync(indexPath, "a");
  }

  close(): void {
    if (this.indexFd !== null) {
      closeSync(this.indexFd);
      this.indexFd = null;
    }
    if (this.payloadsFd !== null) {
      closeSync(this.payloadsFd);
      this.payloadsFd = null;
    }
  }

  appendHeight(blobs: readonly DecodedSubmitBlob[]): bigint {
    const height = this._headHeight + 1n;
    const entries: StoredBlobEntry[] = [];
    const persisted: PersistedBlobEntry[] = [];
    let shareOffset = 0;

    for (const blob of blobs) {
      const meta: StoredBlobMetadata = {
        height,
        index: shareOffset,
        namespaceBase64: blob.namespaceBase64,
        shareVersion: blob.shareVersion,
        commitmentBase64: blob.commitmentBase64,
        ...(blob.signerBase64 !== undefined
          ? { signerBase64: blob.signerBase64 }
          : {}),
        byteLength: blob.data.length,
      };
      shareOffset += sharesForBlob(
        blob.data.length,
        blob.signerBase64 !== undefined,
      );

      if (this.payloadsFd !== null) {
        const offset = this.nextOffset;
        writeAll(this.payloadsFd, blob.data, offset);
        this.nextOffset += blob.data.length;
        entries.push({ meta, offset });
        persisted.push({
          index: meta.index,
          namespaceBase64: meta.namespaceBase64,
          shareVersion: meta.shareVersion,
          commitmentBase64: meta.commitmentBase64,
          ...(meta.signerBase64 !== undefined
            ? { signerBase64: meta.signerBase64 }
            : {}),
          offset,
          byteLength: meta.byteLength,
        });
      } else {
        entries.push({ meta, data: Buffer.from(blob.data) });
      }
    }

    if (this.indexFd !== null) {
      const line: PersistedHeightLine = {
        height: height.toString(),
        blobs: persisted,
      };
      writeAll(this.indexFd, Buffer.from(`${JSON.stringify(line)}\n`, "utf8"));
    }

    this._headHeight = height;
    this.heights.set(height, entries);
    for (const entry of entries) {
      this._blobCount += 1;
      this._totalBytes += entry.meta.byteLength;
    }
    this._submitCount += 1;
    return height;
  }

  getBlobsAtHeight(height: bigint): readonly StoredBlobEntry[] | undefined {
    return this.heights.get(height);
  }

  readBlobData(entry: StoredBlobEntry): Buffer {
    if (!isFileEntry(entry)) return entry.data;
    if (this.payloadsFd === null) {
      throw new Error("MockCelestiaBlobStore payload file is closed");
    }
    const buf = Buffer.allocUnsafe(entry.meta.byteLength);
    let read = 0;
    while (read < entry.meta.byteLength) {
      const n = readSync(
        this.payloadsFd,
        buf,
        read,
        entry.meta.byteLength - read,
        entry.offset + read,
      );
      if (n <= 0) {
        throw new Error(
          `Unexpected EOF reading persisted blob at offset ${entry.offset.toString()}`,
        );
      }
      read += n;
    }
    return buf;
  }

  private replayIndex(indexPath: string, payloadFileSize: number): void {
    const raw = readFileSync(indexPath, "utf8");
    const lines = raw.split("\n");
    for (const line of lines) {
      if (line.trim() === "") continue;
      let rawParsed: unknown;
      try {
        rawParsed = JSON.parse(line);
      } catch {
        // Ignore a truncated trailing line left by an abrupt process kill.
        break;
      }
      if (
        rawParsed === null ||
        typeof rawParsed !== "object" ||
        Array.isArray(rawParsed)
      ) {
        break;
      }
      const parsed = rawParsed as Partial<PersistedHeightLine>;
      if (
        typeof parsed.height !== "string" ||
        !/^\d+$/u.test(parsed.height) ||
        !Array.isArray(parsed.blobs)
      ) {
        break;
      }
      const height = BigInt(parsed.height);
      const entries: FileBlobEntry[] = [];
      let valid = true;
      for (const item of parsed.blobs) {
        if (
          typeof item !== "object" ||
          item === null ||
          !Number.isSafeInteger(item.index) ||
          item.index < 0 ||
          typeof item.namespaceBase64 !== "string" ||
          (item.shareVersion !== 0 && item.shareVersion !== 1) ||
          typeof item.commitmentBase64 !== "string" ||
          (item.signerBase64 !== undefined &&
            typeof item.signerBase64 !== "string") ||
          !Number.isSafeInteger(item.offset) ||
          !Number.isSafeInteger(item.byteLength) ||
          item.offset < 0 ||
          item.byteLength <= 0 ||
          item.offset + item.byteLength > payloadFileSize
        ) {
          valid = false;
          break;
        }
        entries.push({
          meta: {
            height,
            index: item.index,
            namespaceBase64: item.namespaceBase64,
            shareVersion: item.shareVersion,
            commitmentBase64: item.commitmentBase64,
            ...(item.signerBase64 !== undefined
              ? { signerBase64: item.signerBase64 }
              : {}),
            byteLength: item.byteLength,
          },
          offset: item.offset,
        });
      }
      if (!valid) break;
      this.heights.set(height, entries);
      if (height > this._headHeight) this._headHeight = height;
      for (const entry of entries) {
        this._blobCount += 1;
        this._totalBytes += entry.meta.byteLength;
      }
      this._submitCount += 1;
    }
    if (this._headHeight < this.initialHeight) {
      this._headHeight = this.initialHeight;
    }
  }
}

const writeAll = (fd: number, data: Buffer, position?: number): void => {
  let written = 0;
  while (written < data.length) {
    const n =
      position === undefined
        ? writeSync(fd, data, written, data.length - written)
        : writeSync(
            fd,
            data,
            written,
            data.length - written,
            position + written,
          );
    written += n;
  }
};
