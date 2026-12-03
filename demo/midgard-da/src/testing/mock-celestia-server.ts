import { timingSafeEqual } from "node:crypto";
import {
  createServer,
  type IncomingMessage,
  type Server,
  type ServerResponse,
} from "node:http";
import type { AddressInfo } from "node:net";

import { DEFAULT_CELESTIA_MAX_ENVELOPE_BYTES } from "../adapters/celestia.js";
import {
  MockCelestiaBlobStore,
  type StoredBlobEntry,
} from "./mock-celestia-storage.js";
import {
  checkHeight,
  checkSubmitOptions,
  decodeBlob,
  decodeCommitment,
  decodeHeight,
  decodeNamespace,
  expectParams,
  METHOD_NOT_FOUND,
  parseJsonRpcEnvelope,
  RpcError,
} from "./mock-celestia-validation.js";

/** Default maximum HTTP request body read by `MockCelestiaServer` (32 MiB). */
export const DEFAULT_MOCK_CELESTIA_MAX_REQUEST_BYTES = 32 * 1024 * 1024;

export type MockCelestiaServerOptions = {
  /** Require `Authorization: Bearer <token>` on every JSON-RPC POST request. */
  readonly authToken?: string;
  /** Initial head height before any submit (default `1n`). */
  readonly initialHeight?: bigint;
  /** Maximum decoded blob data size in bytes (default `1_800_000`). */
  readonly maxBlobBytes?: number;
  /** Maximum HTTP POST request body size in bytes (default `32 MiB`). */
  readonly maxRequestBytes?: number;
  /** Artificial inclusion delay in ms added to every `blob.Submit` (default `0`). */
  readonly latencyMs?: number;
  /** Number of upcoming `blob.Submit` calls to fail with an app RPC error (default `0`). */
  readonly failNextSubmits?: number;
  /**
   * Persist blob payloads (`blobs.bin`) and committed height index (`index.jsonl`)
   * in this directory instead of keeping payloads in memory. Re-opening on the
   * same directory restores all previously committed blobs and head height.
   */
  readonly dataDir?: string;
};

const blobKey = (
  height: bigint,
  namespaceBase64: string,
  commitmentBase64: string,
): string => `${height.toString()}:${namespaceBase64}:${commitmentBase64}`;

const tokensEqual = (presented: string, expected: string): boolean => {
  const a = Buffer.from(presented, "utf8");
  const b = Buffer.from(expected, "utf8");
  return a.length === b.length && timingSafeEqual(a, b);
};

const sleep = (ms: number): Promise<void> =>
  new Promise((resolve) => setTimeout(resolve, ms));

const assertSafeInt = (name: string, value: number, min: number): number => {
  if (!Number.isSafeInteger(value) || value < min) {
    throw new RangeError(`${name} must be a safe integer >= ${min.toString()}`);
  }
  return value;
};

const readBoundedBody = (
  req: IncomingMessage,
  maxBytes: number,
): Promise<Buffer | null> =>
  new Promise((resolve, reject) => {
    const chunks: Buffer[] = [];
    let total = 0;
    let settled = false;

    req.on("data", (chunk: Buffer | string) => {
      if (settled) return;
      const buf = Buffer.isBuffer(chunk) ? chunk : Buffer.from(chunk);
      total += buf.length;
      if (total > maxBytes) {
        settled = true;
        req.resume();
        resolve(null);
        return;
      }
      chunks.push(buf);
    });
    req.on("end", () => {
      if (settled) return;
      settled = true;
      resolve(Buffer.concat(chunks, total));
    });
    req.on("error", (err) => {
      if (settled) return;
      settled = true;
      reject(err);
    });
  });

/**
 * Local Celestia JSON-RPC mock server speaking `celestia-node` OpenRPC v0.34.4
 * (`blob.Submit`, `blob.Get`, `blob.GetAll`, `header.NetworkHead`,
 * `header.LocalHead`) plus `/healthz` and `/readyz` probes.
 *
 * Strictly validates namespaces, base64, blob sizes, share versions, signers,
 * submit options, heights, and independently recomputed NMT/RFC-6962 share
 * commitments. Supports disk-backed restart persistence (`dataDir`), inclusion
 * latency simulation (`latencyMs`), and fault injection (`setFailNextSubmits`,
 * `withholdBlob`, `corruptBlob`, `restoreBlob`).
 */
export class MockCelestiaServer {
  private readonly server: Server;
  private readonly authToken?: string;
  private readonly maxBlobBytes: number;
  private readonly maxRequestBytes: number;
  private readonly latencyMs: number;
  private readonly store: MockCelestiaBlobStore;
  private readonly withheld = new Set<string>();
  private readonly corrupted = new Map<string, string>();
  private failNextSubmits: number;
  private listenUrl: string | null = null;
  private writeChain: Promise<void> = Promise.resolve();

  constructor(options: MockCelestiaServerOptions = {}) {
    const initialHeight = options.initialHeight ?? 1n;
    if (initialHeight < 1n) {
      throw new RangeError("initialHeight must be >= 1");
    }
    this.authToken = options.authToken;
    this.maxBlobBytes = assertSafeInt(
      "maxBlobBytes",
      options.maxBlobBytes ?? DEFAULT_CELESTIA_MAX_ENVELOPE_BYTES,
      1,
    );
    this.maxRequestBytes = assertSafeInt(
      "maxRequestBytes",
      options.maxRequestBytes ?? DEFAULT_MOCK_CELESTIA_MAX_REQUEST_BYTES,
      1,
    );
    this.latencyMs = assertSafeInt("latencyMs", options.latencyMs ?? 0, 0);
    this.failNextSubmits = assertSafeInt(
      "failNextSubmits",
      options.failNextSubmits ?? 0,
      0,
    );
    this.store = new MockCelestiaBlobStore({
      initialHeight,
      ...(options.dataDir !== undefined ? { dataDir: options.dataDir } : {}),
    });
    this.server = createServer((req, res) => {
      void this.handleRequest(req, res);
    });
  }

  async start(host = "127.0.0.1", port = 0): Promise<string> {
    if (this.listenUrl !== null) return this.listenUrl;
    this.store.open();
    try {
      await new Promise<void>((resolve, reject) => {
        this.server.once("error", reject);
        this.server.listen(port, host, () => {
          this.server.removeListener("error", reject);
          resolve();
        });
      });
    } catch (error) {
      this.store.close();
      throw error;
    }
    const addr = this.server.address() as AddressInfo;
    const formattedHost = host.includes(":") ? `[${host}]` : host;
    this.listenUrl = `http://${formattedHost}:${addr.port.toString()}`;
    return this.listenUrl;
  }

  async close(): Promise<void> {
    if (this.listenUrl === null) {
      this.store.close();
      return;
    }
    await new Promise<void>((resolve, reject) => {
      this.server.close((err) => (err ? reject(err) : resolve()));
    });
    await this.writeChain;
    this.store.close();
    this.listenUrl = null;
  }

  get url(): string {
    if (this.listenUrl === null) {
      throw new Error("MockCelestiaServer has not been started");
    }
    return this.listenUrl;
  }

  get headHeight(): bigint {
    return this.store.headHeight;
  }

  get blobCount(): number {
    return this.store.blobCount;
  }

  get totalBytes(): number {
    return this.store.totalBytes;
  }

  get submitCount(): number {
    return this.store.submitCount;
  }

  setFailNextSubmits(count: number): void {
    this.failNextSubmits = assertSafeInt("failNextSubmits", count, 0);
  }

  withholdBlob(
    height: bigint,
    namespaceBase64: string,
    commitmentBase64: string,
  ): void {
    this.withheld.add(blobKey(height, namespaceBase64, commitmentBase64));
  }

  corruptBlob(
    height: bigint,
    namespaceBase64: string,
    commitmentBase64: string,
    corruptedBytes: Uint8Array,
  ): void {
    this.corrupted.set(
      blobKey(height, namespaceBase64, commitmentBase64),
      Buffer.from(corruptedBytes).toString("base64"),
    );
  }

  restoreBlob(
    height: bigint,
    namespaceBase64: string,
    commitmentBase64: string,
  ): void {
    const key = blobKey(height, namespaceBase64, commitmentBase64);
    this.withheld.delete(key);
    this.corrupted.delete(key);
  }

  private formatBlobJson(entry: StoredBlobEntry): Record<string, unknown> {
    const { meta } = entry;
    const key = blobKey(
      meta.height,
      meta.namespaceBase64,
      meta.commitmentBase64,
    );
    const dataBase64 =
      this.corrupted.get(key) ??
      this.store.readBlobData(entry).toString("base64");
    return {
      namespace: meta.namespaceBase64,
      data: dataBase64,
      share_version: meta.shareVersion,
      commitment: meta.commitmentBase64,
      index: meta.index,
      ...(meta.signerBase64 !== undefined ? { signer: meta.signerBase64 } : {}),
    };
  }

  private enqueueAppend<T>(fn: () => T): Promise<T> {
    const result = this.writeChain.then(fn);
    this.writeChain = result.then(
      () => undefined,
      () => undefined,
    );
    return result;
  }

  private async handleRequest(
    req: IncomingMessage,
    res: ServerResponse,
  ): Promise<void> {
    if (
      req.method === "GET" &&
      (req.url === "/healthz" || req.url === "/readyz")
    ) {
      res.writeHead(200, { "content-type": "application/json" }).end(
        JSON.stringify({
          ok: true,
          headHeight: this.store.headHeight.toString(),
          blobCount: this.store.blobCount,
          totalBytes: this.store.totalBytes,
          submitCount: this.store.submitCount,
        }),
      );
      return;
    }

    if (req.method !== "POST") {
      res
        .writeHead(405, { "content-type": "text/plain" })
        .end("JSON-RPC requests must be sent with POST\n");
      return;
    }

    if (this.authToken !== undefined) {
      const authHeader = req.headers.authorization;
      const presented =
        typeof authHeader === "string" && authHeader.startsWith("Bearer ")
          ? authHeader.slice("Bearer ".length)
          : undefined;
      if (presented === undefined || !tokensEqual(presented, this.authToken)) {
        res
          .writeHead(401, { "content-type": "text/plain" })
          .end(
            authHeader === undefined
              ? "missing bearer token\n"
              : "invalid bearer token\n",
          );
        return;
      }
    }

    let rawBody: Buffer | null;
    try {
      rawBody = await readBoundedBody(req, this.maxRequestBytes);
    } catch {
      res
        .writeHead(400, { "content-type": "text/plain" })
        .end("request body unreadable\n");
      return;
    }
    if (rawBody === null) {
      res
        .writeHead(413, {
          "content-type": "text/plain",
          connection: "close",
        })
        .end("request body too large\n");
      return;
    }

    const sendRpc = (
      id: unknown,
      payload:
        | { readonly ok: true; readonly result: unknown }
        | { readonly ok: false; readonly error: RpcError },
    ) => {
      const body = payload.ok
        ? { jsonrpc: "2.0", id, result: payload.result }
        : {
            jsonrpc: "2.0",
            id,
            error: { code: payload.error.code, message: payload.error.message },
          };
      res
        .writeHead(200, { "content-type": "application/json" })
        .end(JSON.stringify(body));
    };

    const parsed = parseJsonRpcEnvelope(rawBody);
    if (!parsed.ok) {
      sendRpc(parsed.id, { ok: false, error: parsed.error });
      return;
    }

    try {
      const result = await this.dispatch(parsed.method, parsed.params);
      sendRpc(parsed.id, { ok: true, result });
    } catch (error) {
      const rpcError =
        error instanceof RpcError
          ? error
          : RpcError.app(
              error instanceof Error ? error.message : String(error),
            );
      sendRpc(parsed.id, { ok: false, error: rpcError });
    }
  }

  private async dispatch(
    method: string,
    params: readonly unknown[],
  ): Promise<unknown> {
    switch (method) {
      case "header.NetworkHead":
      case "header.LocalHead": {
        expectParams(params, 0, method);
        const head = this.store.headHeight.toString();
        return {
          header: {
            version: { block: "11" },
            chain_id: "midgard-celestia-mock",
            height: head,
            time: new Date().toISOString(),
          },
          commit: { height: head },
        };
      }
      case "blob.Submit": {
        if (this.failNextSubmits > 0) {
          this.failNextSubmits -= 1;
          throw RpcError.app("injected failure: blob.Submit");
        }
        expectParams(params, 2, "blob.Submit");
        const blobList = params[0];
        if (!Array.isArray(blobList)) {
          throw RpcError.params("blobs must be an array");
        }
        if (blobList.length === 0) {
          throw RpcError.params("no blobs to submit");
        }
        checkSubmitOptions(params[1]);
        const decoded = blobList.map((raw, idx) =>
          decodeBlob(raw, idx, this.maxBlobBytes),
        );
        if (this.latencyMs > 0) {
          await sleep(this.latencyMs);
        }
        const height = await this.enqueueAppend(() =>
          this.store.appendHeight(decoded),
        );
        return Number(height);
      }
      case "blob.Get": {
        expectParams(params, 3, "blob.Get");
        const height = decodeHeight(params[0]);
        const namespaceBase64 = decodeNamespace(params[1]).toString("base64");
        const commitmentBase64 = decodeCommitment(params[2]).toString("base64");
        checkHeight(this.store.headHeight, height);
        const blobs = this.store.getBlobsAtHeight(height);
        const match = blobs?.find(
          (entry) =>
            entry.meta.namespaceBase64 === namespaceBase64 &&
            entry.meta.commitmentBase64 === commitmentBase64,
        );
        const key = blobKey(height, namespaceBase64, commitmentBase64);
        if (match === undefined || this.withheld.has(key)) {
          throw RpcError.app("blob: not found");
        }
        return this.formatBlobJson(match);
      }
      case "blob.GetAll": {
        expectParams(params, 2, "blob.GetAll");
        const height = decodeHeight(params[0]);
        if (!Array.isArray(params[1])) {
          throw RpcError.params("namespaces must be an array");
        }
        const namespaces = params[1].map((raw) =>
          decodeNamespace(raw).toString("base64"),
        );
        checkHeight(this.store.headHeight, height);
        const blobs = this.store.getBlobsAtHeight(height);
        const found: Record<string, unknown>[] = [];
        if (blobs !== undefined) {
          for (const ns of namespaces) {
            for (const entry of blobs) {
              if (entry.meta.namespaceBase64 !== ns) continue;
              const key = blobKey(
                height,
                entry.meta.namespaceBase64,
                entry.meta.commitmentBase64,
              );
              if (this.withheld.has(key)) continue;
              found.push(this.formatBlobJson(entry));
            }
          }
        }
        // celestia-node returns a Go nil slice (`null`) when nothing matches.
        return found.length === 0 ? null : found;
      }
      default:
        throw new RpcError(METHOD_NOT_FOUND, `method '${method}' not found`);
    }
  }
}
