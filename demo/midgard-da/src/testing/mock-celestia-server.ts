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
  mockBlobKey,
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

const MAX_REQUEST_BYTES = 32 * 1024 * 1024;

export type MockCelestiaServerOptions = {
  /** Require `Authorization: Bearer <token>` on every JSON-RPC POST request. */
  readonly authToken?: string;
  /** Initial head height before any submit (default `1n`). */
  readonly initialHeight?: bigint;
  /** Maximum decoded blob data size in bytes (default `1_800_000`). */
  readonly maxBlobBytes?: number;
  /**
   * Persist blob payloads (`blobs.bin`) and committed height index (`index.jsonl`)
   * in this directory instead of keeping payloads in memory. Re-opening on the
   * same directory restores all previously committed blobs and head height.
   */
  readonly dataDir?: string;
};

const assertSafeInt = (name: string, value: number, min: number): number => {
  if (!Number.isSafeInteger(value) || value < min) {
    throw new RangeError(`${name} must be a safe integer >= ${min.toString()}`);
  }
  return value;
};

const sendRpcResult = (
  res: ServerResponse,
  id: unknown,
  result: unknown,
): void => {
  res
    .writeHead(200, { "content-type": "application/json" })
    .end(JSON.stringify({ jsonrpc: "2.0", id, result }));
};

const sendRpcError = (
  res: ServerResponse,
  id: unknown,
  error: RpcError,
): void => {
  res.writeHead(200, { "content-type": "application/json" }).end(
    JSON.stringify({
      jsonrpc: "2.0",
      id,
      error: { code: error.code, message: error.message },
    }),
  );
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
 * (`blob.Submit`, `blob.Get`, `header.NetworkHead`), share-version 0 only.
 */
export class MockCelestiaServer {
  private readonly server: Server;
  private readonly authTokenBuf?: Buffer;
  private readonly maxBlobBytes: number;
  private readonly store: MockCelestiaBlobStore;
  private readonly withheld = new Set<string>();
  private readonly corrupted = new Map<string, string>();
  private listenUrl: string | null = null;

  constructor(options: MockCelestiaServerOptions = {}) {
    const initialHeight = options.initialHeight ?? 1n;
    if (initialHeight < 1n) {
      throw new RangeError("initialHeight must be >= 1");
    }
    this.authTokenBuf =
      options.authToken !== undefined
        ? Buffer.from(options.authToken, "utf8")
        : undefined;
    this.maxBlobBytes = assertSafeInt(
      "maxBlobBytes",
      options.maxBlobBytes ?? DEFAULT_CELESTIA_MAX_ENVELOPE_BYTES,
      1,
    );
    this.store = new MockCelestiaBlobStore({
      initialHeight,
      dataDir: options.dataDir,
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

  withholdBlob(
    height: bigint,
    namespaceBase64: string,
    commitmentBase64: string,
  ): void {
    this.withheld.add(mockBlobKey(height, namespaceBase64, commitmentBase64));
  }

  corruptBlob(
    height: bigint,
    namespaceBase64: string,
    commitmentBase64: string,
    corruptedBytes: Uint8Array,
  ): void {
    this.corrupted.set(
      mockBlobKey(height, namespaceBase64, commitmentBase64),
      Buffer.from(corruptedBytes).toString("base64"),
    );
  }

  restoreBlob(
    height: bigint,
    namespaceBase64: string,
    commitmentBase64: string,
  ): void {
    const key = mockBlobKey(height, namespaceBase64, commitmentBase64);
    this.withheld.delete(key);
    this.corrupted.delete(key);
  }

  private formatBlobJson(
    entry: StoredBlobEntry,
    key: string,
  ): Record<string, unknown> {
    const { meta } = entry;
    const dataBase64 =
      this.corrupted.get(key) ??
      this.store.readBlobData(entry).toString("base64");
    return {
      namespace: meta.namespaceBase64,
      data: dataBase64,
      share_version: 0,
      commitment: meta.commitmentBase64,
    };
  }

  private async handleRequest(
    req: IncomingMessage,
    res: ServerResponse,
  ): Promise<void> {
    if (req.method !== "POST") {
      res
        .writeHead(405, { "content-type": "text/plain" })
        .end("JSON-RPC requests must be sent with POST\n");
      return;
    }

    if (this.authTokenBuf !== undefined) {
      const authHeader = req.headers.authorization;
      const presented =
        typeof authHeader === "string" && authHeader.startsWith("Bearer ")
          ? Buffer.from(authHeader.slice("Bearer ".length), "utf8")
          : undefined;
      if (
        presented === undefined ||
        presented.length !== this.authTokenBuf.length ||
        !timingSafeEqual(presented, this.authTokenBuf)
      ) {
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
      rawBody = await readBoundedBody(req, MAX_REQUEST_BYTES);
    } catch {
      res
        .writeHead(400, { "content-type": "text/plain" })
        .end("request body unreadable\n");
      return;
    }
    if (rawBody === null) {
      res
        .writeHead(413, { "content-type": "text/plain", connection: "close" })
        .end("request body too large\n");
      return;
    }

    const parsed = parseJsonRpcEnvelope(rawBody);
    if (!parsed.ok) {
      sendRpcError(res, parsed.id, parsed.error);
      return;
    }

    try {
      const result = this.dispatch(parsed.method, parsed.params);
      sendRpcResult(res, parsed.id, result);
    } catch (error) {
      const rpcError =
        error instanceof RpcError
          ? error
          : RpcError.app(
              error instanceof Error ? error.message : String(error),
            );
      sendRpcError(res, parsed.id, rpcError);
    }
  }

  private dispatch(method: string, params: readonly unknown[]): unknown {
    switch (method) {
      case "header.NetworkHead": {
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
        return Number(this.store.appendHeight(decoded));
      }
      case "blob.Get": {
        expectParams(params, 3, "blob.Get");
        const height = decodeHeight(params[0]);
        const namespaceBase64 = decodeNamespace(params[1]).toString("base64");
        const commitmentBase64 = decodeCommitment(params[2]).toString("base64");
        checkHeight(this.store.headHeight, height);
        const key = mockBlobKey(height, namespaceBase64, commitmentBase64);
        const match = this.store.getBlob(key);
        if (match === undefined || this.withheld.has(key)) {
          throw RpcError.app("blob: not found");
        }
        return this.formatBlobJson(match, key);
      }
      default:
        throw new RpcError(METHOD_NOT_FOUND, `method '${method}' not found`);
    }
  }
}
