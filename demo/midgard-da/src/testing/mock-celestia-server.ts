import {
  createServer,
  type IncomingMessage,
  type Server,
  type ServerResponse,
} from "node:http";
import type { AddressInfo } from "node:net";

import {
  shareCommitment,
  validateUserNamespace,
} from "../engine/celestia-commitment.js";

type StoredBlob = {
  readonly namespaceBase64: string;
  readonly dataBase64: string;
  readonly shareVersion: number;
  readonly commitmentBase64: string;
  readonly index: number;
};

export type MockCelestiaServerOptions = {
  readonly authToken?: string;
  readonly initialHeight?: bigint;
};

const blobKey = (
  height: bigint,
  namespaceBase64: string,
  commitmentBase64: string,
): string => `${height.toString()}:${namespaceBase64}:${commitmentBase64}`;

/**
 * Local in-process Celestia JSON-RPC mock server speaking `celestia-node`
 * OpenRPC v0.34.4 (`blob.Submit`, `blob.Get`, `blob.GetAll`, `header.NetworkHead`).
 * Independently recomputes NMT/RFC-6962 share commitments on `blob.Submit` and
 * rejects mismatches, matching `mdl2-da`'s mock Celestia node.
 */
export class MockCelestiaServer {
  private readonly server: Server;
  private readonly authToken?: string;
  private headHeight: bigint;
  private readonly blobs = new Map<string, StoredBlob>();
  private readonly blobsByHeight = new Map<bigint, StoredBlob[]>();
  private readonly withheld = new Set<string>();
  private readonly corrupted = new Map<string, string>();
  private failNextSubmitMessage: string | null = null;
  private listenUrl: string | null = null;

  constructor(options: MockCelestiaServerOptions = {}) {
    this.authToken = options.authToken;
    this.headHeight = options.initialHeight ?? 10n;
    this.server = createServer((req, res) => {
      void this.handleRequest(req, res);
    });
  }

  async start(host = "127.0.0.1", port = 0): Promise<string> {
    if (this.listenUrl !== null) return this.listenUrl;
    await new Promise<void>((resolve, reject) => {
      this.server.once("error", reject);
      this.server.listen(port, host, () => {
        this.server.removeListener("error", reject);
        resolve();
      });
    });
    const addr = this.server.address() as AddressInfo;
    this.listenUrl = `http://${host}:${addr.port.toString()}`;
    return this.listenUrl;
  }

  async close(): Promise<void> {
    if (this.listenUrl === null) return;
    await new Promise<void>((resolve, reject) => {
      this.server.close((err) => (err ? reject(err) : resolve()));
    });
    this.listenUrl = null;
  }

  get url(): string {
    if (this.listenUrl === null) {
      throw new Error("MockCelestiaServer has not been started");
    }
    return this.listenUrl;
  }

  get currentHeight(): bigint {
    return this.headHeight;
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

  failNextSubmit(message: string): void {
    this.failNextSubmitMessage = message;
  }

  private async handleRequest(
    req: IncomingMessage,
    res: ServerResponse,
  ): Promise<void> {
    if (req.method !== "POST") {
      res.writeHead(405).end("Method Not Allowed");
      return;
    }
    if (
      this.authToken !== undefined &&
      req.headers.authorization !== `Bearer ${this.authToken}`
    ) {
      res.writeHead(401).end("Unauthorized");
      return;
    }
    const chunks: Buffer[] = [];
    for await (const chunk of req) {
      chunks.push(Buffer.isBuffer(chunk) ? chunk : Buffer.from(chunk));
    }
    let body: {
      readonly id?: unknown;
      readonly method?: string;
      readonly params?: unknown[];
    };
    try {
      body = JSON.parse(Buffer.concat(chunks).toString("utf8")) as typeof body;
    } catch {
      res.writeHead(400).end("Invalid JSON");
      return;
    }

    const sendResult = (result: unknown) => {
      res
        .writeHead(200, { "content-type": "application/json" })
        .end(JSON.stringify({ jsonrpc: "2.0", id: body.id ?? 1, result }));
    };
    const sendError = (code: number, message: string) => {
      res.writeHead(200, { "content-type": "application/json" }).end(
        JSON.stringify({
          jsonrpc: "2.0",
          id: body.id ?? 1,
          error: { code, message },
        }),
      );
    };

    const asString = (value: unknown): string =>
      typeof value === "string" ? value : "";

    try {
      switch (body.method ?? "") {
        case "header.NetworkHead": {
          sendResult({
            header: { height: this.headHeight.toString() },
          });
          return;
        }
        case "blob.Submit": {
          if (this.failNextSubmitMessage !== null) {
            const msg = this.failNextSubmitMessage;
            this.failNextSubmitMessage = null;
            sendError(-32000, msg);
            return;
          }
          const blobList = body.params?.[0];
          if (!Array.isArray(blobList) || blobList.length === 0) {
            sendError(-32602, "blob.Submit requires a non-empty blob array");
            return;
          }
          this.headHeight += 1n;
          const height = this.headHeight;
          const storedAtHeight: StoredBlob[] = [];
          for (const [idx, raw] of blobList.entries()) {
            const entry = raw as Record<string, unknown>;
            const nsBase64 = asString(entry.namespace);
            const dataBase64 = asString(entry.data);
            const commitmentBase64 = asString(entry.commitment);
            const shareVersion = Number(entry.share_version ?? 0);
            const nsBytes = validateUserNamespace(
              Buffer.from(nsBase64, "base64"),
            );
            const dataBytes = Buffer.from(dataBase64, "base64");
            const recomputed = shareCommitment(
              nsBytes,
              dataBytes,
              shareVersion === 1 ? 1 : 0,
            );
            if (recomputed.toString("base64") !== commitmentBase64) {
              sendError(
                -32602,
                `blob commitment mismatch: expected ${recomputed.toString("base64")}, got ${commitmentBase64}`,
              );
              return;
            }
            const stored: StoredBlob = {
              namespaceBase64: nsBase64,
              dataBase64,
              shareVersion,
              commitmentBase64,
              index: idx,
            };
            this.blobs.set(blobKey(height, nsBase64, commitmentBase64), stored);
            storedAtHeight.push(stored);
          }
          this.blobsByHeight.set(height, storedAtHeight);
          sendResult(Number(height));
          return;
        }
        case "blob.Get": {
          const height = BigInt(Number(body.params?.[0] ?? 0));
          const nsBase64 = asString(body.params?.[1]);
          const commitmentBase64 = asString(body.params?.[2]);
          const key = blobKey(height, nsBase64, commitmentBase64);
          const stored = this.blobs.get(key);
          if (stored === undefined || this.withheld.has(key)) {
            sendError(-32000, "blob: not found");
            return;
          }
          sendResult({
            namespace: stored.namespaceBase64,
            data: this.corrupted.get(key) ?? stored.dataBase64,
            share_version: stored.shareVersion,
            commitment: stored.commitmentBase64,
            index: stored.index,
          });
          return;
        }
        case "blob.GetAll": {
          const height = BigInt(Number(body.params?.[0] ?? 0));
          const nsList = Array.isArray(body.params?.[1])
            ? (body.params![1] as string[])
            : [];
          const nsSet = new Set(nsList);
          const all = (this.blobsByHeight.get(height) ?? [])
            .filter((b) => nsSet.has(b.namespaceBase64))
            .map((b) => ({
              namespace: b.namespaceBase64,
              data:
                this.corrupted.get(
                  blobKey(height, b.namespaceBase64, b.commitmentBase64),
                ) ?? b.dataBase64,
              share_version: b.shareVersion,
              commitment: b.commitmentBase64,
              index: b.index,
            }));
          sendResult(all);
          return;
        }
        default: {
          sendError(-32601, `Method not found: ${String(body.method)}`);
        }
      }
    } catch (error) {
      sendError(-32000, error instanceof Error ? error.message : String(error));
    }
  }
}
