import {
  type ChildProcessWithoutNullStreams,
  execFile,
  type ExecFileException,
  spawn,
} from "node:child_process";
import { createHash, timingSafeEqual } from "node:crypto";
import { once } from "node:events";
import { readFile } from "node:fs/promises";
import { fileURLToPath } from "node:url";
import { promisify } from "node:util";

import { midgardBlake2b256 } from "@al-ft/midgard-core/codec/hash";

import {
  encodeNativeMpfRpcFrame,
  MIN_FRAME_BYTES,
  NativeMpfRpcFrameDecoder,
  toBufferView,
} from "./codec.js";
import {
  assertBufferLength,
  assertNativeMpfHashHex,
  NATIVE_MPF_OWNER_DEFAULT_CAPS as caps,
  NATIVE_MPF_RPC_SCHEMA,
  NativeMpfRequestRefused,
  type NativeMpfRpcFrame,
  NativeMpfRpcKind,
  ZERO_EPOCH,
} from "./protocol.js";
import { NativeOwnerBinaryPinMismatchError } from "./restart-policy.js";
import {
  assertHelloAck,
  assertReady,
  encodeHello,
  encodeSetRoot,
} from "./rpc-payloads.js";

const EMPTY_BUFFER = Buffer.alloc(0);

type ExpectedRpcKinds = NativeMpfRpcKind | ReadonlySet<NativeMpfRpcKind>;

const matchesExpected = (
  expected: ExpectedRpcKinds,
  kind: NativeMpfRpcKind,
): boolean =>
  typeof expected === "number" ? expected === kind : expected.has(kind);

type PendingRequest = {
  readonly expected: ExpectedRpcKinds;
  readonly resolve: (frame: NativeMpfRpcFrame) => void;
  readonly reject: (error: Error) => void;
  readonly timer: NodeJS.Timeout;
};

type PendingPromotion = {
  readonly chunks: Buffer[];
  totalBytes: number;
  readonly resolve: (value: {
    frame: NativeMpfRpcFrame;
    bytes: Buffer;
  }) => void;
  readonly reject: (error: Error) => void;
  readonly timer: NodeJS.Timeout;
};

/** Default compiled binary path within this workspace package. */
export const defaultNativeMpfOwnerBinaryPath = (): string =>
  fileURLToPath(
    new URL("../native/target/release/architecture-g-owner", import.meta.url),
  );

export const computeBinarySha256 = async (
  binaryPath: string,
): Promise<string> =>
  createHash("sha256")
    .update(await readFile(binaryPath))
    .digest("hex");

export const assertPinnedOwnerBinary = async (
  binaryPath: string,
  binarySha256: string,
): Promise<void> => {
  const actualSha = await computeBinarySha256(binaryPath);
  if (actualSha !== binarySha256) {
    throw new NativeOwnerBinaryPinMismatchError(
      `Native MPF owner binary SHA-256 mismatch: expected=${binarySha256},actual=${actualSha}`,
    );
  }
};

const runOwner = promisify(execFile);

export const inspectNativeKvRoot = async (
  dbPath: string,
  binaryPath = defaultNativeMpfOwnerBinaryPath(),
): Promise<string | undefined> => {
  const result = await runOwner(binaryPath, ["--inspect-root", dbPath], {
    timeout: 15_000,
  }).catch((error: ExecFileException) => {
    if (error.code === 3) return undefined;
    throw new Error(
      `Native MPF KV inspect-root failed: ${error.stderr?.trim() || error.message}`,
      { cause: error },
    );
  });
  if (result === undefined) return undefined;
  const root = result.stdout.trim();
  assertNativeMpfHashHex(root, "Native MPF KV inspect-root result");
  return root;
};

export class NativeChildRpc {
  private readonly child: ChildProcessWithoutNullStreams;
  private readonly decoder: NativeMpfRpcFrameDecoder;
  private readonly handshakeTimeoutMs: number;
  private readonly pending = new Map<bigint, PendingRequest>();
  private readonly promotions = new Map<bigint, PendingPromotion>();
  private requestId = 0n;
  private ownerEpoch = ZERO_EPOCH;
  private stderr = "";
  private closed = false;
  private failureHandler: ((error: Error) => void) | undefined;

  public constructor(
    binaryPath: string,
    private readonly binarySha256: string,
    private readonly maxFrameBytes: number,
    private readonly timeoutMs: number,
    onChildSpawnForTests?: (pid: number) => void,
    dbPath?: string,
  ) {
    this.decoder = new NativeMpfRpcFrameDecoder(
      midgardBlake2b256,
      maxFrameBytes,
    );
    // A KV owner opens its database and recovers the journal before HelloAck.
    this.handshakeTimeoutMs =
      dbPath === undefined ? caps.handshakeTimeoutMs : timeoutMs;
    const args = dbPath !== undefined ? ["--rpc", "--db", dbPath] : ["--rpc"];
    this.child = spawn(binaryPath, args, {
      stdio: ["pipe", "pipe", "pipe"],
    });
    if (this.child.pid !== undefined) onChildSpawnForTests?.(this.child.pid);
    this.child.stdout.on("data", (chunk: Buffer) => this.onData(chunk));
    this.child.stderr.on("data", (chunk: Buffer) => {
      this.stderr = (this.stderr + chunk.toString("utf8")).slice(-16_384);
    });
    this.child.once("error", (error) => this.failAll(error));
    this.child.stdin.on("error", (error) => {
      this.child.kill("SIGKILL");
      this.failAll(
        new Error(
          `Native MPF owner stdin failed: ${error.message},stderr=${this.stderr}`,
          { cause: error },
        ),
      );
    });
    this.child.once("exit", (code, signal) => {
      const error = new Error(
        `Native MPF owner exited: code=${String(code)},signal=${String(signal)},stderr=${this.stderr}`,
      );
      if (code !== 0 || !this.exitedOnShutdown(error)) this.failAll(error);
    });
  }

  // Node can deliver a clean exit before ShutdownAck. Resolve that shutdown
  // and fail other pending requests without reporting a crash.
  private exitedOnShutdown(error: Error): boolean {
    const shutdown = [...this.pending].find(
      ([, pending]) => pending.expected === NativeMpfRpcKind.ShutdownAck,
    );
    if (shutdown === undefined) return false;
    const [requestId, pending] = shutdown;
    clearTimeout(pending.timer);
    this.pending.delete(requestId);
    this.failureHandler = undefined;
    this.failAll(error);
    pending.resolve({
      schema: NATIVE_MPF_RPC_SCHEMA,
      kind: NativeMpfRpcKind.ShutdownAck,
      requestId,
      ownerEpoch: this.ownerEpoch,
      payload: EMPTY_BUFFER,
    });
    return true;
  }

  public async handshake(cacheBytes: number): Promise<void> {
    const response = await this.request(
      NativeMpfRpcKind.Hello,
      encodeHello(this.binarySha256, cacheBytes),
      NativeMpfRpcKind.HelloAck,
      true,
      this.handshakeTimeoutMs,
    );
    this.ownerEpoch = assertBufferLength(response.ownerEpoch, 16, "ownerEpoch");
    assertHelloAck(response.payload, this.binarySha256, cacheBytes);
  }

  public get epoch(): Buffer {
    return Buffer.from(this.ownerEpoch);
  }

  public get isClosed(): boolean {
    return this.closed;
  }

  public setFailureHandler(handler: (error: Error) => void): void {
    this.failureHandler = handler;
  }

  public get maxPayloadBytes(): number {
    return this.maxFrameBytes - MIN_FRAME_BYTES;
  }

  public request(
    kind: NativeMpfRpcKind,
    payload: Uint8Array,
    expected: ExpectedRpcKinds,
    zeroEpoch = false,
    timeoutMs = this.timeoutMs,
  ): Promise<NativeMpfRpcFrame> {
    if (this.closed)
      return Promise.reject(new Error("Native MPF owner is closed"));
    const requestId = ++this.requestId;
    return new Promise((resolve, reject) => {
      const timer = setTimeout(() => {
        const error = new Error(
          `Native MPF RPC request timed out: kind=${kind.toString()}`,
        );
        this.child.kill("SIGKILL");
        this.failAll(error);
      }, timeoutMs);
      this.pending.set(requestId, { expected, resolve, reject, timer });
      try {
        const send = (part: NativeMpfRpcKind, bytes: Uint8Array) =>
          this.child.stdin.write(
            encodeNativeMpfRpcFrame(
              {
                schema: NATIVE_MPF_RPC_SCHEMA,
                kind: part,
                requestId,
                ownerEpoch: zeroEpoch ? ZERO_EPOCH : this.ownerEpoch,
                payload: bytes,
              },
              midgardBlake2b256,
              this.maxFrameBytes,
            ),
          );
        // One request and one reply. Enqueue all parts synchronously so another
        // caller cannot interleave a write before the final AdoptRoot frame.
        if (
          kind === NativeMpfRpcKind.AdoptRoot &&
          payload.byteLength > this.maxPayloadBytes
        ) {
          const size = Math.min(this.maxPayloadBytes, caps.maxChunkBytes);
          if (size <= 0 || payload.byteLength > caps.maxGeneratedBytes)
            throw new Error("Native MPF adoption exceeds owner limits");
          while (payload.byteLength > size) {
            send(NativeMpfRpcKind.AdoptRootChunk, payload.subarray(0, size));
            payload = payload.subarray(size);
          }
        }
        send(kind, payload);
      } catch (error) {
        clearTimeout(timer);
        this.pending.delete(requestId);
        reject(error instanceof Error ? error : new Error(String(error)));
      }
    });
  }

  public promotion(
    generationId: Uint8Array,
    timeoutMs: number,
  ): Promise<{ frame: NativeMpfRpcFrame; bytes: Buffer }> {
    if (this.closed)
      return Promise.reject(new Error("Native MPF owner is closed"));
    const requestId = ++this.requestId;
    return new Promise((resolve, reject) => {
      const timer = setTimeout(() => {
        const error = new Error("Native MPF promotion stream timed out");
        this.child.kill("SIGKILL");
        this.failAll(error);
      }, timeoutMs);
      this.promotions.set(requestId, {
        chunks: [],
        totalBytes: 0,
        resolve,
        reject,
        timer,
      });
      try {
        this.child.stdin.write(
          encodeNativeMpfRpcFrame(
            {
              schema: NATIVE_MPF_RPC_SCHEMA,
              kind: NativeMpfRpcKind.PreparePromotion,
              requestId,
              ownerEpoch: this.ownerEpoch,
              payload: generationId,
            },
            midgardBlake2b256,
            this.maxFrameBytes,
          ),
        );
      } catch (error) {
        clearTimeout(timer);
        this.promotions.delete(requestId);
        reject(error instanceof Error ? error : new Error(String(error)));
      }
    });
  }

  private onData(chunk: Buffer): void {
    try {
      for (const frame of this.decoder.push(chunk)) this.dispatch(frame);
    } catch (error) {
      this.child.kill("SIGKILL");
      this.failAll(error instanceof Error ? error : new Error(String(error)));
    }
  }

  private dispatch(frame: NativeMpfRpcFrame): void {
    if (!timingSafeEqual(frame.ownerEpoch, this.ownerEpoch)) {
      if (
        !(
          this.ownerEpoch.equals(ZERO_EPOCH) &&
          frame.kind === NativeMpfRpcKind.HelloAck
        )
      ) {
        throw new Error("Native MPF RPC response owner epoch mismatch");
      }
    }
    const promotion = this.promotions.get(frame.requestId);
    if (promotion !== undefined) {
      if (frame.kind === NativeMpfRpcKind.PromotionChunk) {
        const nextTotal = promotion.totalBytes + frame.payload.byteLength;
        if (nextTotal > caps.maxGeneratedBytes) {
          throw new Error(
            "Native MPF promotion stream exceeds generated-byte cap",
          );
        }
        promotion.chunks.push(toBufferView(frame.payload));
        promotion.totalBytes = nextTotal;
        return;
      }
      clearTimeout(promotion.timer);
      this.promotions.delete(frame.requestId);
      if (frame.kind === NativeMpfRpcKind.Error) {
        promotion.reject(
          new NativeMpfRequestRefused(
            toBufferView(frame.payload).toString("utf8"),
          ),
        );
      } else if (frame.kind !== NativeMpfRpcKind.PromotionEnd) {
        promotion.reject(
          new Error(
            `Unexpected native MPF promotion response ${frame.kind.toString()}`,
          ),
        );
      } else {
        const bytes =
          promotion.chunks.length === 0
            ? EMPTY_BUFFER
            : promotion.chunks.length === 1
              ? promotion.chunks[0]!
              : Buffer.concat(promotion.chunks, promotion.totalBytes);
        promotion.resolve({ frame, bytes });
      }
      return;
    }
    const pending = this.pending.get(frame.requestId);
    if (pending === undefined) {
      throw new Error(
        `Native MPF RPC unsolicited response id=${frame.requestId.toString()}`,
      );
    }
    clearTimeout(pending.timer);
    this.pending.delete(frame.requestId);
    if (frame.kind === NativeMpfRpcKind.Error) {
      pending.reject(
        new NativeMpfRequestRefused(
          toBufferView(frame.payload).toString("utf8"),
        ),
      );
    } else if (!matchesExpected(pending.expected, frame.kind)) {
      pending.reject(
        new Error(
          `Unexpected native MPF RPC response kind ${frame.kind.toString()}`,
        ),
      );
    } else {
      pending.resolve(frame);
    }
  }

  private failAll(error: Error): void {
    if (this.closed) return;
    this.closed = true;
    for (const pending of this.pending.values()) {
      clearTimeout(pending.timer);
      pending.reject(error);
    }
    this.pending.clear();
    for (const pending of this.promotions.values()) {
      clearTimeout(pending.timer);
      pending.reject(error);
    }
    this.promotions.clear();
    this.failureHandler?.(error);
  }

  public unref(): void {
    this.child.unref();
    for (const stream of [
      this.child.stdin,
      this.child.stdout,
      this.child.stderr,
    ]) {
      const candidate = stream as unknown as { unref?: () => void };
      candidate.unref?.();
    }
  }

  public async close(): Promise<void> {
    if (this.closed) return;
    await this.request(
      NativeMpfRpcKind.Shutdown,
      EMPTY_BUFFER,
      NativeMpfRpcKind.ShutdownAck,
      false,
      caps.shutdownTimeoutMs,
    );
    this.closed = true;
    this.child.stdin.end();
    // ShutdownAck precedes the final flush and release of the database lock.
    if (this.child.exitCode === null && this.child.signalCode === null) {
      this.child.ref();
      await once(this.child, "exit");
    }
  }
}

export const setChildRoot = async (
  rpc: NativeChildRpc,
  root: string,
): Promise<void> => {
  const ready = await rpc.request(
    NativeMpfRpcKind.SetRoot,
    encodeSetRoot(root),
    NativeMpfRpcKind.Ready,
  );
  assertReady(ready.payload, root);
};

export const startNativeChild = async ({
  options,
  root,
}: {
  readonly options: {
    readonly binaryPath: string;
    readonly binarySha256: string;
    readonly skipBinaryHashCheck?: boolean;
    readonly maxFrameBytes: number;
    readonly requestTimeoutMs: number;
    readonly nodeCacheBytes: number;
    readonly dbPath?: string;
    readonly onChildSpawnForTests?: (pid: number) => void;
  };
  readonly root?: string;
}): Promise<NativeChildRpc> => {
  if (options.skipBinaryHashCheck !== true) {
    await assertPinnedOwnerBinary(options.binaryPath, options.binarySha256);
  }
  const rpc = new NativeChildRpc(
    options.binaryPath,
    options.binarySha256,
    options.maxFrameBytes,
    options.requestTimeoutMs,
    options.onChildSpawnForTests,
    options.dbPath,
  );
  try {
    await rpc.handshake(options.nodeCacheBytes);
    if (root !== undefined) {
      await setChildRoot(rpc, root);
    }
    return rpc;
  } catch (error) {
    await rpc.close().catch(() => undefined);
    throw error;
  }
};
