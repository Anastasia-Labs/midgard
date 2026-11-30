import { type ChildProcessWithoutNullStreams, spawn } from "node:child_process";
import { createHash, timingSafeEqual } from "node:crypto";
import { readFile } from "node:fs/promises";
import { fileURLToPath } from "node:url";

import { midgardBlake2b256 } from "@al-ft/midgard-core/codec/hash";

import { encodeNativeMpfRpcFrame, NativeMpfRpcFrameDecoder } from "./codec.js";
import {
  assertBufferLength,
  NATIVE_MPF_OWNER_DEFAULT_CAPS,
  NATIVE_MPF_RPC_SCHEMA,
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

type PendingRequest = {
  readonly expected: ReadonlySet<NativeMpfRpcKind>;
  readonly resolve: (frame: NativeMpfRpcFrame) => void;
  readonly reject: (error: Error) => void;
  readonly timer: NodeJS.Timeout;
};

type PendingPromotion = {
  readonly chunks: Buffer[];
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

export class NativeChildRpc {
  private readonly child: ChildProcessWithoutNullStreams;
  private readonly decoder: NativeMpfRpcFrameDecoder;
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
  ) {
    this.decoder = new NativeMpfRpcFrameDecoder(
      (chunks) => midgardBlake2b256(chunks),
      maxFrameBytes,
    );
    this.child = spawn(binaryPath, ["--rpc"], {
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
      this.failAll(
        new Error(
          `Native MPF owner exited: code=${String(code)},signal=${String(signal)},stderr=${this.stderr}`,
        ),
      );
    });
  }

  public async handshake(cacheBytes: number): Promise<void> {
    const response = await this.request(
      NativeMpfRpcKind.Hello,
      encodeHello(this.binarySha256, cacheBytes),
      new Set([NativeMpfRpcKind.HelloAck]),
      true,
      NATIVE_MPF_OWNER_DEFAULT_CAPS.handshakeTimeoutMs,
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

  public request(
    kind: NativeMpfRpcKind,
    payload: Uint8Array,
    expected: ReadonlySet<NativeMpfRpcKind>,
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
        this.child.stdin.write(
          encodeNativeMpfRpcFrame(
            {
              schema: NATIVE_MPF_RPC_SCHEMA,
              kind,
              requestId,
              ownerEpoch: zeroEpoch ? ZERO_EPOCH : this.ownerEpoch,
              payload,
            },
            (chunks) => midgardBlake2b256(chunks),
            this.maxFrameBytes,
          ),
        );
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
      this.promotions.set(requestId, { chunks: [], resolve, reject, timer });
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
            (chunks) => midgardBlake2b256(chunks),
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
    if (!timingSafeEqual(Buffer.from(frame.ownerEpoch), this.ownerEpoch)) {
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
        const total = promotion.chunks.reduce(
          (sum, value) => sum + value.length,
          0,
        );
        if (
          total + frame.payload.byteLength >
          NATIVE_MPF_OWNER_DEFAULT_CAPS.maxGeneratedBytes
        ) {
          throw new Error(
            "Native MPF promotion stream exceeds generated-byte cap",
          );
        }
        promotion.chunks.push(Buffer.from(frame.payload));
        return;
      }
      clearTimeout(promotion.timer);
      this.promotions.delete(frame.requestId);
      if (frame.kind === NativeMpfRpcKind.Error) {
        promotion.reject(
          new Error(Buffer.from(frame.payload).toString("utf8")),
        );
      } else if (frame.kind !== NativeMpfRpcKind.PromotionEnd) {
        promotion.reject(
          new Error(
            `Unexpected native MPF promotion response ${frame.kind.toString()}`,
          ),
        );
      } else {
        promotion.resolve({ frame, bytes: Buffer.concat(promotion.chunks) });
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
      pending.reject(new Error(Buffer.from(frame.payload).toString("utf8")));
    } else if (!pending.expected.has(frame.kind)) {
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

  public async close(): Promise<void> {
    if (this.closed) return;
    await this.request(
      NativeMpfRpcKind.Shutdown,
      Buffer.alloc(0),
      new Set([NativeMpfRpcKind.ShutdownAck]),
      false,
      NATIVE_MPF_OWNER_DEFAULT_CAPS.shutdownTimeoutMs,
    );
    this.closed = true;
    this.child.stdin.end();
  }
}

export const setChildRoot = async (
  rpc: NativeChildRpc,
  root: string,
): Promise<void> => {
  const ready = await rpc.request(
    NativeMpfRpcKind.SetRoot,
    encodeSetRoot(root),
    new Set([NativeMpfRpcKind.Ready]),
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
    readonly maxFrameBytes: number;
    readonly requestTimeoutMs: number;
    readonly nodeCacheBytes: number;
    readonly onChildSpawnForTests?: (pid: number) => void;
  };
  readonly root: string;
}): Promise<NativeChildRpc> => {
  await assertPinnedOwnerBinary(options.binaryPath, options.binarySha256);
  const rpc = new NativeChildRpc(
    options.binaryPath,
    options.binarySha256,
    options.maxFrameBytes,
    options.requestTimeoutMs,
    options.onChildSpawnForTests,
  );
  try {
    await rpc.handshake(options.nodeCacheBytes);
    await setChildRoot(rpc, root);
    return rpc;
  } catch (error) {
    await rpc.close().catch(() => undefined);
    throw error;
  }
};
