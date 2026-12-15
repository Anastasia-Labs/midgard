import { timingSafeEqual } from "node:crypto";
import { MessageChannel, type MessagePort } from "node:worker_threads";

import { MAX_COMMIT_BLOCKS } from "@al-ft/midgard-core/da-blob";
import {
  createRetainedReplay,
  type Ledger,
} from "@al-ft/midgard-fault-proofs/ledger-store";
import {
  assertPinnedOwnerBinary,
  decodeAppliedResponse,
  decodeDiagnostics,
  encodeScratchRootRequest,
  hashRecoveryId,
  NativeChildRpc,
  NativeMpfRequestRefused,
  type NativeMpfWitnessMode,
  type NativeMpfWitnessResult,
  type NativeOwnerRestartHealth,
  NativeOwnerRestartPolicy,
  requestScratchRoot,
  rpcReadMembership,
  startNativeChild,
} from "@al-ft/midgard-mpf-native";

import { prepareEventFlatDigest } from "../../workers/utils/mpf-event-flat-digest.js";
import {
  assertNativeMpfGenerationHandle,
  assertNativeMpfHashHex,
  NATIVE_MPF_OWNER_DEFAULT_CAPS,
  NATIVE_MPF_REPLAY_SCHEMA,
  type NativeMpfApplyResult,
  type NativeMpfCanonicalRootRecovery,
  type NativeMpfGenerationHandle,
  type NativeMpfOwnerDiagnostics,
  type NativeMpfOwnerService,
  NativeMpfRpcKind,
  type PersistedNativeMpfReplay,
  type ReplayDelta,
} from "./protocol.js";
import {
  assertRetainedForRestore,
  classifyKvApplyError,
  createOwnerLedgerSource,
  kvDurableRoot,
  kvGetRecoveryReceipt,
  kvHasRoot,
  kvPromoteEpoch,
  kvProveWitness,
  kvRetainRoots,
  kvRewindToRoot,
  openOwnerLedgerAt,
  persistOwnerLedgerView,
} from "./service.kv-helpers.js";
import {
  createOwnerLedgerLock,
  type LedgerRetention,
} from "./service.ledger-lock.js";
import {
  assertStoredHash,
  digest,
  EVENT_LOG_DIGEST_DOMAIN,
  type NativeMpfOwnerServiceOptions,
  type NormalizedNativeMpfOwnerServiceOptions,
  prepareNativeOwnerOptions,
  type WorkerGenerationLease,
} from "./service.normalize-owner-options.js";
import type {
  LedgerOutputReader,
  NativeOwnerLedger,
} from "./service.open-ledger.js";
import {
  parseWorkerRequest,
  readWorkerNodes,
  workerGenerationKey,
} from "./service.read-worker-nodes.js";

export class ProductionNativeMpfOwnerService implements NativeMpfOwnerService {
  private readonly workerPorts = new Set<MessagePort>();
  private readonly workerPortLastRequestId = new Map<MessagePort, number>();
  private readonly workerGenerationLeases = new Map<
    string,
    WorkerGenerationLease
  >();
  private childRestarts = 0;
  private readonly restartPolicy: NativeOwnerRestartPolicy;
  private restartPromise: Promise<void> | undefined;
  private closing = false;
  private activeOperations = 0;
  private restoration: Promise<void> | undefined;
  private recoveryFailure: Error | undefined;
  private lastChildError: Error | undefined;
  private applyTail: Promise<unknown> = Promise.resolve();
  private readonly withLedgerLock = createOwnerLedgerLock();
  private readonly replay: ReturnType<typeof createRetainedReplay>;
  private readonly retained: {
    handle: NativeMpfGenerationHandle;
    epoch: number;
    digest: string;
  }[] = [];

  private constructor(
    private readonly dbPath: string,
    readOutputs: LedgerOutputReader,
    private rpc: NativeChildRpc,
    private readonly binarySha256: string,
    private durableRoot: string,
    private readonly options: NormalizedNativeMpfOwnerServiceOptions,
  ) {
    this.restartPolicy = new NativeOwnerRestartPolicy(options);
    const getRpc = () => this.ensureRpc();
    this.replay = createRetainedReplay(
      createOwnerLedgerSource(getRpc, readOutputs),
      {
        fork: (root) => this.forkRoot(root, NativeMpfRpcKind.ForkRetained),
        applyEvents: this.applyEvents.bind(this),
        applyIncremental: this.applyIncremental.bind(this),
        discard: this.discard.bind(this),
      },
      getRpc,
    );
  }

  /** Takes ownership of the KV store at `ledger.dbPath` inside `architecture-g-owner --rpc --db`. */
  public static async create(
    ledger: NativeOwnerLedger,
    options: NativeMpfOwnerServiceOptions,
  ): Promise<ProductionNativeMpfOwnerService> {
    let rpc: NativeChildRpc | undefined;
    try {
      await prepareEventFlatDigest();
      const normalized = await prepareNativeOwnerOptions(options);
      const { binaryPath, binarySha256 } = normalized;
      assertNativeMpfHashHex(binarySha256, "binarySha256");
      await assertPinnedOwnerBinary(binaryPath, binarySha256);
      rpc = await startNativeChild({
        options: { ...normalized, dbPath: ledger.dbPath },
      });
      const marker = assertStoredHash(await kvDurableRoot(rpc), "durableRoot");
      const service = new ProductionNativeMpfOwnerService(
        ledger.dbPath,
        ledger.readOutputs,
        rpc,
        binarySha256,
        marker,
        normalized,
      );
      service.installFailureHandler(rpc);
      return service;
    } catch (error) {
      await rpc?.close().catch(() => undefined);
      throw error;
    }
  }

  public currentDurableRoot = (): string => {
    this.assertCanOperate();
    return this.durableRoot;
  };

  public fork(baseRoot: string): Promise<NativeMpfGenerationHandle> {
    return this.forkRoot(baseRoot, NativeMpfRpcKind.Fork);
  }

  private forkRoot(
    baseRoot: string,
    kind: NativeMpfRpcKind.Fork | NativeMpfRpcKind.ForkRetained,
  ): Promise<NativeMpfGenerationHandle> {
    return this.runOperation(async () => {
      const rpc = await this.ensureRpc();
      assertNativeMpfHashHex(baseRoot, "baseRoot");
      if (kind === NativeMpfRpcKind.Fork && baseRoot !== this.durableRoot) {
        throw new Error(
          `Native MPF fork base is stale: requested=${baseRoot},durable=${this.durableRoot}`,
        );
      }
      const response = await rpc.request(
        kind,
        Buffer.from(baseRoot, "hex"),
        NativeMpfRpcKind.Forked,
      );
      const payload = Buffer.from(response.payload);
      if (
        payload.length !== 48 ||
        payload.subarray(16).toString("hex") !== baseRoot
      ) {
        throw new Error("Native MPF Forked payload is invalid");
      }
      return {
        ownerEpoch: rpc.epoch,
        generationId: Buffer.from(payload.subarray(0, 16)),
        baseRoot,
      };
    });
  }

  private runApply(
    kind:
      | NativeMpfRpcKind.ApplyEvents
      | NativeMpfRpcKind.ApplyIncremental
      | NativeMpfRpcKind.ApplyChild,
    handle: NativeMpfGenerationHandle,
    eventLog: Uint8Array,
  ): Promise<NativeMpfApplyResult> {
    return this.runOperation(async () => {
      const rpc = await this.ensureRpc();
      this.assertOwnedHandle(handle, rpc);
      const request = Buffer.concat([handle.generationId, eventLog]);
      const log = request.subarray(handle.generationId.byteLength);
      // The owner authenticates the stream, including its digest and caps.
      // Only a fresh apply starts at the worker handle's declared base.
      if (
        kind === NativeMpfRpcKind.ApplyEvents &&
        log.subarray(28, 60).toString("hex") !== handle.baseRoot
      )
        throw new Error("Native MPF event log base differs from its handle");
      const applied = this.applyTail.then(() =>
        rpc
          .request(
            kind,
            request,
            NativeMpfRpcKind.Applied,
            false,
            NATIVE_MPF_OWNER_DEFAULT_CAPS.applyTimeoutMs,
          )
          .catch((error: unknown) => {
            throw classifyKvApplyError(error, handle.baseRoot);
          }),
      );
      this.applyTail = applied.catch(() => undefined);
      const result = decodeAppliedResponse((await applied).payload, handle);
      if (result.eventRoots.length !== log.readUInt32LE(8))
        throw new Error("Native MPF Applied event count mismatch");
      if (
        result.eventLogDigest !==
        digest(EVENT_LOG_DIGEST_DOMAIN, log).toString("hex")
      )
        throw new Error("Native MPF Applied event-log digest mismatch");
      return result;
    });
  }

  public applyEvents(
    handle: NativeMpfGenerationHandle,
    eventLog: Uint8Array,
  ): Promise<NativeMpfApplyResult> {
    return this.runApply(NativeMpfRpcKind.ApplyEvents, handle, eventLog);
  }

  public applyChild(
    handle: NativeMpfGenerationHandle,
    eventLog: Uint8Array,
  ): Promise<NativeMpfApplyResult> {
    return this.runApply(NativeMpfRpcKind.ApplyChild, handle, eventLog);
  }

  public applyIncremental(
    handle: NativeMpfGenerationHandle,
    eventLog: Uint8Array,
  ): Promise<NativeMpfApplyResult> {
    return this.runApply(NativeMpfRpcKind.ApplyIncremental, handle, eventLog);
  }

  public buildScratchRoot(
    entries: readonly { readonly key: Buffer; readonly value: Buffer }[],
  ): Promise<string> {
    return this.buildScratchRootPayload(encodeScratchRootRequest(entries));
  }

  private buildScratchRootPayload(payload: Uint8Array): Promise<string> {
    return this.runOperation(async () =>
      requestScratchRoot(await this.ensureRpc(), payload),
    );
  }

  public proveWitness(
    root: string,
    key: Buffer,
    mode: NativeMpfWitnessMode = "auto",
  ): Promise<NativeMpfWitnessResult> {
    return this.runOperation(async () =>
      kvProveWitness(await this.ensureRpc(), root, key, mode),
    );
  }

  public async discard(handle: NativeMpfGenerationHandle): Promise<void> {
    return this.runOperation(async () => {
      const rpc = await this.ensureRpc();
      this.assertOwnedHandle(handle, rpc);
      const response = await rpc.request(
        NativeMpfRpcKind.Discard,
        handle.generationId,
        NativeMpfRpcKind.Discarded,
      );
      if (
        !timingSafeEqual(
          Buffer.from(response.payload),
          Buffer.from(handle.generationId),
        )
      ) {
        throw new Error("Native MPF Discarded handle mismatch");
      }
      this.workerGenerationLeases.delete(workerGenerationKey(handle));
    });
  }

  public async promote(
    handle: NativeMpfGenerationHandle,
    blockCount?: number,
  ): Promise<void> {
    await this.commitGeneration(handle, undefined, blockCount);
  }

  public async promoteRetained(digest: string): Promise<boolean> {
    const saved = this.retained[0];
    if (saved?.digest !== digest) return false;
    return this.commitGeneration(saved.handle, saved.epoch);
  }

  private commitGeneration(
    handle: NativeMpfGenerationHandle,
    epoch?: number,
    blockCount?: number,
  ): Promise<boolean> {
    return this.runOperation(() =>
      this.withLedgerLock(async () => {
        const rpc = await this.ensureRpc();
        if (epoch !== undefined && this.retained[0]?.handle !== handle)
          return false;
        try {
          this.assertOwnedHandle(handle, rpc);
          if (handle.baseRoot !== this.durableRoot)
            throw new Error("Native MPF promotion base is stale");
        } catch (error) {
          if (epoch === undefined) throw error;
          return false;
        }
        await this.options.faultInjectionForTests?.("before_promotion_batch");
        const promoted = await kvPromoteEpoch(
          rpc,
          handle.generationId,
          epoch ?? 0,
          undefined,
          blockCount,
        ).catch((error: unknown) => {
          if (
            epoch !== undefined &&
            error instanceof NativeMpfRequestRefused &&
            (error.message === "Retained replay is stale" ||
              error.message === "Architecture G generation handle is stale")
          )
            return undefined;
          throw error;
        });
        if (epoch === undefined || promoted === undefined)
          this.retained.length = 0;
        else this.retained.shift();
        if (promoted === undefined) return false;
        await this.options.faultInjectionForTests?.(
          "after_promotion_batch_before_ack",
        );
        this.durableRoot = promoted.candidateRoot;
        this.workerGenerationLeases.delete(workerGenerationKey(handle));
        return true;
      }),
    );
  }

  public retain(
    roots: ReadonlySet<string>,
    expectedDurableRoot: string,
  ): Promise<LedgerRetention> {
    const requested = new Set(roots);
    return this.withLedgerLock(async () => {
      const rpc = await this.ensureRpc();
      // A promotion while the follower was collecting roots makes its list
      // incomplete. In particular it cannot name the new append's children.
      if (this.durableRoot !== expectedDurableRoot)
        throw new Error("Native MPF retention root changed");
      requested.add(this.durableRoot);
      for (const { handle } of this.workerGenerationLeases.values()) {
        requested.add(handle.baseRoot);
      }
      const res = await kvRetainRoots(rpc, requested);
      return { notRetained: new Set(res.notRetained) };
    });
  }

  public ledger(root: string): Promise<Ledger> {
    return openOwnerLedgerAt(() => this.ensureRpc(), this.replay.at, root);
  }

  public async persistLedger(
    ledger: Ledger,
    replay?: ReplayDelta,
  ): Promise<void> {
    await this.runOperation(() =>
      this.withLedgerLock(async () => {
        const saved = await this.replay.persist(ledger);
        if (saved === undefined) {
          await persistOwnerLedgerView(await this.ensureRpc(), ledger);
          return;
        }
        // A net delta omits cancelled outputs and can hide a replacement.
        // Require canonical inserts and every distinct inserted key in SQL.
        if (saved.handle.baseRoot === this.durableRoot)
          this.retained.length = 0;
        if (
          replay === undefined ||
          replay.produced !== saved.inserts ||
          this.retained.length === MAX_COMMIT_BLOCKS
        ) {
          this.retained.length = 0;
          return;
        }
        this.retained.push({
          handle: saved.handle,
          epoch: saved.epoch,
          digest: replay.digest,
        });
      }),
    );
  }

  public async recover(replay: PersistedNativeMpfReplay): Promise<void> {
    return this.runOperation(async () => {
      if (replay.schema !== NATIVE_MPF_REPLAY_SCHEMA) {
        throw new Error("Native MPF replay schema mismatch");
      }
      if (replay.ownerBinarySha256 !== this.binarySha256) {
        throw new Error("Native MPF replay binary SHA-256 mismatch");
      }
      const log = Buffer.from(replay.eventLog);
      if (
        digest(EVENT_LOG_DIGEST_DOMAIN, log).toString("hex") !==
        replay.eventLogDigest
      ) {
        throw new Error("Native MPF replay event-log digest mismatch");
      }
      if (replay.baseRoot !== this.durableRoot) {
        if (replay.candidateRoot === this.durableRoot) return;
        throw new Error(
          "Native MPF replay marker is neither base nor candidate",
        );
      }
      const handle = await this.fork(replay.baseRoot);
      try {
        const applied = await this.applyEvents(handle, log);
        if (
          applied.candidateRoot !== replay.candidateRoot ||
          applied.eventRoots.length !== replay.eventCount ||
          !timingSafeEqual(
            Buffer.from(applied.eventRoots.join(""), "hex"),
            Buffer.from(replay.eventRoots),
          )
        ) {
          throw new Error(
            "Native MPF replay roots diverged from durable journal",
          );
        }
        await this.promote(handle);
      } catch (error) {
        await this.discard(handle).catch(() => undefined);
        throw error;
      }
    });
  }

  public async diagnostics(): Promise<NativeMpfOwnerDiagnostics> {
    this.assertCanOperate();
    const rpc = await this.ensureRpc();
    const response = await rpc.request(
      NativeMpfRpcKind.Diagnostics,
      Buffer.alloc(0),
      NativeMpfRpcKind.DiagnosticsResult,
    );
    return {
      ownerEpoch: rpc.epoch,
      ...decodeDiagnostics(response.payload),
      childRestarts: this.childRestarts,
    };
  }

  protected checkRootRetained(
    rpc: NativeChildRpc,
    root: string,
  ): Promise<boolean> {
    return kvHasRoot(rpc, root);
  }

  public restoreCanonicalRoot(
    plan: NativeMpfCanonicalRootRecovery,
  ): Promise<void> {
    let captured: NativeMpfCanonicalRootRecovery;
    try {
      captured = {
        recoveryId: plan.recoveryId,
        expectedRoot: plan.expectedRoot,
        targetRoot: plan.targetRoot,
      };
      this.assertCanOperate();
      if (this.activeOperations !== 0 || this.restartPromise !== undefined) {
        throw new Error(
          "Native MPF canonical recovery requires drained operations",
        );
      }
      assertNativeMpfHashHex(captured.recoveryId, "recoveryId");
      assertNativeMpfHashHex(captured.expectedRoot, "expectedRoot");
      assertNativeMpfHashHex(captured.targetRoot, "targetRoot");
    } catch (error) {
      return Promise.reject(
        error instanceof Error ? error : new Error(String(error)),
      );
    }
    const restore = this.withLedgerLock(async () => {
      await this.restoreRetainedRoot(captured);
    });
    this.restoration = restore;
    void restore
      .finally(() => {
        if (this.restoration === restore) this.restoration = undefined;
      })
      .catch(() => undefined);
    return restore;
  }

  private async restoreRetainedRoot(
    plan: NativeMpfCanonicalRootRecovery,
  ): Promise<void> {
    const record = JSON.stringify({
      recoveryId: plan.recoveryId,
      expectedRoot: plan.expectedRoot,
      targetRoot: plan.targetRoot,
    });
    const rpc = await this.ensureRpc();
    const marker = assertStoredHash(await kvDurableRoot(rpc), "durableRoot");
    const previous = await kvGetRecoveryReceipt(rpc, plan.recoveryId);
    if (previous !== undefined && previous !== record) {
      throw new Error(
        "Native MPF canonical recovery identifier conflicts with retained plan",
      );
    }
    if (marker === plan.targetRoot && previous === record) {
      if (this.durableRoot !== marker) {
        throw new Error(
          "Native MPF canonical recovery is committed but not installed yet",
        );
      }
      return;
    }
    if (
      marker !== plan.expectedRoot ||
      this.durableRoot !== plan.expectedRoot
    ) {
      throw new Error("Native MPF canonical recovery base changed");
    }
    await assertRetainedForRestore(
      (root) => this.checkRootRetained(rpc, root),
      plan.targetRoot,
    );
    const diag = await rpc.request(
      NativeMpfRpcKind.Diagnostics,
      Buffer.alloc(0),
      NativeMpfRpcKind.DiagnosticsResult,
    );
    if (decodeDiagnostics(diag.payload).activeGenerations !== 0) {
      throw new Error(
        "Native MPF canonical recovery requires drained generations",
      );
    }
    let committed = false;
    try {
      await this.options.faultInjectionForTests?.("before_root_restore_batch");
      await kvRewindToRoot(rpc, {
        targetRoot: plan.targetRoot,
        expectedRoot: plan.expectedRoot,
        recovery: {
          recoveryIdHash: hashRecoveryId(plan.recoveryId),
          receipt: Buffer.from(record, "utf8"),
        },
      });
      committed = true;
      await this.options.faultInjectionForTests?.(
        "after_root_restore_batch_before_ack",
      );
      this.durableRoot = plan.targetRoot;
      this.workerGenerationLeases.clear();
    } catch (error) {
      if (committed) {
        this.recoveryFailure =
          error instanceof Error ? error : new Error(String(error));
      }
      throw error;
    }
  }

  public terminalFailure(): Error | undefined {
    this.resumeRestart();
    return this.refusal();
  }

  public restartHealth(): NativeOwnerRestartHealth {
    return this.restartPolicy.health();
  }

  private refusal(): Error | undefined {
    const held = this.restartPolicy.held();
    if (held !== undefined) return held;
    if (this.recoveryFailure !== undefined) {
      return new Error(
        "Native MPF canonical recovery is not installed yet; the owner restarts from its durable root",
        { cause: this.recoveryFailure },
      );
    }
    return undefined;
  }

  private resumeRestart(): void {
    if (
      this.closing ||
      this.restartPromise !== undefined ||
      this.restoration !== undefined ||
      (this.recoveryFailure === undefined && !this.rpc.isClosed) ||
      this.restartPolicy.held() !== undefined
    )
      return;
    void this.scheduleRestart().catch(() => undefined);
  }

  private assertCanOperate(): void {
    if (this.closing) throw new Error("Native MPF owner service is closed");
    const refusal = this.refusal();
    if (refusal !== undefined) {
      this.resumeRestart();
      throw refusal;
    }
    if (this.restoration !== undefined) {
      throw new Error("Native MPF canonical recovery is in progress");
    }
  }

  private async runOperation<A>(work: () => Promise<A>): Promise<A> {
    this.assertCanOperate();
    this.activeOperations += 1;
    try {
      return await work();
    } finally {
      this.activeOperations -= 1;
    }
  }

  public createWorkerPort(): MessagePort {
    this.assertCanOperate();
    const channel = new MessageChannel();
    this.workerPorts.add(channel.port1);
    this.workerPortLastRequestId.set(channel.port1, 0);
    channel.port1.on("message", (message: unknown) => {
      void this.handleWorkerMessage(channel.port1, message);
    });
    channel.port1.once("close", () => {
      this.workerPorts.delete(channel.port1);
      this.workerPortLastRequestId.delete(channel.port1);
      void this.releaseWorkerLeases(channel.port1);
    });
    channel.port1.start();
    return channel.port2;
  }

  public async close(): Promise<void> {
    this.closing = true;
    for (const port of this.workerPorts) port.close();
    this.workerPorts.clear();
    this.workerPortLastRequestId.clear();
    this.workerGenerationLeases.clear();
    await this.restoration?.catch(() => undefined);
    this.restartPolicy.cancel();
    await this.restartPromise?.catch(() => undefined);
    await this.rpc.close();
  }

  private installFailureHandler(rpc: NativeChildRpc): void {
    rpc.setFailureHandler((error) => {
      this.lastChildError = error;
      this.workerGenerationLeases.clear();
      if (this.restartPolicy.recordFailure(error, "death")) return;
      if (
        this.restoration === undefined &&
        this.recoveryFailure === undefined
      ) {
        void this.scheduleRestart().catch(() => undefined);
      }
    });
  }

  private scheduleRestart(): Promise<void> {
    if (this.closing) {
      return Promise.reject(new Error("Native MPF owner service is closing"));
    }
    if (this.restartPromise !== undefined) return this.restartPromise;
    const held = this.restartPolicy.held();
    if (held !== undefined) return Promise.reject(held);
    const delayMs = this.restartPolicy.startRestart();
    const restart = this.restartPolicy.wait(delayMs).then(() => {
      if (this.closing) {
        throw new Error(
          "Native MPF owner service closed during restart backoff",
        );
      }
      return this.restartChild();
    });
    this.restartPromise = restart;
    void restart.then(
      () => {
        this.restartPolicy.recordStarted();
        if (this.restartPromise === restart) this.restartPromise = undefined;
      },
      (restartError: unknown) => {
        this.lastChildError =
          restartError instanceof Error
            ? restartError
            : new Error(String(restartError));
        this.restartPolicy.recordFailure(this.lastChildError, "restart");
        if (this.restartPromise === restart) this.restartPromise = undefined;
      },
    );
    return restart;
  }

  private async restartChild(): Promise<void> {
    if (!this.rpc.isClosed) await this.rpc.close().catch(() => undefined);
    const rpc = await startNativeChild({
      options: { ...this.options, dbPath: this.dbPath },
    });
    if (this.closing) {
      await rpc.close().catch(() => undefined);
      throw new Error("Native MPF owner service closed during child restart");
    }
    const marker = assertStoredHash(await kvDurableRoot(rpc), "durableRoot");
    this.rpc = rpc;
    this.durableRoot = marker;
    this.workerGenerationLeases.clear();
    this.recoveryFailure = undefined;
    this.childRestarts += 1;
    this.installFailureHandler(rpc);
  }

  private async ensureRpc(): Promise<NativeChildRpc> {
    if (this.closing) throw new Error("Native MPF owner service is closed");
    if (!this.rpc.isClosed) return this.rpc;
    await this.scheduleRestart();
    if (this.rpc.isClosed) {
      throw this.lastChildError ?? new Error("Native MPF owner restart failed");
    }
    return this.rpc;
  }

  private assertOwnedHandle(
    handle: NativeMpfGenerationHandle,
    rpc: NativeChildRpc,
  ): void {
    assertNativeMpfGenerationHandle(handle);
    if (!timingSafeEqual(Buffer.from(handle.ownerEpoch), rpc.epoch)) {
      throw new Error(
        "Native MPF generation handle belongs to a stale owner epoch",
      );
    }
  }

  private async handleWorkerMessage(
    port: MessagePort,
    message: unknown,
  ): Promise<void> {
    const parsed = parseWorkerRequest(
      message,
      this.workerPortLastRequestId.get(port),
    );
    if (parsed === undefined) {
      port.close();
      return;
    }
    const { requestId, request } = parsed;
    this.workerPortLastRequestId.set(port, requestId);
    try {
      let value: unknown;
      if (request.method === "fork") {
        const handle = await this.fork(String(request.baseRoot));
        if (!this.workerPorts.has(port)) {
          await this.discard(handle).catch(() => undefined);
          return;
        }
        this.workerGenerationLeases.set(workerGenerationKey(handle), {
          port,
          handle,
          journalOwned: false,
        });
        value = handle;
      } else if (
        request.method === "applyEvents" ||
        request.method === "applyChild"
      ) {
        const handle = request.handle as NativeMpfGenerationHandle;
        this.assertWorkerLease(port, handle);
        value = await this[request.method](
          handle,
          request.eventLog as Uint8Array,
        );
      } else if (request.method === "discard") {
        const handle = request.handle as NativeMpfGenerationHandle;
        this.assertWorkerLease(port, handle);
        await this.discard(handle);
      } else if (request.method === "retainForJournal") {
        this.assertWorkerLease(
          port,
          request.handle as NativeMpfGenerationHandle,
        ).journalOwned = true;
      } else if (request.method === "readMembership") {
        value = await rpcReadMembership(
          await this.ensureRpc(),
          request.payload as Uint8Array,
        );
      } else if (request.method === "readNodes") {
        value = await readWorkerNodes(await this.ensureRpc(), request.hashes);
      } else if (request.method === "proveWitness") {
        value = await this.proveWitness(
          String(request.root),
          Buffer.from(request.key as Uint8Array),
          (request.mode as NativeMpfWitnessMode | undefined) ?? "auto",
        );
      } else if (request.method === "buildScratchRoot") {
        value = await this.buildScratchRootPayload(
          request.payload as Uint8Array,
        );
      } else {
        throw new Error(
          `Unknown native MPF worker method ${String(request.method)}`,
        );
      }
      port.postMessage({ requestId, ok: true, value });
    } catch (error) {
      port.postMessage({
        requestId,
        ok: false,
        error: error instanceof Error ? error.message : String(error),
      });
    }
  }

  private assertWorkerLease(
    port: MessagePort,
    handle: NativeMpfGenerationHandle,
  ): WorkerGenerationLease {
    const lease = this.workerGenerationLeases.get(workerGenerationKey(handle));
    if (lease === undefined || lease.port !== port) {
      throw new Error(
        "Native MPF generation is not leased to this worker port",
      );
    }
    return lease;
  }

  private async releaseWorkerLeases(port: MessagePort): Promise<void> {
    const abandoned: NativeMpfGenerationHandle[] = [];
    for (const [key, lease] of this.workerGenerationLeases) {
      if (lease.port !== port || lease.journalOwned) continue;
      this.workerGenerationLeases.delete(key);
      abandoned.push(lease.handle);
    }
    await Promise.all(
      abandoned.map((handle) => this.discard(handle).catch(() => undefined)),
    );
  }
}
