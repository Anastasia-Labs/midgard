export type NativeOwnerRestartPolicyOptions = {
  readonly restartLimit: number;
  readonly restartWindowMs: number;
  readonly restartBackoffBaseMs: number;
  readonly restartBackoffMaxMs: number;
};

export const DEFAULT_RESTART_BACKOFF_BASE_MS = 1_000;
export const DEFAULT_RESTART_BACKOFF_MAX_MS = 60_000;
export const DEFAULT_RESTART_WINDOW_MS = 60 * 60 * 1000;

export class NativeOwnerBinaryPinMismatchError extends Error {
  override readonly name = "NativeOwnerBinaryPinMismatchError";
}

export type NativeOwnerRestartHealth = {
  readonly restartsInWindow: number;
  readonly failuresInARow: number;
  readonly restartLimit: number;
  readonly restartWindowMs: number;
  readonly held: boolean;
};

export const nativeOwnerFailureKey = (error: Error): string =>
  error.message.replace(/,stderr=[\s\S]*$/u, "");

export class NativeOwnerRestartPolicy {
  private restartsAt: number[] = [];
  private failure: { key: string; count: number } | undefined;
  private heldBy: Error | undefined;
  private childStartedAt: number;
  private cancelWait: (() => void) | undefined;

  public constructor(
    private readonly options: NativeOwnerRestartPolicyOptions,
    private readonly now: () => number = () => performance.now(),
  ) {
    this.childStartedAt = now();
  }

  private prune(now: number): void {
    this.restartsAt = this.restartsAt.filter(
      (at) => now - at < this.options.restartWindowMs,
    );
  }

  public held(): Error | undefined {
    return this.heldBy;
  }

  public startRestart(): number {
    const now = this.now();
    this.prune(now);
    const previous = this.restartsAt.length;
    this.restartsAt.push(now);
    if (previous === 0) return 0;
    return Math.min(
      this.options.restartBackoffMaxMs,
      this.options.restartBackoffBaseMs * 2 ** Math.min(previous - 1, 30),
    );
  }

  public recordStarted(): void {
    this.childStartedAt = this.now();
  }

  public recordFailure(error: Error, kind: "death" | "restart"): boolean {
    if (this.heldBy !== undefined) return true;
    const key = nativeOwnerFailureKey(error);
    const ranLong =
      kind === "death" &&
      this.now() - this.childStartedAt >= this.options.restartWindowMs;
    const count =
      !ranLong && this.failure?.key === key ? this.failure.count + 1 : 1;
    this.failure = { key, count };
    if (error instanceof NativeOwnerBinaryPinMismatchError)
      this.heldBy = new Error(
        `Native MPF owner holds: no restart repairs this failure, so it restarts no more until the node restarts. Restore the pinned binary, then restart the node: ${error.message}`,
        { cause: error },
      );
    else if (count >= Math.max(1, this.options.restartLimit))
      this.heldBy = new Error(
        `Native MPF owner holds: the same failure ${count.toString()} time(s) in a row, so it restarts no more until the node restarts. Read the child's error, fix its cause, then restart the node: ${error.message}`,
        { cause: error },
      );
    return this.heldBy !== undefined;
  }

  public health(): NativeOwnerRestartHealth {
    this.prune(this.now());
    return {
      restartsInWindow: this.restartsAt.length,
      failuresInARow: this.failure?.count ?? 0,
      restartLimit: this.options.restartLimit,
      restartWindowMs: this.options.restartWindowMs,
      held: this.heldBy !== undefined,
    };
  }

  public wait(ms: number): Promise<void> {
    if (ms <= 0) return Promise.resolve();
    return new Promise((resolve) => {
      const timer = setTimeout(() => {
        this.cancelWait = undefined;
        resolve();
      }, ms);
      this.cancelWait = () => {
        clearTimeout(timer);
        this.cancelWait = undefined;
        resolve();
      };
    });
  }

  public cancel(): void {
    this.cancelWait?.();
  }
}
