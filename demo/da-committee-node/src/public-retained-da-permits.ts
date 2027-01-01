/**
 * A fixed number of permits. A request at a full pool waits a bounded time
 * for one (a burst slightly over the limit is served rather than refused),
 * and the wait queue is itself bounded by the limit, so memory stays bounded
 * under any load; past either bound the request is refused as overloaded.
 */
export class AsyncPermitPool {
  private active = 0;
  private readonly waiters: (() => void)[] = [];

  constructor(
    private readonly limit: number,
    private readonly waitMs: number,
  ) {
    if (!Number.isSafeInteger(limit) || limit <= 0) {
      throw new RangeError(
        "public retained DA permit limit must be a positive integer",
      );
    }
  }

  get isIdle(): boolean {
    return this.active === 0 && this.waiters.length === 0;
  }

  async acquire(): Promise<() => void> {
    if (this.active < this.limit) {
      this.active += 1;
    } else if (this.waitMs <= 0 || this.waiters.length >= this.limit) {
      throw new PublicRetainedDaOverloadError();
    } else {
      // A released permit is handed straight to the first waiter, so the
      // active count does not change while it passes between them.
      await new Promise<void>((resolve, reject) => {
        const admit = (): void => {
          clearTimeout(timer);
          resolve();
        };
        const timer = setTimeout(() => {
          const index = this.waiters.indexOf(admit);
          if (index >= 0) this.waiters.splice(index, 1);
          reject(new PublicRetainedDaOverloadError());
        }, this.waitMs);
        this.waiters.push(admit);
      });
    }
    let released = false;
    return () => {
      if (released) return;
      released = true;
      const next = this.waiters.shift();
      if (next === undefined) this.active -= 1;
      else next();
    };
  }

  async run<T>(operation: () => Promise<T>): Promise<T> {
    const release = await this.acquire();
    try {
      return await operation();
    } finally {
      release();
    }
  }
}

export class PublicRetainedDaOverloadError extends Error {
  constructor() {
    super("public retained DA is overloaded");
    this.name = "PublicRetainedDaOverloadError";
  }
}
