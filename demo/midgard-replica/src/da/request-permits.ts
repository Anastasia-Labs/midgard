/** Bounded FIFO shared by concurrent reads. A waiting request keeps its original deadline. */
export class RetainedDaRequestPermits {
  private active = 0;
  private readonly waiting = new Set<{
    grant(): void;
    signal: AbortSignal;
    onAbort(): void;
  }>();

  constructor(private readonly maximum: number) {}

  async acquire(signal: AbortSignal): Promise<() => void> {
    signal.throwIfAborted();
    if (this.active < this.maximum) {
      this.active += 1;
      return this.releaseOnce();
    }
    if (this.waiting.size >= 64) {
      throw new Error("retained-DA request queue is full");
    }
    return await new Promise<() => void>((resolve, reject) => {
      const waiter = {
        signal,
        grant: () => {
          this.active += 1;
          resolve(this.releaseOnce());
        },
        onAbort: () => {
          this.waiting.delete(waiter);
          reject(
            signal.reason instanceof Error
              ? signal.reason
              : new Error("retained-DA request aborted", {
                  cause: signal.reason,
                }),
          );
        },
      };
      this.waiting.add(waiter);
      signal.addEventListener("abort", waiter.onAbort, { once: true });
    });
  }

  private releaseOnce(): () => void {
    let released = false;
    return () => {
      if (released) return;
      released = true;
      this.active -= 1;
      for (const waiter of this.waiting) {
        this.waiting.delete(waiter);
        waiter.signal.removeEventListener("abort", waiter.onAbort);
        if (!waiter.signal.aborted) {
          waiter.grant();
          break;
        }
      }
    };
  }
}
