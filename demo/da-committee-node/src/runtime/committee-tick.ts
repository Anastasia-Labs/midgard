import type { FollowStatus } from "@al-ft/midgard-l1-follower";

/** What one tick does, in this order. */
export type CommitteeTickSteps = Readonly<{
  /** The landing comparison's step at the follower's last status. */
  landing: (
    status: Pick<FollowStatus, "atTip" | "replaying">,
  ) => Promise<unknown>;
  /** Backfill's step. Its throw is a member fault. */
  backfill: () => Promise<void>;
  /** The bond pool read; records its own failure. */
  readBondPool: () => Promise<void>;
  /** Nudges the availability responder; never waits on its drain. */
  nudgeResponder: () => void;
  /** Backfill threw: the tick stops. */
  onBackfillFault: (error: Error) => void;
  /** A landing step that failed; the next tick runs it again. */
  onLandingFailure: (error: Error) => void;
  /** How long one tick may stay in flight before it counts as hung. */
  hungAfterMs: number;
  /** The tick in flight outran `hungAfterMs`: no tick runs again. */
  onHung: (inFlightMs: number) => void;
  /** Monotonic milliseconds. */
  now: () => number;
}>;

const asError = (error: unknown): Error =>
  error instanceof Error ? error : new Error(String(error));

/**
 * The committee's tick: each poll interval, one at a time, the landing
 * comparison's step, backfill's step, the bond pool read and the
 * responder's nudge. A tick still running when the interval comes round is
 * not joined by another. It keeps the follower's last status for the
 * landing step, and how long the tick in flight has run, the process's
 * liveness. A tick still in flight past `hungAfterMs` when the interval
 * comes round is abandoned: it is reported once, no tick runs again, and
 * `stop` no longer waits for it.
 */
export class CommitteeTick {
  readonly #steps: CommitteeTickSteps;
  #status: Pick<FollowStatus, "atTip" | "replaying"> | null = null;
  #running: Promise<void> | undefined;
  #startedAt: number | undefined;
  #interval: ReturnType<typeof setInterval> | undefined;
  #stopped = false;
  #abandoned = false;

  constructor(steps: CommitteeTickSteps) {
    this.#steps = steps;
  }

  /** The follower's latest status, which the next landing step reads. */
  onStatus(status: Pick<FollowStatus, "atTip" | "replaying">): void {
    this.#status = status;
  }

  /** Runs a tick now and then every `pollIntervalMs`. */
  start(pollIntervalMs: number): void {
    if (this.#stopped || this.#interval !== undefined) return;
    void this.run();
    this.#interval = setInterval(() => {
      if (this.#running === undefined) {
        void this.run();
        return;
      }
      const inFlightMs = this.inFlightMs();
      if (inFlightMs === undefined || inFlightMs <= this.#steps.hungAfterMs)
        return;
      this.#abandoned = true;
      this.#stopped = true;
      clearInterval(this.#interval);
      this.#interval = undefined;
      this.#steps.onHung(inFlightMs);
    }, pollIntervalMs);
  }

  /** One tick, or the one in flight. */
  run(): Promise<void> {
    if (this.#stopped) return Promise.resolve();
    this.#running ??= this.#tick().finally(() => {
      this.#running = undefined;
      this.#startedAt = undefined;
    });
    return this.#running;
  }

  /** How long the tick in flight has run, or undefined when none runs. */
  inFlightMs(): number | undefined {
    return this.#startedAt === undefined
      ? undefined
      : this.#steps.now() - this.#startedAt;
  }

  /**
   * No tick starts after this; it waits for the one in flight, unless that
   * one was abandoned as hung.
   */
  async stop(): Promise<void> {
    this.#stopped = true;
    clearInterval(this.#interval);
    this.#interval = undefined;
    if (!this.#abandoned) await this.#running;
  }

  async #tick(): Promise<void> {
    const steps = this.#steps;
    this.#startedAt = steps.now();
    const status = this.#status;
    if (status !== null) {
      try {
        await steps.landing(status);
      } catch (error) {
        steps.onLandingFailure(asError(error));
      }
    }
    try {
      await steps.backfill();
    } catch (error) {
      this.#stopped = true;
      clearInterval(this.#interval);
      steps.onBackfillFault(asError(error));
      return;
    }
    await steps.readBondPool();
    steps.nudgeResponder();
  }
}
