import { Cause, Effect, Exit, Fiber, Logger } from "effect";
import { describe, expect, it, vi } from "vitest";

import {
  retainedPayloadServerStatus,
  retainedPayloadServerThread,
} from "../src/commands/listen.retained-payload-server-thread.js";

const retrieve = async () => undefined;

describe("retained-payload server start retries", () => {
  it("retries a failing bind until it serves, and never ends the thread", async () => {
    const close = vi.fn(async () => undefined);
    let attempts = 0;
    const start = vi.fn(async () => {
      attempts += 1;
      if (attempts <= 3)
        throw Object.assign(new Error("listen EADDRINUSE: 0.0.0.0:4001"), {
          code: "EADDRINUSE",
        });
      return {
        configured: true as const,
        deploymentFingerprint: "ab".repeat(28),
        localPeerId: "peer",
        listenMultiaddrs: ["/ip4/0.0.0.0/tcp/4001"],
        announceMultiaddrs: [],
        close,
      };
    });
    const fiber = Effect.runFork(
      retainedPayloadServerThread(
        { readBlob: async () => undefined, retrieveByHeaderHash: retrieve },
        {
          start,
          retryInitialMs: 10,
          retryMaxMs: 20,
        },
      ),
    );
    await vi.waitFor(() => {
      const status = retainedPayloadServerStatus();
      expect(status.state).toBe("retrying");
      if (status.state === "retrying") {
        expect(status.attempts).toBeGreaterThanOrEqual(1);
        expect(status.lastError).toMatch(/EADDRINUSE/u);
      }
    });
    await vi.waitFor(() =>
      expect(retainedPayloadServerStatus().state).toBe("serving"),
    );
    expect(start).toHaveBeenCalledTimes(4);
    expect(retainedPayloadServerStatus()).not.toHaveProperty("lastError");
    // Serving holds the thread open until the node stops it.
    await new Promise((resolve) => setTimeout(resolve, 50));
    expect(fiber.unsafePoll()).toBeNull();
    await Effect.runPromise(Fiber.interrupt(fiber));
    expect(close).toHaveBeenCalledTimes(1);
  });

  it("closes a server that finishes starting after the node stopped the thread", async () => {
    const close = vi.fn(async () => undefined);
    const started = vi.fn();
    let finishStart = () => {};
    const start = vi.fn(
      () =>
        new Promise<{
          configured: true;
          deploymentFingerprint: string;
          localPeerId: string;
          listenMultiaddrs: string[];
          announceMultiaddrs: string[];
          close: typeof close;
        }>((resolve) => {
          finishStart = () =>
            resolve({
              configured: true,
              deploymentFingerprint: "ab".repeat(28),
              localPeerId: "peer",
              listenMultiaddrs: ["/ip4/0.0.0.0/tcp/4001"],
              announceMultiaddrs: [],
              close,
            });
        }),
    );
    const fiber = Effect.runFork(
      retainedPayloadServerThread(
        { readBlob: async () => undefined, retrieveByHeaderHash: retrieve },
        { start, onStarted: () => Effect.sync(started) },
      ),
    );
    await vi.waitFor(() => expect(start).toHaveBeenCalledTimes(1));
    // The node stops while libp2p is still binding its listener.
    const stopped = Effect.runPromise(Fiber.interrupt(fiber));
    finishStart();
    await stopped;
    expect(close).toHaveBeenCalledTimes(1);
    expect(started).not.toHaveBeenCalled();
  });

  const serving = (close: () => Promise<undefined>) => async () => ({
    configured: true as const,
    deploymentFingerprint: "ab".repeat(28),
    localPeerId: "peer",
    listenMultiaddrs: ["/ip4/0.0.0.0/tcp/4001"],
    announceMultiaddrs: [],
    close,
  });

  it("finishes a start hook the node stopped mid-way and closes what it started", async () => {
    const close = vi.fn(async () => undefined);
    const closeStarted = vi.fn(async () => undefined);
    const stopped = vi.fn();
    let started: { close: typeof closeStarted } | undefined;
    let finishHook = () => {};
    const hookCalled = vi.fn();
    const fiber = Effect.runFork(
      retainedPayloadServerThread(
        { readBlob: async () => undefined, retrieveByHeaderHash: retrieve },
        {
          start: serving(close),
          onStarted: () =>
            Effect.gen(function* () {
              hookCalled();
              // As the soft feed's relay node is: started, then handed over.
              started = yield* Effect.promise(
                () =>
                  new Promise<{ close: typeof closeStarted }>((resolve) => {
                    finishHook = () => resolve({ close: closeStarted });
                  }),
              );
            }),
          onStopped: () =>
            Effect.gen(function* () {
              stopped();
              if (started !== undefined)
                yield* Effect.promise(() => started!.close());
            }),
        },
      ),
    );
    await vi.waitFor(() => expect(hookCalled).toHaveBeenCalledTimes(1));
    // The node stops while the hook waits for what it is starting.
    const interrupted = Effect.runPromise(Fiber.interrupt(fiber));
    finishHook();
    await interrupted;
    expect(stopped).toHaveBeenCalledTimes(1);
    expect(closeStarted).toHaveBeenCalledTimes(1);
    expect(close).toHaveBeenCalledTimes(1);
  });

  it("logs a server close that fails and still stops as interrupted", async () => {
    const warnings: string[] = [];
    const fiber = Effect.runFork(
      retainedPayloadServerThread(
        { readBlob: async () => undefined, retrieveByHeaderHash: retrieve },
        {
          start: serving(async () => {
            throw new Error("listener already closed");
          }),
        },
      ).pipe(
        Effect.provide(
          Logger.replace(
            Logger.defaultLogger,
            Logger.make(({ logLevel, message }) => {
              if (logLevel._tag === "Warning") warnings.push(String(message));
            }),
          ),
        ),
      ),
    );
    await vi.waitFor(() =>
      expect(retainedPayloadServerStatus().state).toBe("serving"),
    );
    const exit = await Effect.runPromise(Fiber.interrupt(fiber));
    expect(Exit.isFailure(exit) && Cause.isInterruptedOnly(exit.cause)).toBe(
      true,
    );
    expect(warnings).toEqual([
      "DA libp2p retained-payload server stop failed: Error: listener already closed",
    ]);
  });

  it("stops at once while it waits to retry a failed start", async () => {
    const start = vi.fn(async () => {
      throw new Error("bind failed");
    });
    const fiber = Effect.runFork(
      retainedPayloadServerThread(
        { readBlob: async () => undefined, retrieveByHeaderHash: retrieve },
        { start, retryInitialMs: 60_000, retryMaxMs: 60_000 },
      ),
    );
    await vi.waitFor(() =>
      expect(retainedPayloadServerStatus().state).toBe("retrying"),
    );
    await Effect.runPromise(Fiber.interrupt(fiber));
    expect(start).toHaveBeenCalledTimes(1);
  });

  it("doubles its retry delay up to the cap", async () => {
    const delays: number[] = [];
    const start = vi.fn(async () => {
      const status = retainedPayloadServerStatus();
      if (status.state === "retrying") delays.push(status.retryInMs);
      if (start.mock.calls.length > 5)
        return { configured: false as const, reason: "off" };
      throw new Error("bind failed");
    });
    await Effect.runPromise(
      retainedPayloadServerThread(
        { readBlob: async () => undefined, retrieveByHeaderHash: retrieve },
        {
          start,
          retryInitialMs: 5,
          retryMaxMs: 20,
        },
      ),
    );
    expect(delays).toEqual([5, 10, 20, 20, 20]);
    expect(retainedPayloadServerStatus()).toEqual({
      state: "not_configured",
      reason: "off",
    });
  });
});
