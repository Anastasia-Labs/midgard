import {
  findLedgerSignatureVerifierUnavailable,
  LEDGER_ED25519_READY_TIMEOUT_MS,
} from "@al-ft/midgard-core";
import { afterAll, beforeAll, describe, expect, it, vi } from "vitest";

import { committeeFailureExit } from "../src/config-refusal-exit.js";
import {
  type CommitteeNodeLocalSetup,
  openCommitteeNodeRuntime,
} from "../src/node-runtime.js";
import {
  CommitteeStartupFailedError,
  retryStartup,
  type StartingServer,
  startOrHold,
  startupFailureOutcome,
} from "../src/startup.js";

vi.mock(
  "../../midgard-core/node_modules/libsodium-wrappers-sumo",
  async (importOriginal) => {
    const actual = (
      await importOriginal<{ default: { ready: Promise<void> } }>()
    ).default;
    const ready = new Promise<void>(() => undefined);
    return {
      default: new Proxy(actual, {
        get: (target, key, receiver) =>
          key === "ready"
            ? ready
            : (Reflect.get(target, key, receiver) as unknown),
      }),
    };
  },
);

// The native addon is hidden from this file, so the verifier initialises
// libsodium's WebAssembly build, whose initialisation the mock above sets.
vi.mock("../../midgard-core/node_modules/sodium-native", () => {
  throw new Error("sodium-native is hidden from this file");
});

const rejectionOf = async (run: Promise<unknown>): Promise<unknown> =>
  run.then(
    (value) => ({ resolved: value }),
    (error: unknown) => error,
  );

describe("the committee startup with a verifier that never initialises", () => {
  let failure: unknown;
  const lines: string[] = [];
  const reasons: string[] = [];
  const server = { closed: 0, held: [] as string[], attempts: 0 };
  const attempt = () => {
    server.attempts += 1;
    return openCommitteeNodeRuntime(
      { config: {} } as unknown as CommitteeNodeLocalSetup,
      {},
      undefined,
      () => undefined,
    );
  };

  beforeAll(async () => {
    vi.useFakeTimers();
    const starting: StartingServer = {
      address: () => null,
      setReason: (reason) => reasons.push(reason),
      hold: (detail) => server.held.push(detail),
      close: async () => {
        server.closed += 1;
      },
    };
    const started = rejectionOf(
      startOrHold(
        starting,
        (line) => lines.push(line),
        () =>
          retryStartup({
            attempt,
            onFailure: (reason) => reasons.push(reason),
            write: (line) => lines.push(line),
            sleep: () => Promise.resolve(),
          }),
      ),
    );
    await vi.advanceTimersByTimeAsync(LEDGER_ED25519_READY_TIMEOUT_MS);
    failure = await started;
  });

  afterAll(() => {
    vi.useRealTimers();
  });

  it("exits non-zero at its bound, without a retry or a hold", () => {
    expect(failure).toBeInstanceOf(CommitteeStartupFailedError);
    expect(failure).toMatchObject({
      reason: "committee_startup_verifier_unavailable",
      attempts: 1,
    });
    expect(findLedgerSignatureVerifierUnavailable(failure)).toBeDefined();
    expect(startupFailureOutcome(failure)).toBe("exit");
    expect(committeeFailureExit(failure).code).toBe(1);
    expect(server).toEqual({ closed: 1, held: [], attempts: 1 });
    expect(reasons).toEqual([]);
    expect(lines).toEqual([]);
  });
});
