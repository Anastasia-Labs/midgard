import { DEPLOYMENT_MANIFEST_L1_FINALITY } from "@al-ft/midgard-core/deployment-manifest-identity";
import { Effect } from "effect";
import { afterEach, describe, expect, it, vi } from "vitest";

import { SUBMIT_INGRESS_MIN_IN_FLIGHT_BYTES } from "../src/services/config.ingress.js";
import { NodeConfig } from "../src/services/config.make-config.js";

const loadNodeConfig = () =>
  Effect.runPromise(
    Effect.gen(function* () {
      return yield* NodeConfig;
    }).pipe(Effect.provide(NodeConfig.layer)),
  );

describe("validation retry configuration", () => {
  afterEach(() => {
    vi.unstubAllEnvs();
  });

  it("rejects non-positive retry delays", async () => {
    vi.stubEnv("VALIDATION_RETRY_BACKOFF_BASE_MS", "0");
    vi.stubEnv("VALIDATION_RETRY_BACKOFF_MAX_MS", "1000");

    await expect(loadNodeConfig()).rejects.toThrow(
      "VALIDATION_RETRY_BACKOFF_BASE_MS must be a positive safe integer",
    );
  });

  it("rejects a retry cap below the base delay", async () => {
    vi.stubEnv("VALIDATION_RETRY_BACKOFF_BASE_MS", "1000");
    vi.stubEnv("VALIDATION_RETRY_BACKOFF_MAX_MS", "999");

    await expect(loadNodeConfig()).rejects.toThrow(
      "VALIDATION_RETRY_BACKOFF_MAX_MS must not be less than VALIDATION_RETRY_BACKOFF_BASE_MS",
    );
  });
});

describe("pending pool byte bound configuration", () => {
  afterEach(() => {
    vi.unstubAllEnvs();
  });

  it("rejects non-positive byte quotas", async () => {
    vi.stubEnv("PENDING_POOL_MAX_BYTES", "0");
    await expect(loadNodeConfig()).rejects.toThrow(
      "PENDING_POOL_MAX_BYTES must be a positive safe integer",
    );
  });
});

describe("submit ingress resource configuration", () => {
  afterEach(() => {
    vi.unstubAllEnvs();
  });

  it("accepts a byte cap of one largest submission body", async () => {
    vi.stubEnv(
      "SUBMIT_INGRESS_MAX_IN_FLIGHT_BYTES",
      String(SUBMIT_INGRESS_MIN_IN_FLIGHT_BYTES),
    );
    await expect(loadNodeConfig()).resolves.toMatchObject({
      SUBMIT_INGRESS_MAX_IN_FLIGHT_BYTES: SUBMIT_INGRESS_MIN_IN_FLIGHT_BYTES,
    });
  });

  it("rejects non-positive concurrency and a byte cap below one submission body", async () => {
    vi.stubEnv("SUBMIT_INGRESS_MAX_CONCURRENCY", "0");
    await expect(loadNodeConfig()).rejects.toThrow(
      "SUBMIT_INGRESS_MAX_CONCURRENCY must be a positive safe integer",
    );

    vi.stubEnv("SUBMIT_INGRESS_MAX_CONCURRENCY", "4");
    vi.stubEnv(
      "SUBMIT_INGRESS_MAX_IN_FLIGHT_BYTES",
      String(SUBMIT_INGRESS_MIN_IN_FLIGHT_BYTES - 1),
    );
    await expect(loadNodeConfig()).rejects.toThrow(
      "SUBMIT_INGRESS_MAX_IN_FLIGHT_BYTES must be a safe integer at least",
    );
  });
});

describe("commit-event depth configuration", () => {
  afterEach(() => {
    vi.unstubAllEnvs();
  });

  it("is the deployment profile's commit-event depth, which no environment variable overrides", async () => {
    const depth = DEPLOYMENT_MANIFEST_L1_FINALITY.commitEventDepth;
    vi.stubEnv("COMMIT_EVENT_DEPTH", String(depth + 1));
    vi.stubEnv("HISTORY_COMMIT_HORIZON_LAG_BLOCKS", String(depth + 1));
    await expect(loadNodeConfig()).resolves.toMatchObject({
      COMMIT_EVENT_DEPTH: depth,
    });
  });
});
