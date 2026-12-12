import { runDaZstdStartupSelfTest } from "@al-ft/midgard-core/da-compression";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import { daBlobStoreRoot } from "../src/da/hardening-config.js";
import {
  assertDaDeploymentIdentityCompatible,
  assertDaThresholdCompatible,
  runDaIdentityGatedStartupSequence,
} from "../src/da/startup.js";

describe("DA hardening startup and configuration", () => {
  it("runs the required native zstd startup round-trip", async () => {
    await expect(runDaZstdStartupSelfTest()).resolves.toBeUndefined();
  });

  it("fails closed when the transport threshold is below on-chain quorum", () => {
    expect(() => assertDaThresholdCompatible(1, 2n)).toThrow(
      /transport threshold is lower/,
    );
    expect(() => assertDaThresholdCompatible(2, 2n)).not.toThrow();
    expect(() => assertDaThresholdCompatible(3, 2n)).not.toThrow();
  });

  it("binds DA startup to the exact selected deployment manifest", () => {
    const hubOraclePolicyId = "ab".repeat(28);
    expect(() =>
      assertDaDeploymentIdentityCompatible(hubOraclePolicyId, {
        kind: "manifest",
        hubOraclePolicyId,
        path: "/deployment.json",
      }),
    ).not.toThrow();
    expect(() =>
      assertDaDeploymentIdentityCompatible("cd".repeat(28), {
        kind: "manifest",
        hubOraclePolicyId,
        path: "/deployment.json",
      }),
    ).toThrow(/identities do not match/);
    expect(() =>
      assertDaDeploymentIdentityCompatible(hubOraclePolicyId, {
        kind: "derived",
      }),
    ).toThrow(/requires a verified deployment-manifest contract source/);
  });

  it("rejects deployment mismatch before any later startup effect", async () => {
    const calls: string[] = [];
    const hubOraclePolicyId = "ab".repeat(28);
    const localPreflight = Effect.sync(() => {
      assertDaDeploymentIdentityCompatible("cd".repeat(28), {
        kind: "manifest",
        hubOraclePolicyId,
        path: "/deployment.json",
      });
      throw new Error("deployment mismatch unexpectedly accepted");
    });

    await expect(
      Effect.runPromise(
        runDaIdentityGatedStartupSequence({
          localPreflight,
          initializeDatabase: Effect.sync(() => calls.push("database")).pipe(
            Effect.asVoid,
          ),
          initializeProtocol: Effect.sync(() =>
            calls.push("protocol-status-init-and-reference-scripts"),
          ).pipe(Effect.asVoid),
          followL1: Effect.sync(() => calls.push("follow")).pipe(Effect.asVoid),
          providerAssertions: () =>
            Effect.sync(() => calls.push("threshold")).pipe(Effect.asVoid),
        }),
      ),
    ).rejects.toThrow(/identities do not match/);
    expect(calls).toEqual([]);
  });

  it("requires a configured durable blob directory", () => {
    expect(() => daBlobStoreRoot({ DA_BLOB_STORE_PATH: "  " })).toThrow(
      /DA_BLOB_STORE_PATH/,
    );
    expect(daBlobStoreRoot({ DA_BLOB_STORE_PATH: " /var/da " })).toBe(
      "/var/da",
    );
  });
});
