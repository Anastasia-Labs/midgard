import {
  MIDGARD_RETENTION_WINDOW,
  RETENTION_MS_PER_DAY,
} from "@al-ft/midgard-core";
import { Effect } from "effect";
import { beforeAll, describe, expect, it } from "vitest";

import {
  evaluateRetentionCheck,
  parseRetentionAlertThresholdOption,
  retentionCheckExitCode,
} from "../src/commands/retention-check.js";
import { storeSealedBlock } from "../src/da/retained-block.js";
import { makeFinalizedDeploymentManifestFixture } from "./helpers/finalized-deployment-manifest.js";
import { deterministicFixtureBytes } from "./utils.js";

export const REQUIRED_RETENTION_MS =
  MIDGARD_RETENTION_WINDOW.requiredRetentionMs;

export const NOW = new Date("2026-08-03T00:00:00.000Z");

export let deploymentManifest: Awaited<
  ReturnType<typeof makeFinalizedDeploymentManifestFixture>
>;

// The fixture compiles and parameterizes the whole canonical contract set —
// 287 contracts as of this writing — so it runs well past Vitest's 10-second
// default hook budget. The budget is the fixture's, not a symptom: the suite's
// own assertions are pure and fast.
beforeAll(async () => {
  deploymentManifest = await makeFinalizedDeploymentManifestFixture();
}, 120_000);

describe("executable retention deadline alert", () => {
  const headerHash = "ab".repeat(28);
  const blockTimeMs = NOW.getTime() - REQUIRED_RETENTION_MS / 2;

  it("raises no deadline alert without an operator threshold", () => {
    // Opt-in alert: with no threshold, not even a
    // record one millisecond from its deadline alerts. Pruning never removes
    // still-challengeable evidence, so ageing towards the deadline is no fault.
    const result = evaluateRetentionCheck({
      nowMillis: blockTimeMs + REQUIRED_RETENTION_MS - 1,
      records: [
        {
          headerHash,
          blockTimeMs,
          headerStatus: "attested",
          queueReference: "none",
        },
      ],
    });
    expect(result.stillChallengeable).toBe(1);
    expect(result.ok).toBe(true);
    expect(result.alerts).toEqual([]);
    expect(result.alertThresholdMs).toBeNull();
    expect(retentionCheckExitCode(result)).toBe(0);
  });

  it("exits 0 when every retained record has headroom", () => {
    const alertThresholdMs = REQUIRED_RETENTION_MS / 4;
    const result = evaluateRetentionCheck({
      nowMillis: NOW.getTime(),
      alertThresholdMs,
      records: [
        {
          headerHash,
          blockTimeMs,
          headerStatus: "attested",
          queueReference: "none",
        },
      ],
    });
    expect(result.stillChallengeable).toBe(1);
    expect(result.ok).toBe(true);
    expect(result.alerts).toEqual([]);
    expect(retentionCheckExitCode(result)).toBe(0);
    expect(result.alertThresholdMs).toBe(alertThresholdMs);
    expect(result.requiredRetentionMs).toBe(REQUIRED_RETENTION_MS);
    expect(result.deployedRetentionMs).toBe(
      MIDGARD_RETENTION_WINDOW.retentionDays * RETENTION_MS_PER_DAY,
    );
    expect(result.marginMs).toBe(
      result.deployedRetentionMs - REQUIRED_RETENTION_MS,
    );
  });

  it("reports the retention period in force, not the derived minimum", () => {
    const result = evaluateRetentionCheck({
      nowMillis: NOW.getTime(),
      retentionDays: 120,
      records: [],
    });
    expect(result.deployedRetentionMs).toBe(120 * RETENTION_MS_PER_DAY);
    expect(result.marginMs).toBe(
      120 * RETENTION_MS_PER_DAY - REQUIRED_RETENTION_MS,
    );
  });

  it("alerts at zero remaining headroom but not at one millisecond", () => {
    const at = (remainingMs: number) =>
      evaluateRetentionCheck({
        nowMillis: blockTimeMs + REQUIRED_RETENTION_MS - remainingMs,
        alertThresholdMs: 0,
        records: [
          {
            headerHash,
            blockTimeMs,
            headerStatus: "attested",
            queueReference: "none",
          },
        ],
      });
    expect(at(0).ok).toBe(false);
    expect(retentionCheckExitCode(at(0))).toBe(1);
    expect(at(1).ok).toBe(true);
    expect(retentionCheckExitCode(at(1))).toBe(0);
  });

  it("retains and alerts on a deployment fingerprint mismatch", () => {
    const result = evaluateRetentionCheck({
      nowMillis: NOW.getTime(),
      expectedDeploymentFingerprint: "aa".repeat(28),
      records: [
        {
          headerHash,
          blockTimeMs,
          headerStatus: "attested",
          queueReference: "none",
          deploymentFingerprint: "bb".repeat(28),
        },
      ],
    });
    expect(result.ok).toBe(false);
    expect(result.stillChallengeable).toBe(1);
    expect(result.alerts[0]?.reasonCode).toBe(
      "deployment_fingerprint_mismatch",
    );
    expect(retentionCheckExitCode(result)).toBe(1);
  });

  it("counts only still-challengeable records toward the deadline alert", () => {
    const pastHorizon = NOW.getTime() - REQUIRED_RETENTION_MS - 1;
    const result = evaluateRetentionCheck({
      nowMillis: NOW.getTime(),
      alertThresholdMs: REQUIRED_RETENTION_MS,
      records: [
        {
          headerHash: "01".repeat(28),
          blockTimeMs: pastHorizon,
          headerStatus: "unobserved",
          queueReference: "none",
        },
        {
          headerHash: "02".repeat(28),
          blockTimeMs: pastHorizon,
          headerStatus: "merged",
          queueReference: "confirmed_head",
        },
        {
          headerHash: "03".repeat(28),
          blockTimeMs,
          headerStatus: "removed",
          queueReference: "none",
        },
        {
          headerHash: "04".repeat(28),
          blockTimeMs,
          headerStatus: "unobserved",
          queueReference: "none",
        },
      ],
    });
    expect(result.checked).toBe(4);
    expect(result.stillChallengeable).toBe(1);
    expect(result.alerts.map((alert) => alert.headerHash)).toEqual([
      "04".repeat(28),
    ]);
  });

  it("rejects malformed alert thresholds", () => {
    for (const bad of [Number.NaN, -1, 1.5, 2 ** 53]) {
      expect(() =>
        evaluateRetentionCheck({
          nowMillis: NOW.getTime(),
          alertThresholdMs: bad,
          records: [],
        }),
      ).toThrow(/alertThresholdMs/u);
    }
  });

  it("accepts --alert-threshold-ms only below the merged-payload window", () => {
    // A header merges no earlier than block maturity after its end time, so a
    // merged payload has at most the horizon minus maturity left.
    const mergedWindowMs =
      REQUIRED_RETENTION_MS - MIDGARD_RETENTION_WINDOW.maturityMs;
    expect(parseRetentionAlertThresholdOption(undefined)).toBeUndefined();
    expect(
      parseRetentionAlertThresholdOption((mergedWindowMs - 1).toString()),
    ).toBe(mergedWindowMs - 1);
    // At the window, or anywhere up to the horizon, every merged payload
    // alerts from the moment it merges.
    for (const refused of [mergedWindowMs, REQUIRED_RETENTION_MS - 1]) {
      expect(() =>
        parseRetentionAlertThresholdOption(refused.toString()),
      ).toThrow(
        /--alert-threshold-ms=\d+ must be below the merged-payload window/u,
      );
    }
    for (const bad of ["-1", "1.5", "soon", ""]) {
      expect(() => parseRetentionAlertThresholdOption(bad)).toThrow(
        /--alert-threshold-ms must be a non-negative integer/u,
      );
    }
  });
});

export const dbEnabled = process.env.MIDGARD_SKIP_DB_TESTS !== "1";

export const daPayloadFixture = (label: string, blockTime: Date) => ({
  headerHash: deterministicFixtureBytes(`retention-${label}`, 28),
  header: deterministicFixtureBytes(`header-${label}`, 64),
  deploymentFingerprint: Buffer.alloc(28, 1),
  bytes: Buffer.from([0x41, 0x01]),
  blockTime,
});

export const seedPayload = (label: string, blockTime: Date) =>
  Effect.gen(function* () {
    const row = daPayloadFixture(label, blockTime);
    yield* storeSealedBlock(row);
    return row.headerHash;
  });

export const h32 = (byte: string): string => byte.repeat(64);
