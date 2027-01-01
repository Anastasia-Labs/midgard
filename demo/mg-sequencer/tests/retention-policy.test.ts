import {
  MIDGARD_RETENTION_WINDOW,
  RETENTION_MS_PER_DAY,
} from "@al-ft/midgard-core";
import { describe, expect, it } from "vitest";

import {
  computeChallengeableCutoff,
  computeHousekeepingCutoff,
  computeRetentionCutoff,
  resolveHousekeepingRetentionDays,
} from "../src/database/retention-policy.js";

describe("retention policy", () => {
  it("computes cutoff date by subtracting whole days", () => {
    const now = new Date("2026-02-24T00:00:00.000Z");
    const cutoff = computeRetentionCutoff(now, 15);
    expect(cutoff.toISOString()).toBe("2026-02-09T00:00:00.000Z");
  });

  it("computes the challengeability cutoff from maturity plus the proof bound", () => {
    const now = new Date("2026-02-24T00:00:00.000Z");
    const cutoff = computeChallengeableCutoff(now);
    expect(now.getTime() - cutoff.getTime()).toBe(
      MIDGARD_RETENTION_WINDOW.requiredRetentionMs,
    );
  });
});

describe("resolveHousekeepingRetentionDays", () => {
  it("enables housekeeping by default only with a verified committee manifest", () => {
    const defaults = (hasCommitteeManifest: boolean) =>
      resolveHousekeepingRetentionDays({
        configured: undefined,
        hasCommitteeManifest,
      });
    expect(defaults(false)).toBe(0);
    expect(defaults(true)).toBe(15);
    expect(defaults(true) * RETENTION_MS_PER_DAY).toBeGreaterThanOrEqual(
      MIDGARD_RETENTION_WINDOW.requiredRetentionMs,
    );
  });

  it.each([0, 15, 21])(
    "honours RETENTION_DAYS=%i with or without a committee manifest",
    (configured) => {
      for (const hasCommitteeManifest of [true, false]) {
        expect(
          resolveHousekeepingRetentionDays({
            configured,
            hasCommitteeManifest,
          }),
        ).toBe(configured);
      }
    },
  );
});

describe("computeHousekeepingCutoff", () => {
  it("never reaches inside the DA challenge horizon", () => {
    const now = new Date("2026-02-24T00:00:00.000Z");
    const challengeable = computeChallengeableCutoff(now);
    for (const days of [1, 15, 30]) {
      const cutoff = computeHousekeepingCutoff(now, days);
      expect(cutoff.getTime()).toBeLessThanOrEqual(challengeable.getTime());
      expect(cutoff.getTime()).toBeLessThanOrEqual(
        computeRetentionCutoff(now, days).getTime(),
      );
    }
  });
});
