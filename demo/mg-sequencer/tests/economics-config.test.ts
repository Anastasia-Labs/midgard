import { Effect } from "effect";
import { afterEach, describe, expect, it, vi } from "vitest";

import {
  NON_PRODUCTION_DEFAULT_WAIT_BETWEEN_BLOCK_COMMITMENT_MS,
  PRODUCTION_DEFAULT_WAIT_BETWEEN_BLOCK_COMMITMENT_MS,
  resolveWaitBetweenBlockCommitmentMs,
} from "../src/services/config.commit.js";
import { NodeConfig } from "../src/services/config.make-config.js";
import { resolveMinFeeCoefficients } from "../src/services/config.validation.js";

const loadConfig = () =>
  Effect.runPromise(
    Effect.gen(function* () {
      return yield* NodeConfig;
    }).pipe(Effect.provide(NodeConfig.layer)),
  );

afterEach(() => {
  vi.unstubAllEnvs();
});

describe("release-bound economics configuration", () => {
  it("uses the explicit bounded profile without inferring economics from Preprod", async () => {
    vi.stubEnv("NETWORK", "Preprod");
    vi.stubEnv("MIDGARD_DEPLOYMENT_PROFILE", "preprod-testing");
    vi.stubEnv("OPERATOR_REQUIRED_BOND_LOVELACE", "900000000");
    vi.stubEnv("OPERATOR_SLASHING_PENALTY_LOVELACE", "500000000");
    vi.stubEnv("WAIT_BETWEEN_RETENTION_SWEEPS", undefined);
    vi.stubEnv("L1_VIEW_FATAL_MS", undefined);
    await expect(loadConfig()).resolves.toMatchObject({
      NETWORK: "Preprod",
      DEPLOYMENT_ECONOMICS_PROFILE: "bounded-acceptance-v1",
      OPERATOR_REQUIRED_BOND_LOVELACE: 900_000_000n,
      OPERATOR_SLASHING_PENALTY_LOVELACE: 500_000_000n,
      WAIT_BETWEEN_RETENTION_SWEEPS: 150_000,
      L1_VIEW_FATAL_MS: 600_000,
    });
  });

  it("rejects selecting the public profile with testing artifacts", async () => {
    vi.stubEnv("NETWORK", "Preprod");
    vi.stubEnv("MIDGARD_DEPLOYMENT_PROFILE", "preprod-public");
    vi.stubEnv("OPERATOR_REQUIRED_BOND_LOVELACE", "100000000000");
    vi.stubEnv("OPERATOR_SLASHING_PENALTY_LOVELACE", "25000000000");

    await expect(loadConfig()).rejects.toThrow(
      /must match the compiled profile/u,
    );
  });

  it("rejects operator economics that disagree with the explicit profile", async () => {
    vi.stubEnv("MIDGARD_DEPLOYMENT_PROFILE", "preprod-testing");
    vi.stubEnv("OPERATOR_REQUIRED_BOND_LOVELACE", "100000000000");
    vi.stubEnv("OPERATOR_SLASHING_PENALTY_LOVELACE", "500000000");

    await expect(loadConfig()).rejects.toThrow(
      /OPERATOR_REQUIRED_BOND_LOVELACE must equal bounded-acceptance-v1 profile economics 900000000/u,
    );
  });

  it("rejects an unknown profile instead of falling back to the Cardano network", async () => {
    vi.stubEnv("MIDGARD_DEPLOYMENT_PROFILE", "preprod");

    await expect(loadConfig()).rejects.toThrow(
      /MIDGARD_DEPLOYMENT_PROFILE must match/u,
    );
  });
});

describe("production L2 minimum fee floor", () => {
  it.each(["mainnet", "preprod-public", "preprod-rehearsal"] as const)(
    "refuses MIN_FEE_A = 0 and MIN_FEE_B = 0 on %s",
    (profileName) => {
      expect(() =>
        resolveMinFeeCoefficients({
          minFeeA: 0n,
          minFeeB: 0n,
          profileName,
        }),
      ).toThrow(/MIN_FEE_A and MIN_FEE_B must not both be 0/u);
    },
  );

  it.each(["mainnet", "preprod-public", "preprod-rehearsal"] as const)(
    "accepts positive fee coefficients on %s",
    (profileName) => {
      expect(
        resolveMinFeeCoefficients({
          minFeeA: 1n,
          minFeeB: 2_000n,
          profileName,
        }),
      ).toEqual({ MIN_FEE_A: 1n, MIN_FEE_B: 2_000n });
      expect(
        resolveMinFeeCoefficients({
          minFeeA: 0n,
          minFeeB: 2_000n,
          profileName,
        }),
      ).toEqual({ MIN_FEE_A: 0n, MIN_FEE_B: 2_000n });
      expect(
        resolveMinFeeCoefficients({
          minFeeA: 1n,
          minFeeB: 0n,
          profileName,
        }),
      ).toEqual({ MIN_FEE_A: 1n, MIN_FEE_B: 0n });
    },
  );

  it("allows 0/0 on non-production profiles and rejects negative coefficients everywhere", () => {
    for (const profileName of [
      "preprod-testing",
      "local-devnet-testing",
      "preprod-emulator-testing",
    ]) {
      expect(
        resolveMinFeeCoefficients({
          minFeeA: 0n,
          minFeeB: 0n,
          profileName,
        }),
      ).toEqual({ MIN_FEE_A: 0n, MIN_FEE_B: 0n });
    }
    expect(() =>
      resolveMinFeeCoefficients({
        minFeeA: -1n,
        minFeeB: 2_000n,
        profileName: "preprod-testing",
      }),
    ).toThrow(/MIN_FEE_A must be a non-negative integer/u);
    expect(() =>
      resolveMinFeeCoefficients({
        minFeeA: 1n,
        minFeeB: -1n,
        profileName: "mainnet",
      }),
    ).toThrow(/MIN_FEE_B must be a non-negative integer/u);
  });
});

describe("profile-aware WAIT_BETWEEN_BLOCK_COMMITMENT defaults", () => {
  it.each(["mainnet", "preprod-public", "preprod-rehearsal"] as const)(
    "defaults to 15 minutes (900_000 ms) on %s when unset",
    (profileName) => {
      expect(
        resolveWaitBetweenBlockCommitmentMs({
          configured: undefined,
          profileName,
        }),
      ).toBe(PRODUCTION_DEFAULT_WAIT_BETWEEN_BLOCK_COMMITMENT_MS);
    },
  );

  it.each([
    "preprod-testing",
    "local-devnet-testing",
    "preprod-emulator-testing",
  ] as const)(
    "defaults to 1 second (1_000 ms) on %s when unset",
    (profileName) => {
      expect(
        resolveWaitBetweenBlockCommitmentMs({
          configured: undefined,
          profileName,
        }),
      ).toBe(NON_PRODUCTION_DEFAULT_WAIT_BETWEEN_BLOCK_COMMITMENT_MS);
    },
  );

  it("pins production default to 900_000 ms and non-production default to 1_000 ms", () => {
    expect(PRODUCTION_DEFAULT_WAIT_BETWEEN_BLOCK_COMMITMENT_MS).toBe(900_000);
    expect(NON_PRODUCTION_DEFAULT_WAIT_BETWEEN_BLOCK_COMMITMENT_MS).toBe(1_000);
  });

  it("loads WAIT_BETWEEN_BLOCK_COMMITMENT = 1_000 on preprod-testing via loadConfig() when unset", async () => {
    vi.stubEnv("NETWORK", "Preprod");
    vi.stubEnv("MIDGARD_DEPLOYMENT_PROFILE", "preprod-testing");
    vi.stubEnv("WAIT_BETWEEN_BLOCK_COMMITMENT", undefined);
    await expect(loadConfig()).resolves.toMatchObject({
      WAIT_BETWEEN_BLOCK_COMMITMENT: 1_000,
    });
  });

  it("honors explicit positive overrides and rejects non-positive values", () => {
    expect(
      resolveWaitBetweenBlockCommitmentMs({
        configured: 30_000,
        profileName: "mainnet",
      }),
    ).toBe(30_000);
    expect(() =>
      resolveWaitBetweenBlockCommitmentMs({
        configured: 0,
        profileName: "preprod-testing",
      }),
    ).toThrow(/WAIT_BETWEEN_BLOCK_COMMITMENT/u);
  });
});
