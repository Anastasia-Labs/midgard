import { readFileSync } from "node:fs";

import { Data } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import {
  applyBlueprintParams,
  AVAILABILITY_CHALLENGE_SCRIPT_TITLES,
  availabilityResponseGeometry,
  buildAvailabilityChallengeValidator,
  buildCelestiaDaVerifierValidator,
  buildCommitteeDaVerifierValidator,
  buildDaBondPoolValidator,
  buildDaParamsGovernorValidator,
  buildEventHistoryDeployments,
  buildFeeAccountsMintPolicy,
  buildFeeAccountsValidator,
  buildReserveValidator,
  DA_AVAILABILITY_CHALLENGER_BOND_LOVELACE_MEASUREMENT_CANDIDATE,
  DA_AVAILABILITY_PROFILE_BOND_AMOUNTS,
  DA_AVAILABILITY_RESPONSE_GEOMETRY_MEASUREMENT_CANDIDATE,
  DA_VERIFIER_SCRIPT_TITLES,
  DaAvailabilityCommitmentError,
  daAvailabilityParameters,
  encodeDaAvailabilityParameters,
  FEE_ACCOUNTS_SCRIPT_TITLES,
  makeMintingPolicy,
  makeSpendingValidator,
  makeWithdrawalValidator,
  parseFaultProofBlueprint,
  RESERVE_SCRIPT_TITLES,
} from "../src/index.js";

const blueprint = parseFaultProofBlueprint(
  JSON.parse(
    readFileSync(
      new URL("../../../onchain/plutarch/plutus.json", import.meta.url),
      "utf8",
    ),
  ) as unknown,
);

const NETWORK = "Preprod";
const HUB_ORACLE_POLICY_ID = "11".repeat(28);
const REFERENCE_SCRIPT_AUTH_POLICY_ID = "22".repeat(28);
const DA_PARAMS_POLICY_ID = "33".repeat(28);
const DA_BOND_POOL_POLICY_ID = "44".repeat(28);

const PARAMETERS = daAvailabilityParameters({
  responseGeometry: availabilityResponseGeometry(
    DA_AVAILABILITY_RESPONSE_GEOMETRY_MEASUREMENT_CANDIDATE,
  ),
  ...DA_AVAILABILITY_PROFILE_BOND_AMOUNTS,
  challengerBondLovelace:
    DA_AVAILABILITY_CHALLENGER_BOND_LOVELACE_MEASUREMENT_CANDIDATE,
  maxOpenFeeLovelace: 500_000n,
  maxPublicationFeeLovelace: 500_000n,
  maxSettlementFeeLovelace: 500_000n,
  maxCloseFeeLovelace: 1_000_000n,
  maxTimeoutFeeLovelace: 1_200_000n,
});
const ENCODED_PARAMETERS = Data.from(
  encodeDaAvailabilityParameters(PARAMETERS),
);

const blueprintParameterTitles = (title: string): readonly string[] => {
  const validator = blueprint.validators.find(
    (candidate) => candidate.title === title,
  );
  expect(validator, title).toBeDefined();
  return validator!.parameters.map((parameter) => parameter.title);
};

// Applies the values in the order the BLUEPRINT declares its slots, so a
// builder that swaps, drops or reuses a slot produces a different script.
const applyByTitle = (
  title: string,
  valueByTitle: Readonly<Record<string, Data>>,
): string =>
  applyBlueprintParams(
    blueprint,
    title,
    blueprintParameterTitles(title).map((parameterTitle) => {
      const value = valueByTitle[parameterTitle];
      expect(value, `${title}: ${parameterTitle}`).toBeDefined();
      return value!;
    }),
  );

const committeeDaVerifier = () =>
  buildCommitteeDaVerifierValidator(
    blueprint,
    {
      daParamsGovernor: { policyId: DA_PARAMS_POLICY_ID },
      hubOracle: { policyId: HUB_ORACLE_POLICY_ID },
      daBondPool: { policyId: DA_BOND_POOL_POLICY_ID },
    },
    PARAMETERS,
  );

const availabilityChallenge = () =>
  buildAvailabilityChallengeValidator(
    blueprint,
    NETWORK,
    HUB_ORACLE_POLICY_ID,
    REFERENCE_SCRIPT_AUTH_POLICY_ID,
    DA_BOND_POOL_POLICY_ID,
    PARAMETERS,
  );

describe("public protocol deployment recipes", () => {
  it.each([
    { txHash: "ab", outputIndex: 0 },
    { txHash: "ab".repeat(32), outputIndex: -1 },
  ])("refuses malformed governor initialization references: %j", (outRef) => {
    expect(() =>
      buildDaParamsGovernorValidator(blueprint, "Preprod", outRef, 256, 16),
    ).toThrow();
  });

  it("builds committee and celestia DA verifiers in the blueprint's slots", () => {
    expect(
      blueprintParameterTitles(DA_VERIFIER_SCRIPT_TITLES.committee),
    ).toEqual([
      "da_params_policy_id",
      "hub_oracle_policy_id",
      "da_bond_pool_policy_id",
      "availability_parameters",
    ]);
    expect(
      blueprintParameterTitles(DA_VERIFIER_SCRIPT_TITLES.celestia),
    ).toEqual(["celestia_authority"]);
    const valueByTitle: Readonly<Record<string, Data>> = {
      da_params_policy_id: DA_PARAMS_POLICY_ID,
      hub_oracle_policy_id: HUB_ORACLE_POLICY_ID,
      da_bond_pool_policy_id: DA_BOND_POOL_POLICY_ID,
      availability_parameters: ENCODED_PARAMETERS,
    };
    const builtCommittee = committeeDaVerifier();
    expect(builtCommittee.withdrawalScriptHash).toBe(
      makeWithdrawalValidator(
        applyByTitle(DA_VERIFIER_SCRIPT_TITLES.committee, valueByTitle),
      ).withdrawalScriptHash,
    );
    const CELESTIA_AUTHORITY_KEY_HASH = "cc".repeat(28);
    const builtCelestia = buildCelestiaDaVerifierValidator(
      blueprint,
      CELESTIA_AUTHORITY_KEY_HASH,
    );
    expect(builtCelestia.withdrawalScriptHash).toBe(
      makeWithdrawalValidator(
        applyByTitle(DA_VERIFIER_SCRIPT_TITLES.celestia, {
          celestia_authority: CELESTIA_AUTHORITY_KEY_HASH,
        }),
      ).withdrawalScriptHash,
    );
    expect(builtCelestia.withdrawalScriptHash).not.toBe(
      builtCommittee.withdrawalScriptHash,
    );
  });

  it("builds exactly the open, settle, close and timeout yields, each in its blueprint slots", () => {
    const built = availabilityChallenge();
    expect(Object.keys(built.yields).sort()).toEqual([
      "close",
      "open",
      "settle",
      "timeout",
    ]);
    expect(Object.keys(AVAILABILITY_CHALLENGE_SCRIPT_TITLES).sort()).toEqual([
      "closeYield",
      "mint",
      "openYield",
      "settleYield",
      "spend",
      "timeoutYield",
    ]);

    const valueByTitle: Readonly<Record<string, Data>> = {
      hub_oracle_policy_id: HUB_ORACLE_POLICY_ID,
      reference_script_auth_policy_id: REFERENCE_SCRIPT_AUTH_POLICY_ID,
      availability_policy_id: built.policyId,
      da_bond_pool_policy_id: DA_BOND_POOL_POLICY_ID,
      parameters: ENCODED_PARAMETERS,
    };
    expect(built.policyId).toBe(
      makeMintingPolicy(
        applyByTitle(AVAILABILITY_CHALLENGE_SCRIPT_TITLES.mint, valueByTitle),
      ).policyId,
    );
    expect(built.spendingScriptHash).toBe(
      makeSpendingValidator(
        NETWORK,
        applyByTitle(AVAILABILITY_CHALLENGE_SCRIPT_TITLES.spend, valueByTitle),
      ).spendingScriptHash,
    );
    for (const [arm, title] of [
      ["open", AVAILABILITY_CHALLENGE_SCRIPT_TITLES.openYield],
      ["settle", AVAILABILITY_CHALLENGE_SCRIPT_TITLES.settleYield],
      ["close", AVAILABILITY_CHALLENGE_SCRIPT_TITLES.closeYield],
      ["timeout", AVAILABILITY_CHALLENGE_SCRIPT_TITLES.timeoutYield],
    ] as const) {
      expect(built.yields[arm].withdrawalScriptHash, arm).toBe(
        makeWithdrawalValidator(applyByTitle(title, valueByTitle))
          .withdrawalScriptHash,
      );
    }
    // Only the timeout yield slashes the pool, so only it takes the pool
    // policy (DECISIONS C8).
    expect(
      blueprintParameterTitles(
        AVAILABILITY_CHALLENGE_SCRIPT_TITLES.timeoutYield,
      ),
    ).toContain("da_bond_pool_policy_id");
    for (const title of [
      AVAILABILITY_CHALLENGE_SCRIPT_TITLES.mint,
      AVAILABILITY_CHALLENGE_SCRIPT_TITLES.spend,
      AVAILABILITY_CHALLENGE_SCRIPT_TITLES.openYield,
      AVAILABILITY_CHALLENGE_SCRIPT_TITLES.settleYield,
      AVAILABILITY_CHALLENGE_SCRIPT_TITLES.closeYield,
    ]) {
      expect(blueprintParameterTitles(title), title).not.toContain(
        "da_bond_pool_policy_id",
      );
    }
  });

  it("finds no per-block bond yield or retired payout validators in the blueprint", () => {
    expect(
      blueprint.validators.filter((validator) =>
        validator.title.startsWith("availability_challenge_yields.bond."),
      ),
    ).toEqual([]);
    expect(
      blueprint.validators.filter((validator) =>
        validator.title.startsWith("payout."),
      ),
    ).toEqual([]);
  });

  it("builds reserve spend and withdraw validators in the blueprint's slots", () => {
    expect(blueprintParameterTitles(RESERVE_SCRIPT_TITLES.withdraw)).toEqual([
      "hub_oracle",
      "withdrawal_retirement_observer",
    ]);
    expect(blueprintParameterTitles(RESERVE_SCRIPT_TITLES.spend)).toEqual([
      "reserve_observer",
    ]);
    const eventHistory = buildEventHistoryDeployments({
      blueprint,
      network: NETWORK,
      hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
      initializationNonce: { txHash: "66".repeat(32), outputIndex: 0 },
      protectionDurationMs: 60_000n,
      bounds: {
        inlineLimitBytes: 1_024n,
        maxPayloadBytes: 8_192n,
        maxPayloadNodes: 256n,
      },
    });
    const built = buildReserveValidator(blueprint, NETWORK, {
      hubOracle: {
        policyId: HUB_ORACLE_POLICY_ID,
        spendingScriptCBOR: "",
        spendingScript: { type: "PlutusV3", script: "" },
        spendingScriptHash: HUB_ORACLE_POLICY_ID,
        spendingScriptAddress: "",
        mintingScriptCBOR: "",
        mintingScript: { type: "PlutusV3", script: "" },
      },
      eventHistory,
    });
    const expectedWithdraw = makeWithdrawalValidator(
      applyByTitle(RESERVE_SCRIPT_TITLES.withdraw, {
        hub_oracle: HUB_ORACLE_POLICY_ID,
        withdrawal_retirement_observer:
          eventHistory.withdrawal.retirement.withdrawalScriptHash,
      }),
    );
    const expectedSpend = makeSpendingValidator(
      NETWORK,
      applyByTitle(RESERVE_SCRIPT_TITLES.spend, {
        reserve_observer: expectedWithdraw.withdrawalScriptHash,
      }),
    );
    expect(built.withdrawalScriptHash).toBe(
      expectedWithdraw.withdrawalScriptHash,
    );
    expect(built.spendingScriptHash).toBe(expectedSpend.spendingScriptHash);
  });

  it("builds fee_accounts mint and spend validators in the blueprint's slots", () => {
    expect(blueprintParameterTitles(FEE_ACCOUNTS_SCRIPT_TITLES.mint)).toEqual([
      "hub_oracle_script_hash",
      "state_queue_policy_id",
    ]);
    expect(blueprintParameterTitles(FEE_ACCOUNTS_SCRIPT_TITLES.spend)).toEqual([
      "fee_accounts_policy_id",
      "state_queue_policy_id",
      "reserve_observer_script_hash",
    ]);
    const STATE_QUEUE_POLICY_ID = "77".repeat(28);
    const RESERVE_OBSERVER_HASH = "88".repeat(28);
    const mintOnly = buildFeeAccountsMintPolicy(blueprint, {
      hubOracle: { policyId: HUB_ORACLE_POLICY_ID },
      stateQueue: { policyId: STATE_QUEUE_POLICY_ID },
    });
    const built = buildFeeAccountsValidator(blueprint, NETWORK, {
      hubOracle: { policyId: HUB_ORACLE_POLICY_ID },
      stateQueue: { policyId: STATE_QUEUE_POLICY_ID },
      reserve: { withdrawalScriptHash: RESERVE_OBSERVER_HASH },
    });
    const expectedMint = makeMintingPolicy(
      applyByTitle(FEE_ACCOUNTS_SCRIPT_TITLES.mint, {
        hub_oracle_script_hash: HUB_ORACLE_POLICY_ID,
        state_queue_policy_id: STATE_QUEUE_POLICY_ID,
      }),
    );
    const expectedSpend = makeSpendingValidator(
      NETWORK,
      applyByTitle(FEE_ACCOUNTS_SCRIPT_TITLES.spend, {
        fee_accounts_policy_id: expectedMint.policyId,
        state_queue_policy_id: STATE_QUEUE_POLICY_ID,
        reserve_observer_script_hash: RESERVE_OBSERVER_HASH,
      }),
    );
    expect(mintOnly.policyId).toBe(expectedMint.policyId);
    expect(built.policyId).toBe(expectedMint.policyId);
    expect(built.spendingScriptHash).toBe(expectedSpend.spendingScriptHash);
  });

  // The on-chain scripts trust their availability parameters, so these
  // builders are the only place a bad geometry or fee reserve is refused.
  // Under the candidate geometry a full response costs 4,800
  // publications, so a 10,000 ADA challenger bond funds a 2,081,416 publication
  // fee and not 2,081,417, and with 500,000 fees the bond floor is exactly
  // 2,409,200,000.
  const withParameters = (
    overrides: Partial<typeof PARAMETERS>,
  ): typeof PARAMETERS => ({ ...PARAMETERS, ...overrides });
  const geometry = PARAMETERS.response_geometry;

  it.each([
    [
      "an unfunded publication fee",
      { max_publication_fee_lovelace: 2_081_417n },
    ],
    [
      "a challenger bond at the fee floor",
      { challenger_bond_lovelace: 2_409_200_000n },
    ],
    ["a zero timeout fee ceiling", { max_timeout_fee_lovelace: 0n }],
    [
      "a slash penalty of the whole DA bond",
      { da_slash_penalty_lovelace: PARAMETERS.da_bond_lovelace },
    ],
    ["a zero slash penalty", { da_slash_penalty_lovelace: 0n }],
    ["a zero minimum top-up", { da_bond_min_top_up_lovelace: 0n }],
    ["a zero pool floor", { da_bond_pool_floor_lovelace: 0n }],
    ["a zero challenge-record amount", { challenge_record_lovelace: 0n }],
    [
      "a zero chunk",
      { response_geometry: { ...geometry, chunk_byte_length: 0n } },
    ],
    [
      "a tranche below the small class",
      {
        response_geometry: {
          ...geometry,
          tranche_byte_length: 64n * 1024n - 1n,
        },
      },
    ],
    [
      "too few tranches for the full class",
      { response_geometry: { ...geometry, max_tranche_count: 15n } },
    ],
  ] as const)("refuses to build the DA scripts with %s", (_, overrides) => {
    const parameters = withParameters(overrides);
    expect(() =>
      buildCommitteeDaVerifierValidator(
        blueprint,
        {
          daParamsGovernor: { policyId: DA_PARAMS_POLICY_ID },
          hubOracle: { policyId: HUB_ORACLE_POLICY_ID },
          daBondPool: { policyId: DA_BOND_POOL_POLICY_ID },
        },
        parameters,
      ),
    ).toThrow(DaAvailabilityCommitmentError);
    expect(() =>
      buildAvailabilityChallengeValidator(
        blueprint,
        NETWORK,
        HUB_ORACLE_POLICY_ID,
        REFERENCE_SCRIPT_AUTH_POLICY_ID,
        DA_BOND_POOL_POLICY_ID,
        parameters,
      ),
    ).toThrow(DaAvailabilityCommitmentError);
  });

  it("refuses to build the DA bond pool with an unfunded publication fee", () => {
    expect(() =>
      buildDaBondPoolValidator(
        blueprint,
        NETWORK,
        { txHash: "55".repeat(32), outputIndex: 0 },
        HUB_ORACLE_POLICY_ID,
        DA_PARAMS_POLICY_ID,
        withParameters({ max_publication_fee_lovelace: 2_081_417n }),
      ),
    ).toThrow(DaAvailabilityCommitmentError);
  });

  it.each([
    [
      "the last funded publication fee",
      { max_publication_fee_lovelace: 2_081_416n },
    ],
    [
      "a challenger bond one above the fee floor",
      { challenger_bond_lovelace: 2_409_200_001n },
    ],
  ] as const)("builds the DA scripts with %s", (_, overrides) => {
    const parameters = withParameters(overrides);
    expect(
      buildCommitteeDaVerifierValidator(
        blueprint,
        {
          daParamsGovernor: { policyId: DA_PARAMS_POLICY_ID },
          hubOracle: { policyId: HUB_ORACLE_POLICY_ID },
          daBondPool: { policyId: DA_BOND_POOL_POLICY_ID },
        },
        parameters,
      ).withdrawalScriptHash,
    ).toMatch(/^[0-9a-f]{56}$/);
    expect(
      buildAvailabilityChallengeValidator(
        blueprint,
        NETWORK,
        HUB_ORACLE_POLICY_ID,
        REFERENCE_SCRIPT_AUTH_POLICY_ID,
        DA_BOND_POOL_POLICY_ID,
        parameters,
      ).policyId,
    ).toMatch(/^[0-9a-f]{56}$/);
  });
});
