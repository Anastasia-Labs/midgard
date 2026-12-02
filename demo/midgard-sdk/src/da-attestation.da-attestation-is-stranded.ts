import { asDataType } from "@al-ft/midgard-core/lucid-data";
import { Data, fromText, toUnit } from "@lucid-evolution/lucid";

import { type AuthenticatedValidator } from "./common.js";

export const DA_PARAMS_ASSET_NAME = fromText("MIDGARD_DA_PARAMS");

export const SIGNATURE_HEX_LENGTH = 64 * 2;

export const VERIFICATION_KEY_HEX_LENGTH = 32 * 2;

export const DaParamsDatumSchema = Data.Object({
  committee: Data.Bytes(),
  committee_signers_hash: Data.Bytes({ minLength: 32, maxLength: 32 }),
  da_threshold: Data.Integer(),
  owners: Data.Array(Data.Bytes({ minLength: 28, maxLength: 28 })),
  update_threshold: Data.Integer(),
});

export type DaParamsDatum = Data.Static<typeof DaParamsDatumSchema>;

export const DaParamsDatum = asDataType<DaParamsDatum>(DaParamsDatumSchema);

/**
 * Smallest owner set the DA params governor will represent: **one**.
 *
 * A one-owner set carrying `updateThreshold === 1` is representable.
 * Single-key governance — one key rotating the committee and both thresholds —
 * is accepted behaviour, not an unreachable state.
 *
 * On-chain there is no matching constant: at one the check would be a
 * guard that cannot fail, because `sorted_unique_len_at_most` aborts on an
 * empty list before a count exists, so `da-params-governor.ak` carries the
 * non-emptiness refusal structurally and declares no `min_owner_count`.
 *
 * Off-chain the constant survives because the check here is *not* vacuous:
 * {@link daParamsFloorViolations} takes `ownerCount` as caller-supplied data
 * and a caller can pass zero. It is reported as its own
 * `owner_set_below_minimum` class so a caller can tell an empty set apart from
 * a threshold that merely sits below its floor.
 *
 * Source: `docs/midgard/decisions/0002-canonical-v1-goal-economics-and-margins.md`
 * §4.
 */
export const MIN_DA_OWNER_COUNT = 1;

/**
 * Smallest DA committee the governor will represent: **one**.
 *
 * The committee-side twin of {@link MIN_DA_OWNER_COUNT}, and it exists for the
 * same reason. On-chain the empty committee is refused structurally — the same
 * `sorted_unique_*` walker aborts before any count exists — so the validator
 * declares no constant for it either. Off-chain {@link daParamsFloorViolations}
 * takes `committeeLength` as caller-supplied data and a caller can pass zero,
 * where the threshold bounds alone would say nothing: `governedThresholdFloor(0)
 * === 0`, so `daThreshold: 0` sits on that floor and does not exceed the empty
 * committee either. Without this class an empty committee would be reported as
 * no violation at all.
 */
export const MIN_DA_COMMITTEE_SIZE = 1;

/**
 * The governed threshold floor: `ceil(2*setLength/3)`, defined for
 * `setLength >= 1`.
 *
 * TypeScript twin of `governed_threshold_floor` in
 * `onchain/aiken/validators/da-params-governor.ak`. Both evaluate the ceiling
 * as `(2*setLength + 2) / 3` under integer division, and neither carries a
 * lower clamp: a one-member DA committee floors at one and a single-key attest
 * loop is representable. The owner set has the same shape — see
 * {@link MIN_DA_OWNER_COUNT} — so a lone owner governs at
 * `updateThreshold === 1`. What the floor still guarantees at every set size is
 * that it never returns less than one: no set can name a threshold of zero.
 *
 * How far the cross-language agreement is actually measured differs by side,
 * and the two should not be conflated. Off-chain,
 * `tests/da-governor-safety.test.ts` sweeps every representable set size — 0
 * through `max_indexed_signer_count` (256), the largest committee the
 * attested-signer bitmap can index — and pins the whole table by digest.
 * On-chain, the equivalent Aiken test pins a *sample* of set sizes (the lifted
 * region, the boundary where the ceiling overtakes two, and the top of the
 * range), because a full sweep in a Plutus test is not practical. So:
 * full-table off-chain, sample-pinned on-chain, against the same shared
 * vectors.
 */
export const governedThresholdFloor = (setLength: number): number => {
  if (!Number.isSafeInteger(setLength) || setLength < 0) {
    throw new Error(
      `governed threshold floor requires a non-negative integer set size, received ${String(setLength)}`,
    );
  }
  return Math.floor((2 * setLength + 2) / 3);
};

/** One governed-bound violation class reported by {@link daParamsFloorViolations}. */
export type DaParamsFloorViolation =
  | "committee_below_minimum"
  | "owner_set_below_minimum"
  | "da_threshold_below_floor"
  | "da_threshold_exceeds_committee"
  | "update_threshold_below_floor"
  | "update_threshold_exceeds_owner_set";

/**
 * Off-chain twin of the governed bounds `valid_datum` enforces in
 * `da-params-governor.ak`. Returns every violated class so a caller can reject
 * DA params before submitting a transaction the governor would refuse.
 *
 * This deliberately covers only the governed thresholds and set sizes; the
 * sorted-unique committee encoding and the `committee_signers_hash` binding
 * remain the on-chain validator's checks.
 */
export const daParamsFloorViolations = (params: {
  readonly committeeLength: number;
  readonly daThreshold: number;
  readonly ownerCount: number;
  readonly updateThreshold: number;
}): DaParamsFloorViolation[] => {
  const violations: DaParamsFloorViolation[] = [];

  if (params.committeeLength < MIN_DA_COMMITTEE_SIZE) {
    violations.push("committee_below_minimum");
  }
  if (params.daThreshold < governedThresholdFloor(params.committeeLength)) {
    violations.push("da_threshold_below_floor");
  }
  if (params.daThreshold > params.committeeLength) {
    violations.push("da_threshold_exceeds_committee");
  }
  if (params.ownerCount < MIN_DA_OWNER_COUNT) {
    violations.push("owner_set_below_minimum");
  }
  if (params.updateThreshold < governedThresholdFloor(params.ownerCount)) {
    violations.push("update_threshold_below_floor");
  }
  if (params.updateThreshold > params.ownerCount) {
    violations.push("update_threshold_exceeds_owner_set");
  }

  return violations;
};

export const daParamsUnit = (
  daParamsGovernor: AuthenticatedValidator,
): string => toUnit(daParamsGovernor.policyId, DA_PARAMS_ASSET_NAME);
