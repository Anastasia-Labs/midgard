import {
  type Assets,
  type BuildTxWithRedeemer,
  credentialToAddress,
  Data,
  type LucidEvolution,
  type RedeemerContext,
  type TxSignBuilder,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import * as Availability from "./availability-challenge.js";
import {
  type AuthenticatedValidator,
  type AvailabilityChallengeValidator,
  type MidgardValidators,
} from "./common.js";
import { DaBondPoolDatum } from "./da-bond-pool.js";
import { type StateQueueUTxO, utxoToStateQueueUTxO } from "./state-queue.js";
import {
  requireMintRedeemerIndex,
  requireOwnSpendPurpose,
} from "./tx-context-redeemer.js";
import { outputDatumCborMatches } from "./tx-output-utils.js";

export type DaAvailabilityTransactionAction =
  | "open"
  | "publish"
  | "settle"
  | "close"
  | "timeout"
  | "prune"
  | "remove";

/**
 * Everything a challenge builder authenticates against. The pooled DA bond is
 * part of the deployment: `contracts.daBondPool` is its spending validator and
 * NFT policy, and `referenceScripts["da-bond-pool spending"]` is the
 * authenticated reference script `TimeoutChallenge` spends it with.
 */
export type DaAvailabilityDeployment = {
  readonly contracts: Pick<
    MidgardValidators,
    "stateQueue" | "correctionLock"
  > & {
    readonly availabilityChallenge: AvailabilityChallengeValidator;
    readonly daBondPool: AuthenticatedValidator;
  };
  readonly hubOraclePolicyId: string;
  readonly referenceScriptAuthPolicyId: string;
  readonly parameters: Availability.DaAvailabilityParameters;
  readonly referenceScripts: Readonly<Record<string, UTxO>>;
  readonly hubOracleRefInput: UTxO;
};

/**
 * The longest validity interval (`validTo - validFrom`, ms) an availability
 * builder, the funding preparation included, accepts.
 */
export const DA_AVAILABILITY_MAX_VALIDITY_RANGE_MS = 240_000n;

export type DaAvailabilityTransactionResources = {
  /**
   * Plain-ADA wallet coins offered as collateral. The builder picks at most
   * three of them, largest first, covering the ledger's collateral percentage
   * of the exact fee.
   */
  readonly collateralInputs: readonly UTxO[];
  readonly feeLovelace: bigint;
  readonly validFrom: bigint;
  readonly validTo: bigint;
};

export type DaAvailabilityExpectedOutput = {
  readonly address: string;
  readonly assets: Assets;
  readonly datum?: string;
};

export type BuiltDaAvailabilityTransaction = {
  readonly tx: TxSignBuilder;
  readonly unsignedCbor: string;
  readonly txId: string;
  readonly action: DaAvailabilityTransactionAction;
  readonly headerHash: string;
  readonly challengeAssetName: string;
  readonly validityRange: {
    readonly validFrom: bigint;
    readonly validTo: bigint;
  };
  readonly spentOutRefs: readonly UTxO[];
  readonly referenceOutRefs: readonly UTxO[];
  readonly collateralOutRefs: readonly UTxO[];
  readonly expectedOutputs: readonly DaAvailabilityExpectedOutput[];
  readonly feeLovelace: bigint;
  /**
   * Timeout only: the slashed penalty share of the fee, `min(penalty, taken)`.
   * The challenger's own contribution is `feeLovelace - timeoutFeePartLovelace`.
   */
  readonly timeoutFeePartLovelace?: bigint;
};

export type DaAvailabilityChallengeSnapshot = {
  readonly headerHash: string;
  readonly record?: UTxO;
  readonly recordDatum?: Availability.DaAvailabilityChallengeRecord;
  readonly pool?: UTxO;
  readonly poolDatum?: DaBondPoolDatum;
  readonly queue?: StateQueueUTxO;
  readonly confirmedState: StateQueueUTxO;
  /** The queue element (root or block node) whose `next` points to `headerHash`. */
  readonly predecessor?: StateQueueUTxO;
  readonly descendant?: StateQueueUTxO;
  /** The immediate descendant’s terminal, when it has an open challenge. */
  readonly descendantTerminal?: UTxO;
  readonly correctionLock: UTxO;
  readonly terminal?: UTxO;
  readonly terminalDatum?: Availability.DaAvailabilityTerminalAccumulatorDatum;
  readonly tranches: readonly {
    readonly utxo: UTxO;
    readonly datum: Availability.DaAvailabilityTrancheDatum;
    readonly carrier?: UTxO;
  }[];
};

export type OpenDaAvailabilityChallengeParams =
  DaAvailabilityTransactionResources & {
    /**
     * The full signed commitment. Its hash must equal the queue node's
     * `da_commitment`; recover it from the CommitBlockHeader transaction with
     * `recoverDaAvailabilityCommitmentFromCommitTx` when it is not at hand.
     */
    readonly commitment: Availability.DaAvailabilityCommitment;
    readonly queue: UTxO;
    /** Challenger-owned input covering `challenger_bond_lovelace + challenge_record_lovelace + fee + queueTopUp` (plus change min-ADA if larger). */
    readonly challengerFunding: UTxO;
    readonly challenger: string;
    /**
     * The deployment profile's `timing.da_challenge_window_ms` (compiled into
     * the validator as `da_challenge_window_ms_v1`).
     */
    readonly daChallengeWindowMs: bigint;
  };

export type PublishDaAvailabilityChunkParams =
  DaAvailabilityTransactionResources & {
    readonly thread: UTxO;
    readonly previousCarrier?: UTxO;
    readonly publication: Availability.DaAvailabilityPublicationDatum;
  };

export type SettleDaAvailabilityTrancheParams =
  DaAvailabilityTransactionResources & {
    /** The challenge record, read as a reference input. */
    readonly record: UTxO;
    readonly terminal: UTxO;
    readonly thread: UTxO;
    readonly carrier?: UTxO;
  };

export type CloseDaAvailabilityChallengeParams =
  DaAvailabilityTransactionResources & {
    readonly record: UTxO;
    readonly terminal: UTxO;
    /** Omit exactly when the terminal has been detached by queue removal. */
    readonly queue?: UTxO;
  };

export type DaAvailabilityRemovalParams = DaAvailabilityTransactionResources & {
  readonly queue: UTxO;
  /**
   * Immediately preceding state-queue element (root or prior block node).
   * Required when removing the challenged block itself (`descendant` omitted);
   * ignored when pruning a descendant.
   */
  readonly predecessor?: UTxO;
  readonly descendant?: UTxO;
  /** Required only when pruning a descendant with an open challenge. */
  readonly descendantTerminal?: UTxO;
  readonly correctionLock: UTxO;
  readonly challengeAssetName: string;
  readonly headerHash: string;
  readonly rentRefundAddress: string;
  readonly feeFunding?: UTxO;
  readonly fundingQueueTailRefInput?: UTxO;
};

/**
 * The timeout derives its own exact fee, `min(penalty, taken) + c`, so it takes
 * no `feeLovelace` and no fee funding: the removed record, terminal and pool
 * pay it.
 */
export type TimeoutDaAvailabilityChallengeParams = Omit<
  DaAvailabilityRemovalParams,
  "feeLovelace" | "feeFunding"
> & {
  readonly record: UTxO;
  readonly terminal: UTxO;
  /** The one pooled DA bond UTxO, slashed whatever its backing. */
  readonly pool: UTxO;
  /**
   * Pins the challenger's fee contribution `c`. When absent the builder
   * measures the smallest `c` the ledger accepts (see
   * `buildTimeoutDaAvailabilityChallengeTxProgram`).
   */
  readonly challengerFeeLovelace?: bigint;
};

export type DaAvailabilityTransactionErrorReason =
  /** The commitment does not hash to the node's `Attested{commitment_hash}`. */
  | "commitment-hash-mismatch"
  /** The record's live min-UTxO exceeds `challenge_record_lovelace`. */
  | "record-min-ada"
  /** The open's upper bound is at or past `block_time + da_challenge_window_ms`. */
  | "challenge-window-closed"
  /** The timeout needs a challenger fee contribution above `max_timeout_fee`. */
  | "timeout-challenger-fee-cap"
  /** No three wallet coins cover the ledger collateral for the exact fee. */
  | "collateral-insufficient"
  /** Lucid could not complete the transaction at the pinned exact fee. */
  | "completion-failed"
  /** The Apply transaction does not yield the attested commitment. */
  | "apply-commitment-unrecoverable"
  /** The Open's challenger input cannot fund the opening outputs and valid change. */
  | "challenger-funding-not-exact"
  /** A preparation amount or validity interval is malformed. */
  | "preparation-invalid-request"
  /** The preparing wallet is not a payment-key wallet. */
  | "preparation-wallet-not-key"
  /** Lucid has no live protocol parameters to size outputs and collateral. */
  | "protocol-parameters-unavailable"
  /** A prepared ADA-only output is below the live ledger minimum ADA. */
  | "preparation-below-min-ada"
  /** The wallet offers no input the preparation could spend. */
  | "preparation-no-wallet-inputs"
  /** The wallet's lovelace cannot cover the prepared outputs, fee and change. */
  | "preparation-insufficient-lovelace"
  /** The completed preparation does not have the requested layout. */
  | "preparation-layout-mismatch"
  /** A selected preparation input is no longer unspent as observed. */
  | "preparation-input-stale";

/**
 * What a refusal needs from the wallet, in lovelace: the exact opening input
 * and its collateral, or the shortfall a preparation hit.
 */
export type DaAvailabilityTransactionErrorDetail = Readonly<{
  opening?: DaAvailabilityOpeningInputRequirement;
  requiredLovelace?: bigint;
  availableLovelace?: bigint;
}>;

/**
 * The funding input an Open spends from the challenger: a challenger-owned
 * UTxO covering `challenger_bond_lovelace + challenge_record_lovelace + fee +
 * queueTopUpLovelace` (either exact ADA-only, or larger with surplus ADA
 * meeting change min-ADA for any returned tokens). The Open also posts
 * separate plain-ADA collateral: in at most three coins, exactly
 * `collateralLovelace` or at least
 * `collateralLovelace + collateralReturnLovelace`.
 */
export type DaAvailabilityOpeningInputRequirement = Readonly<{
  address: string;
  lovelace: bigint;
  bondLovelace: bigint;
  recordLovelace: bigint;
  feeLovelace: bigint;
  queueTopUpLovelace?: bigint;
  collateralLovelace: bigint;
  collateralReturnLovelace: bigint;
}>;

export class DaAvailabilityTransactionError extends Error {
  readonly name = "DaAvailabilityTransactionError";
  constructor(
    message: string,
    readonly reason?: DaAvailabilityTransactionErrorReason,
    readonly detail?: DaAvailabilityTransactionErrorDetail,
  ) {
    super(message);
  }
}

export const fail = (
  message: string,
  reason?: DaAvailabilityTransactionErrorReason,
  detail?: DaAvailabilityTransactionErrorDetail,
): never => {
  throw new DaAvailabilityTransactionError(message, reason, detail);
};

export const effect = <A>(
  body: () => Promise<A>,
): Effect.Effect<A, DaAvailabilityTransactionError> =>
  Effect.tryPromise({
    try: body,
    catch: (cause) =>
      cause instanceof DaAvailabilityTransactionError
        ? cause
        : new DaAvailabilityTransactionError(
            cause instanceof Error ? cause.message : String(cause),
          ),
  });

export const refKey = (u: Pick<UTxO, "txHash" | "outputIndex">) =>
  `${u.txHash}#${u.outputIndex}`;

export const inline = (value: string) => ({ kind: "inline" as const, value });

export const datum = (u: UTxO): string =>
  u.datum ?? fail(`Missing inline datum on ${refKey(u)}`);

// Providers may return a ledger-normalized CBOR representation. Validate the
// typed Plutus Data value; wire canonicality belongs to signed payload codecs.
export const recordDatum = (u: UTxO, d: DaAvailabilityDeployment) => {
  const value = Data.from(datum(u), Availability.DaAvailabilityChallengeRecord);
  Availability.assertCanonicalDaAvailabilityChallengeRecord(
    value,
    d.parameters,
  );
  return value;
};

export const trancheDatum = (u: UTxO) => {
  const value = Data.from(datum(u), Availability.DaAvailabilityTrancheDatum);
  Availability.assertCanonicalDaAvailabilityTrancheDatum(value);
  return value;
};

export const terminalDatum = (u: UTxO) => {
  const value = Data.from(
    datum(u),
    Availability.DaAvailabilityTerminalAccumulatorDatum,
  );
  Availability.assertCanonicalDaAvailabilityTerminalAccumulatorDatum(value);
  return value;
};

export const state = (u: UTxO, d: DaAvailabilityDeployment) => {
  if (
    u.address !== d.contracts.stateQueue.spendingScriptAddress ||
    u.scriptRef != null
  )
    fail("Unauthentic state queue address");
  return Effect.runPromise(
    utxoToStateQueueUTxO(u, d.contracts.stateQueue.policyId),
  );
};

export const keyAddress = (lucid: LucidEvolution, hash: string) =>
  credentialToAddress(lucid.config().network ?? fail("Missing network"), {
    type: "Key",
    hash,
  });

export const sameAssets = (a: Assets, b: Assets) =>
  Object.keys(a).length === Object.keys(b).length &&
  Object.entries(a).every(([u, v]) => b[u] === v);

export const auth = (u: UTxO, address: string, units: readonly string[]) => {
  if (
    u.address !== address ||
    u.scriptRef != null ||
    units.some((unit) => u.assets[unit] !== 1n) ||
    Object.entries(u.assets).some(
      ([unit, value]) =>
        unit !== "lovelace" && (!units.includes(unit) || value !== 1n),
    )
  )
    fail(`Unauthentic protocol input ${refKey(u)}`);
  datum(u);
};

/**
 * The redeemer index of an output the builder placed itself. Lucid keeps the
 * pay order and these builders add no change output, so each protected output
 * sits at the position the builder chose; this proves it before encoding it.
 */
export const at = (
  ctx: RedeemerContext,
  index: number,
  o: DaAvailabilityExpectedOutput,
  label: string,
): bigint => {
  const actual = ctx.outputs[index];
  if (
    actual === undefined ||
    actual.address !== o.address ||
    !sameAssets(actual.assets, o.assets) ||
    (o.datum === undefined
      ? actual.datum != null
      : !outputDatumCborMatches(actual, o.datum))
  )
    fail(`${label} output is not at its reserved position ${index}`);
  return BigInt(index);
};

export const spend =
  (
    u: UTxO,
    build: (ctx: RedeemerContext) => Availability.DaAvailabilitySpendRedeemer,
  ): BuildTxWithRedeemer =>
  (ctx) => {
    requireOwnSpendPurpose(ctx, u, "availability");
    return Data.to(build(ctx), Availability.DaAvailabilitySpendRedeemer);
  };

export const coordinate = (u: UTxO, policy: string): BuildTxWithRedeemer =>
  spend(u, (ctx) => ({
    Coordinate: {
      mint_redeemer_index: requireMintRedeemerIndex(
        ctx,
        policy,
        "availability",
      ),
    },
  }));
