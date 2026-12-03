import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import {
  calculateMinLovelaceFromUTxO,
  credentialToAddress,
  Data,
  type LucidEvolution,
  type Network,
  type UTxO,
} from "@lucid-evolution/lucid";

import { type DeploymentManifest } from "./contract-deployment-info.js";

export type AvailabilityCommandAction =
  | "prepare"
  | "open"
  | "respond"
  | "settle"
  | "close"
  | "timeout"
  | "status"
  | "recover";

export type AvailabilityCommandOptions = Readonly<{
  manifest: string;
  journal: string;
  headerHash: string;
  walletSeedEnv: string;
  collateralOutRef?: string;
  fundingOutRef?: string;
  payloadFile?: string;
  trancheIndex?: number;
}>;

export const parseAvailabilityOutRef = (
  value: string,
): { txHash: string; outputIndex: number } => {
  const match = /^([0-9a-f]{64})#(0|[1-9][0-9]*)$/u.exec(value);
  const outputIndex = Number(match?.[2]);
  if (!match || !Number.isSafeInteger(outputIndex) || outputIndex > 65_535)
    throw new Error(
      "Availability output references must be canonical txHash#outputIndex",
    );
  return { txHash: match[1]!, outputIndex };
};

export const planAvailabilityCommandAction = (
  action: Exclude<AvailabilityCommandAction, "prepare" | "status" | "recover">,
  snapshot: Pick<
    SDKDa.DaAvailabilityChallengeSnapshot,
    | "recordDatum"
    | "terminalDatum"
    | "correctionLock"
    | "headerHash"
    | "descendant"
  >,
  nowMs: number,
): SDKDa.DaAvailabilityTransactionAction => {
  if (action === "respond") return "publish";
  if (action !== "timeout") return action;
  if (snapshot.recordDatum) {
    const record = snapshot.recordDatum;
    if (BigInt(nowMs) <= record.response_deadline)
      throw new Error(
        "Availability timeout requires the strict response deadline to have passed",
      );
    if (!snapshot.terminalDatum)
      throw new Error(
        "Availability timeout is missing its terminal accumulator",
      );
    if (
      snapshot.terminalDatum.next_tranche_index <
      BigInt(record.commitment.tranche_descriptors.length)
    )
      return "settle";
    if (!snapshot.terminalDatum.has_timed_out_tranche)
      throw new Error(
        "Fully answered availability challenges must close instead of timing out",
      );
    return "timeout";
  }
  const lock = snapshot.correctionLock.datum
    ? Data.from(snapshot.correctionLock.datum, SDK.CorrectionLockDatum)
    : undefined;
  if (
    typeof lock !== "object" ||
    !lock ||
    !("Locked" in lock) ||
    lock.Locked.target_header_hash !== snapshot.headerHash ||
    typeof lock.Locked.correction_identity !== "object" ||
    !("AvailabilityChallenge" in lock.Locked.correction_identity)
  ) {
    throw new Error("Availability timeout has no matching active removal lock");
  }
  return snapshot.descendant ? "prune" : "remove";
};

export const required = <T>(value: T | undefined, name: string): T => {
  if (value === undefined)
    throw new Error(`Availability action requires ${name}`);
  return value;
};

export const liveOutRef = async (
  lucid: LucidEvolution,
  label: string | undefined,
  name: string,
): Promise<UTxO> => {
  const reference = parseAvailabilityOutRef(required(label, name));
  const utxos = await lucid.utxosByOutRef([reference]);
  if (utxos.length !== 1)
    throw new Error(`Availability ${name} is not currently unspent`);
  return utxos[0]!;
};

export const assertAvailabilityCommandRemovalCapital = (input: {
  readonly action: "open" | "timeout" | "prune" | "remove";
  readonly parameters: SDKDa.DaAvailabilityParameters;
  readonly remainingRemovalSteps: number;
  readonly minimumChangeLovelace: bigint;
  readonly walletAddress: string;
  readonly walletUtxos: readonly UTxO[];
  readonly collateral: UTxO;
  readonly reservedOutRefs: ReadonlySet<string>;
}): void => {
  if (
    !Number.isSafeInteger(input.remainingRemovalSteps) ||
    input.remainingRemovalSteps < 1
  )
    throw new Error(
      "Availability capital requires an authenticated remaining removal path",
    );
  const outRef = (utxo: UTxO) => `${utxo.txHash}#${utxo.outputIndex}`;
  const available = input.walletUtxos.filter(
    (utxo) =>
      utxo.address === input.walletAddress &&
      utxo.datum == null &&
      utxo.datumHash == null &&
      utxo.scriptRef == null &&
      Object.keys(utxo.assets).length === 1 &&
      (utxo.assets.lovelace ?? 0n) > 0n &&
      outRef(utxo) !== outRef(input.collateral) &&
      !input.reservedOutRefs.has(outRef(utxo)),
  );
  const requiredCapital =
    BigInt(input.remainingRemovalSteps) *
      input.parameters.max_timeout_fee_lovelace +
    input.minimumChangeLovelace +
    (input.action === "open"
      ? input.parameters.challenger_bond_lovelace +
        input.parameters.challenge_record_lovelace +
        input.parameters.max_open_fee_lovelace
      : 0n);
  const availableCapital = available.reduce(
    (sum, utxo) => sum + utxo.assets.lovelace,
    0n,
  );
  if (availableCapital < requiredCapital)
    throw new Error(
      `Availability actor cannot fund the challenger bond, the challenge record and the remaining descendant removal path after excluding collateral and reserved inputs: it needs ${requiredCapital.toString()} lovelace in ADA-only coins with no datum and holds ${availableCapital.toString()}; availability-challenge prepare pays them from any wallet`,
    );
};

/** The change an availability action keeps: a plain 2-ADA coin's min-ADA. */
export const availabilityCommandMinimumChangeLovelace = (
  coinsPerUtxoByte: bigint,
  walletAddress: string,
): bigint =>
  calculateMinLovelaceFromUTxO(coinsPerUtxoByte, {
    address: walletAddress,
    assets: { lovelace: 2_000_000n },
    txHash: "00".repeat(32),
    outputIndex: 0,
  });

/**
 * The ADA-only coins `prepare` pays the actor for one challenge, in lovelace:
 * the exact opening input (bond, record and maximum opening fee), one
 * collateral coin every workflow step accepts, and the working capital the
 * Open's removal-path check asks for beside the opening input. The
 * preparation's own fee is the maximum opening fee.
 */
export const availabilityPreparationAmounts = (input: {
  readonly parameters: SDKDa.DaAvailabilityParameters;
  readonly collateralPercentage: number;
  readonly coinsPerUtxoByte: bigint;
  readonly walletAddress: string;
  readonly remainingRemovalSteps: number;
}) => {
  if (
    !Number.isSafeInteger(input.remainingRemovalSteps) ||
    input.remainingRemovalSteps < 1
  )
    throw new Error(
      "Availability preparation requires an authenticated remaining removal path",
    );
  const p = input.parameters;
  return {
    openingLovelace:
      p.challenger_bond_lovelace +
      p.challenge_record_lovelace +
      p.max_open_fee_lovelace,
    collateralLovelace: SDKDa.daAvailabilityWorkflowCollateralLovelace({
      parameters: p,
      challengerAddress: input.walletAddress,
      collateralPercentage: input.collateralPercentage,
      coinsPerUtxoByte: input.coinsPerUtxoByte,
    }),
    workingCapitalLovelace:
      BigInt(input.remainingRemovalSteps) * p.max_timeout_fee_lovelace +
      availabilityCommandMinimumChangeLovelace(
        input.coinsPerUtxoByte,
        input.walletAddress,
      ),
    feeLovelace: p.max_open_fee_lovelace,
  };
};

/**
 * The collateral a Timeout must post in the worst case: the ledger's
 * collateral percentage of the largest Timeout fee. That fee is the slashed
 * part, at most `da_slash_penalty_lovelace`, plus the challenger's part, at
 * most `max_timeout_fee_lovelace`. On Cardano's 150% this is
 * `1.5 × (penalty + max_timeout_fee)`.
 */
export const availabilityTimeoutCollateralLovelace = (input: {
  readonly parameters: SDKDa.DaAvailabilityParameters;
  readonly collateralPercentage: number;
}): bigint => {
  if (
    !Number.isSafeInteger(input.collateralPercentage) ||
    input.collateralPercentage <= 0
  )
    throw new Error(
      "Availability timeout collateral needs a positive ledger collateral percentage",
    );
  const fee =
    input.parameters.da_slash_penalty_lovelace +
    input.parameters.max_timeout_fee_lovelace;
  return (fee * BigInt(input.collateralPercentage) + 99n) / 100n;
};

/** Refuses a Timeout collateral coin that cannot cover the worst-case fee. */
export const assertAvailabilityTimeoutCollateral = (input: {
  readonly parameters: SDKDa.DaAvailabilityParameters;
  readonly collateralPercentage: number;
  readonly collateral: UTxO;
}): void => {
  const requiredLovelace = availabilityTimeoutCollateralLovelace(input);
  const held = input.collateral.assets.lovelace ?? 0n;
  if (held < requiredLovelace)
    throw new Error(
      `Availability timeout collateral holds ${held.toString()} lovelace; it needs at least ${requiredLovelace.toString()} (${input.collateralPercentage.toString()}% of the largest timeout fee, da_slash_penalty_lovelace + max_timeout_fee_lovelace)`,
    );
};

/**
 * Where a Timeout returns the queue node's rent. The builder refuses the
 * challenger's own enterprise key address, which already receives the one
 * protected challenger output, so the rent goes to the actor's base address
 * (payment and stake both the actor key). The actor controls both.
 */
export const availabilityTimeoutRentRefundAddress = (
  network: Network,
  actor: string,
): string =>
  credentialToAddress(
    network,
    { type: "Key", hash: actor },
    { type: "Key", hash: actor },
  );

/**
 * The inline datums of every retained output that ever held one unit, live or
 * spent (the canonical source's `unitHistory`: Kupo under `--l1 kupmios`).
 */
export type AvailabilityUnitHistory = (
  input: Readonly<{ policyId: string; assetName: string }>,
) => Promise<readonly (string | null)[]>;

export type AvailabilityUnitMintTxResolver = (
  input: Readonly<{ policyId: string; assetName: string }>,
) => Promise<Readonly<{ txHash: string; cbor: string }> | undefined>;

/**
 * Recovers the `CommitmentV1` preimage from the `CommitBlockHeader` tx's
 * `da_verifier.committee.withdraw` redeemer and verifies that its hash equals
 * the node's `da_commitment`.
 */
export const recoverAvailabilityOpenCommitment = async (input: {
  readonly commitTxHash: string;
  readonly daVerifierScriptHash: string;
  readonly fetchTransactionCbor?: (
    txHash: string,
  ) => Promise<string | undefined>;
  readonly headerHash: string;
  readonly commitmentHash: string;
}): Promise<SDKDa.DaAvailabilityCommitment> => {
  if (input.fetchTransactionCbor === undefined) {
    throw new Error(
      `Commit transaction CBOR lookup is required to recover availability commitment ${input.commitmentHash} for header ${input.headerHash}`,
    );
  }
  const recovered = await SDKDa.recoverDaAvailabilityCommitmentFromCommitTx({
    commitTxHash: input.commitTxHash,
    daVerifierScriptHash: input.daVerifierScriptHash,
    fetchTransactionCbor: input.fetchTransactionCbor,
    expectedHeaderHash: input.headerHash,
    expectedCommitmentHash: input.commitmentHash,
  });
  return recovered.commitment;
};

/** The deployment facts the command builder reads beyond the SDK deployment. */
export type AvailabilityCommandBuildContext = Readonly<{
  daChallengeWindowMs: bigint;
  /** Absent when the manifest records no DA verifier withdrawal script. */
  daVerifierScriptHash: string | undefined;
  /** Transaction CBOR lookup Open reads the commitment preimage from. */
  fetchTransactionCbor?: (txHash: string) => Promise<string | undefined>;
  /** Locates the minting `CommitBlockHeader` transaction and its CBOR for any queue node (tail or non-tail). */
  resolveUnitMintTx?: AvailabilityUnitMintTxResolver;
  /** Legacy unit history reader retained for command source compatibility. */
  unitHistory: AvailabilityUnitHistory;
}>;

export const availabilityCommandBuildContext = (
  manifest: DeploymentManifest,
  unitHistory: AvailabilityUnitHistory,
  fetchTransactionCbor?: (txHash: string) => Promise<string | undefined>,
  resolveUnitMintTx?: AvailabilityUnitMintTxResolver,
): AvailabilityCommandBuildContext => ({
  daChallengeWindowMs: BigInt(
    manifest.deploymentProfile.timing.da_challenge_window_ms,
  ),
  daVerifierScriptHash: manifest.contracts.daVerifierWithdraw?.scriptHash,
  ...(fetchTransactionCbor === undefined ? {} : { fetchTransactionCbor }),
  ...(resolveUnitMintTx === undefined ? {} : { resolveUnitMintTx }),
  unitHistory,
});
