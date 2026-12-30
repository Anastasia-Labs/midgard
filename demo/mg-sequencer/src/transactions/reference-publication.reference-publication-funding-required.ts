import * as SDK from "@al-ft/midgard-sdk/state-queue";
import {
  calculateMinLovelaceFromUTxO,
  type CML,
  coreToTxOutput,
  Emulator,
  type LucidEvolution,
  type TxSigned,
  type UTxO,
} from "@lucid-evolution/lucid";

/** Canonical synchronization must include indexer catch-up, not a wall-clock slot estimate. */
export type ReferencePublicationOptions = {
  readonly mode: "serial" | "chained";
  readonly synchronize: () => Promise<number>;
  readonly wait?: () => Promise<void>;
  /** Opt into Custom-network devnet throughput tuning even under Vitest. */
  readonly fastDevnet?: boolean;
  /**
   * True only when the caller proved no earlier attempt existed under this
   * auth policy (brand-new chain); false explicitly forbids cold-start skip.
   */
  readonly coldStart?: boolean;
};

const configuredOptions = new WeakMap<
  LucidEvolution,
  ReferencePublicationOptions
>();

const coldStartSubmissionPolicies = new WeakMap<LucidEvolution, Set<string>>();

/** Marks that a submission was attempted under `authPolicyId`, forbidding later cold-start skips. */
export const recordColdStartSubmission = (
  lucid: LucidEvolution,
  authPolicyId: string,
): void => {
  let policies = coldStartSubmissionPolicies.get(lucid);
  if (policies === undefined) {
    policies = new Set();
    coldStartSubmissionPolicies.set(lucid, policies);
  }
  policies.add(authPolicyId);
};

export const hasColdStartSubmission = (
  lucid: LucidEvolution,
  authPolicyId: string,
): boolean =>
  coldStartSubmissionPolicies.get(lucid)?.has(authPolicyId) === true;

/**
 * Decides whether a cold-start `restartBound` skip is provably safe:
 * requires zero canonical refs, `fastDevnet` enabled, no prior submission
 * attempted on this `(lucid, authPolicyId)`, and either an empty follower
 * journal view or explicit `coldStartAuthorized` when no follower is attached.
 */
export const evaluateColdStartSkip = async <
  TView extends Readonly<{
    held: ReadonlySet<unknown>;
    predictedBy: ReadonlyMap<unknown, unknown>;
  }>,
>(input: {
  readonly lucid: LucidEvolution;
  readonly authPolicyId: string;
  readonly canonicalSize: number;
  readonly tuning: ReferencePublicationTuning;
  readonly planKind: string;
  readonly readWalletView: () => Promise<TView>;
}): Promise<
  | { readonly skip: true; readonly preloadedWalletView?: TView }
  | { readonly skip: false }
> => {
  if (
    input.canonicalSize !== 0 ||
    !input.tuning.fastDevnet ||
    hasColdStartSubmission(input.lucid, input.authPolicyId)
  )
    return { skip: false };
  if (input.planKind !== "none") {
    const view = await input.readWalletView();
    const skip = view.held.size === 0 && view.predictedBy.size === 0;
    return skip ? { skip: true, preloadedWalletView: view } : { skip: false };
  }
  return input.tuning.coldStartAuthorized ? { skip: true } : { skip: false };
};

export const configureReferencePublication = (
  lucid: LucidEvolution,
  options: ReferencePublicationOptions,
): void => {
  configuredOptions.set(lucid, options);
};

export const referencePublicationOptions = (
  lucid: LucidEvolution,
): ReferencePublicationOptions => {
  const configured = configuredOptions.get(lucid);
  if (configured !== undefined) return configured;
  const provider = lucid.config().provider;
  if (provider instanceof Emulator)
    return {
      mode: "chained",
      synchronize: async () => provider.slot,
      wait: async () => {
        provider.awaitBlock(1);
      },
    };
  throw new Error(
    "Reference publication requires canonical provider synchronization configuration",
  );
};

export const MAX_OUTSTANDING_BYTES = 65_536;
/** Higher mempool window used only on local Custom devnets (never Preprod/Mainnet). */
export const DEVNET_MAX_OUTSTANDING_BYTES = 524_288;
export const DEVNET_CHAINED_LANE_COUNT = 8;
export const DEVNET_CHAINED_DEPTH = 8;
export const DEVNET_POLL_INTERVAL_MS = 250;
export const DEVNET_TARGET_BATCH_BYTES = 15_000;
export const DEVNET_MAX_TARGETS_PER_BATCH = 8;

/** Plain wallet inputs that one funding consolidation transaction collects. */
export const CONSOLIDATION_INPUTS = 100;

export const referencePublicationLaneCount = (
  mode: ReferencePublicationOptions["mode"],
  fastDevnet = false,
): number =>
  mode === "chained" ? (fastDevnet ? DEVNET_CHAINED_LANE_COUNT : 2) : 1;

export type ReferencePublicationTuning = Readonly<{
  fastDevnet: boolean;
  maxOutstandingBytes: number;
  laneCount: number;
  depth: number;
  pollIntervalMs: number;
  byteAwarePacking: boolean;
  coldStartAuthorized: boolean;
}>;

const isFastDevnetContext = (
  lucid: LucidEvolution,
  options?: Pick<ReferencePublicationOptions, "fastDevnet">,
): boolean =>
  lucid.config().network === "Custom" &&
  !(lucid.config().provider instanceof Emulator) &&
  (options?.fastDevnet === true ||
    configuredOptions.get(lucid)?.fastDevnet === true ||
    (process.env.VITEST !== "true" &&
      process.env.MIDGARD_REFERENCE_PUBLICATION_CONSERVATIVE !== "1"));

/**
 * Resolves publication throughput bounds. Preprod and Mainnet always stay on
 * the conservative bounds; only non-Emulator `Custom` local devnets enable
 * byte-aware packing, wider chaining, faster polling, and cold-start skip.
 */
export const resolveReferencePublicationTuning = (
  lucid: LucidEvolution,
  options: ReferencePublicationOptions,
): ReferencePublicationTuning => {
  const fastDevnet = isFastDevnetContext(lucid, options);
  const coldStartAuthorized =
    fastDevnet &&
    options.coldStart !== false &&
    (options.coldStart === true ||
      process.env.MIDGARD_REFERENCE_PUBLICATION_COLD_START === "1");
  return {
    fastDevnet,
    maxOutstandingBytes: fastDevnet
      ? DEVNET_MAX_OUTSTANDING_BYTES
      : MAX_OUTSTANDING_BYTES,
    laneCount: referencePublicationLaneCount(options.mode, fastDevnet),
    depth:
      options.mode === "chained" ? (fastDevnet ? DEVNET_CHAINED_DEPTH : 3) : 1,
    pollIntervalMs: fastDevnet ? DEVNET_POLL_INTERVAL_MS : 1_000,
    byteAwarePacking: fastDevnet,
    coldStartAuthorized,
  };
};

/**
 * Packs publication targets into transaction batches. Conservative mode keeps
 * fixed 4-target slices; Custom devnets pack greedily up to ~15 KiB (matching
 * `publishReferenceChain`) to avoid `Max transaction size exceeded` rebuilds.
 */
export const packReferencePublicationBatches = (
  targets: readonly SDK.ReferenceScriptTarget[],
  byteAware: boolean,
): SDK.ReferenceScriptTarget[][] => {
  if (!byteAware) {
    const batches: SDK.ReferenceScriptTarget[][] = [];
    for (let i = 0; i < targets.length; i += 4)
      batches.push(targets.slice(i, i + 4));
    return batches;
  }
  const batches: SDK.ReferenceScriptTarget[][] = [];
  let current: SDK.ReferenceScriptTarget[] = [];
  let estimatedBytes = 1024;
  for (const target of targets) {
    const targetBytes = target.script.script.length / 2 + 512;
    if (
      current.length > 0 &&
      (current.length >= DEVNET_MAX_TARGETS_PER_BATCH ||
        estimatedBytes + targetBytes > DEVNET_TARGET_BATCH_BYTES)
    ) {
      batches.push(current);
      current = [];
      estimatedBytes = 1024;
    }
    current.push(target);
    estimatedBytes += targetBytes;
  }
  if (current.length > 0) batches.push(current);
  return batches;
};

/** Greedily distributes ordered funding UTxOs to the lane with the lowest balance. */
export const allocateFundingToLanes = (
  funding: readonly UTxO[],
  laneCount: number,
): { readonly groups: UTxO[][]; readonly balances: bigint[] } => {
  const groups: UTxO[][] = Array.from({ length: laneCount }, () => []);
  const balances = Array<bigint>(laneCount).fill(0n);
  for (const utxo of SDK.orderReferenceScriptFundingUtxos(funding)) {
    let lane = 0;
    for (let index = 1; index < laneCount; index += 1) {
      if (balances[index]! < balances[lane]!) lane = index;
    }
    groups[lane]!.push(utxo);
    balances[lane]! += utxo.assets.lovelace;
  }
  return { groups, balances };
};

/** Splits total funding across `requirements.length` lanes with equal surplus share. */
export const computeLaneSplitAmounts = (
  balances: readonly bigint[],
  requirements: readonly bigint[],
): bigint[] => {
  const laneCount = requirements.length;
  const totalBalance = balances.reduce((sum, value) => sum + value, 0n);
  const totalRequired = requirements.reduce((sum, value) => sum + value, 0n);
  const available =
    totalBalance - SDK.SCRIPT_REF_PUBLICATION_FUNDING_BUFFER_LOVELACE;
  if (available < totalRequired) {
    const label =
      laneCount === 2
        ? "two publication lanes"
        : `${laneCount} publication lanes`;
    throw new Error(
      `Insufficient plain wallet funding for ${label}: available=${available.toString()},required=${totalRequired.toString()}`,
    );
  }
  const surplus = available - totalRequired;
  const share = surplus / BigInt(laneCount);
  const remainder = surplus - share * BigInt(laneCount);
  return requirements.map(
    (required, index) =>
      required + share + (index === laneCount - 1 ? remainder : 0n),
  );
};

/** Locates each exact plain ADA lane output index in a built split transaction. */
export const matchLaneSplitOutputIndexes = (
  splitOutputs: CML.TransactionOutputList,
  walletAddress: string,
  amounts: readonly bigint[],
): number[] => {
  const requiredOutputIndexes: number[] = [];
  for (const amount of amounts) {
    const index = Array.from({ length: splitOutputs.len() }, (_, i) => i).find(
      (i) => {
        const output = coreToTxOutput(splitOutputs.get(i));
        return (
          !requiredOutputIndexes.includes(i) &&
          output.address === walletAddress &&
          output.assets.lovelace === amount &&
          output.scriptRef == null &&
          output.datum == null &&
          output.datumHash == null &&
          Object.keys(output.assets).length === 1
        );
      },
    );
    if (index === undefined)
      throw new Error("Funding split omitted an exact lane output");
    requiredOutputIndexes.push(index);
  }
  return requiredOutputIndexes;
};

/** Groups confirmed split outputs into exact single-UTxO lane roots. */
export const matchConfirmedSplitLanes = (
  outputs: readonly UTxO[],
  requiredOutputIndexes: readonly number[],
  amounts: readonly bigint[],
): UTxO[][] => {
  const matched = requiredOutputIndexes.map((outputIndex, i) =>
    outputs.filter(
      (output) =>
        output.outputIndex === outputIndex &&
        output.assets.lovelace === amounts[i],
    ),
  );
  if (matched.some((group) => group.length !== 1))
    throw new Error(
      "Canonical split outputs differ from the signed transaction",
    );
  return matched;
};

/**
 * Upper bound on the fees publication pays to compact fragmented funding
 * before any lane is funded: one maximum-size transaction per consolidation
 * step. Working capital covers this on top of the lane requirements, which
 * already carry the lane split's fee in their buffer.
 */
export const referencePublicationPreparationFeeAllowance = (
  lucid: LucidEvolution,
  plainFundingCount: number,
  laneCount: number,
): bigint => {
  if (plainFundingCount <= laneCount) return 0n;
  const parameters = lucid.config().protocolParameters;
  if (parameters === undefined)
    throw new Error("Missing publication protocol parameters");
  const steps = Math.ceil((plainFundingCount - 1) / (CONSOLIDATION_INPUTS - 1));
  const maximumFee =
    BigInt(parameters.minFeeA) * BigInt(parameters.maxTxSize) +
    BigInt(parameters.minFeeB);
  return BigInt(steps) * maximumFee;
};

export const key = (utxo: Pick<UTxO, "txHash" | "outputIndex">) =>
  `${utxo.txHash}#${utxo.outputIndex}`;

export type Publication = {
  readonly hash: string;
  readonly cbor: string;
  /** The signed tx the submit seam sends (its bytes are `cbor`). */
  readonly signed: TxSigned;
  readonly inputs: readonly UTxO[];
  readonly outputs: readonly UTxO[];
  readonly targets: readonly SDK.ReferenceScriptTarget[];
  readonly expiresAtSlot: number;
  readonly referenceIndexes: ReadonlyMap<string, number>;
  lastSubmission?: {
    readonly outcome: "accepted" | "rejected" | "ambiguous";
    readonly cause?: unknown;
  };
  accepted: boolean;
  confirmed: boolean;
};

export type Lane = {
  funding: readonly UTxO[];
  readonly roots: readonly UTxO[];
  readonly queue: SDK.ReferenceScriptTarget[][];
  readonly records: Publication[];
  recovering: boolean;
};

/** The lovelace a published reference-script output for `target` locks. */
export const referenceScriptDepositLovelace = (
  lucid: LucidEvolution,
  address: string,
  target: SDK.ReferenceScriptTarget,
  authPolicy: SDK.ReferenceScriptAuthMintingPolicy,
): bigint => {
  const coinsPerByte = lucid.config().protocolParameters?.coinsPerUtxoByte;
  if (coinsPerByte === undefined)
    throw new Error("Missing publication protocol parameters");
  const assets = SDK.referenceScriptRoleAssets(target, authPolicy);
  const minimum = calculateMinLovelaceFromUTxO(coinsPerByte, {
    txHash: "00".repeat(32),
    outputIndex: 0,
    address,
    assets,
    scriptRef: target.script,
  });
  return minimum > assets.lovelace ? minimum : assets.lovelace;
};

/** Per-lane funding requirement: actual script deposits, fees, and one lane buffer. */
export const referencePublicationLaneFundingRequired = (
  lucid: LucidEvolution,
  address: string,
  targets: readonly SDK.ReferenceScriptTarget[],
  authPolicy: SDK.ReferenceScriptAuthMintingPolicy,
): bigint =>
  targets.reduce(
    (sum, target) =>
      sum +
      referenceScriptDepositLovelace(lucid, address, target, authPolicy) +
      2_000_000n,
    SDK.SCRIPT_REF_PUBLICATION_FUNDING_BUFFER_LOVELACE +
      SDK.SCRIPT_REF_OUTPUT_LOVELACE,
  );

/**
 * Fund min-ADA for the actual script outputs and worst-case one-target batches.
 * On Custom devnets using up to 8 chained lanes, include the extra lane buffers
 * above the 2-lane baseline so working-capital preflight matches `computeLaneSplitAmounts`.
 */
export const referencePublicationFundingRequired = (
  lucid: LucidEvolution,
  address: string,
  targets: readonly SDK.ReferenceScriptTarget[],
  authPolicy: SDK.ReferenceScriptAuthMintingPolicy,
): bigint => {
  const base = referencePublicationLaneFundingRequired(
    lucid,
    address,
    targets,
    authPolicy,
  );
  if (targets.length === 0 || !isFastDevnetContext(lucid)) return base;
  const configured = configuredOptions.get(lucid);
  if (configured !== undefined && configured.mode !== "chained") return base;
  const batches = packReferencePublicationBatches(targets, true);
  const laneCount = Math.min(
    DEVNET_CHAINED_LANE_COUNT,
    Math.max(2, batches.length),
  );
  const extraLanes = BigInt(Math.max(0, laneCount - 2));
  const perLaneOverhead =
    SDK.SCRIPT_REF_PUBLICATION_FUNDING_BUFFER_LOVELACE +
    SDK.SCRIPT_REF_OUTPUT_LOVELACE;
  return base + extraLanes * perLaneOverhead;
};
