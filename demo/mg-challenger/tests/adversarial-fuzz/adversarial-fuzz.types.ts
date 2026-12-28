import type { L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import type * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKDa from "@al-ft/midgard-sdk/da";
import type * as SDKUsers from "@al-ft/midgard-sdk/users";
import type { FuzzRng } from "@al-ft/midgard-test-support/plutus-data-fuzz";
import type { CML, UTxO } from "@lucid-evolution/lucid";

import type { WatcherInstalledWorkflowCategory } from "../../src/fault-proofs/fault-proof-application.production-dependencies.js";

/** All 51 single-party fault-proof categories installed in mg-challenger. */
export type SinglePartyFaultCategory = Exclude<
  WatcherInstalledWorkflowCategory,
  "validationTraceDispute"
>;

export type AdversarialCategory =
  | WatcherInstalledWorkflowCategory
  | "honest"
  | "compound"
  | "differential"
  | "scale"
  | "dir_b_all"
  | "multi_block"
  | "restart";

export type AdversarialDirection =
  | "A"
  | "B"
  | "block"
  | "compound"
  | "honest"
  | "differential"
  | "scale"
  | "dir_b_all"
  | "multi_block"
  | "restart"
  | "dispute";

export type OracleBlockVerdict = Readonly<{
  readonly valid: boolean;
  readonly reason: string;
  readonly expectedPhase?: string;
  readonly unansweredByDesign?: boolean;
}>;

export type DisputeDefenseMode =
  | "undefended"
  | "defended_cek_compute"
  | "defended_cek_machine";

/** One predecessor UTxO entry in canonical `(outRefCbor, outputCbor)` form. */
export type CanonicalLedgerEntry = Readonly<{
  readonly outRef: Buffer;
  readonly output: Buffer;
}>;

/** Real on-chain L1 deposit minted on the emulator before candidate commit. */
export type MintedL1Deposit = Readonly<{
  readonly order: SDKUsers.DepositUTxO;
  readonly inclusionTimeMs: number;
  readonly outRefCbor: Buffer;
  readonly outputCbor: Buffer;
}>;

/** Real on-chain L1 withdrawal minted on the emulator before candidate commit. */
export type MintedL1Withdrawal = Readonly<{
  readonly order: SDKUsers.WithdrawalUTxO;
  readonly inclusionTimeMs: number;
}>;

/** Real on-chain L1 forced tx order minted on the emulator before candidate commit. */
export type MintedL1ForcedTxOrder = Readonly<{
  readonly utxo: UTxO;
  readonly txOrderId: SDK.OutputReference;
  readonly datum: SDKUsers.TxOrderDatum;
  readonly inclusionTimeMs: number;
}>;

/** Optional carriage material needed to publish a forced tx order on L1. */
export type MintForcedTxOrderInput = Readonly<{
  readonly submittedTxCbor: Buffer;
  readonly lovelace?: bigint;
}>;

export type MintDepositInput = Readonly<{
  readonly l2Address: string;
  readonly lovelace: bigint;
  readonly additionalAssets?: Readonly<Record<string, bigint>>;
  readonly l2Datum?: string | null;
}>;

export type MintWithdrawalInput = Readonly<{
  readonly l2OutRef: SDK.OutputReference;
  readonly l2OwnerKey: CML.PrivateKey;
  readonly l2Value: bigint;
  readonly additionalAssets?: ReadonlyMap<string, ReadonlyMap<string, bigint>>;
  readonly l1Address: SDK.AddressData;
  readonly corruptSignature?: boolean;
}>;

/**
 * Runtime context handed to a scenario builder after the emulator has been
 * restored to its clean post-deployment snapshot.
 */
export type AdversarialBuildContext = Readonly<{
  readonly rng: FuzzRng;
  readonly seed: number;
  readonly operatorVkey: string;
  readonly genesisHeaderHash: string;
  readonly genesisUtxosRoot: string;
  readonly genesisEndTime: bigint;
  readonly l1SlotConfig: L1SlotConfig;
  readonly nowMs: () => number;
  readonly blockSlotFor: (unixTimeMs: bigint) => bigint;
  readonly advanceToMs: (targetUnixTimeMs: number) => Promise<void>;
  readonly mintDeposit: (input: MintDepositInput) => Promise<MintedL1Deposit>;
  readonly mintWithdrawal: (
    input: MintWithdrawalInput,
  ) => Promise<MintedL1Withdrawal>;
  readonly mintForcedTxOrder: (
    input: MintForcedTxOrderInput,
  ) => Promise<MintedL1ForcedTxOrder>;
}>;

export type BuiltHeaderBlock = Readonly<{
  readonly header: SDK.Header;
  readonly headerHash: string;
  readonly payloadEnvelopeCbor: Uint8Array;
  readonly view: SDKDa.DaBlockView;
}>;

export type HonestChainBlock = Readonly<{
  readonly block: BuiltHeaderBlock;
  /** Canonical post-block ledger entries (used for independent verification and child assembly). */
  readonly ledgerAfter: readonly CanonicalLedgerEntry[];
  /** When true, host replays this block via real `createReplayedLedger` instead of pre-admitting its root. */
  readonly replayThroughLedgerStore?: boolean;
}>;

export type AdversarialBuiltBlocks = Readonly<{
  readonly protocolFees?: SDK.ProtocolFees;
  readonly predecessor: BuiltHeaderBlock;
  readonly predecessorLedger: readonly CanonicalLedgerEntry[];
  /** Canonical post-candidate ledger entries sorted by outRef (populated by `assembleAdversarialBlocks`). */
  readonly candidateLedger?: readonly CanonicalLedgerEntry[];
  /** Optional honest intermediate blocks committed after `predecessor` and before `candidate`. */
  readonly honestBlocks?: readonly HonestChainBlock[];
  readonly candidate: BuiltHeaderBlock;
  /** Optional descendant blocks committed after `candidate` to exercise non-tail peeling. */
  readonly descendantBlocks?: readonly BuiltHeaderBlock[];
  /** Optional raw committed transactions_root leaves for direct daHashPreimage route. */
  readonly rawTransactionsLeaves?: readonly (readonly [string, string])[];
  /** Optional independent honest L2 validity oracle verdict for differential checking. */
  readonly oracleVerdict?: OracleBlockVerdict;
  /** Human-readable summary of injected mutation(s) for failure reports. */
  readonly mutationSummary: string;
}>;

export type AdversarialScenario = Readonly<{
  readonly id: string;
  readonly label: string;
  readonly seed: number;
  /** Optional top-level suite seed printed in failure repro commands. */
  readonly rootSeed?: number;
  readonly family: AdversarialCategory;
  readonly direction: AdversarialDirection;
  /** Acceptable winning categories from mg-challenger's classifier. Empty allows any fault_detected. */
  readonly expectedCategories: readonly WatcherInstalledWorkflowCategory[];
  readonly expectHealthy?: boolean;
  /** Optional scale descriptor for telemetry grouping (e.g. "tier3-24kb", "120-assets", "140-node-ns"). */
  readonly scaleTag?: string;
  /** When set, revokes permit after the K-th proof tx, closes & recreates watcher, and resumes from L1. */
  readonly restartAfterTx?: number;
  /** Interactive defense mode when exercising validationTraceDispute (00000006). */
  readonly disputeDefense?: DisputeDefenseMode;
  /** Standard path runs mg-challenger's full classifier + runner; specialized modes exercise raw-leaf or dispute games. */
  readonly mode?:
    | "watcher_e2e"
    | "da_hash_preimage_raw"
    | "validation_trace_dispute";
  readonly build: (
    ctx: AdversarialBuildContext,
  ) => Promise<AdversarialBuiltBlocks>;
}>;

export type SubmittedTxTelemetry = Readonly<{
  readonly txHash: string;
  readonly signedBytes: number;
  readonly memoryUnits: bigint;
  readonly cpuUnits: bigint;
  readonly isPublication: boolean;
}>;

export type CaseTelemetry = Readonly<{
  readonly id: string;
  readonly family: AdversarialCategory;
  readonly direction: AdversarialDirection;
  readonly seed: number;
  readonly classifiedDecision: string;
  readonly classifiedCategory: string | null;
  readonly proofTxCount: number;
  readonly peakSignedBytes: number;
  readonly peakMemoryUnits: bigint;
  readonly peakCpuUnits: bigint;
  readonly durationMs: number;
  readonly restarted?: boolean;
  readonly oracleValid?: boolean;
  readonly scaleTag?: string;
}>;
