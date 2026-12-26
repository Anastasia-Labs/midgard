import type {
  ScriptLanguageName,
  ScriptLanguageTag,
} from "@al-ft/midgard-core/codec";
import type { MidgardConsensusProfile } from "@al-ft/midgard-core/consensus-profile";
import type { EventBlockProof } from "@al-ft/midgard-core/mmr";

import type {
  Address,
  MidgardHeadLevel,
  MidgardProtocolParameters,
  MidgardUtxo,
  OutRef,
  SubmitTxResult,
  TxHash,
  TxStatus,
} from "../core/index.js";

export type ProtocolScriptLanguage = {
  readonly name: ScriptLanguageName;
  readonly tag: ScriptLanguageTag;
};

type MidgardProtocolInfoCommon = {
  readonly network: string;
  readonly midgardNativeTxVersion: number;
  readonly currentSlot: bigint;
  readonly supportedScriptLanguages: readonly ProtocolScriptLanguage[];
  readonly protocolFeeParameters: {
    readonly minFeeA: bigint;
    readonly minFeeB: bigint;
  };
  readonly submissionLimits: {
    readonly maxSubmitTxCborBytes: number;
  };
  readonly validation: {
    readonly strictnessProfile: string;
    readonly localValidationIsAuthoritative: false;
  };
};

export type MidgardProtocolInfo = MidgardProtocolInfoCommon & {
  readonly apiVersion: 1;
  readonly consensusProfile: MidgardConsensusProfile;
  /** The deployment's hub-oracle policy id, 56 lowercase hex characters. */
  readonly hubOraclePolicyId?: string;
  /** How long the deployment makes its slow steps wait. */
  readonly timing?: MidgardTiming;
};

export type MidgardTiming = {
  /** From a block's commit on L1 until nothing can undo it, in milliseconds. */
  readonly blockMaturityMs: number;
  /** From a deposit or withdrawal reaching L1 until a block may take it. */
  readonly eventWaitMs: number;
};

export type ProviderDiagnostics = {
  readonly endpoint: string;
  readonly protocolInfoSource: "node" | "offline" | "unknown";
};

/** The ex-units one redeemer's script spends, by redeemer pointer. */
export type MidgardRedeemerBudget = {
  readonly tag: number;
  readonly index: bigint;
  readonly memory: bigint;
  readonly steps: bigint;
};

export type MidgardBlocksQueryOptions = {
  readonly limit?: number;
  readonly cursor?: string;
};

export type MidgardBlockSummary = Readonly<Record<string, unknown>>;

export type MidgardBlocksPage = {
  readonly blocks: readonly MidgardBlockSummary[];
  readonly nextCursor: string | null;
};

export type MidgardEvaluateTxOptions = Readonly<{
  /** Extra UTxOs overlaid onto the node's ledger state (Ogmios pattern for intra-block chaining). */
  additionalUtxos?: readonly MidgardUtxo[];
  /** Let the HTTP provider use ledger inputs alone if the overlay exceeds its request limits. */
  allowLedgerFallback?: boolean;
  /** Explicit head finality level to evaluate against (`landed`, `safe`, `merged`, `final`). */
  head?: MidgardHeadLevel;
}>;

export type MidgardEventMembershipProof = Readonly<{
  phasRoot: string;
  count: bigint;
  proofCbor: string;
}>;

export type MidgardEventBlockProof = EventBlockProof;

export type MidgardWithdrawalStatus = Readonly<{
  eventId: string;
  status: "awaiting" | "projected" | "settled" | "refunded";
  cardanoTxHash: string | null;
  inclusionTime: string | null;
  retiredReason: "settled" | "refunded" | null;
  headerHash: string | null;
  withdrawalsRoot: string | null;
  headLevel?: MidgardHeadLevel;
  withdrawalInfoCbor: string | null;
  validity: string | null;
  validityCbor: string | null;
  membership: MidgardEventMembershipProof | null;
  mmrProof: MidgardEventBlockProof | null;
}>;

export type MidgardDepositStatus = Readonly<{
  eventId: string;
  eventInfo: string | null;
  status: "awaiting" | "projected" | "consumed";
  cardanoTxHash: string | null;
  inclusionTime: string | null;
  projectedHeaderHash: string | null;
  depositsRoot: string | null;
  headLevel?: MidgardHeadLevel;
}>;

export type MidgardProvider = {
  getUtxos(address: Address): Promise<readonly MidgardUtxo[]>;
  getUtxoByOutRef(outRef: OutRef): Promise<MidgardUtxo | undefined>;
  getUtxosByOutRefs?(
    outRefs: readonly OutRef[],
  ): Promise<readonly MidgardUtxo[]>;
  getUtxosByUnit?(unit: string): Promise<readonly MidgardUtxo[]>;
  getProtocolInfo(): Promise<MidgardProtocolInfo>;
  getProtocolParameters(): Promise<MidgardProtocolParameters>;
  getCurrentSlot(): Promise<bigint>;
  blocks?(options?: MidgardBlocksQueryOptions): Promise<MidgardBlocksPage>;
  getBridgedPolicies?(
    l2PolicyIds: readonly string[],
  ): Promise<Readonly<Record<string, string>>>;
  submitTx(txCanonicalCborHex: string): Promise<SubmitTxResult>;
  /**
   * The ex-units each Plutus redeemer of a draft transaction spends, as the
   * node's Phase B charges them. The draft's declared ex-units are ignored.
   */
  evaluateTx?(
    txCanonicalCborHex: string,
    options?: MidgardEvaluateTxOptions,
  ): Promise<readonly MidgardRedeemerBudget[]>;
  getTxStatus(txId: TxHash): Promise<TxStatus>;
  getTxStatuses?(txIds: readonly TxHash[]): Promise<readonly TxStatus[]>;
  getWithdrawalStatus?(
    eventIdHex: string,
  ): Promise<MidgardWithdrawalStatus | undefined>;
  getDepositStatus?(
    eventIdHex: string,
  ): Promise<MidgardDepositStatus | undefined>;
  diagnostics(): ProviderDiagnostics;
};

export type MidgardFetch = (
  input: string | URL,
  init?: RequestInit,
) => Promise<Response>;

export type MidgardNodeProviderOptions = {
  readonly endpoint: string;
  /** Optional dedicated submit endpoint (e.g. direct `mg-sequencer` URL); defaults to `endpoint`. */
  readonly submitEndpoint?: string;
  readonly fetch?: MidgardFetch;
};
