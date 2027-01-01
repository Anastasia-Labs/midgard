/**
 * Coarse-grained batched TypeScript bindings for the shared native Rust V1
 * validation and block-replay engine (`midgard-uplc-evaluator.node`).
 *
 * Exchanges compact binary buffers across the N-API boundary so multi-thousand
 * transaction batches execute entirely in parallel across Rust Rayon threads
 * (defaulting to `available_parallelism()`, overrideable via
 * `MIDGARD_NATIVE_THREADS`) with zero per-transaction JS↔Rust marshalling.
 */
import type { L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";

import {
  type NativeBlockEventInput,
  type NativeBlockReplayResult,
  type NativeExtractedOutRefs,
  type NativeStatefulBatchResult,
  type NativeStatelessItemResult,
  type NativeTxInput,
  type NativeUtxoEntry,
  packBlockEvents,
  packTxBatch,
  packUtxoSnapshot,
} from "./native-validator.wire-pack.js";
import {
  unpackBlockReplayResult,
  unpackCommittedNormalImport,
  unpackExtractedOutRefs,
  unpackStatefulBatchResult,
  unpackStatelessResults,
} from "./native-validator.wire-unpack.js";
import { MidgardUplcCapabilityError } from "./plutus-script-evaluator.capability-error.js";
import {
  type NativeValidationAddon,
  resolveNativeValidationAddon,
} from "./plutus-script-evaluator.native.js";

export type {
  NativeBlockEventInput,
  NativeBlockEventVerdict,
  NativeBlockReplayResult,
  NativeBlockStepDelta,
  NativeExtractedOutRefs,
  NativeScriptExUnits,
  NativeStatefulAccepted,
  NativeStatefulBatchResult,
  NativeStatefulRejected,
  NativeStatelessItemResult,
  NativeTxInput,
  NativeUtxoEntry,
} from "./native-validator.wire-pack.js";
export {
  packBlockEvents,
  packTxBatch,
  packUtxoSnapshot,
} from "./native-validator.wire-pack.js";
export {
  type CommittedScriptSummary,
  unpackBlockReplayResult,
  unpackExtractedOutRefs,
  unpackStatefulBatchResult,
  unpackStatelessResults,
} from "./native-validator.wire-unpack.js";

export const hasNativeCommittedImport = (): boolean =>
  typeof resolveNativeValidationAddon()?.prepareCommittedNormalImportAsync ===
  "function";

export type NativeValidationBuildInfo = {
  readonly threads: number;
  readonly version: string;
  readonly features: readonly string[];
};

export type NativeStatelessBatchParams = {
  readonly expectedNetworkId: bigint | number;
  readonly minFeeA: bigint;
  readonly minFeeB: bigint;
  readonly skipConsensusCheck?: boolean;
  readonly includeOutrefs?: boolean;
};

export type NativeStatefulBatchParams = {
  readonly expectedNetworkId: bigint | number;
  readonly minFeeA: bigint;
  readonly minFeeB: bigint;
  readonly nowCardanoSlotNo: bigint;
  readonly l1SlotConfig: L1SlotConfig;
  readonly coinsPerUtxoByte?: bigint;
  readonly enforceScriptBudget?: boolean;
  readonly skipConsensusCheck?: boolean;
  readonly includeDeltas?: boolean;
};

export type NativeBlockReplayParams = {
  readonly expectedNetworkId: bigint | number;
  readonly minFeeA: bigint;
  readonly minFeeB: bigint;
  readonly nowCardanoSlotNo: bigint;
  readonly l1SlotConfig: L1SlotConfig;
  readonly coinsPerUtxoByte?: bigint;
  readonly enforceScriptBudget?: boolean;
  readonly skipConsensusCheck?: boolean;
  readonly includeNetDeltas?: boolean;
  readonly includeStepDeltas?: boolean;
  readonly failFastOnNormalReject?: boolean;
};

const requireNativeAddon = (): NativeValidationAddon => {
  const addon = resolveNativeValidationAddon();
  if (addon === undefined) {
    throw new MidgardUplcCapabilityError(
      "Native Rust V1 batch validator is unavailable (addon missing or MIDGARD_UPLC_EVALUATOR=wasm)",
    );
  }
  return addon;
};

const toNetworkIdU32 = (value: bigint | number): number => {
  const n = typeof value === "bigint" ? Number(value) : value;
  if (!Number.isSafeInteger(n) || n < 0 || n > 0xffff_ffff) {
    throw new RangeError(
      `expectedNetworkId out of u32 range: ${String(value)}`,
    );
  }
  return n;
};

const toBigIntSlotParam = (value: bigint | number): bigint =>
  typeof value === "bigint" ? value : BigInt(value);

/** Returns true when the verified native Rust batch validator is loaded. */
export const hasNativeBatchValidator = (): boolean =>
  resolveNativeValidationAddon() !== undefined;

/** Returns thread count and feature metadata for the native Rayon pool. */
export const nativeValidationInfo = ():
  | NativeValidationBuildInfo
  | undefined => {
  const addon = resolveNativeValidationAddon();
  if (addon === undefined) return undefined;
  return JSON.parse(addon.nativeValidationInfo()) as NativeValidationBuildInfo;
};

/** Direct native libsodium-exact Ed25519 verification helper. */
export const verifyEd25519Native = (
  vkey: Uint8Array,
  message: Uint8Array,
  signature: Uint8Array,
): boolean =>
  requireNativeAddon().verifyEd25519Native(vkey, message, signature);

/**
 * Lightweight CBOR-only extraction of spend/reference out-refs and output
 * counts for a batch of transactions (zero hashing or Ed25519 verification).
 */
export const extractBatchOutRefs = (
  txs: Uint8Array | readonly NativeTxInput[],
): NativeExtractedOutRefs[] => {
  const addon = requireNativeAddon();
  const packed = txs instanceof Uint8Array ? txs : packTxBatch(txs);
  return unpackExtractedOutRefs(addon.extractBatchOutRefs(packed));
};

/**
 * Off-thread async lightweight CBOR-only out-ref extractor on the native Rayon
 * pool (zero hashing or Ed25519 verification).
 */
export const extractBatchOutRefsAsync = async (
  txs: Uint8Array | readonly NativeTxInput[],
): Promise<NativeExtractedOutRefs[]> => {
  const addon = requireNativeAddon();
  const packed = txs instanceof Uint8Array ? txs : packTxBatch(txs);
  return unpackExtractedOutRefs(await addon.extractBatchOutRefsAsync(packed));
};

const toStatelessNapiParams = (
  params: NativeStatelessBatchParams,
  includeOutrefs: boolean,
) => ({
  expectedNetworkId: toNetworkIdU32(params.expectedNetworkId),
  minFeeA: params.minFeeA,
  minFeeB: params.minFeeB,
  skipConsensusCheck: params.skipConsensusCheck,
  includeOutrefs,
});

/**
 * Synchronous coarse-grained parallel Phase-A stateless batch check.
 * Accepts either a pre-packed buffer or a list of `NativeTxInput` records.
 */
export const checkBatchStateless = (
  txs: Uint8Array | readonly NativeTxInput[],
  params: NativeStatelessBatchParams,
): NativeStatelessItemResult[] => {
  const addon = requireNativeAddon();
  const packed = txs instanceof Uint8Array ? txs : packTxBatch(txs);
  const includeOutrefs = params.includeOutrefs ?? false;
  const raw = addon.checkBatchStateless(
    packed,
    toStatelessNapiParams(params, includeOutrefs),
  );
  return unpackStatelessResults(raw, includeOutrefs);
};

/**
 * Off-thread async parallel Phase-A stateless batch check on the native Rayon
 * pool (never blocks the Node.js event loop).
 */
export const checkBatchStatelessAsync = async (
  txs: Uint8Array | readonly NativeTxInput[],
  params: NativeStatelessBatchParams,
): Promise<NativeStatelessItemResult[]> => {
  const addon = requireNativeAddon();
  const packed = txs instanceof Uint8Array ? txs : packTxBatch(txs);
  const includeOutrefs = params.includeOutrefs ?? false;
  const raw = await addon.checkBatchStatelessAsync(
    packed,
    toStatelessNapiParams(params, includeOutrefs),
  );
  return unpackStatelessResults(raw, includeOutrefs);
};

const toStatefulNapiParams = (params: NativeStatefulBatchParams) => ({
  expectedNetworkId: toNetworkIdU32(params.expectedNetworkId),
  minFeeA: params.minFeeA,
  minFeeB: params.minFeeB,
  nowCardanoSlotNo: params.nowCardanoSlotNo,
  zeroTime: toBigIntSlotParam(params.l1SlotConfig.zeroTime),
  zeroSlot: toBigIntSlotParam(params.l1SlotConfig.zeroSlot),
  slotLength: toBigIntSlotParam(params.l1SlotConfig.slotLength),
  coinsPerUtxoByte: params.coinsPerUtxoByte,
  enforceScriptBudget: params.enforceScriptBudget,
  skipConsensusCheck: params.skipConsensusCheck,
  includeDeltas: params.includeDeltas,
});

/**
 * Synchronous coarse-grained parallel Phase-A + Phase-B stateful batch
 * validation with in-process Rayon UPLC evaluation.
 */
export const validateBatchStateful = (
  txs: Uint8Array | readonly NativeTxInput[],
  utxos: Uint8Array | Iterable<NativeUtxoEntry>,
  params: NativeStatefulBatchParams,
): NativeStatefulBatchResult => {
  const addon = requireNativeAddon();
  const packedTxs = txs instanceof Uint8Array ? txs : packTxBatch(txs);
  const packedUtxos =
    utxos instanceof Uint8Array ? utxos : packUtxoSnapshot(utxos);
  const raw = addon.validateBatchStateful(
    packedTxs,
    packedUtxos,
    toStatefulNapiParams(params),
  );
  return unpackStatefulBatchResult(raw);
};

/**
 * Off-thread async coarse-grained parallel Phase-A + Phase-B stateful batch
 * validation with in-process Rayon UPLC evaluation.
 */
export const validateBatchStatefulAsync = async (
  txs: Uint8Array | readonly NativeTxInput[],
  utxos: Uint8Array | Iterable<NativeUtxoEntry>,
  params: NativeStatefulBatchParams,
): Promise<NativeStatefulBatchResult> => {
  const addon = requireNativeAddon();
  const packedTxs = txs instanceof Uint8Array ? txs : packTxBatch(txs);
  const packedUtxos =
    utxos instanceof Uint8Array ? utxos : packUtxoSnapshot(utxos);
  const raw = await addon.validateBatchStatefulAsync(
    packedTxs,
    packedUtxos,
    toStatefulNapiParams(params),
  );
  return unpackStatefulBatchResult(raw);
};

const requireReplayAddon = (params: NativeBlockReplayParams) => {
  const addon = requireNativeAddon();
  // Reading the native info starts Rayon. Keep this off the evaluator load path.
  if (params.failFastOnNormalReject === false) {
    const info = JSON.parse(
      addon.nativeValidationInfo(),
    ) as NativeValidationBuildInfo;
    if (
      !Array.isArray(info.features) ||
      !info.features.includes("cek_unavailable_all_purposes")
    )
      throw new MidgardUplcCapabilityError(
        "Native complete replay lacks CEK failure attribution",
      );
  }
  return addon;
};

const toBlockReplayNapiParams = (params: NativeBlockReplayParams) => ({
  expectedNetworkId: toNetworkIdU32(params.expectedNetworkId),
  minFeeA: params.minFeeA,
  minFeeB: params.minFeeB,
  nowCardanoSlotNo: params.nowCardanoSlotNo,
  zeroTime: toBigIntSlotParam(params.l1SlotConfig.zeroTime),
  zeroSlot: toBigIntSlotParam(params.l1SlotConfig.zeroSlot),
  slotLength: toBigIntSlotParam(params.l1SlotConfig.slotLength),
  coinsPerUtxoByte: params.coinsPerUtxoByte,
  enforceScriptBudget: params.enforceScriptBudget,
  skipConsensusCheck: params.skipConsensusCheck,
  includeNetDeltas: params.includeNetDeltas,
  includeStepDeltas: params.includeStepDeltas,
  failFastOnNormalReject: params.failFastOnNormalReject,
});

const completeReplayEvents = (
  events: Uint8Array | readonly NativeBlockEventInput[],
  params: NativeBlockReplayParams,
) =>
  params.failFastOnNormalReject === false &&
  params.includeStepDeltas &&
  !(events instanceof Uint8Array)
    ? events
    : undefined;

/**
 * Synchronous full parallel canonical V1 block replay and UTxO delta engine.
 */
export const replayBlockNative = (
  events: Uint8Array | readonly NativeBlockEventInput[],
  preStateUtxos: Uint8Array | Iterable<NativeUtxoEntry>,
  params: NativeBlockReplayParams,
): NativeBlockReplayResult => {
  const addon = requireReplayAddon(params);
  const packedEvents =
    events instanceof Uint8Array ? events : packBlockEvents(events);
  const packedUtxos =
    preStateUtxos instanceof Uint8Array
      ? preStateUtxos
      : packUtxoSnapshot(preStateUtxos);
  const raw = addon.replayBlockNative(
    packedEvents,
    packedUtxos,
    toBlockReplayNapiParams(params),
  );
  return unpackBlockReplayResult(raw, completeReplayEvents(events, params));
};

/** Projection of already committed normal inclusions. Every pending script
 * still requires verification by the operator's durable import checker. */
export const prepareCommittedNormalImportAsync = async (
  events: readonly (Required<NativeBlockEventInput> & {
    sourceKind: "normal";
  })[],
  preStateUtxos: Iterable<NativeUtxoEntry>,
  params: Pick<
    NativeBlockReplayParams,
    | "expectedNetworkId"
    | "minFeeA"
    | "minFeeB"
    | "nowCardanoSlotNo"
    | "l1SlotConfig"
  >,
) => {
  const prepare = requireNativeAddon().prepareCommittedNormalImportAsync;
  if (prepare === undefined)
    throw new MidgardUplcCapabilityError("native committed import unavailable");
  const raw = await prepare(
    packBlockEvents(events),
    packUtxoSnapshot(preStateUtxos),
    toBlockReplayNapiParams(params),
  );
  return unpackCommittedNormalImport(raw, events.length);
};

/**
 * Off-thread async full parallel canonical V1 block replay and UTxO delta
 * engine on the native Rayon pool.
 */
export const replayBlockNativeAsync = async (
  events: Uint8Array | readonly NativeBlockEventInput[],
  preStateUtxos: Uint8Array | Iterable<NativeUtxoEntry>,
  params: NativeBlockReplayParams,
): Promise<NativeBlockReplayResult> => {
  const addon = requireReplayAddon(params);
  const packedEvents =
    events instanceof Uint8Array ? events : packBlockEvents(events);
  const packedUtxos =
    preStateUtxos instanceof Uint8Array
      ? preStateUtxos
      : packUtxoSnapshot(preStateUtxos);
  const raw = await addon.replayBlockNativeAsync(
    packedEvents,
    packedUtxos,
    toBlockReplayNapiParams(params),
  );
  return unpackBlockReplayResult(raw, completeReplayEvents(events, params));
};
