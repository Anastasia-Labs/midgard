import { Trie } from "@aiken-lang/merkle-patricia-forestry";
import * as CoreCodec from "@al-ft/midgard-core/codec";
import {
  type L1SlotConfig,
  l1SlotToPosixTimeMs,
} from "@al-ft/midgard-core/l1-slot-config";
import * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKDa from "@al-ft/midgard-sdk/da";
import {
  buildOpaqueNativeReferenceScriptLedgerOutputMaterial,
  createCanonicalMidgardLedgerDescriptorResolver,
} from "@al-ft/midgard-validation/ledger-output-descriptor";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import type {
  BuiltHeaderBlock,
  CanonicalLedgerEntry,
  OracleBlockVerdict,
} from "./adversarial-fuzz.types.js";

export const isOracleVerdict = (value: unknown): value is OracleBlockVerdict =>
  typeof value === "object" &&
  value !== null &&
  "valid" in value &&
  typeof (value as { valid: unknown }).valid === "boolean";

export const PHASE_RANK: Readonly<Record<SDK.TransitionPhase, number>> =
  Object.freeze({
    Withdrawal: 0,
    ForcedTransaction: 1,
    L2Transaction: 2,
    Deposit: 3,
  });

export const errorMsg = (error: unknown): string =>
  error instanceof Error ? error.message : String(error);

export const oracleFail = (
  reason: string,
  expectedPhase?: string,
  unansweredByDesign?: boolean,
): OracleBlockVerdict => ({
  valid: false,
  reason,
  ...(expectedPhase === undefined ? {} : { expectedPhase }),
  ...(unansweredByDesign === undefined ? {} : { unansweredByDesign }),
});

export const normalizeMpfRoot = (
  hash: Uint8Array | null | undefined,
): string => {
  if (hash === null || hash === undefined) return SDK.EMPTY_MERKLE_TREE_ROOT;
  const hex = Buffer.from(hash).toString("hex");
  return hex === "00".repeat(32) ? SDK.EMPTY_MERKLE_TREE_ROOT : hex;
};

const uniqueHexMap = (
  entries: readonly SDKDa.DaPayloadEntry[],
  label: string,
): Map<string, string> | string => {
  const map = new Map<string, string>();
  for (const [rawKey, rawValue] of entries) {
    const key = rawKey.toLowerCase();
    if (map.has(key)) return `duplicate_key_${label}:${key.slice(0, 16)}`;
    map.set(key, rawValue.toLowerCase());
  }
  return map;
};

const computeCountedRoot = async (
  domain: SDK.RootDomain,
  entries: readonly SDKDa.DaPayloadEntry[],
  label: string,
): Promise<
  | {
      readonly ok: true;
      readonly root: string;
      readonly map: Map<string, string>;
    }
  | { readonly ok: false; readonly reason: string }
> => {
  const mapOrErr = uniqueHexMap(entries, label);
  if (typeof mapOrErr === "string") return { ok: false, reason: mapOrErr };
  const phasRoot =
    entries.length === 0
      ? SDK.EMPTY_MERKLE_TREE_ROOT
      : normalizeMpfRoot(
          (
            await Trie.fromList(
              entries.map(([keyHex, valueHex]) => ({
                key: Buffer.from(keyHex, "hex"),
                value: Buffer.from(valueHex, "hex"),
              })),
            )
          ).hash,
        );
  const root = await Effect.runPromise(
    SDK.commitCountedRootProgram({
      domain,
      phasRoot,
      count: BigInt(entries.length),
    }),
  );
  return { ok: true, root, map: mapOrErr };
};

export type LiveLedgerState = Readonly<{
  readonly outputs: Map<string, Buffer>;
  readonly root: () => string;
  readonly deleteKey: (outRefHex: string) => Promise<void>;
  readonly insertCanonical: (
    outRefHex: string,
    outputCbor: Buffer,
  ) => Promise<void>;
}>;

export const createLiveLedger = async (
  predecessorLedger: readonly CanonicalLedgerEntry[],
): Promise<LiveLedgerState | OracleBlockVerdict> => {
  const resolveDescriptor = createCanonicalMidgardLedgerDescriptorResolver();
  const outputs = new Map<string, Buffer>();
  const trieEntries: { key: Buffer; value: Buffer }[] = [];

  for (const entry of predecessorLedger) {
    const outRef = Buffer.from(entry.outRef);
    const output = Buffer.from(entry.output);
    const outRefHex = outRef.toString("hex");
    if (outputs.has(outRefHex)) {
      return oracleFail("predecessor_ledger_duplicate_outref", "ledger");
    }
    let descriptor: Buffer;
    try {
      descriptor = resolveDescriptor({ outRef, outputCbor: output });
    } catch {
      try {
        const { outputIndex } = CoreCodec.decodeMidgardSpendInputItem(outRef);
        descriptor = buildOpaqueNativeReferenceScriptLedgerOutputMaterial({
          outputIndex,
          outputCbor: output,
        }).descriptorCbor;
      } catch {
        return oracleFail("predecessor_ledger_non_canonical_entry", "ledger");
      }
    }
    outputs.set(outRefHex, output);
    trieEntries.push({ key: outRef, value: descriptor });
  }

  let trie =
    trieEntries.length === 0 ? new Trie() : await Trie.fromList(trieEntries);

  return {
    outputs,
    root: () =>
      outputs.size === 0
        ? SDK.EMPTY_MERKLE_TREE_ROOT
        : normalizeMpfRoot(trie.hash),
    deleteKey: async (outRefHex) => {
      const normalized = outRefHex.toLowerCase();
      if (!outputs.has(normalized)) {
        throw new Error(`Cannot delete absent outRef ${normalized}`);
      }
      outputs.delete(normalized);
      trie = await trie.delete(Buffer.from(normalized, "hex"));
    },
    insertCanonical: async (outRefHex, outputCbor) => {
      const normalized = outRefHex.toLowerCase();
      if (outputs.has(normalized)) {
        throw new Error(`Cannot insert duplicate outRef ${normalized}`);
      }
      const outRef = Buffer.from(normalized, "hex");
      const output = Buffer.from(outputCbor);
      const descriptor = resolveDescriptor({ outRef, outputCbor: output });
      outputs.set(normalized, output);
      trie = await trie.insert(outRef, descriptor);
    },
  };
};

export const applyStatePatch = async (
  ledger: LiveLedgerState,
  statePatch: {
    readonly deletedOutRefs: readonly string[];
    readonly upsertedOutRefs: readonly (readonly [string, Buffer])[];
  },
): Promise<void> => {
  for (const deletedHex of statePatch.deletedOutRefs) {
    await ledger.deleteKey(deletedHex);
  }
  for (const [outRefHex, outputCbor] of statePatch.upsertedOutRefs) {
    await ledger.insertCanonical(outRefHex, outputCbor);
  }
};

export const eventKeyPhase = (key: SDK.EventKey): SDK.TransitionPhase => {
  if ("WithdrawalEventKey" in key) return "Withdrawal";
  if ("ForcedTransactionEventKey" in key) return "ForcedTransaction";
  if ("L2TransactionEventKey" in key) return "L2Transaction";
  if ("DepositEventKey" in key) return "Deposit";
  const exhaustive: never = key;
  throw new Error(`Unknown EventKey: ${String(exhaustive)}`);
};

export const operatorVerdictsEqual = (
  committed: SDK.OperatorVerdict,
  expected: SDK.OperatorVerdict,
): boolean =>
  Data.to(committed, SDK.OperatorVerdict) ===
  Data.to(expected, SDK.OperatorVerdict);

export const isForcedPlutusExecutionFailedVerdict = (
  verdict: SDK.OperatorVerdict,
): boolean =>
  verdict !== "ForcedTxValid" &&
  typeof verdict.ForcedTxInvalid.reason === "object" &&
  "PlutusExecutionFailed" in verdict.ForcedTxInvalid.reason;

export const forcedTxHasNonEmptyRedeemers = (forcedCbor: Buffer): boolean => {
  try {
    const material =
      CoreCodec.deriveMidgardForcedTxFaultEvidenceMaterial(forcedCbor);
    const redeemerPreimage = material.fieldPreimages[8];
    return (
      redeemerPreimage !== undefined &&
      CoreCodec.decodeMidgardFieldPreimage(redeemerPreimage).length > 0
    );
  } catch {
    return false;
  }
};

export const rejectionExpectedPhase = (rejection: {
  readonly code: string;
  readonly phase?: string;
  readonly subject?: { readonly arm: string };
}): string =>
  rejection.subject?.arm === "PlutusExecutionFailed"
    ? "cek"
    : (rejection.phase ?? rejection.code);

export const verifyDueEventCompleteness = <T>(input: {
  readonly startTime: bigint;
  readonly endTime: bigint;
  readonly committedMap: ReadonlyMap<string, string>;
  readonly allItems: readonly Readonly<{
    readonly keyHex: string;
    readonly inclusionTimeMs: number;
    readonly item: T;
  }>[];
  readonly label: "withdrawal" | "forced_tx" | "deposit";
}): ReadonlyMap<string, T> | OracleBlockVerdict => {
  const dueByKey = new Map<string, T>();
  const outsideKeys = new Set<string>();
  for (const entry of input.allItems) {
    const key = entry.keyHex.toLowerCase();
    const inc = BigInt(entry.inclusionTimeMs);
    if (input.startTime < inc && inc <= input.endTime) {
      dueByKey.set(key, entry.item);
    } else {
      outsideKeys.add(key);
    }
  }
  for (const committedKey of input.committedMap.keys()) {
    if (outsideKeys.has(committedKey))
      return oracleFail(
        `outside_window_${input.label}:${committedKey.slice(0, 16)}`,
        "l1_events",
      );
    if (!dueByKey.has(committedKey))
      return oracleFail(
        `fabricated_${input.label}:${committedKey.slice(0, 16)}`,
        "l1_events",
      );
  }
  for (const dueKey of dueByKey.keys()) {
    if (!input.committedMap.has(dueKey))
      return oracleFail(
        `omitted_due_${input.label}:${dueKey.slice(0, 16)}`,
        "l1_events",
      );
  }
  return dueByKey;
};

export type VerifiedDaViewMaps = Readonly<{
  readonly withdrawals: ReadonlyMap<string, string>;
  readonly forced: ReadonlyMap<string, string>;
  readonly forcedPreimages: ReadonlyMap<string, string>;
  readonly txPreimages: ReadonlyMap<string, string>;
  readonly deposits: ReadonlyMap<string, string>;
  readonly trace: ReadonlyMap<string, string>;
  readonly eventToStep: ReadonlyMap<string, string>;
}>;

export const verifyViewCountsRootsAndLeaves = async (
  header: SDK.Header,
  view: SDKDa.DaBlockView,
): Promise<VerifiedDaViewMaps | OracleBlockVerdict> => {
  if (
    BigInt(view.withdrawals.length) !== header.withdrawalCount ||
    BigInt(view.forced_transactions.length) !== header.forcedTransactionCount ||
    BigInt(view.forced_transaction_preimages.length) !==
      header.forcedTransactionCount ||
    BigInt(view.transactions.length) !== header.l2TransactionCount ||
    BigInt(view.transaction_preimages.length) !== header.l2TransactionCount ||
    BigInt(view.deposits.length) !== header.depositCount ||
    BigInt(view.transition_trace.length) !== header.transitionStepCount ||
    BigInt(view.event_to_step.length) !== header.totalEventCount
  ) {
    return oracleFail("da_count_parity_mismatch", "da");
  }

  const rootSpecs = [
    [
      "withdrawals",
      SDK.ROOT_DOMAINS.withdrawals,
      view.withdrawals,
      header.withdrawalsRoot,
    ],
    [
      "forced_transactions",
      SDK.ROOT_DOMAINS.forcedTransactionsV1,
      view.forced_transactions,
      header.forcedTransactionsRoot,
    ],
    [
      "transactions",
      SDK.ROOT_DOMAINS.transactionsV1,
      view.transactions,
      header.transactionsRoot,
    ],
    ["deposits", SDK.ROOT_DOMAINS.deposits, view.deposits, header.depositsRoot],
    [
      "transition_trace",
      SDK.ROOT_DOMAINS.transitionTrace,
      view.transition_trace,
      header.transitionTraceRoot,
    ],
    [
      "event_to_step",
      SDK.ROOT_DOMAINS.eventToStep,
      view.event_to_step,
      header.eventToStepRoot,
    ],
  ] as const;

  const mapsByLabel = new Map<string, Map<string, string>>();
  for (const [label, domain, entries, expected] of rootSpecs) {
    const res = await computeCountedRoot(domain, entries, label);
    if (!res.ok) return oracleFail(res.reason, "roots");
    if (res.root !== expected.toLowerCase()) {
      return oracleFail(`counted_root_mismatch_${label}`, "roots");
    }
    mapsByLabel.set(label, res.map);
  }

  const txPre = uniqueHexMap(view.transaction_preimages, "tx_preimages");
  if (typeof txPre === "string") return oracleFail(txPre, "da");
  const fPre = uniqueHexMap(
    view.forced_transaction_preimages,
    "forced_preimages",
  );
  if (typeof fPre === "string") return oracleFail(fPre, "da");

  const txLeafMap = mapsByLabel.get("transactions")!;
  for (const [txIdHex, preimageHex] of txPre) {
    const committedLeaf = txLeafMap.get(txIdHex);
    if (committedLeaf === undefined)
      return oracleFail("l2_tx_preimage_missing_leaf", "da");
    try {
      const derivedHex = SDK.encodeTransactionRootValue(
        Buffer.from(preimageHex, "hex"),
      ).toString("hex");
      if (derivedHex !== committedLeaf)
        return oracleFail("l2_tx_leaf_value_mismatch", "da");
    } catch (error) {
      return oracleFail(
        `l2_tx_consensus_or_leaf_invalid:${errorMsg(error)}`,
        "canonicalDecode",
      );
    }
  }

  const forcedMap = mapsByLabel.get("forced_transactions")!;
  for (const [orderKeyHex, leafHex] of forcedMap) {
    const preimageHex = fPre.get(orderKeyHex);
    if (preimageHex === undefined)
      return oracleFail("forced_tx_missing_preimage", "da");
    try {
      const leaf = Data.from(leafHex, SDK.ForcedInclusionTxV1);
      const mat = CoreCodec.deriveMidgardForcedTxFaultEvidenceMaterial(
        Buffer.from(preimageHex, "hex"),
      );
      if (
        leaf.tx_id.toLowerCase() !== mat.transactionId.toString("hex") ||
        leaf.submitted_source.compact_cbor.toLowerCase() !==
          mat.proofSource.compactCbor.toString("hex") ||
        leaf.submitted_source.witness_set_compact_cbor.toLowerCase() !==
          mat.proofSource.witnessSetCompactCbor.toString("hex") ||
        leaf.submitted_source.field_preimage_lengths_cbor.toLowerCase() !==
          mat.proofSource.fieldPreimageLengthsCbor.toString("hex")
      ) {
        return oracleFail(
          "forced_tx_submitted_source_mismatch",
          "canonicalDecode",
        );
      }
      CoreCodec.verifyMidgardForcedTxProofSource({
        transactionId: mat.transactionId,
        source: mat.proofSource,
      });
    } catch (error) {
      return oracleFail(
        `forced_tx_leaf_invalid:${errorMsg(error)}`,
        "canonicalDecode",
      );
    }
  }

  return {
    withdrawals: mapsByLabel.get("withdrawals")!,
    forced: forcedMap,
    forcedPreimages: fPre,
    txPreimages: txPre,
    deposits: mapsByLabel.get("deposits")!,
    trace: mapsByLabel.get("transition_trace")!,
    eventToStep: mapsByLabel.get("event_to_step")!,
  };
};

export const verifyHeaderStage = async (input: {
  readonly predecessorHeader: SDK.Header;
  readonly predecessorHeaderHash: string;
  readonly candidate: BuiltHeaderBlock;
  readonly l1SlotConfig: L1SlotConfig;
  readonly expectedNetworkId: bigint;
  readonly minFeeA: bigint;
  readonly minFeeB: bigint;
}): Promise<OracleBlockVerdict | null> => {
  const { header, headerHash } = input.candidate;
  if (header.protocolVersion !== 1n)
    return oracleFail("header_protocol_version_invalid", "header");
  if (header.prevHeaderHash !== input.predecessorHeaderHash)
    return oracleFail("header_prev_hash_mismatch", "header");
  if (header.prevUtxosRoot !== input.predecessorHeader.utxosRoot)
    return oracleFail("header_prev_utxos_root_mismatch", "header");
  if (header.startTime !== input.predecessorHeader.endTime)
    return oracleFail("header_start_time_mismatch", "header");
  if (header.expectedNetworkId !== input.expectedNetworkId)
    return oracleFail("header_network_id_mismatch", "header");
  if (header.minFeeA !== input.minFeeA || header.minFeeB !== input.minFeeB)
    return oracleFail("header_fee_params_mismatch", "header");
  if (header.totalEventCount <= 0n)
    return oracleFail("header_empty_block", "header");
  if (header.blockSlot < 0n)
    return oracleFail("header_negative_block_slot", "header");
  try {
    const computedHash = await Effect.runPromise(SDK.hashBlockHeader(header));
    if (computedHash.toLowerCase() !== headerHash.toLowerCase()) {
      return oracleFail("header_hash_mismatch", "header");
    }
  } catch (error) {
    return oracleFail(`header_hash_failed:${errorMsg(error)}`, "header");
  }
  const slotEnd =
    l1SlotToPosixTimeMs(input.l1SlotConfig, header.blockSlot) +
    BigInt(input.l1SlotConfig.slotLength) -
    1n;
  const slotAligned =
    header.startTime === header.endTime
      ? header.blockSlot === input.predecessorHeader.blockSlot &&
        header.endTime === slotEnd &&
        header.l2TransactionCount > 0n &&
        header.totalEventCount === header.l2TransactionCount
      : header.startTime < header.endTime &&
        header.endTime <= slotEnd &&
        (header.l2TransactionCount === 0n || header.endTime === slotEnd);
  if (!slotAligned)
    return oracleFail("header_slot_alignment_invalid", "header");
  try {
    await Effect.runPromise(
      SDK.validateHeaderTransitionCommitmentsProgram(header),
    );
  } catch (error) {
    return oracleFail(
      `header_transition_commitments_invalid:${errorMsg(error)}`,
      "header",
    );
  }
  return null;
};
