import { compareOutRefs } from "@al-ft/midgard-core/out-ref";
import { aikenSerialisedPlutusDataCborPreservingMapOrder } from "@al-ft/midgard-core/plutus-data-cbor";
import {
  type Assets,
  calculateMinLovelaceFromUTxO,
  Data,
  type UTxO,
} from "@lucid-evolution/lucid";

import { Value } from "../common.js";
import { RESERVE_OVERPACKED_SPLIT_THRESHOLD_BYTES } from "../reserve.js";
import {
  addAssets,
  assetsToValue,
  hasNonZeroAssetQuantity,
  isPureAdaUtxo,
  LOVELACE_UNIT,
  minPositiveAssets,
  normalizeAssets,
  subtractAssets,
} from "./assets.js";

/**
 * Max reserve inputs in one `DirectWithdrawal` tx before reactive compaction.
 * Measured on Plutus V3 (`validators/reserve.ak` has no cap): 24 inputs stay
 * well inside Cardano's protocol tx size and ExUnit limits.
 */
export const RESERVE_DIRECT_WITHDRAWAL_MAX_INPUTS = 24;

/** Maximum reserve inputs compacted in one permissionless `ConsolidateReserve` tx. */
export const RESERVE_CONSOLIDATE_MAX_INPUTS = 35;

const MAX_CBOR_UINT64_LOVELACE_PLACEHOLDER = 10_000_000_000n;
const COVERAGE_SCALE = 1_000_000_000_000n;

const compareUnits = (a: string, b: string): number =>
  a < b ? -1 : a > b ? 1 : 0;

/** Why the reserve validator can never spend this reserve UTxO. It requires a
 * `NoDatum`, script-free reserve input, and anyone can pay to the reserve
 * address, so invalid shapes must never be selected. */
export const reserveInputShapeRejection = (utxo: UTxO): string | undefined =>
  utxo.datum != null
    ? "carries an inline datum"
    : utxo.datumHash != null
      ? "carries a datum hash"
      : utxo.scriptRef != null
        ? "carries a reference script"
        : undefined;

/** Exact Plutus-Data CBOR byte length of `assets` matching Aiken's
 * `bytearray.length(builtin.serialise_data(val_data))` in `validators/reserve.ak`. */
export const reserveValueCborBytes = (assets: Assets): number => {
  const cbor = aikenSerialisedPlutusDataCborPreservingMapOrder(
    Data.to(assetsToValue(assets), Value),
  );
  return cbor.length / 2;
};

export const minReserveLovelace = (
  coinsPerUtxoByte: bigint,
  sampleAddress: string,
  assets: Assets,
): bigint =>
  calculateMinLovelaceFromUTxO(coinsPerUtxoByte, {
    txHash: "00".repeat(32),
    outputIndex: 0,
    address: sampleAddress,
    assets,
  });

const positiveMissingAssets = (needed: Assets, available: Assets): Assets => {
  const missing: Record<string, bigint> = {};
  for (const [unit, qty] of Object.entries(needed)) {
    if (qty <= 0n) continue;
    const have = available[unit] ?? 0n;
    if (have < qty) missing[unit] = qty - have;
  }
  return missing as Assets;
};

export const sumUtxoAssets = (utxos: readonly UTxO[]): Assets => {
  const total: Record<string, bigint> = {};
  for (const { assets } of utxos) {
    for (const [unit, quantity] of Object.entries(normalizeAssets(assets))) {
      total[unit] = (total[unit] ?? 0n) + quantity;
    }
  }
  return total;
};

const finalizeReserveOutputs = (
  buckets: readonly Record<string, bigint>[],
  availableAda: bigint,
  reserveAddress: string,
  coinsPerUtxoByte: bigint,
): Readonly<{ outputs: Assets[]; topUpLovelace: bigint }> => {
  const mins = buckets.map((bucket) =>
    minReserveLovelace(coinsPerUtxoByte, reserveAddress, bucket),
  );
  const totalMin = mins.reduce((acc, m) => acc + m, 0n);
  const topUpLovelace = availableAda < totalMin ? totalMin - availableAda : 0n;
  const excessAda = availableAda + topUpLovelace - totalMin;
  const outputs = buckets.map((bucket, idx) =>
    normalizeAssets({
      ...bucket,
      lovelace: mins[idx]! + (idx === 0 ? excessAda : 0n),
    }),
  );
  return { outputs, topUpLovelace };
};

export type PartitionedReserveChange = Readonly<{
  readonly outputs: readonly Assets[];
  readonly topUpLovelace: bigint;
}>;

/**
 * Partitions leftover reserve `change` into `1..maxOutputs` (`<= in_count`)
 * reserve change outputs so no output exceeds `2,400 B` Plutus Value CBOR
 * (well below Cardano's `5,000 B` `maxValSize`) whenever input sizes permit,
 * and ensures every output carries at least its Cardano min-UTxO lovelace.
 */
export const partitionReserveChangeOutputs = (
  change: Assets,
  maxOutputs: number,
  reserveAddress: string,
  coinsPerUtxoByte: bigint,
): PartitionedReserveChange => {
  const normalized = normalizeAssets(change);
  if (!hasNonZeroAssetQuantity(normalized)) {
    return { outputs: [], topUpLovelace: 0n };
  }
  const outputCap = Math.max(1, maxOutputs);
  const nonAda = Object.entries(normalized)
    .filter(([unit]) => unit !== LOVELACE_UNIT)
    .sort(([a], [b]) => compareUnits(a, b));

  let buckets: Record<string, bigint>[];
  if (
    outputCap === 1 ||
    nonAda.length === 0 ||
    reserveValueCborBytes({
      ...normalized,
      lovelace: MAX_CBOR_UINT64_LOVELACE_PLACEHOLDER,
    }) <= RESERVE_OVERPACKED_SPLIT_THRESHOLD_BYTES
  ) {
    buckets = [Object.fromEntries(nonAda)];
  } else {
    buckets = [{}];
    const overflow: [string, bigint][] = [];
    for (const [unit, qty] of nonAda) {
      const target = buckets.find(
        (b) =>
          reserveValueCborBytes({
            lovelace: MAX_CBOR_UINT64_LOVELACE_PLACEHOLDER,
            ...b,
            [unit]: qty,
          }) <= RESERVE_OVERPACKED_SPLIT_THRESHOLD_BYTES,
      );
      if (target !== undefined) target[unit] = qty;
      else if (buckets.length < outputCap) buckets.push({ [unit]: qty });
      else overflow.push([unit, qty]);
    }
    if (overflow.length > 0) {
      const sizes = buckets.map((b) =>
        reserveValueCborBytes({
          lovelace: MAX_CBOR_UINT64_LOVELACE_PLACEHOLDER,
          ...b,
        }),
      );
      for (const [unit, qty] of overflow) {
        let bestIdx = 0;
        for (let i = 1; i < sizes.length; i += 1) {
          if (sizes[i]! < sizes[bestIdx]!) bestIdx = i;
        }
        buckets[bestIdx]![unit] = qty;
        sizes[bestIdx] = reserveValueCborBytes({
          lovelace: MAX_CBOR_UINT64_LOVELACE_PLACEHOLDER,
          ...buckets[bestIdx]!,
        });
      }
    }
  }

  return finalizeReserveOutputs(
    buckets,
    normalized.lovelace ?? 0n,
    reserveAddress,
    coinsPerUtxoByte,
  );
};

export type ReserveFundingSelection =
  | {
      readonly ok: true;
      readonly inputs: readonly UTxO[];
      readonly changeOutputs: readonly Assets[];
      readonly topUpLovelace: bigint;
    }
  | {
      readonly ok: false;
      readonly reason: "insufficient_assets";
      readonly missingAssets: Assets;
    }
  | {
      readonly ok: false;
      readonly reason: "needs_consolidation";
      readonly availableCount: number;
      readonly selectedCount: number;
    };

/**
 * Multi-UTxO reserve coin selection for atomic `DirectWithdrawal`:
 * - Ranks candidates by (1) deficit coverage progress, (2) fewest extraneous
 *   non-deficit tokens, then canonical outref order.
 * - Reports exact `missingAssets` when aggregate reserve lacks required assets.
 * - Reports `needs_consolidation` when covering `deficit` exceeds `maxInputs`.
 * - Splits multi-asset change across `<= inputs.length` outputs (`<= 2,400 B`
 *   each when inputs permit) and self-funds min-ADA via one extra pure-ADA
 *   reserve UTxO or a minimal fee-wallet `topUpLovelace`.
 */
export const selectReserveFundingInputs = (
  reserveUtxos: readonly UTxO[],
  deficit: Assets,
  coinsPerUtxoByte: bigint,
  options?: { readonly maxInputs?: number },
): ReserveFundingSelection => {
  const normalizedDeficit = normalizeAssets(deficit);
  const maxInputs = options?.maxInputs ?? RESERVE_DIRECT_WITHDRAWAL_MAX_INPUTS;
  if (!hasNonZeroAssetQuantity(normalizedDeficit)) {
    return { ok: true, inputs: [], changeOutputs: [], topUpLovelace: 0n };
  }
  const spendable = reserveUtxos
    .filter((u) => reserveInputShapeRejection(u) === undefined)
    .sort(compareOutRefs);
  const missingAssets = positiveMissingAssets(
    normalizedDeficit,
    sumUtxoAssets(spendable),
  );
  if (hasNonZeroAssetQuantity(missingAssets)) {
    return { ok: false, reason: "insufficient_assets", missingAssets };
  }

  let remaining = normalizedDeficit;
  const selected: UTxO[] = [];
  const chosen = new Set<number>();

  // `spendable` is already sorted canonically by `compareOutRefs`, so strict
  // `>` / `<` preserves deterministic lowest-outref tie-breaking automatically.
  while (hasNonZeroAssetQuantity(remaining)) {
    let bestIdx = -1;
    let bestCoverage = -1n;
    let bestExtraTokens = Number.MAX_SAFE_INTEGER;

    for (let i = 0; i < spendable.length; i += 1) {
      if (chosen.has(i)) continue;
      const candidate = spendable[i]!;
      const taken = minPositiveAssets(candidate.assets, remaining);
      if (!hasNonZeroAssetQuantity(taken)) continue;

      let coverage = 0n;
      for (const [unit, qty] of Object.entries(taken)) {
        const need = remaining[unit] ?? 0n;
        if (qty > 0n && need > 0n) coverage += (qty * COVERAGE_SCALE) / need;
      }
      let extraTokens = 0;
      for (const [unit, qty] of Object.entries(candidate.assets)) {
        if (
          unit !== LOVELACE_UNIT &&
          qty > 0n &&
          (remaining[unit] ?? 0n) <= 0n
        ) {
          extraTokens += 1;
        }
      }

      if (
        bestIdx < 0 ||
        coverage > bestCoverage ||
        (coverage === bestCoverage && extraTokens < bestExtraTokens)
      ) {
        bestIdx = i;
        bestCoverage = coverage;
        bestExtraTokens = extraTokens;
      }
    }

    const best = spendable[bestIdx]!;
    selected.push(best);
    chosen.add(bestIdx);
    remaining = positiveMissingAssets(remaining, best.assets);
  }

  if (selected.length > maxInputs) {
    return {
      ok: false,
      reason: "needs_consolidation",
      availableCount: spendable.length,
      selectedCount: selected.length,
    };
  }

  const reserveAddr = selected[0]!.address;
  const rawChange = subtractAssets(sumUtxoAssets(selected), normalizedDeficit);
  let partitioned = partitionReserveChangeOutputs(
    rawChange,
    selected.length,
    reserveAddr,
    coinsPerUtxoByte,
  );

  if (partitioned.topUpLovelace > 0n && selected.length < maxInputs) {
    const extra = spendable
      .filter((u, i) => !chosen.has(i) && isPureAdaUtxo(u))
      .sort((a, b) => {
        const diff = (b.assets.lovelace ?? 0n) - (a.assets.lovelace ?? 0n);
        return diff === 0n ? compareOutRefs(a, b) : diff > 0n ? 1 : -1;
      })[0];
    if (extra !== undefined) {
      const trial = partitionReserveChangeOutputs(
        addAssets(rawChange, extra.assets),
        selected.length + 1,
        reserveAddr,
        coinsPerUtxoByte,
      );
      if (trial.topUpLovelace < partitioned.topUpLovelace) {
        selected.push(extra);
        partitioned = trial;
      }
    }
  }

  return {
    ok: true,
    inputs: selected,
    changeOutputs: partitioned.outputs,
    topUpLovelace: partitioned.topUpLovelace,
  };
};

/** Sums `inputs` into one compacted reserve output, topping up lovelace to Cardano min-UTxO if needed. */
export const compactedReserveOutput = (
  inputs: readonly UTxO[],
  coinsPerUtxoByte: bigint,
): Readonly<{ output: Assets; topUpLovelace: bigint }> => {
  const combined = sumUtxoAssets(inputs);
  const minOut = minReserveLovelace(
    coinsPerUtxoByte,
    inputs[0]!.address,
    combined,
  );
  const topUpLovelace =
    (combined.lovelace ?? 0n) < minOut
      ? minOut - (combined.lovelace ?? 0n)
      : 0n;
  return {
    output:
      topUpLovelace > 0n
        ? addAssets(combined, { lovelace: topUpLovelace })
        : combined,
    topUpLovelace,
  };
};

export type ReserveConsolidationPlan =
  | {
      readonly kind: "compact";
      readonly inputs: readonly UTxO[];
      readonly outputs: readonly [Assets];
      readonly topUpLovelace: bigint;
    }
  | {
      readonly kind: "split_overpacked";
      readonly inputs: readonly [UTxO];
      readonly outputs: readonly [Assets, Assets];
      readonly topUpLovelace: bigint;
    };

/**
 * Plans one `ConsolidateReserve` tx: compacts `2..maxInputs` (default 35) UTxOs
 * into one `<= 2,400 B` output (`priorityUnits` first, dust sweep), or if none
 * merge, reactively splits a `> 2,400 B` UTxO `1 -> 2` into two smaller outputs.
 */
export const planReserveConsolidation = (
  reserveUtxos: readonly UTxO[],
  coinsPerUtxoByte: bigint,
  options?: {
    readonly maxInputs?: number;
    readonly priorityUnits?: readonly string[];
  },
): ReserveConsolidationPlan | undefined => {
  const maxInputs = options?.maxInputs ?? RESERVE_CONSOLIDATE_MAX_INPUTS;
  const prioritySet = new Set(options?.priorityUnits ?? []);
  const entries = reserveUtxos
    .filter((u) => reserveInputShapeRejection(u) === undefined)
    .sort(compareOutRefs)
    .map((utxo) => ({
      utxo,
      bytes: reserveValueCborBytes(utxo.assets),
      priority:
        prioritySet.size > 0 &&
        Object.entries(utxo.assets).some(
          ([unit, qty]) => prioritySet.has(unit) && qty > 0n,
        ),
    }));

  const compactable = entries
    .filter((e) => e.bytes <= RESERVE_OVERPACKED_SPLIT_THRESHOLD_BYTES)
    .sort((a, b) => {
      if (a.priority !== b.priority) return a.priority ? -1 : 1;
      const diff =
        (a.utxo.assets.lovelace ?? 0n) - (b.utxo.assets.lovelace ?? 0n);
      return diff === 0n ? compareOutRefs(a.utxo, b.utxo) : diff < 0n ? -1 : 1;
    });

  if (compactable.length >= 2) {
    for (let startIdx = 0; startIdx < compactable.length - 1; startIdx += 1) {
      const seed = compactable[startIdx]!.utxo;
      const picked: UTxO[] = [seed];
      let combined: Assets = seed.assets;
      for (let j = startIdx + 1; j < compactable.length; j += 1) {
        if (picked.length >= maxInputs) break;
        const candidate = compactable[j]!.utxo;
        const next = addAssets(combined, candidate.assets);
        if (
          reserveValueCborBytes({
            ...next,
            lovelace: MAX_CBOR_UINT64_LOVELACE_PLACEHOLDER,
          }) > RESERVE_OVERPACKED_SPLIT_THRESHOLD_BYTES
        ) {
          continue;
        }
        picked.push(candidate);
        combined = next;
      }
      if (picked.length >= 2) {
        const { output, topUpLovelace } = compactedReserveOutput(
          picked,
          coinsPerUtxoByte,
        );
        return {
          kind: "compact",
          inputs: picked,
          outputs: [output],
          topUpLovelace,
        };
      }
    }
  }

  const overpacked = entries.find(
    (e) =>
      e.bytes > RESERVE_OVERPACKED_SPLIT_THRESHOLD_BYTES &&
      (prioritySet.size === 0 || e.priority),
  )?.utxo;
  if (overpacked === undefined) return undefined;

  const normalized = normalizeAssets(overpacked.assets);
  const nonAda = Object.entries(normalized)
    .filter(([unit]) => unit !== LOVELACE_UNIT)
    .sort(([a], [b]) => {
      const aPri = prioritySet.has(a);
      const bPri = prioritySet.has(b);
      return aPri !== bPri ? (aPri ? -1 : 1) : compareUnits(a, b);
    });
  const half = Math.ceil(nonAda.length / 2);
  const { outputs, topUpLovelace } = finalizeReserveOutputs(
    [
      Object.fromEntries(nonAda.slice(0, half)),
      Object.fromEntries(nonAda.slice(half)),
    ],
    normalized.lovelace ?? 0n,
    overpacked.address,
    coinsPerUtxoByte,
  );
  return {
    kind: "split_overpacked",
    inputs: [overpacked],
    outputs: [outputs[0]!, outputs[1]!],
    topUpLovelace,
  };
};
