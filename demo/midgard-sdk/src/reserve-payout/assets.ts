import {
  addAssets,
  assetsEqual,
  assetUnitFromParts,
  assetUnitParts,
  LOVELACE_UNIT,
  normalizeAssets,
  subtractAssetsDelta as subtractAssets,
} from "@al-ft/midgard-core/assets";
import type { Assets, UTxO } from "@lucid-evolution/lucid";

import * as SDK from "./primitives.js";

export {
  addAssets,
  assetsEqual,
  LOVELACE_UNIT,
  normalizeAssets,
  subtractAssets,
};

export const hasNonZeroAssetQuantity = (assets: Assets): boolean =>
  Object.values(assets).some((quantity) => quantity !== 0n);

const compareHexBytes = (left: string, right: string): number => {
  const a = left.toLowerCase();
  const b = right.toLowerCase();
  const minLen = a.length < b.length ? a.length : b.length;
  for (let i = 0; i < minLen; i++) {
    const diff = a.charCodeAt(i) - b.charCodeAt(i);
    if (diff !== 0) return diff;
  }
  return a.length - b.length;
};

export const assetsToValue = (assets: Assets): SDK.Value => {
  const grouped = new Map<string, Map<string, bigint>>();
  for (const [unit, quantity] of Object.entries(normalizeAssets(assets))) {
    const { policyId, assetName } = assetUnitParts(unit);
    const inner = grouped.get(policyId) ?? new Map<string, bigint>();
    inner.set(assetName, (inner.get(assetName) ?? 0n) + quantity);
    grouped.set(policyId, inner);
  }
  const sortedOuter = new Map<string, Map<string, bigint>>();
  for (const policyId of [...grouped.keys()].sort(compareHexBytes)) {
    const inner = grouped.get(policyId)!;
    const sortedInner = new Map<string, bigint>();
    for (const assetName of [...inner.keys()].sort(compareHexBytes)) {
      sortedInner.set(assetName, inner.get(assetName)!);
    }
    sortedOuter.set(policyId, sortedInner);
  }
  return sortedOuter;
};

export const valueToAssets = (value: SDK.Value): Assets => {
  const assets: Record<string, bigint> = {};
  for (const [policyId, inner] of value.entries()) {
    for (const [assetName, quantity] of inner.entries()) {
      const unit = assetUnitFromParts(policyId, assetName);
      assets[unit] = (assets[unit] ?? 0n) + quantity;
    }
  }
  return normalizeAssets(assets as Assets);
};

export const minPositiveAssets = (left: Assets, right: Assets): Assets => {
  const result: Record<string, bigint> = {};
  for (const [unit, leftQuantity] of Object.entries(left)) {
    const rightQuantity = right[unit] ?? 0n;
    const taken =
      leftQuantity <= 0n || rightQuantity <= 0n
        ? 0n
        : leftQuantity < rightQuantity
          ? leftQuantity
          : rightQuantity;
    if (taken > 0n) {
      result[unit] = taken;
    }
  }
  return result as Assets;
};

export const assertAssetsNonNegative = (
  assets: Assets,
  context: string,
): void => {
  const negative = Object.entries(assets).filter(
    ([, quantity]) => quantity < 0n,
  );
  if (negative.length > 0) {
    throw new Error(
      `${context} contains negative quantities: ${negative
        .map(([unit, quantity]) => `${unit}=${quantity.toString()}`)
        .join(",")}`,
    );
  }
};

export const isPureAdaUtxo = (utxo: UTxO): boolean =>
  Object.entries(utxo.assets).every(
    ([unit, quantity]) => unit === LOVELACE_UNIT || quantity === 0n,
  );
