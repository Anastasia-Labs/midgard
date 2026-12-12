import { LOVELACE_UNIT } from "@al-ft/midgard-core/assets";
import { aikenSerialisedPlutusDataCborPreservingMapOrder } from "@al-ft/midgard-core/plutus-data-cbor";
import type { Assets, TxOutput, UTxO } from "@lucid-evolution/lucid";

export const outputDatumCborMatches = (
  output: Pick<TxOutput, "datum">,
  datumCbor: string,
): boolean =>
  output.datum != null &&
  aikenSerialisedPlutusDataCborPreservingMapOrder(output.datum) ===
    aikenSerialisedPlutusDataCborPreservingMapOrder(datumCbor);

export const outputHasNoDatum = (
  output: Pick<TxOutput, "datum" | "datumHash">,
): boolean => output.datum == null && output.datumHash == null;

/**
 * Whether an output is the linked-list element carrying `unit` at `address`
 * with the inline datum `datum`.
 */
export const outputMatchesElement = ({
  output,
  address,
  datum,
  unit,
}: {
  readonly output: TxOutput;
  readonly address: string;
  readonly datum: string;
  readonly unit: string;
}): boolean =>
  output.address === address &&
  outputDatumCborMatches(output, datum) &&
  (output.assets[unit] ?? 0n) === 1n;

const positiveAssetEntries = (
  assets: Readonly<Assets>,
): readonly (readonly [string, bigint])[] =>
  Object.entries(assets).filter(([, amount]) => amount > 0n);

export const isPlainPositiveAdaOnlyUtxo = (utxo: UTxO): boolean => {
  if (utxo.datum !== undefined || utxo.datumHash !== undefined) {
    return false;
  }
  if (utxo.scriptRef !== undefined) {
    return false;
  }
  const positiveAssets = positiveAssetEntries(utxo.assets);
  return (
    positiveAssets.length === 1 && positiveAssets[0]?.[0] === LOVELACE_UNIT
  );
};
