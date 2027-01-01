import { canonicalPlutusDataCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import { type TxOutput, type UTxO } from "@lucid-evolution/lucid";

export const outputWithDatumAndUnitPredicate = ({
  address,
  datum,
  unit,
}: {
  readonly address: string;
  readonly datum: string;
  readonly unit: string;
}) => {
  const expectedDatum = canonicalPlutusDataCbor(datum);
  return (output: TxOutput): boolean =>
    output.address === address &&
    output.datum != null &&
    canonicalPlutusDataCbor(output.datum) === expectedDatum &&
    (output.assets[unit] ?? 0n) === 1n;
};

export const computationThreadOutputPredicate = outputWithDatumAndUnitPredicate;

/** Each UTxO once, in first-seen order. */
export const uniqueUtxos = (utxos: readonly UTxO[]): readonly UTxO[] => {
  const seen = new Set<string>();
  return utxos.filter((utxo) => {
    const key = `${utxo.txHash}#${utxo.outputIndex.toString()}`;
    if (seen.has(key)) return false;
    seen.add(key);
    return true;
  });
};
