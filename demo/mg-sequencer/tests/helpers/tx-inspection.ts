import { compareOutRefs, type OutRefLike } from "@al-ft/midgard-core/out-ref";
import { CML, type TxSignBuilder } from "@lucid-evolution/lucid";

export const collectSortedInputOutRefs = (
  inputs: CML.TransactionInputList,
): readonly OutRefLike[] =>
  [...Array(inputs.len()).keys()]
    .map((index) => {
      const input = inputs.get(index);
      return {
        txHash: input.transaction_id().to_hex(),
        outputIndex: Number(input.index()),
      };
    })
    .sort(compareOutRefs);

export const measureTxBudget = (
  tx: TxSignBuilder,
): Readonly<{ bytes: number; mem: bigint; cpu: bigint }> => {
  const cborHex = tx.toCBOR();
  const bytes = cborHex.length / 2;
  const parsed = CML.Transaction.from_cbor_hex(cborHex);
  const witnessSet = parsed.witness_set();
  const redeemers = witnessSet.redeemers();
  const flat = redeemers?.to_flat_format();
  try {
    if (flat === undefined) return { bytes, mem: 0n, cpu: 0n };
    let mem = 0n;
    let cpu = 0n;
    for (let i = 0; i < flat.len(); i += 1) {
      const entry = flat.get(i);
      const ex = entry.ex_units();
      mem += ex.mem();
      cpu += ex.steps();
      ex.free();
      entry.free();
    }
    return { bytes, mem, cpu };
  } finally {
    flat?.free();
    redeemers?.free();
    witnessSet.free();
    parsed.free();
  }
};
