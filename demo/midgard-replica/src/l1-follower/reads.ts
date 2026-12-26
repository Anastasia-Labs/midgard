import type { FraudProofRawL1Utxo } from "@al-ft/midgard-fault-proofs/workflow/raw-l1-snapshot";
import {
  createdOutputCbor,
  type OutRef,
  type SqlTx,
} from "@al-ft/midgard-l1-follower";
import { CML } from "@lucid-evolution/lucid";

/**
 * Exact output reads over the follower's facts: an output's bytes as its
 * creating transaction's body holds them, and the same output as a
 * `FraudProofRawL1Utxo`. Only that output is ever decoded: CML refuses some
 * outputs the ledger accepts, and anyone can place one beside another.
 */

export const outRefLabel = (outRef: OutRef): string =>
  `${outRef.txHash.toString("hex")}#${outRef.index.toString()}`;

export const parseOutRefLabel = (label: string): OutRef => {
  const [txHash, index] = label.split("#");
  if (
    txHash === undefined ||
    index === undefined ||
    !/^[0-9a-f]{64}$/u.test(txHash) ||
    !/^(?:0|[1-9][0-9]*)$/u.test(index)
  )
    throw new Error(`not an output reference: ${label}`);
  return { txHash: Buffer.from(txHash, "hex"), index: Number(index) };
};

/** The output `cbor` as a `FraudProofRawL1Utxo`, in canonical CBOR. */
export const rawUtxo = (
  outRef: OutRef,
  cbor: Uint8Array,
): FraudProofRawL1Utxo => {
  const output = CML.TransactionOutput.from_cbor_bytes(cbor);
  try {
    return {
      outRef: outRefLabel(outRef),
      outputCbor: output.to_canonical_cbor_hex(),
      datumCbor: output.datum()?.as_datum()?.to_canonical_cbor_hex() ?? null,
      referenceScriptCbor: output.script_ref()?.to_canonical_cbor_hex() ?? null,
    };
  } finally {
    output.free();
  }
};

const truthy = (value: unknown): boolean =>
  value === true || value === 1 || value === 1n || value === "1";

/**
 * The exact CBOR of the output at `outRef`, from its creating transaction's
 * body when the follower stores that transaction (every transaction that
 * touched the tracked set, while it is retained). Any output of a stored
 * body resolves, tracked or not: the body's bytes are the L1 fact. Null when
 * the creating transaction is not stored (untracked, pruned, or created
 * before the origin: a seed row carries no creating body).
 */
export const createdOutputCborIn = async (
  tx: SqlTx,
  outRef: OutRef,
): Promise<Buffer | null> => {
  const row = (
    await tx.query("SELECT body_cbor, is_valid FROM l1_txs WHERE tx_hash = ?", [
      outRef.txHash,
    ])
  )[0];
  return row === undefined
    ? null
    : createdOutputCbor(
        row.body_cbor as Uint8Array,
        truthy(row.is_valid),
        outRef.index,
      );
};

/** The output at `outRef` as {@link createdOutputCborIn} finds it. */
export const resolveRawUtxoIn = async (
  tx: SqlTx,
  outRef: OutRef,
): Promise<FraudProofRawL1Utxo | null> => {
  const cbor = await createdOutputCborIn(tx, outRef);
  return cbor === null ? null : rawUtxo(outRef, cbor);
};
