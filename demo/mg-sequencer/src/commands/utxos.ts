import type { LedgerSignatureVerifierUnavailableError } from "@al-ft/midgard-core";
import {
  decodeMidgardSpendInputItem,
  decodeMidgardTxOutput,
  encodeMidgardAddressText,
  midgardValueToCmlValue,
} from "@al-ft/midgard-core/codec";
import { compareOutRefs } from "@al-ft/midgard-core/out-ref";
import { type Assets, type UTxO, valueToAssets } from "@lucid-evolution/lucid";
import { Data as EffectData, Effect } from "effect";

import * as MempoolLedgerDB from "../database/mempoolLedger.js";
import { DatabaseError } from "../database/utils/common.js";
import { Database } from "../services/database.js";

/**
 * Tagged error for the `utxos` command path.
 */
export class UtxosCommandError extends EffectData.TaggedError(
  "UtxosCommandError",
)<{
  message: string;
  cause: unknown;
}> {}

/**
 * Raw UTxO record shape read from the database.
 */
export type StoredUtxoRecord = {
  readonly outref: Buffer;
  readonly output: Buffer;
};

/**
 * Structured result returned by the `utxos` command.
 */
export type UtxosCommandResult = {
  readonly address: string;
  readonly utxoCount: number;
  readonly totals: Readonly<Assets>;
  readonly utxos: readonly UTxO[];
};

/**
 * Decodes one stored outref/output pair into a Lucid `UTxO`.
 */
export const decodeStoredUtxo = (
  entry: StoredUtxoRecord,
): Effect.Effect<UTxO, UtxosCommandError> =>
  Effect.try({
    try: () => {
      // Stored `outref` bytes are the §5.3 field-0/1 item form — 38 bytes,
      // `82 ‖ 58 20 tx_id(32) ‖ 19 index_be16` — matching on-chain
      // `ledger_outref_key`, not CML's minimal-index `TransactionInput` CBOR.
      // The decoder bounds the index to a CBOR uint16, so no safe-integer
      // check is needed on the way out.
      const input = decodeMidgardSpendInputItem(entry.outref);
      const output = decodeMidgardTxOutput(entry.output);
      return {
        txHash: Buffer.from(input.txId).toString("hex"),
        outputIndex: input.outputIndex,
        address: encodeMidgardAddressText(output.address),
        assets: valueToAssets(midgardValueToCmlValue(output.value)) as Assets,
        ...(output.datum === undefined
          ? {}
          : { datum: output.datum.cbor.toString("hex") }),
      } satisfies UTxO;
    },
    catch: (cause) =>
      new UtxosCommandError({
        message: `Failed to decode Midgard UTxO ${entry.outref.toString("hex")}`,
        cause,
      }),
  });

/**
 * Sums assets across a collection of UTxOs.
 */
export const sumAssets = (utxos: readonly UTxO[]): Readonly<Assets> => {
  const totals: Assets = { lovelace: 0n };
  for (const utxo of utxos) {
    for (const [unit, amount] of Object.entries(utxo.assets)) {
      totals[unit] = (totals[unit] ?? 0n) + amount;
    }
  }
  return totals;
};

/**
 * Reads, decodes, orders, and summarizes mempool-ledger UTxOs for an address.
 */
export const utxosProgram = (
  address: string,
): Effect.Effect<
  UtxosCommandResult,
  DatabaseError | LedgerSignatureVerifierUnavailableError | UtxosCommandError,
  Database
> =>
  Effect.gen(function* () {
    const entries = yield* MempoolLedgerDB.retrieveSpendableByAddress(address);
    const decoded = yield* Effect.forEach(entries, decodeStoredUtxo);
    const utxos = [...decoded].sort(compareOutRefs);

    return {
      address,
      utxoCount: utxos.length,
      totals: sumAssets(utxos),
      utxos,
    };
  });
