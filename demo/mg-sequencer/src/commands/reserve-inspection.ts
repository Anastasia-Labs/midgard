import { outRefLabel } from "@al-ft/midgard-core/out-ref";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import { addAssets } from "@al-ft/midgard-sdk/users";
import { type Assets } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { Lucid } from "../services/lucid.js";
import { MidgardContracts } from "../services/midgard-contracts.make-midgard-contract-runtime.js";

type ReserveUtxoSummary = {
  readonly outRef: string;
  readonly assets: Readonly<Assets>;
  readonly datum: "NoDatum" | "InlineDatum" | "DatumHash";
  readonly hasReferenceScript: boolean;
  /** False when the reserve observer validator cannot spend it. */
  readonly spendable: boolean;
  readonly unspendableReason: string | null;
};

export type ReserveUtxosResult = {
  readonly reserveAddress: string;
  readonly utxoCount: number;
  readonly totals: Readonly<Assets>;
  /** Totals over the spendable UTxOs only; what direct withdrawals can use. */
  readonly spendableTotals: Readonly<Assets>;
  readonly utxos: readonly ReserveUtxoSummary[];
};

export const reserveUtxosProgram: Effect.Effect<
  ReserveUtxosResult,
  Error | SDK.LucidError,
  Lucid | MidgardContracts
> = Effect.gen(function* () {
  const { api: lucid } = yield* Lucid;
  const contracts = yield* MidgardContracts;
  const utxos = yield* Effect.tryPromise({
    try: () => lucid.utxosAt(contracts.reserve.spendingScriptAddress),
    catch: (cause) =>
      new SDK.LucidError({
        message: "Failed to fetch reserve UTxOs",
        cause,
      }),
  });
  const summaries = utxos.map((utxo): ReserveUtxoSummary => {
    const unspendableReason = SDKUsers.reserveInputShapeRejection(utxo) ?? null;
    return {
      outRef: outRefLabel(utxo),
      assets: utxo.assets,
      datum:
        utxo.datum != null
          ? "InlineDatum"
          : utxo.datumHash != null
            ? "DatumHash"
            : "NoDatum",
      hasReferenceScript: utxo.scriptRef != null,
      spendable: unspendableReason === null,
      unspendableReason,
    };
  });
  const total = (selected: readonly ReserveUtxoSummary[]) =>
    selected.reduce<Assets>(
      (totals, utxo) => addAssets(totals, utxo.assets),
      {},
    );
  return {
    reserveAddress: contracts.reserve.spendingScriptAddress,
    utxoCount: utxos.length,
    totals: total(summaries),
    spendableTotals: total(summaries.filter((utxo) => utxo.spendable)),
    utxos: summaries,
  };
});
