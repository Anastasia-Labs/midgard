import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { Data, type LucidEvolution, type UTxO } from "@lucid-evolution/lucid";
import { Effect } from "effect";

export const fetchDaParamsUtxo = (
  lucid: LucidEvolution,
  contracts: Pick<SDK.MidgardValidators, "daParamsGovernor">,
): Effect.Effect<
  {
    readonly utxo: UTxO;
    readonly datum: SDKDa.DaParamsDatum;
  },
  SDKStateQueue.StateQueueError
> =>
  Effect.gen(function* () {
    const daParamsGovernor = contracts.daParamsGovernor;
    if (daParamsGovernor === undefined) {
      return yield* Effect.fail(
        new SDKStateQueue.StateQueueError({
          message:
            "DA params UTxO fetch requires a committee-v1 daParamsGovernor validator",
          cause: "contracts.daParamsGovernor is undefined",
        }),
      );
    }
    const daParamsUnit = SDKDa.daParamsUnit(daParamsGovernor);
    const daParamsUtxos = yield* Effect.tryPromise({
      try: () =>
        lucid.utxosAtWithUnit(
          daParamsGovernor.spendingScriptAddress,
          daParamsUnit,
        ),
      catch: (cause) =>
        new SDKStateQueue.StateQueueError({
          message: "Failed to fetch DA params UTxO",
          cause,
        }),
    });
    if (daParamsUtxos.length !== 1) {
      return yield* Effect.fail(
        new SDKStateQueue.StateQueueError({
          message: "Failed to resolve unique DA params UTxO",
          cause: `expected=1,found=${daParamsUtxos.length.toString()},unit=${daParamsUnit}`,
        }),
      );
    }
    const utxo = daParamsUtxos[0]!;
    const datum = yield* Effect.try({
      try: () => {
        if (utxo.datum == null) {
          throw new Error("DA params UTxO has no inline datum");
        }
        return Data.from(
          utxo.datum,
          SDKDa.DaParamsDatum as never,
        ) as SDKDa.DaParamsDatum;
      },
      catch: (cause) =>
        new SDKStateQueue.StateQueueError({
          message: "Failed to decode DA params datum",
          cause,
        }),
    });
    return { utxo, datum };
  });
