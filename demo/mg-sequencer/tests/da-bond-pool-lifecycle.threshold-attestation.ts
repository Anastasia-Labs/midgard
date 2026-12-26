import { DEPLOYMENT_PROFILES } from "@al-ft/midgard-core/deployment-profile";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { CML, type UTxO } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { expect } from "vitest";

import {
  assertAvailabilityRefusal,
  type AvailabilityFixture,
  lastAvailabilityEvaluationFailure,
} from "./helpers/availability-challenge-emulator.js";

/**
 * Pooled DA bond lifecycle helpers for the real pool and `da_verifier`
 * validators.
 */

export const LIFECYCLE_TIMEOUT_MS = 600_000;

export const HEADER_END_TIME_LEAD_MS = 900_000;

/** The withdraw delay the preprod-testing blueprint compiles in. */
export const PREPROD_TESTING_WITHDRAW_DELAY_MS = BigInt(
  DEPLOYMENT_PROFILES["preprod-testing"].timing.da_bond_withdraw_delay_ms,
);

export const flip = <E>(program: Effect.Effect<unknown, E>): Promise<E> =>
  Effect.runPromise(Effect.flip(program));

export const sameOutRef = (a: UTxO, b: UTxO) =>
  a.txHash === b.txHash && a.outputIndex === b.outputIndex;

/** The ledger (sorted) position of `utxo` among the inputs of `txCbor`. */
const sortedInputIndex = (txCbor: string, utxo: UTxO): number => {
  const inputs = CML.Transaction.from_cbor_hex(txCbor).body().inputs();
  const found = Array.from({ length: inputs.len() }, (_, i) => ({
    txHash: inputs.get(i).transaction_id().to_hex(),
    outputIndex: Number(inputs.get(i).index()),
  }))
    .sort((a, b) =>
      a.txHash < b.txHash
        ? -1
        : a.txHash > b.txHash
          ? 1
          : a.outputIndex - b.outputIndex,
    )
    .findIndex(
      (input) =>
        input.txHash === utxo.txHash && input.outputIndex === utxo.outputIndex,
    );
  if (found < 0) throw new Error("The pool is not an input of the refused tx");
  return found;
};

/**
 * Asserts the refusal came from the pool's own spend of `pool`: purpose
 * `spend`, script = the pool policy, index = the pool's sorted input position.
 */
export const assertPoolSpendRefusal = async (
  f: AvailabilityFixture,
  attempt: Promise<unknown>,
  pool: UTxO,
) => {
  const refusal = await assertAvailabilityRefusal(
    attempt,
    { purpose: "spend", script: "da-bond-pool" },
    f.scriptNames,
  );
  expect(refusal.scriptHash).toBe(f.contracts.daBondPool.policyId);
  expect(refusal.index).toBe(
    sortedInputIndex(lastAvailabilityEvaluationFailure()!.tx, pool),
  );
  return refusal;
};

/** Pool datum, lovelace and the full asset set. */
export const poolView = (pool: UTxO) => ({
  datum: SDKDa.decodeDaBondPoolDatum(pool.datum!),
  lovelace: pool.assets.lovelace,
  units: Object.keys(pool.assets).sort(),
});

/** The owner-quorum spend config the SDK withdraw builders take. */
export const quorumConfig = async (f: AvailabilityFixture) => ({
  poolValidator: f.contracts.daBondPool,
  parameters: f.parameters,
  pool: { utxo: await f.getPool() },
  daParamsUtxo: f.daParamsUtxo,
  signerKeyHashes: f.daParamsDatum.owners,
  referenceScripts: {
    daBondPoolSpending: f.poolReferences.daBondPoolSpending,
  },
});

export const topUpProgram = async (
  f: AvailabilityFixture,
  amount: bigint,
  options: { skipMinimumPrecheck?: true } = {},
) =>
  SDKDa.buildTopUpDaBondPoolTxProgram(f.lucid, {
    poolValidator: f.contracts.daBondPool,
    parameters: f.parameters,
    pool: { utxo: await f.getPool() },
    amount,
    referenceScripts: {
      daBondPoolSpending: f.poolReferences.daBondPoolSpending,
    },
    ...options,
  });
