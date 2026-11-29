/**
 * L2 transfers on a production-owner emulator lifecycle, as the node's users
 * make them: the depositor's spendable L2 outputs from the node's own ledger,
 * a signed depositor self-transfer, and admission into the node's pending
 * pool (as `/submit` admits), drained until each tx is judged.
 */
import { setTimeout as sleep } from "node:timers/promises";

import { SqlClient } from "@effect/sql";
import { Effect } from "effect";

import type { NodeUtxo } from "../../src/commands/command-utils.js";
import { buildTransferTxWithMinFee } from "../../src/commands/transfer-build-core.build-terminal-drain-tx.js";
import type { BuiltTransferTx } from "../../src/commands/transfer-build-core.js";
import { txQueueProcessorDrainOnce } from "../../src/fibers/tx-queue-processor.tx-queue-processor-drain-once.js";
import { Database } from "../../src/services/database.js";
import { validationPoolLayer } from "../../src/services/validation-pool.make-validation-pool.js";
import { walletFromSeed } from "../deposit-flow-emulator-shared.js";
import type { Lifecycle } from "./correction-admission-scenario.js";
import { fetchLocalUtxos } from "./local-l2-transfer.js";
import { admitToPool, pendingAmong, storedVerdicts } from "./pending-pool.js";

type TransferHandle = Pick<Lifecycle, "fixture" | "production" | "command">;

const read = <A, E>(program: Effect.Effect<A, E, SqlClient.SqlClient>) =>
  Effect.runPromise(program.pipe(Effect.provide(Database.layer)));

/** Every spendable L2 output of the depositor, as the node's own ledger
 * reports it. */
export const depositorL2Utxos = async (
  h: Pick<Lifecycle, "fixture" | "command">,
) =>
  h.command(fetchLocalUtxos(await h.fixture.depositorLucid.wallet().address()));

/** A depositor self-transfer of `lovelace` spending exactly `inputs`. */
export const buildDepositorTransfer = async (
  h: Pick<Lifecycle, "fixture" | "production">,
  inputs: readonly NodeUtxo[],
  lovelace: bigint,
) => {
  const { fixture, production } = h;
  const address = await fixture.depositorLucid.wallet().address();
  return buildTransferTxWithMinFee({
    senderAddress: address,
    destinationAddress: address,
    signer: walletFromSeed(fixture.depositorAccount.seedPhrase, {
      network: "Preprod",
    }).paymentKey,
    availableUtxos: inputs,
    requestedAssets: { lovelace },
    network: "Preprod",
    networkId: 0n,
    minFeeA: production.nodeConfig.MIN_FEE_A,
    minFeeB: production.nodeConfig.MIN_FEE_B,
    consensusProfile:
      fixture.runtimeOverrides!.deploymentIdentity.consensusProfile,
  });
};

/** How long admission waits for its txs to be judged, on the monotonic
 * clock: callers may fake `Date`. */
const ADMISSION_SETTLE_MS = 60_000;
const ADMISSION_SETTLE_POLL_MS = 50;

/**
 * Mempool rows are stamped by the database's real clock, while the emulator
 * fixture fakes `Date` at its own, earlier, chain time; the commit worker only
 * selects rows stamped at or before its (faked) start. Re-stamp every row
 * from the future at the emulator's current time, as the two clocks agree in
 * production.
 */
const alignMempoolToEmulatorClock = (h: Pick<Lifecycle, "fixture">) =>
  read(
    Effect.gen(function* () {
      const sql = yield* SqlClient.SqlClient;
      const now = new Date(h.fixture.emulator.now());
      yield* sql`UPDATE mempool SET time_stamp_tz = ${now}
        WHERE time_stamp_tz > ${now}`;
    }),
  );

/** Admit signed L2 transactions into the node's pending pool, as `/submit`
 * does, then drain the pool until each is judged: transactions admitted
 * together are accepted in one batch, under one inverse receipt. Returns each
 * stored verdict (`accepted`, `rejected`), in order; throws when a tx is
 * still pending after `ADMISSION_SETTLE_MS`. */
export const admitTransfersTogether = async (
  h: TransferHandle,
  builts: readonly BuiltTransferTx[],
) => {
  await h.command(admitToPool(builts));
  return settleAdmissions(
    h,
    builts.map(({ txId }) => txId),
  );
};

/** Drain the node's pending pool until none of `txIds` is pending, as the
 * node's processor would; returns each stored verdict, in order. Throws when
 * a tx is still pending after `ADMISSION_SETTLE_MS`. */
export const settleAdmissions = async (
  h: Pick<Lifecycle, "fixture" | "command">,
  txIds: readonly Buffer[],
) => {
  // A drain whose slot a woken background drain already holds returns at
  // once (the processor coalesces wakeups), leaving the txs to that drain.
  // Drain again until every tx is judged, as the node's processor would.
  const deadline = performance.now() + ADMISSION_SETTLE_MS;
  for (;;) {
    const pending = await h.command(
      txQueueProcessorDrainOnce().pipe(
        Effect.provide(validationPoolLayer),
        Effect.zipRight(pendingAmong(txIds)),
      ),
    );
    if (pending.length === 0) break;
    if (performance.now() >= deadline)
      throw new Error(
        `Admission left ${pending.map((txId) => txId.toString("hex")).join(", ")} pending after ${String(ADMISSION_SETTLE_MS / 1000)} s of draining`,
      );
    await sleep(ADMISSION_SETTLE_POLL_MS);
  }
  await alignMempoolToEmulatorClock(h);
  return (await read(storedVerdicts(txIds))).map((verdict) => verdict?.status);
};

/** Admit a signed L2 transaction into the node's pending pool, as `/submit`
 * does, and drain until it is judged; returns its stored verdict. */
export const admitTransfer = async (
  h: TransferHandle,
  built: BuiltTransferTx,
) => (await admitTransfersTogether(h, [built]))[0];
