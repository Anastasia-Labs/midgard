/**
 * The correction-admission scenario on the emulator:
 * an own block committed, confirmed and locally applied, never attested,
 * then removed on L1 by an attestation-timeout correction. The node learns
 * of the removal only from the follower's facts (the landed state queue),
 * as on a followed chain; the follower-change driver's synchronization runs
 * landed-block processing and its rebase.
 */
import { SqlClient } from "@effect/sql";
import { Effect, Option } from "effect";
import { expect, vi } from "vitest";

import * as Pending from "../../src/database/pendingBlockFinalizations.js";
import { Database } from "../../src/services/database.js";
import { HISTORY_COMMIT_MINIMUM_FUTURE_BUFFER_MS } from "../../src/services/history-commit-window.js";
import {
  advanceHistoryAdmissionClock,
  alignCommitSchedulerBeforeTestWorker,
  assetsToValue,
  type CML,
  ensureSeparateCollateralUtxo,
  fetchLatestCommittedBlock,
  type NodeUtxo,
  paymentCredentialOf,
  runCommitWorkerUntilSubmitted,
  SDK,
  submitWithdrawalWithDiagnostics,
} from "../deposit-flow-emulator-shared.js";
import type { ProductionLifecycle } from "./production-lifecycle.js";

/** Bounded wait: `work` must settle within `ms` of real time, so a wedge
 * fails here instead of hanging until the test timeout. */
const settleWithin = async <A>(work: Promise<A>, ms: number) => {
  let timer: ReturnType<typeof setTimeout> | undefined;
  const stuck = new Promise<never>((_, reject) => {
    timer = setTimeout(
      () => reject(new Error(`Did not settle within ${ms} ms`)),
      ms,
    );
  });
  try {
    return await Promise.race([work, stuck]);
  } finally {
    clearTimeout(timer);
    work.catch(() => undefined);
  }
};

/** One driver synchronization, bounded, so a wedged driver fails here
 * instead of at the test timeout. */
export const synchronizeBounded = (h: {
  synchronize: () => Promise<unknown>;
}) => settleWithin(h.synchronize(), 240_000);

const read = <A, E>(program: Effect.Effect<A, E, SqlClient.SqlClient>) =>
  Effect.runPromise(program.pipe(Effect.provide(Database.layer)));

export type Lifecycle = ProductionLifecycle;

/** Close the lifecycle, then restore real timers whatever the close did. */
export const closeLifecycle = async (h: Pick<Lifecycle, "close">) => {
  try {
    await h.close();
  } finally {
    vi.useRealTimers();
  }
};

/** The block's pending-finalization journal row; it must exist. */
export const readJournal = (headerHash: string) =>
  read(Pending.retrieveByHeaderHash(Buffer.from(headerHash, "hex"))).then(
    (row) => Option.getOrThrow(row),
  );

/** The native MPF's durable root, from the running generation's evidence. */
export const nativeRoot = async (h: Pick<Lifecycle, "evidence">) => {
  const native = (await h.evidence()).native;
  if (native === undefined) throw new Error("Native owner is not open");
  return native.durableRoot;
};

/** Submit one deposit as the running node's users do; returns its L2
 * inclusion time. */
export const submitDeposit = async (h: Lifecycle, lovelace: bigint) => {
  const { fixture, lucidService } = h;
  const wallet = fixture.depositorLucid;
  lucidService.api.clearUTxOOverride();
  await ensureSeparateCollateralUtxo(wallet);
  await advanceHistoryAdmissionClock(fixture, "deposit");
  await alignCommitSchedulerBeforeTestWorker({
    fixture,
    lucidService,
    targetEndTimeMs:
      fixture.emulator.now() + HISTORY_COMMIT_MINIMUM_FUTURE_BUFFER_MS,
  });
  await h.synchronize();
  const built = await Effect.runPromise(
    SDK.buildUnsignedDepositTxWithMetadataProgram(wallet, fixture.contracts, {
      l2Address: await wallet.wallet().address(),
      l2Datum: null,
      lovelace,
      additionalAssets: {},
      referenceScripts: fixture.referenceScripts.deposit,
    }),
  );
  const signed = await built.tx.sign.withWallet().complete();
  expect(await wallet.awaitTx(await signed.submit())).toBe(true);
  await h.synchronize();
  return built.metadata.inclusionTime;
};

/**
 * Submit one withdrawal order of the depositor's L2 output `target`, signed
 * by its owner `signer`, as the running node's users do, and follow the
 * chain past its inclusion. Returns its event id.
 */
export const submitWithdrawal = async (
  h: Lifecycle,
  target: NodeUtxo,
  signer: CML.PrivateKey,
) => {
  const { fixture, lucidService } = h;
  const owner = await fixture.depositorLucid.wallet().address();
  const credential = paymentCredentialOf(owner);
  if (credential?.type !== "Key")
    throw new Error("Expected the depositor to own its L2 output by key");
  const ownerData = await Effect.runPromise(SDK.addressDataFromBech32(owner));
  const body: SDK.WithdrawalBody = {
    l2_outref: {
      transactionId: target.txHash,
      outputIndex: BigInt(target.outputIndex),
    },
    l2_owner: credential.hash,
    l2_value: assetsToValue(target.assets),
    l1_address: ownerData,
    l1_datum: "NoDatum",
  };
  lucidService.api.clearUTxOOverride();
  await ensureSeparateCollateralUtxo(fixture.depositorLucid);
  await advanceHistoryAdmissionClock(fixture, "withdrawal");
  await alignCommitSchedulerBeforeTestWorker({
    fixture,
    lucidService,
    targetEndTimeMs:
      fixture.emulator.now() + HISTORY_COMMIT_MINIMUM_FUTURE_BUFFER_MS,
  });
  await h.synchronize();
  const { withdrawalEventId } = await submitWithdrawalWithDiagnostics(fixture, {
    body,
    signature: SDK.signWithdrawalBody(signer, body),
    refundAddress: ownerData,
    refundDatum: "NoDatum",
  });
  const landed = (
    await Effect.runPromise(
      SDK.fetchWithdrawalUTxOsProgram(
        fixture.depositorLucid,
        SDK.eventHistoryDeploymentFromContracts(
          SDK.requireEventHistoryContracts(fixture.contracts).withdrawal,
        ),
      ),
    )
  ).find(({ idCbor }) => idCbor.toString("hex") === withdrawalEventId);
  if (landed === undefined)
    throw new Error("Expected the submitted withdrawal order on L1");
  await h.deployment.chain.awaitLedgerTime(
    Number(landed.facts.inclusion_time) + 1000,
  );
  vi.setSystemTime(fixture.emulator.now());
  await h.synchronize();
  return Buffer.from(withdrawalEventId, "hex");
};

/** Commit the next block on the landed tail with the production commit
 * worker once `inclusionTime` is due, wait for L1 to take it, then take it
 * in as the node does (`applyLanded`); returns its header hash. */
export const commitLocallyAppliedBlock = async (
  h: Lifecycle,
  inclusionTime: number,
) => {
  const { fixture, lucidService, globals, production } = h;
  await h.deployment.chain.awaitLedgerTime(inclusionTime + 1000);
  vi.setSystemTime(fixture.emulator.now());
  await h.synchronize();
  const committed = await runCommitWorkerUntilSubmitted({
    fixture,
    lucidService,
    latestBlock: await fetchLatestCommittedBlock(
      fixture.operatorLucid,
      fixture.contracts,
    ),
    nodeConfig: production.nodeConfig,
    production: { ...production, globals },
  });
  expect(await fixture.operatorLucid.awaitTx(committed.submittedTxHash)).toBe(
    true,
  );
  await h.applyLanded(committed.submittedHeaderHash);
  return committed.submittedHeaderHash;
};
