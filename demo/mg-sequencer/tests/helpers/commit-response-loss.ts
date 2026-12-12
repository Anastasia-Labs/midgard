import { coreToTxOutput } from "@lucid-evolution/lucid";
import { Effect, Option, Ref } from "effect";
import { expect, vi } from "vitest";

import * as Pending from "../../src/database/pendingBlockFinalizations.js";
import { Database } from "../../src/services/database.js";
import { HISTORY_COMMIT_MINIMUM_FUTURE_BUFFER_MS } from "../../src/services/history-commit-window.js";
import type { WorkerOutput } from "../../src/workers/utils/commit-block-header.js";
import { COMMIT_MINIMUM_FUTURE_BUFFER_MS } from "../../src/workers/utils/commit-end-time.js";
import {
  advanceEmulatorPastLatestBlockEndTime,
  advanceEmulatorPastUnixTime,
  advanceEmulatorToDueWork,
  advanceHistoryAdmissionClock,
  alignCommitSchedulerBeforeTestWorker,
  attestQueuedStateQueueHeader,
  CML,
  Data,
  ensureSeparateCollateralUtxo,
  expectedAuthenticatedEventRoot,
  fetchLatestCommittedBlock,
  mergeMaturityWindow,
  runCommitWorker,
  runMergeUntilMerged,
  SDK,
  utxosProgram,
} from "../deposit-flow-emulator-shared.js";
import { openNodeServices } from "./commit-replacement-state-queue.js";
import type { ProductionLifecycle } from "./production-lifecycle.js";
import {
  expectSignedCommit,
  readSignedCommitJournal,
} from "./signed-commit-journal.js";

/** Fund a deposit, then lose the response only after the emulator has
 * accepted the commitment whose signed bytes the journal already holds. */
export const prepareCommitResponseLoss = async (h: ProductionLifecycle) => {
  const { fixture, lucidService } = h;
  const lucid = fixture.operatorLucid;
  const wallet = fixture.depositorLucid;
  const address = await wallet.wallet().address();
  const observingSubmit = fixture.emulator.submitTx;
  const responseLoss =
    "fixture response lost after emulator accepted signed commitment";
  let providerCalls = 0;
  let accepted:
    | {
        txHash: string;
        signedCbor: string;
        header: SDK.Header;
        headerHash: string;
      }
    | undefined;

  await advanceEmulatorPastLatestBlockEndTime(fixture);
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
      l2Address: address,
      l2Datum: null,
      lovelace: 12_000_000n,
      additionalAssets: {},
      referenceScripts: fixture.referenceScripts.deposit,
    }),
  );
  const signedDeposit = await built.tx.sign.withWallet().complete();
  const depositHash = await signedDeposit.submit();
  expect(await wallet.awaitTx(depositHash)).toBe(true);
  await h.synchronize();
  const deposits = await Effect.runPromise(
    SDK.fetchDepositUTxOsProgram(
      lucid,
      SDK.eventHistoryDeploymentFromContracts(
        SDK.requireEventHistoryContracts(fixture.contracts).deposit,
      ),
    ),
  );
  expect(deposits).toHaveLength(1);
  const deposit = deposits[0]!;
  expect(deposit.originalAssets).toEqual({ lovelace: 12_000_000n });
  await h.deployment.chain.awaitLedgerTime(
    Number(deposit.facts.inclusion_time) + 1000,
  );
  vi.setSystemTime(fixture.emulator.now());
  await h.synchronize();
  const latestBefore = await fetchLatestCommittedBlock(
    lucid,
    fixture.contracts,
  );
  fixture.emulator.submitTx = async (signedCbor) => {
    const transaction = CML.Transaction.from_cbor_hex(signedCbor);
    const body = transaction.body();
    const mint = body.mint();
    const policy = CML.ScriptHash.from_hex(
      fixture.contracts.stateQueue.policyId,
    );
    const assets = mint?.get_assets(policy);
    if (assets === undefined)
      return observingSubmit.call(fixture.emulator, signedCbor);
    providerCalls += 1;
    expect(providerCalls).toBe(1);
    const txHash = CML.hash_transaction(body).to_hex();
    const journal = await readSignedCommitJournal(txHash);
    expectSignedCommit(journal, txHash, signedCbor);
    expect(journal.status).toBe(Pending.OwnBlockStatus.Unlanded);
    const { row } = journal;
    const headerHash = row[Pending.Columns.HEADER_HASH].toString("hex");
    // The journal is live before its commit reaches the provider.
    const live = await Effect.runPromise(
      Pending.retrieveLive().pipe(Effect.provide(Database.layer)),
    );
    expect(
      Option.getOrThrow(live)[Pending.Columns.HEADER_HASH].toString("hex"),
    ).toBe(headerHash);
    const unit =
      fixture.contracts.stateQueue.policyId +
      SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX +
      headerHash;
    const outputs = Array.from({ length: body.outputs().len() }, (_, index) =>
      coreToTxOutput(body.outputs().get(index)),
    ).filter((output) => output.assets[unit] === 1n);
    expect(outputs).toHaveLength(1);
    const header = await Effect.runPromise(
      SDK.getHeaderFromStateQueueDatum(
        SDK.linkedListDatumToNodeView(
          Data.from(outputs[0]!.datum!, SDK.LinkedListDatum),
          SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX + headerHash,
        ),
      ),
    );
    expect(await Effect.runPromise(SDK.hashBlockHeader(header))).toBe(
      headerHash,
    );
    expect(
      Data.from(row[Pending.Columns.HEADER_CBOR].toString("hex"), SDK.Header),
    ).toEqual(header);
    const returnedHash = await observingSubmit.call(
      fixture.emulator,
      signedCbor,
    );
    expect(returnedHash).toBe(txHash);
    accepted = { txHash, signedCbor, header, headerHash };
    throw new Error(responseLoss);
  };

  const expectUnlanded = async (
    output: WorkerOutput,
    receiptsBefore: number,
  ) => {
    expect(providerCalls).toBe(1);
    expect(accepted).toBeDefined();
    if (accepted === undefined)
      throw new Error("Commitment did not reach actual provider acceptance");
    expect(output.type).toBe("FailureOutput");
    if (output.type !== "FailureOutput")
      throw new Error("Lost response must remain unacknowledged");
    expect(output.error).toContain(
      "Signed commit intent retained for canonical reconciliation",
    );
    expect(output.error).toContain(responseLoss);
    const pending = await readSignedCommitJournal(accepted.txHash);
    expectSignedCommit(pending, accepted.txHash, accepted.signedCbor);
    expect(pending.status).toBe(Pending.OwnBlockStatus.Unlanded);
    expect(h.receipts).toHaveLength(receiptsBefore);
    expect(h.observer.pendingCount()).toBe(1);
    expect((await lucid.transactionStatus(accepted.txHash)).status).toBe(
      "pending",
    );

    return { accepted, pending, deposit, address };
  };
  return {
    latestBefore,
    expectUnlanded,
    get calls() {
      return providerCalls;
    },
    restore() {
      fixture.emulator.submitTx = observingSubmit;
    },
  };
};

export const submitWithLostResponse = async (h: ProductionLifecycle) => {
  const { fixture, lucidService, production, globals } = h;
  const loss = await prepareCommitResponseLoss(h);
  let receiptsBefore: number;
  let node: Awaited<ReturnType<typeof openNodeServices>> | undefined;
  // The event wait can place the commitment beyond the current scheduler
  // window. The history-owned worker then registers due scheduler work and
  // leaves the refresh to the block-commitment fiber's pre-lease alignment,
  // which runs at the due slot before the worker is re-run. No state-queue
  // mint reaches the provider before that re-run.
  // The node's services as `runNode` provides them: the follower's
  // journal records the commit's signed bytes before they reach the
  // provider, over the wallet view the node signs with.
  let output: Awaited<ReturnType<typeof runCommitWorker>>;
  try {
    node = await openNodeServices(h);
    for (let attempt = 1; ; attempt += 1) {
      // Scheduler refreshes are L1 receipts of their own; the worker run
      // that reaches the provider must add none.
      receiptsBefore = h.receipts.length;
      output = await runCommitWorker(
        fixture.contracts,
        lucidService,
        loss.latestBefore,
        production.nodeConfig,
        fixture.runtimeOverrides!.deploymentIdentity,
        { ...production, globals },
      );
      if (output.type !== "RegisteredDueWorkOutput") break;
      expect(loss.calls).toBe(0);
      expect(attempt).toBeLessThan(4);
      await advanceEmulatorToDueWork(fixture, output.dueWork);
      await alignCommitSchedulerBeforeTestWorker({
        fixture,
        lucidService,
        targetEndTimeMs:
          fixture.emulator.now() + COMMIT_MINIMUM_FUTURE_BUFFER_MS,
      });
      await h.synchronize();
    }
  } finally {
    loss.restore();
    await node?.close();
  }
  return loss.expectUnlanded(output, receiptsBefore);
};

type LostCommit = Awaited<ReturnType<typeof submitWithLostResponse>>;

export const landLostCommit = async (
  h: ProductionLifecycle,
  { accepted, deposit }: LostCommit,
) => {
  const { fixture, globals } = h;
  const lucid = fixture.operatorLucid;
  expect(await lucid.awaitTx(accepted.txHash)).toBe(true);
  await h.applyLanded(accepted.headerHash);
  const confirmedReceipts = h.receipts.filter(
    ({ transaction }) => transaction.txHash === accepted.txHash,
  );
  expect(confirmedReceipts).toHaveLength(1);
  expect(confirmedReceipts[0]!.signedCbor).toBe(accepted.signedCbor);
  const canonical = await fetchLatestCommittedBlock(lucid, fixture.contracts);
  expect(
    await Effect.runPromise(SDK.getHeaderFromStateQueueDatum(canonical.datum)),
  ).toEqual(accepted.header);
  expect(accepted.header.depositsRoot).toBe(
    await expectedAuthenticatedEventRoot(SDK.ROOT_DOMAINS.deposits, [
      { key: deposit.idCbor, value: deposit.infoCbor },
    ]),
  );
  // The lost response never recorded the submission: the journal keeps
  // its signed intent, and landing applied it.
  const priorToContinuation = await readSignedCommitJournal(accepted.txHash);
  expectSignedCommit(priorToContinuation, accepted.txHash, accepted.signedCbor);
  expect(priorToContinuation.status).toBe(Pending.OwnBlockStatus.Applied);
  const nativeBefore = await Effect.runPromise(
    Ref.get(globals.NATIVE_MPF_OWNER),
  );
  expect(nativeBefore).toBeDefined();
  const nativeBeforeContinuation = await nativeBefore!.diagnostics();
  expect(nativeBeforeContinuation.durableRoot).toBe(accepted.header.utxosRoot);

  return {
    canonical,
    priorToContinuation,
    nativeBefore,
    nativeBeforeContinuation,
  };
};

export const landAndMergeLostCommit = async (
  h: ProductionLifecycle,
  commit: LostCommit,
) => {
  const { fixture, lucidService, production, globals } = h;
  const lucid = fixture.operatorLucid;
  const { address, accepted } = commit;
  await landLostCommit(h, commit);
  const l2 = await h.command(utxosProgram(address));
  expect(l2.utxoCount).toBe(1);
  expect(l2.totals.lovelace).toBe(12_000_000n);

  await attestQueuedStateQueueHeader({
    fixture,
    lucidService,
    globals,
    headerHash: accepted.headerHash,
  });
  await advanceEmulatorPastUnixTime(
    fixture,
    mergeMaturityWindow(lucid, Number(accepted.header.endTime))
      .readyAfterUnixTime,
  );
  vi.setSystemTime(fixture.emulator.now());
  const merged = await runMergeUntilMerged({
    fixture,
    lucidService,
    globals,
    production,
  });
  expect(merged.postMergeSnapshot.blockCount).toBe(0);
  expect(merged.status).toBe("merged");
  if (merged.status === "merged") {
    expect(merged.headerHash).toBe(accepted.headerHash);
  }
  const finalRow = await readSignedCommitJournal(accepted.txHash);
  expectSignedCommit(finalRow, accepted.txHash, accepted.signedCbor);
  expect(finalRow.status).toBe(Pending.OwnBlockStatus.Folded);
  expect(
    h.receipts.filter(
      ({ transaction }) => transaction.txHash === accepted.txHash,
    ),
  ).toHaveLength(1);
  expect(h.observer.pendingCount()).toBe(0);
};
