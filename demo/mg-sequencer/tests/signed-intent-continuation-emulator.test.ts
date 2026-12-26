import { coreToTxOutput } from "@lucid-evolution/lucid";
import { Effect, Ref } from "effect";
import { expect, it, vi } from "vitest";

import * as Pending from "../src/database/pendingBlockFinalizations.js";
import { HISTORY_COMMIT_MINIMUM_FUTURE_BUFFER_MS } from "../src/services/history-commit-window.js";
import { resolveHistoryCommitBlockTime } from "../src/workers/utils/commit-end-time.js";
import { resolveCurrentOperatorSchedulerWindow } from "../src/workers/utils/scheduler-refresh.fetch-fresh-active-operator-input-for-commit.js";
import { expectDaCommitteeAcceptsPersistedPayload } from "./deposit-flow-emulator-shared.chain-helpers.js";
import {
  advanceEmulatorPastUnixTime,
  alignCommitSchedulerBeforeTestWorker,
  CML,
  commitExplicitBlockHeaderProgram,
  Data,
  fetchLatestCommittedBlock,
  SDK,
  utxosProgram,
} from "./deposit-flow-emulator-shared.js";
import {
  landLostCommit,
  submitWithLostResponse,
} from "./helpers/commit-response-loss.js";
import { openProductionLifecycle } from "./helpers/production-lifecycle.js";
import {
  expectSignedCommit,
  readSignedCommitJournal,
} from "./helpers/signed-commit-journal.js";
import { signedIntentContinuationChild } from "./helpers/signed-intent-continuation-child-da.js";

/** Real accepted commitment with a lost provider response, applied when it
 * lands, then an authorized event-only child recreating the parent outref.
 * Synthetic transport ancestry; the parent's journal stays as landing left
 * it. */
it("retains the original signed intent through landing and an accepted queue pointer continuation", async () => {
  const h = await openProductionLifecycle();
  const { fixture, lucidService, globals } = h;
  const lucid = fixture.operatorLucid;
  try {
    const commit = await submitWithLostResponse(h);
    const { address, accepted } = commit;
    const {
      canonical,
      priorToContinuation,
      nativeBefore,
      nativeBeforeContinuation,
    } = await landLostCommit(h, commit);
    expect(canonical.utxo.txHash).toBe(accepted.txHash);
    expect(canonical.datum.next).toBe("Empty");

    await advanceEmulatorPastUnixTime(fixture, Number(accepted.header.endTime));
    vi.setSystemTime(fixture.emulator.now());
    await alignCommitSchedulerBeforeTestWorker({
      fixture,
      lucidService,
      targetEndTimeMs:
        fixture.emulator.now() + HISTORY_COMMIT_MINIMUM_FUTURE_BUFFER_MS,
    });
    await h.synchronize();
    // At the parent's TTL the follower driver leaves the applied journal
    // and its signed intent as they are.
    const recordedAtTtl = await readSignedCommitJournal(accepted.txHash);
    expectSignedCommit(recordedAtTtl, accepted.txHash, accepted.signedCbor);
    expect(recordedAtTtl).toEqual(priorToContinuation);
    // The child takes the latest planner end allowed by the attestation
    // fence, history horizon, submit validity and current scheduler window.
    const childWindow = await Effect.runPromise(
      resolveCurrentOperatorSchedulerWindow(lucid, fixture.contracts),
    );
    if (childWindow === undefined)
      throw new Error("The operator has no current scheduler window");
    const childSlot = fixture.emulator.slot;
    const parentEndTimeMs = Number(accepted.header.endTime);
    const childEndTime = resolveHistoryCommitBlockTime({
      lucid,
      currentSlot: childSlot,
      latestEndTime: parentEndTimeMs,
      nowMs: fixture.emulator.now(),
      minimumFutureBufferMs: HISTORY_COMMIT_MINIMUM_FUTURE_BUFFER_MS,
      schedulerWindowEndTimeMs: childWindow.endTimeMs,
    });
    expect(childEndTime.status).toBe("fits");
    // The child preserves the actual parent ledger without repeating its
    // deposit; its one event is a placeholder withdrawal.
    const { roots: childRoots, daEntries } = await h.command(
      signedIntentContinuationChild(accepted.header.utxosRoot),
    );
    const beforeChildReceiptCount = h.receipts.length;
    expect(Object.keys(fixture.emulator.mempool)).toHaveLength(0);
    const child = await h.command(
      commitExplicitBlockHeaderProgram({
        daEntries,
        utxosRoot: accepted.header.utxosRoot,
        transactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
        depositsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
        ...childRoots,
        withdrawalCount: 1n,
        endTimeMs: childEndTime.resolvedEndTime - 1,
        awaitConfirmation: true,
      }),
    );
    expect(child.submittedTxHash).not.toBe(accepted.txHash);
    expect(h.receipts).toHaveLength(beforeChildReceiptCount + 1);
    const childReceipts = h.receipts.filter(
      ({ transaction }) => transaction.txHash === child.submittedTxHash,
    );
    expect(childReceipts).toHaveLength(1);
    const childSignedCbor = childReceipts[0]!.signedCbor;
    const childBody = CML.Transaction.from_cbor_hex(childSignedCbor).body();
    expect(CML.hash_transaction(childBody).to_hex()).toBe(
      child.submittedTxHash,
    );
    const childInputs = Array.from(
      { length: childBody.inputs().len() },
      (_, index) => {
        const input = childBody.inputs().get(index);
        return {
          txHash: input.transaction_id().to_hex(),
          outputIndex: Number(input.index()),
        };
      },
    );
    expect(childInputs).toContainEqual({
      txHash: canonical.utxo.txHash,
      outputIndex: canonical.utxo.outputIndex,
    });
    expect(await lucid.utxosByOutRef([canonical.utxo])).toHaveLength(0);
    const parentUnit =
      fixture.contracts.stateQueue.policyId +
      SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX +
      accepted.headerHash;
    const continued = await lucid.utxosAtWithUnit(
      fixture.contracts.stateQueue.spendingScriptAddress,
      parentUnit,
    );
    expect(continued).toHaveLength(1);
    const parent = continued[0]!;
    expect(parent.txHash).toBe(child.submittedTxHash);
    // Continuing the parent changes `next` from `Empty` to `Key(childHeaderHash)`
    // (+31 datum bytes), raising the Cardano min-UTxO lovelace accordingly while
    // preserving the exact state-queue node NFT and carrying no extra tokens.
    expect(Object.keys(parent.assets).sort()).toEqual(
      Object.keys(canonical.utxo.assets).sort(),
    );
    expect(parent.assets[parentUnit]).toBe(1n);
    expect(parent.assets.lovelace).toBeGreaterThanOrEqual(
      canonical.utxo.assets.lovelace ?? 0n,
    );
    const parentView = SDK.linkedListDatumToNodeView(
      Data.from(parent.datum!, SDK.LinkedListDatum),
      SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX + accepted.headerHash,
    );
    expect(parentView).toEqual({
      ...canonical.datum,
      next: { Key: { key: child.headerHash } },
    });
    expect(
      await Effect.runPromise(SDK.getHeaderFromStateQueueDatum(parentView)),
    ).toEqual(accepted.header);
    const signedContinuation = coreToTxOutput(
      childBody.outputs().get(parent.outputIndex),
    );
    expect(signedContinuation.address).toBe(parent.address);
    expect(signedContinuation.assets).toEqual(parent.assets);
    expect(signedContinuation.datum).toBe(parent.datum);
    const childNode = await fetchLatestCommittedBlock(lucid, fixture.contracts);
    expect(childNode.utxo.txHash).toBe(child.submittedTxHash);
    const childHeader = await Effect.runPromise(
      SDK.getHeaderFromStateQueueDatum(childNode.datum),
    );
    expect(await Effect.runPromise(SDK.hashBlockHeader(childHeader))).toBe(
      child.headerHash,
    );
    expect(childHeader).toMatchObject({
      prevHeaderHash: accepted.headerHash,
      prevUtxosRoot: accepted.header.utxosRoot,
      utxosRoot: accepted.header.utxosRoot,
      startTime: accepted.header.endTime,
      transactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
      depositsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
      ...childRoots,
      forcedTransactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
      validationTracesRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
      depositCount: 0n,
      withdrawalCount: 1n,
      forcedTransactionCount: 0n,
      l2TransactionCount: 0n,
      totalEventCount: 1n,
      transitionStepCount: 1n,
      validationTraceCount: 0n,
    });
    await expectDaCommitteeAcceptsPersistedPayload({
      headerHash: child.headerHash,
      l1Header: childHeader,
    });
    expect(childHeader.endTime).toBeGreaterThan(accepted.header.endTime);
    expect(childNode.datum.next).toBe("Empty");
    const afterChild = await readSignedCommitJournal(accepted.txHash);
    expectSignedCommit(afterChild, accepted.txHash, accepted.signedCbor);
    expect(afterChild).toEqual(recordedAtTtl);
    expect((await nativeBefore!.diagnostics()).durableRoot).toBe(
      nativeBeforeContinuation.durableRoot,
    );
    // The node follows the chain past the child, another block to this
    // node, never taken for the transaction that signed the parent: the
    // parent's journal stays as landing left it.
    const l2 = await h.command(utxosProgram(address));
    expect(l2.utxoCount).toBe(1);
    expect(l2.totals.lovelace).toBe(12_000_000n);
    expect(await readSignedCommitJournal(accepted.txHash)).toEqual(
      recordedAtTtl,
    );
    const native = await Effect.runPromise(Ref.get(globals.NATIVE_MPF_OWNER));
    expect(native).toBeDefined();
    expect((await native!.diagnostics()).durableRoot).toBe(
      accepted.header.utxosRoot,
    );

    const finalRow = await readSignedCommitJournal(accepted.txHash);
    expectSignedCommit(finalRow, accepted.txHash, accepted.signedCbor);
    // The lost response never recorded the submission, and the recreated
    // outref names the child: the journal keeps its intended hash only.
    expect(finalRow.status).toBe(Pending.OwnBlockStatus.Applied);
    expect(
      h.receipts.filter(
        ({ transaction }) => transaction.txHash === accepted.txHash,
      ),
    ).toHaveLength(1);
    expect(h.observer.pendingCount()).toBe(0);
  } finally {
    try {
      await h.close();
    } finally {
      vi.useRealTimers();
    }
  }
});
