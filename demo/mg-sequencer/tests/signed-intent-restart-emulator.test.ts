import { Effect, Ref } from "effect";
import { expect, it, vi } from "vitest";

import * as Pending from "../src/database/pendingBlockFinalizations.js";
import { Database } from "../src/services/database.js";
import {
  FOLLOWER_VIEW_STALE,
  followerWriteHoldOf,
  runAtFollowerView,
  withFollowerWrite,
} from "../src/services/follower-write-gate.js";
import { Globals } from "../src/services/globals.globals.js";
import {
  expectedAuthenticatedEventRoot,
  fetchLatestCommittedBlock,
  SDK,
  utxosProgram,
} from "./deposit-flow-emulator-shared.js";
import { submitWithLostResponse } from "./helpers/commit-response-loss.js";
import { openProductionLifecycle } from "./helpers/production-lifecycle.js";
import {
  expectSignedCommit,
  readSignedCommitJournal,
} from "./helpers/signed-commit-journal.js";

/** Recreate the follower-change driver, Globals, cache, managed runtime and native child using
 * retained SQL and native ledger state after a real provider response loss. The test process
 * and accepted emulator chain remain alive; this is not an OS-process crash. */
it("recreates production services after accepted response loss, preserves the intent, then applies the landed header on the restarted node", async () => {
  const initial = await openProductionLifecycle();
  let h: Awaited<ReturnType<typeof initial.restartRuntime>> = initial;
  const { fixture } = initial;
  const lucid = fixture.operatorLucid;
  try {
    const { accepted, address, deposit } =
      await submitWithLostResponse(initial);
    const beforeRestart = await h.evidence();
    expect(beforeRestart.native?.durableRoot).toBe(SDK.EMPTY_MERKLE_TREE_ROOT);
    expect(beforeRestart.native?.durableRoot).not.toBe(
      accepted.header.utxosRoot,
    );
    // L1 confirms independently; the node has not followed it yet.
    expect(await lucid.awaitTx(accepted.txHash)).toBe(true);
    const beforeDisposal = await readSignedCommitJournal(accepted.txHash);
    expectSignedCommit(beforeDisposal, accepted.txHash, accepted.signedCbor);
    expect(beforeDisposal.status).toBe(Pending.OwnBlockStatus.Unlanded);
    h = await initial.restartRuntime();
    const { globals } = h;
    expect(h.globals).not.toBe(initial.globals);
    expect(h.production.cache).not.toBe(initial.production.cache);
    expect(h.production.nodeConfig).toEqual(initial.production.nodeConfig);
    expect(h.fixture).toBe(initial.fixture);
    expect(h.deployment).toBe(initial.deployment);
    await expect(initial.synchronize()).rejects.toThrow(
      "runtime generation is closed",
    );
    // A write of the stopped generation's producer is refused: the next
    // generation's driver took a new gate epoch.
    const oldProducer = await Effect.runPromise(
      runAtFollowerView(withFollowerWrite(Effect.succeed(true))).pipe(
        Effect.either,
        Effect.provideService(Globals, initial.globals),
        Effect.provide(Database.layer),
      ),
    );
    expect(oldProducer._tag).toBe("Left");
    if (oldProducer._tag === "Left")
      expect(followerWriteHoldOf(oldProducer.left)?.reason).toBe(
        FOLLOWER_VIEW_STALE,
      );
    const restartedEvidence = await h.evidence();
    expect(restartedEvidence.generation).toBe(1);
    expect(restartedEvidence.native?.ownerEpoch).not.toEqual(
      beforeRestart.native?.ownerEpoch,
    );
    // The restarted node's first synchronization takes the landed block in:
    // its rebase applies it, and the journal keeps its signed intent.
    expect(restartedEvidence.native?.durableRoot).toBe(
      accepted.header.utxosRoot,
    );
    const restartedApplied = await readSignedCommitJournal(accepted.txHash);
    expectSignedCommit(restartedApplied, accepted.txHash, accepted.signedCbor);
    expect(restartedApplied.status).toBe(Pending.OwnBlockStatus.Applied);
    expect(
      await Effect.runPromise(
        Ref.get(globals.UNCONFIRMED_SUBMITTED_BLOCK_TX_HASH),
      ),
    ).toBe("");
    const confirmedReceipts = h.receipts.filter(
      ({ transaction }) => transaction.txHash === accepted.txHash,
    );
    expect(confirmedReceipts).toHaveLength(1);
    expect(confirmedReceipts[0]!.signedCbor).toBe(accepted.signedCbor);
    const canonical = await fetchLatestCommittedBlock(lucid, fixture.contracts);
    expect(
      await Effect.runPromise(
        SDK.getHeaderFromStateQueueDatum(canonical.datum),
      ),
    ).toEqual(accepted.header);
    expect(accepted.header.depositsRoot).toBe(
      await expectedAuthenticatedEventRoot(SDK.ROOT_DOMAINS.deposits, [
        { key: deposit.idCbor, value: deposit.infoCbor },
      ]),
    );
    // Taken in once: the hook, run again, holds nothing and changes nothing.
    await h.applyLanded(accepted.headerHash);
    expect(await readSignedCommitJournal(accepted.txHash)).toEqual(
      restartedApplied,
    );
    const native = await Effect.runPromise(Ref.get(globals.NATIVE_MPF_OWNER));
    expect(native).toBeDefined();
    expect((await native!.diagnostics()).durableRoot).toBe(
      accepted.header.utxosRoot,
    );
    const l2 = await h.command(utxosProgram(address));
    expect(l2.utxoCount).toBe(1);
    expect(l2.totals.lovelace).toBe(12_000_000n);

    const finalRow = await readSignedCommitJournal(accepted.txHash);
    expectSignedCommit(finalRow, accepted.txHash, accepted.signedCbor);
    expect(finalRow.status).toBe(Pending.OwnBlockStatus.Applied);
    expect(h.observer.pendingCount()).toBe(0);
  } finally {
    try {
      await h.close();
    } finally {
      vi.useRealTimers();
    }
  }
});
