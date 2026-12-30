/**
 * Deposit-only block merge journeys in the production lifecycle emulator
 * (single deposit block merge and three mature deposit blocks in one scheduled
 * merge transaction). The full deposit/reserve/withdrawal/payout E2E journey
 * runs in parallel in `deposit-flow-emulator-merge-payout.test.ts`.
 */
import "./helpers/follower-emulator-installed.js";
import "./deposit-flow-emulator-shared.js";
import "./deposit-flow-emulator-merge-payout.admit-l2-tx.js";
import "./helpers/correction-admission-scenario.js";
import "./helpers/production-lifecycle.js";

import { describe, expect, it, vi } from "vitest";

import { expectReconciled } from "./deposit-flow-emulator-merge-payout.admit-l2-tx.js";
import {
  advanceEmulatorPastLatestBlockEndTime,
  advanceEmulatorPastUnixTime,
  attestQueuedStateQueueHeader,
  Effect,
  type EmulatorFixture,
  mergeMaturityWindow,
  runMergeUntilMerged,
  SDK,
  stateQueueFetchConfig,
  toUnit,
} from "./deposit-flow-emulator-shared.js";
import {
  closeLifecycle,
  commitLocallyAppliedBlock,
  submitDeposit,
} from "./helpers/correction-admission-scenario.js";
import { openProductionLifecycle } from "./helpers/production-lifecycle.js";

const depositUtxos = (fixture: EmulatorFixture) =>
  Effect.runPromise(
    SDK.fetchDepositUTxOsProgram(
      fixture.depositorLucid,
      SDK.eventHistoryDeploymentFromContracts(
        SDK.requireEventHistoryContracts(fixture.contracts).deposit,
      ),
    ),
  );

describe(
  "deposit flow emulator — deposit block merges",
  { concurrent: false },
  () => {
    it("merges a committed deposit-only block into confirmed state without touching MMR", async () => {
      const h = await openProductionLifecycle();
      const { fixture, lucidService, globals, production } = h;
      try {
        await advanceEmulatorPastLatestBlockEndTime(fixture);
        const inclusionTime = await submitDeposit(h, 12_000_000n);
        expect(await depositUtxos(fixture)).toHaveLength(1);
        await commitLocallyAppliedBlock(h, inclusionTime);

        const sortedStateQueueBeforeMerge = await Effect.runPromise(
          SDK.fetchSortedStateQueueUTxOsProgram(
            fixture.operatorLucid,
            stateQueueFetchConfig(fixture.contracts),
          ),
        );
        expect(sortedStateQueueBeforeMerge).toHaveLength(2);

        const queuedBlockBeforeMerge = sortedStateQueueBeforeMerge[1]!;
        expect(
          Object.keys(sortedStateQueueBeforeMerge[0]!.utxo.assets).filter(
            (unit) => unit !== "lovelace",
          ),
        ).toHaveLength(1);
        expect(
          Object.keys(queuedBlockBeforeMerge.utxo.assets).filter(
            (unit) => unit !== "lovelace",
          ),
        ).toHaveLength(1);
        const { header: queuedHeaderBeforeMerge, block_time: queuedBlockTime } =
          await Effect.runPromise(
            SDK.getStateQueueNodeFromStateQueueDatum(
              queuedBlockBeforeMerge.datum,
            ),
          );
        const queuedHeaderHash = await Effect.runPromise(
          SDK.hashBlockHeader(queuedHeaderBeforeMerge),
        );
        expect(queuedBlockBeforeMerge.datum.key).toEqual({
          Key: { key: queuedHeaderHash },
        });
        expect(queuedHeaderBeforeMerge.depositsRoot).not.toEqual(
          SDK.EMPTY_MERKLE_TREE_ROOT,
        );

        await attestQueuedStateQueueHeader({
          fixture,
          lucidService,
          globals,
          headerHash: queuedHeaderHash,
        });

        const confirmedBeforeMerge = await Effect.runPromise(
          SDK.getConfirmedStateFromStateQueueDatum(
            sortedStateQueueBeforeMerge[0]!.datum,
          ),
        );
        expect(confirmedBeforeMerge.link).not.toEqual("Empty");

        await advanceEmulatorPastUnixTime(
          fixture,
          mergeMaturityWindow(fixture.operatorLucid, Number(queuedBlockTime))
            .readyAfterUnixTime,
        );
        vi.setSystemTime(new Date(fixture.emulator.now()));

        const mergeResult = await runMergeUntilMerged({
          fixture,
          lucidService,
          globals,
          production,
        });
        expect(mergeResult.postMergeSnapshot.blockCount).toBe(0);

        const sortedStateQueueAfterMerge = await Effect.runPromise(
          SDK.fetchSortedStateQueueUTxOsProgram(
            fixture.operatorLucid,
            stateQueueFetchConfig(fixture.contracts),
          ),
        );
        expect(sortedStateQueueAfterMerge).toHaveLength(1);

        const confirmedAfterMerge = await Effect.runPromise(
          SDK.getConfirmedStateFromStateQueueDatum(
            sortedStateQueueAfterMerge[0]!.datum,
          ),
        );
        expect(confirmedAfterMerge.link).toEqual("Empty");
        expect(confirmedAfterMerge.data.headerHash).toEqual(queuedHeaderHash);
        expect(confirmedAfterMerge.data.prevHeaderHash).toEqual(
          confirmedBeforeMerge.data.headerHash,
        );
        expect(confirmedAfterMerge.data.utxoRoot).toEqual(
          queuedHeaderBeforeMerge.utxosRoot,
        );
        expect(confirmedAfterMerge.data.startTime).toEqual(
          confirmedBeforeMerge.data.startTime,
        );
        expect(confirmedAfterMerge.data.endTime).toEqual(
          queuedHeaderBeforeMerge.endTime,
        );

        const burnedHeaderUnit = toUnit(
          fixture.contracts.stateQueue.policyId,
          queuedBlockBeforeMerge.assetName,
        );
        const burnedHeaderUtxos = await fixture.operatorLucid.utxosAtWithUnit(
          fixture.contracts.stateQueue.spendingScriptAddress,
          burnedHeaderUnit,
        );
        expect(burnedHeaderUtxos).toHaveLength(0);

        const confirmedQueueAfter = await Effect.runPromise(
          SDK.fetchSortedStateQueueUTxOsProgram(
            fixture.operatorLucid,
            stateQueueFetchConfig(fixture.contracts),
          ),
        );
        expect(confirmedQueueAfter).toHaveLength(1);
        const confirmedAfter = await Effect.runPromise(
          SDK.getConfirmedStateFromStateQueueDatum(
            confirmedQueueAfter[0]!.datum,
          ),
        );
        expect(confirmedAfter.data.headerHash).toEqual(queuedHeaderHash);
        expect(confirmedAfter.data.utxoRoot).toEqual(
          queuedHeaderBeforeMerge.utxosRoot,
        );
        expect(confirmedAfter.data.eventBlocksCount).toEqual(0n);
        expect(confirmedAfter.data.mmrRoot).toEqual(SDK.MMR_EMPTY_ROOT);
      } finally {
        await closeLifecycle(h);
      }
    }, 900_000);

    it("merges three mature deposit blocks in one scheduled transaction", async () => {
      const h = await openProductionLifecycle();
      const { fixture, lucidService, globals, production } = h;
      try {
        const nodeConfig = production.nodeConfig;
        const harness = { fixture, lucidService, globals, production };

        const queuedHeaders: SDK.Header[] = [];
        let latestBlockTime = 0n;
        for (const lovelace of [4_000_000n, 5_000_000n, 6_000_000n]) {
          // Each deposit must be admitted after the previous header's end time,
          // or it is due for a block that is already committed.
          await advanceEmulatorPastLatestBlockEndTime(fixture);
          vi.setSystemTime(new Date(fixture.emulator.now()));
          await commitLocallyAppliedBlock(h, await submitDeposit(h, lovelace));
          const queue = await Effect.runPromise(
            SDK.fetchSortedStateQueueUTxOsProgram(
              fixture.operatorLucid,
              stateQueueFetchConfig(fixture.contracts),
            ),
          );
          const tail = await Effect.runPromise(
            SDK.getStateQueueNodeFromStateQueueDatum(queue.at(-1)!.datum),
          );
          const header = tail.header;
          latestBlockTime = tail.block_time;
          // Attest before time moves on: an unattested block past its window
          // pauses every later commit.
          await attestQueuedStateQueueHeader({
            fixture,
            lucidService,
            globals,
            headerHash: await Effect.runPromise(SDK.hashBlockHeader(header)),
          });
          queuedHeaders.push(header);
        }
        const queuedHeaderHashes = await Promise.all(
          queuedHeaders.map((header) =>
            Effect.runPromise(SDK.hashBlockHeader(header)),
          ),
        );
        expect(new Set(queuedHeaderHashes).size).toBe(3);
        const queueBeforeMerges = await Effect.runPromise(
          SDK.fetchSortedStateQueueUTxOsProgram(
            fixture.operatorLucid,
            stateQueueFetchConfig(fixture.contracts),
          ),
        );
        expect(queueBeforeMerges).toHaveLength(4);
        await advanceEmulatorPastUnixTime(
          fixture,
          mergeMaturityWindow(fixture.operatorLucid, Number(latestBlockTime))
            .readyAfterUnixTime,
        );
        vi.setSystemTime(new Date(fixture.emulator.now()));
        await expectReconciled("three blocks queued, none merged", h);

        const confirmedHeaderHash = async () => {
          const queue = await Effect.runPromise(
            SDK.fetchSortedStateQueueUTxOsProgram(
              fixture.operatorLucid,
              stateQueueFetchConfig(fixture.contracts),
            ),
          );
          const confirmed = await Effect.runPromise(
            SDK.getConfirmedStateFromStateQueueDatum(queue[0]!.datum),
          );
          return { queueLength: queue.length - 1, confirmed: confirmed.data };
        };

        const tail = await runMergeUntilMerged({
          ...harness,
          nodeConfig,
        });
        if (tail.status !== "merged") throw new Error("unreachable");
        expect(tail.trigger).toBe("mature");
        expect(tail.headerHash).toBe(queuedHeaderHashes[0]);
        const afterTail = await confirmedHeaderHash();
        expect(afterTail.queueLength).toBe(0);
        expect(afterTail.confirmed.headerHash).toBe(queuedHeaderHashes[2]);
        expect(afterTail.confirmed.prevHeaderHash).toBe(queuedHeaderHashes[1]);
        expect(afterTail.confirmed.utxoRoot).toBe(queuedHeaders[2]!.utxosRoot);
        expect(afterTail.confirmed.eventBlocksCount).toBe(0n);
        expect(afterTail.confirmed.mmrRoot).toBe(SDK.MMR_EMPTY_ROOT);
        await expectReconciled("after one three-block merge", h);
      } finally {
        await closeLifecycle(h);
      }
    }, 900_000);
  },
);
