import { applyChainSyncEvent } from "@al-ft/midgard-l1-follower";
import { type SimTx, simTxHash } from "@al-ft/midgard-l1-follower/testing";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import type { EventSettlementProofResolution } from "../src/commands/event-settlement-proof.js";
import * as WithdrawalsDB from "../src/database/withdrawals.js";
import {
  countOwnInFlightSettlementTxs,
  settlementTick,
  type SettlementTickEnv,
} from "../src/services/settlement.scheduler.js";
import {
  setupSettlementSimProvider,
  signSimTx,
} from "./helpers/settlement-sim-provider.js";
import { makeReserveLifecycleBuilderFixture } from "./reserve-payout-builders.make-reserve-lifecycle-builder-fixture.js";

describe("Blocker #2 stateless settlement recovery across 3-block rollback & restart", () => {
  it("re-derives live settlement state cleanly after a 3-block L1 rollback and fresh worker restart", async () => {
    const mempool: Uint8Array[] = [];
    const {
      ownKey,
      ownAddr,
      ownAddrBytes,
      seed,
      store,
      chain,
      pendingRead,
      provider,
    } = await setupSettlementSimProvider({
      seedLovelace: 40_000_000n,
      mempoolTxs: () => mempool,
    });

    // Advance 3 blocks applying 3 chained settlement txs + 1 in-flight mempool tx.
    let prev = seed.outRef;
    for (let step = 1; step <= 3; step += 1) {
      const tx: SimTx = {
        inputs: [prev],
        outputs: [
          {
            address: ownAddrBytes,
            lovelace: 40_000_000n - BigInt(step) * 2_000_000n,
          },
        ],
        nonce: chain.nonce(),
      };
      const { event } = chain.forward([tx]);
      expect((await applyChainSyncEvent(store, event)).result.kind).toBe(
        "applied",
      );
      prev = { txHash: simTxHash(tx), index: 0 };
    }
    mempool.push(
      signSimTx(
        {
          inputs: [prev],
          outputs: [{ address: ownAddrBytes, lovelace: 32_000_000n }],
          nonce: chain.nonce(),
        },
        ownKey,
      ),
    );
    expect(
      countOwnInFlightSettlementTxs(
        (await pendingRead.atTip()).pending,
        ownAddr,
      ),
    ).toBe(1);
    const liveBeforeRewind = await provider.getUtxos(ownAddr);
    expect(liveBeforeRewind).toHaveLength(1);
    expect(liveBeforeRewind[0]!.assets.lovelace).toBe(32_000_000n);

    // 3-block rollback + mempool eviction -> original seed UTxO reappears cleanly.
    const rollback = chain.backward(3);
    expect((await applyChainSyncEvent(store, rollback)).result.kind).toBe(
      "rewound",
    );
    mempool.length = 0;
    const afterRewind = await pendingRead.atTip();
    expect(countOwnInFlightSettlementTxs(afterRewind.pending, ownAddr)).toBe(0);
    const liveAfterRewind = await provider.getUtxos(ownAddr);
    expect(liveAfterRewind).toHaveLength(1);
    expect(liveAfterRewind[0]!.assets.lovelace).toBe(40_000_000n);
    await store.close();

    // Fresh worker instances (new refCache, zero SQL settlement state) complete
    // targeted zero-MPF absorption then atomic direct withdrawal across a restart boundary.
    const f = await makeReserveLifecycleBuilderFixture();
    type WithdrawalResolution = Extract<
      EventSettlementProofResolution,
      { readonly kind: "withdrawal" }
    >;
    const makeEnv = (): SettlementTickEnv => ({
      lucid: f.lucid,
      contracts: f.contracts,
      walletAddress: f.operator.address,
      referenceScriptsAddress: f.referenceScriptsAddress,
      readPendingTxs: async () => [],
      readNowMs: () => Effect.succeed(f.emulator.now()),
      proofs: {
        resolveWithdrawalProof: () =>
          Effect.succeed({
            kind: "withdrawal",
            eventId: f.withdrawal.idCbor.toString("hex"),
            headerHash: "cc",
            confirmedStateRefInput: f.confirmedRefInput,
            blockProof: f.withdrawalBlockProof,
            root: f.withdrawalMembershipProof.root,
            proof: f.withdrawalMembershipProof,
            proofCbor: "",
            status: "finalized",
            validity: WithdrawalsDB.Validity.WithdrawalIsValid,
          } as unknown as WithdrawalResolution),
      },
      refCache: {},
      maxInFlight: 1,
    });

    const tick1 = await Effect.runPromise(settlementTick(makeEnv()));
    expect(tick1.lastAction).toBe("absorb_deposits");
    await f.lucid.awaitTx(tick1.submittedTxHashes[0]!);

    const tick2 = await Effect.runPromise(settlementTick(makeEnv()));
    expect(tick2.lastAction).toBe("settle_withdrawals");
    await f.lucid.awaitTx(tick2.submittedTxHashes[0]!);
    expect(
      (await f.lucid.utxosAt(f.beneficiary.address)).some(
        (u) => u.assets.lovelace === 7_000_000n,
      ),
    ).toBe(true);
  }, 120_000);
});
