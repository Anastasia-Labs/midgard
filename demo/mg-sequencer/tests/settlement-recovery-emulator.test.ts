import type { L1NodeTransport } from "@al-ft/l1-node-transport";
import {
  applyChainSyncEvent,
  decodeLedgerUtxos,
  openSqliteFactStore,
} from "@al-ft/midgard-l1-follower";
import {
  createPendingRead,
  L1FollowerProvider,
} from "@al-ft/midgard-l1-follower/provider";
import {
  encodeSimTx,
  encodeUtxoAnswer,
  SIM_ORIGIN,
  SimChain,
  simStoreOptions,
  type SimTx,
  simTxHash,
  simUniverse,
  type SimUtxo,
} from "@al-ft/midgard-l1-follower/testing";
import { CML } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import type { EventSettlementProofResolution } from "../src/commands/event-settlement-proof.js";
import * as WithdrawalsDB from "../src/database/withdrawals.js";
import {
  countOwnInFlightSettlementTxs,
  settlementTick,
  type SettlementTickEnv,
} from "../src/services/settlement.scheduler.js";
import { makeReserveLifecycleBuilderFixture } from "./reserve-payout-builders.make-reserve-lifecycle-builder-fixture.js";

describe("Blocker #2 stateless settlement recovery across 3-block rollback & restart", () => {
  it("re-derives live settlement state cleanly after a 3-block L1 rollback and fresh worker restart", async () => {
    const ownKey = CML.PrivateKey.generate_ed25519();
    const ownCmlAddr = CML.BaseAddress.new(
      0,
      CML.Credential.new_pub_key(ownKey.to_public().hash()),
      CML.Credential.new_pub_key(ownKey.to_public().hash()),
    ).to_address();
    const ownAddrBytes = Buffer.from(ownCmlAddr.to_raw_bytes());
    const ownAddr = ownCmlAddr.to_bech32();
    const signSimTx = (tx: SimTx): Uint8Array => {
      const cml = CML.Transaction.from_cbor_bytes(encodeSimTx(tx));
      const ws = CML.TransactionWitnessSet.new();
      const list = CML.VkeywitnessList.new();
      list.add(
        CML.Vkeywitness.new(ownKey.to_public(), ownKey.sign(simTxHash(tx))),
      );
      ws.set_vkeywitnesses(list);
      return CML.Transaction.new(
        cml.body(),
        ws,
        cml.is_valid(),
        cml.auxiliary_data(),
      ).to_cbor_bytes();
    };
    const U = simUniverse();
    const seed: SimUtxo = {
      outRef: { txHash: Buffer.alloc(32, 0x01), index: 0 },
      output: { address: ownAddrBytes, lovelace: 40_000_000n },
    };
    const baseOpts = simStoreOptions([], 3, "sqlite");
    const store = openSqliteFactStore({
      ...baseOpts,
      trackedSet: {
        ...baseOpts.trackedSet,
        addresses: new Set([
          ...baseOpts.trackedSet.addresses,
          ownAddrBytes.toString("hex"),
        ]),
      },
      path: ":memory:",
    });
    expect((await store.start()).kind).toBe("ready");
    expect((await store.initialize(SIM_ORIGIN)).kind).toBe("initialized");
    await store.insertSeedOutputs(
      SIM_ORIGIN.point,
      decodeLedgerUtxos(encodeUtxoAnswer([seed])).map(({ outRef, output }) => ({
        outRef,
        output,
      })),
    );
    const chain = new SimChain(U, SIM_ORIGIN, store.trackedSet(), [seed]);
    const mempool: Uint8Array[] = [];
    const pendingRead = createPendingRead({
      store,
      node: { mempoolTxs: async () => [...mempool] },
      nodeTip: async () => ({
        slot: chain.tip.point.slot,
        hash: chain.tip.point.hash.toString("hex"),
      }),
    });
    const provider = new L1FollowerProvider({
      store,
      transport: {
        withLedgerState: async (
          _at: unknown,
          use: (session: { query: () => Promise<Uint8Array> }) => unknown,
        ) => await use({ query: async () => encodeUtxoAnswer([]) }),
      } as unknown as L1NodeTransport,
      pending: pendingRead.latest,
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
      signSimTx({
        inputs: [prev],
        outputs: [{ address: ownAddrBytes, lovelace: 32_000_000n }],
        nonce: chain.nonce(),
      }),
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
    // targeted absorption then atomic direct withdrawal across a restart boundary.
    const f = await makeReserveLifecycleBuilderFixture();
    type DepositResolution = Extract<
      EventSettlementProofResolution,
      { readonly kind: "deposit" }
    >;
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
        resolveDepositProof: () =>
          Effect.succeed({
            kind: "deposit",
            eventId: f.deposit.idCbor.toString("hex"),
            headerHash: "cc",
            settlementRefInput: f.settlementRefInput,
            root: f.depositMembershipProof.root,
            proof: f.depositMembershipProof,
            proofCbor: "",
            status: "consumed",
          } as unknown as DepositResolution),
        resolveWithdrawalProof: () =>
          Effect.succeed({
            kind: "withdrawal",
            eventId: f.withdrawal.idCbor.toString("hex"),
            headerHash: "cc",
            settlementRefInput: f.settlementRefInput,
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
