import type { L1NodeTransport } from "@al-ft/l1-node-transport";
import {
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
import { expect } from "vitest";

export const signSimTx = (tx: SimTx, signer: CML.PrivateKey): Uint8Array => {
  const cml = CML.Transaction.from_cbor_bytes(encodeSimTx(tx));
  const ws = CML.TransactionWitnessSet.new();
  const list = CML.VkeywitnessList.new();
  list.add(CML.Vkeywitness.new(signer.to_public(), signer.sign(simTxHash(tx))));
  ws.set_vkeywitnesses(list);
  return CML.Transaction.new(
    cml.body(),
    ws,
    cml.is_valid(),
    cml.auxiliary_data(),
  ).to_cbor_bytes();
};

/**
 * A fresh own wallet holding one seed output, followed by an in-memory fact
 * store and SimChain, with a provider reading `mempoolTxs` as pending.
 */
export const setupSettlementSimProvider = async ({
  seedLovelace,
  mempoolTxs,
}: {
  readonly seedLovelace: bigint;
  readonly mempoolTxs: () => readonly Uint8Array[];
}) => {
  const ownKey = CML.PrivateKey.generate_ed25519();
  const ownCmlAddr = CML.BaseAddress.new(
    0,
    CML.Credential.new_pub_key(ownKey.to_public().hash()),
    CML.Credential.new_pub_key(ownKey.to_public().hash()),
  ).to_address();
  const ownAddrBytes = Buffer.from(ownCmlAddr.to_raw_bytes());
  const ownAddr = ownCmlAddr.to_bech32();
  const U = simUniverse();
  const seed: SimUtxo = {
    outRef: { txHash: Buffer.alloc(32, 0x01), index: 0 },
    output: { address: ownAddrBytes, lovelace: seedLovelace },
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
  const pendingRead = createPendingRead({
    store,
    node: { mempoolTxs: async () => [...mempoolTxs()] },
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
  return {
    ownKey,
    ownAddr,
    ownAddrBytes,
    seed,
    store,
    chain,
    pendingRead,
    provider,
  };
};
