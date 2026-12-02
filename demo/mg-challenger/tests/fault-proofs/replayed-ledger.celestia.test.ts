import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import {
  CelestiaDaBackend,
  HttpCelestiaRpcAdapter,
  userNamespaceV0,
} from "@al-ft/midgard-da";
import { MockCelestiaServer } from "@al-ft/midgard-da/testing";
import {
  createLedgerStore,
  createMemoryLedgerStorage,
} from "@al-ft/midgard-fault-proofs/ledger-store";
import { memoryVerifiedHead } from "@al-ft/midgard-fault-proofs/replayed-ledger";
import { replayedLedgerChain } from "@al-ft/midgard-fault-proofs/test-support/replayed-ledger-chain";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import { createWatcherReplayedLedger } from "../../src/fault-proofs/replayed-ledger.js";
import { observation } from "./fault-decision-bridge.observation.js";

describe("mg-challenger replayed ledger over modular celestia-v1 DA", () => {
  it("advances and persists a confirmed block via CelestiaDaBackend with availability challenges disabled", async () => {
    const server = new MockCelestiaServer();
    await server.start();
    try {
      const chain = await replayedLedgerChain(1);
      const block = chain.blocks[0]!;
      const store = createLedgerStore(createMemoryLedgerStorage());
      await store.admit(chain.base, chain.baseRoot);

      const celestia = new CelestiaDaBackend({
        deploymentIdentity: "c7".repeat(28),
        verifierScriptHash: "aa".repeat(28),
        namespace: userNamespaceV0(Buffer.from("midgard1")),
        rpc: new HttpCelestiaRpcAdapter({ url: server.url }),
      });
      const proof = await celestia.publish({
        headerHash: block.headerHash,
        payloadEnvelopeCbor: Buffer.from(block.payloadEnvelopeCbor),
      });
      expect(proof.daCommitment.length).toBe(40);
      expect(celestia.availabilityChallenge).toBeUndefined();

      const keeper = createWatcherReplayedLedger({
        verifiedHead: memoryVerifiedHead(),
        daReader: celestia,
        follower: {
          epoch: () => 0,
          headerAt: async (headerHash) =>
            headerHash === block.headerHash ? block.header : undefined,
          ledgerWindow: async () => ({ blocks: [], newestRoot: undefined }),
          confirmed: async () => ({
            state: {
              ...SDK.makeGenesisConfirmedState(1000n),
              headerHash: block.headerHash,
              utxoRoot: block.header.utxosRoot,
            },
            current: () => true,
          }),
          materialFor: async (payload) => ({
            blockTimeMs: Number(payload.block_body.header.endTime),
            replayUserEvent: () => Effect.die("the block has no user event"),
            verifyForcedSource: () =>
              Effect.die("the block has no forced order"),
          }),
          daBinding: async (headerHash) => {
            if (headerHash !== block.headerHash) {
              throw new Error(`unexpected headerHash ${headerHash}`);
            }
            return {
              daCommitment: proof.daCommitment.toString("hex"),
              availabilityChallenge: null,
            };
          },
          checkpointDurable: () => undefined,
          close: () => undefined,
        },
        l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
        store,
      });

      // Zero committee libp2p sources, zero availabilityAuthority: CelestiaDaBackend drives replay cleanly.
      const readiness = await keeper.advance(observation([]), []);
      expect(readiness).toEqual([]);
      const persisted = await store.at(block.header.utxosRoot);
      expect(persisted.root).toBe(block.header.utxosRoot);
    } finally {
      await server.close();
    }
  });
});
