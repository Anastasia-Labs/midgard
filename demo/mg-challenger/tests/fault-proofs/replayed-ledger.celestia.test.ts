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
import { retainedPayloadReplaySource } from "@al-ft/midgard-fault-proofs/retained-payload-replay-source";
import { replayedLedgerChain } from "@al-ft/midgard-fault-proofs/test-support/replayed-ledger-chain";
import {
  fetchRetainedDaPayloadByHeaderHash,
  isRetainedDaPayloadUnavailableError,
} from "@al-ft/midgard-fault-proofs/transition-trace/fetch";
import { createWatcherDaReaderFromManifest } from "@al-ft/midgard-replica/da";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import { isClassificationMissHandled } from "../../src/fault-proofs/fault-decision-bridge.classification-miss.js";
import { failsDecisionPass } from "../../src/fault-proofs/fault-detector-isolation.js";
import { createWatcherReplayedLedger } from "../../src/fault-proofs/replayed-ledger.js";
import { observation } from "./fault-decision-bridge.observation.js";

describe("mg-challenger replayed ledger over modular celestia-v1 DA", () => {
  it("validates CELESTIA_RPC_TIMEOUT_MS strictly in createWatcherDaReaderFromManifest", () => {
    const namespaceHex = userNamespaceV0(Buffer.from("midgard1")).toString(
      "hex",
    );
    const da = {
      scheme: "celestia-v1" as const,
      namespaceHex,
      authorityKeyHash: "cc".repeat(28),
      maxBlobBytes: 1_800_000,
      envelopeEncoding: "zstd" as const,
      zstdLevel: 3,
    };
    for (const bad of ["0", "-5", "abc", "1.5"]) {
      expect(() =>
        createWatcherDaReaderFromManifest({
          da,
          deploymentIdentity: "c7".repeat(28),
          verifierScriptHash: "aa".repeat(28),
          env: {
            CELESTIA_RPC_URL: "http://127.0.0.1:26658",
            CELESTIA_RPC_TIMEOUT_MS: bad,
          },
        }),
      ).toThrow(/CELESTIA_RPC_TIMEOUT_MS/u);
    }
    const reader = createWatcherDaReaderFromManifest({
      da,
      deploymentIdentity: "c7".repeat(28),
      verifierScriptHash: "aa".repeat(28),
      env: {
        CELESTIA_RPC_URL: "http://127.0.0.1:26658",
        CELESTIA_RPC_TIMEOUT_MS: "15000",
      },
    });
    expect(reader?.scheme).toBe("celestia-v1");
  });

  it("advances and persists a confirmed block via CelestiaDaBackend, rejects commitment mismatch, and treats RPC outage as pending", async () => {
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

      let returnedCommitment = proof.daCommitment.toString("hex");
      const makeKeeper = (
        reader: CelestiaDaBackend,
        ledgerStore: ReturnType<typeof createLedgerStore>,
      ) =>
        createWatcherReplayedLedger({
          verifiedHead: memoryVerifiedHead(),
          daReader: reader,
          follower: {
            epoch: () => 0,
            protocolFees: async () => ({ minFeeA: 0n, minFeeB: 0n }),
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
            materialFor: async ({ header }) => ({
              blockTimeMs: Number(header.endTime),
              replayUserEvent: () => Effect.die("the block has no user event"),
              verifyForcedSource: () =>
                Effect.die("the block has no forced order"),
            }),
            daBinding: async (headerHash) => {
              if (headerHash !== block.headerHash) {
                throw new Error(`unexpected headerHash ${headerHash}`);
              }
              return {
                daCommitment: returnedCommitment,
                availabilityChallenge: null,
              };
            },
            checkpointDurable: () => undefined,
            close: () => undefined,
          },
          l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
          store: ledgerStore,
        });

      // 1. Happy path: advances and persists with zero committee sources, and
      //    passes `fetchRetainedDaPayloadByHeaderHash` provenance verification.
      const keeper = makeKeeper(celestia, store);
      const readiness = await keeper.advance(observation([]), []);
      expect(readiness).toEqual([]);
      const persisted = await store.at(block.header.utxosRoot);
      expect(persisted.root).toBe(block.header.utxosRoot);
      const replaySource = retainedPayloadReplaySource({
        daReader: celestia,
        availability: { binding: keeper.daBinding },
        sources: [],
      });
      const fetchedViaProvenance = await fetchRetainedDaPayloadByHeaderHash({
        headerHash: block.headerHash,
        sources: replaySource.sources,
      });
      expect(fetchedViaProvenance.provenance.sourceId).toMatch(
        /^da-reader:celestia-v1\/celestia:height=\d+$/u,
      );

      // 2. Wrong share commitment on-chain does not persist ledger (fails closed as pending/not_found).
      const store2 = createLedgerStore(createMemoryLedgerStorage());
      await store2.admit(chain.base, chain.baseRoot);
      const tamperedCommitment = Buffer.from(proof.daCommitment);
      tamperedCommitment[39]! ^= 0xff;
      returnedCommitment = tamperedCommitment.toString("hex");
      const keeper2 = makeKeeper(celestia, store2);
      const readiness2 = await keeper2.advance(observation([]), []);
      expect(readiness2).toEqual(
        expect.arrayContaining([
          expect.objectContaining({ reason: "replayed_ledger_source_pending" }),
        ]),
      );
      await expect(store2.at(block.header.utxosRoot)).rejects.toThrow();

      // 3. Transient Celestia RPC failure surfaces as pending readiness, never crashes.
      returnedCommitment = proof.daCommitment.toString("hex");
      const failingCelestia = new CelestiaDaBackend({
        deploymentIdentity: "c7".repeat(28),
        verifierScriptHash: "aa".repeat(28),
        namespace: userNamespaceV0(Buffer.from("midgard1")),
        rpc: new HttpCelestiaRpcAdapter({
          url: "http://127.0.0.1:26658",
          fetchImpl: async () => new Response("unavailable", { status: 503 }),
        }),
      });
      const keeper3 = makeKeeper(failingCelestia, store2);
      const readiness3 = await keeper3.advance(observation([]), []);
      expect(readiness3).toEqual(
        expect.arrayContaining([
          expect.objectContaining({ reason: "replayed_ledger_source_pending" }),
        ]),
      );
      await expect(store2.at(block.header.utxosRoot)).rejects.toThrow();

      // 4. Retryable Celestia DaError translates to RetainedDaPayloadUnavailableError(unreachable)
      //    so classification defers (pending_da) instead of blaming a detector or failing closed.
      const failingReplay = retainedPayloadReplaySource({
        daReader: failingCelestia,
        availability: { binding: keeper3.daBinding },
        sources: [],
      });
      const directErr = await failingReplay
        .payloadAt(block.headerHash)
        .catch((err: unknown) => err);
      expect(isRetainedDaPayloadUnavailableError(directErr)).toBe(true);
      expect((directErr as { availability?: string }).availability).toBe(
        "unreachable",
      );
      expect(isClassificationMissHandled(directErr)).toBe(true);
      expect(failsDecisionPass(directErr)).toBe(true);
      const sourceErr = await fetchRetainedDaPayloadByHeaderHash({
        headerHash: block.headerHash,
        sources: failingReplay.sources,
        retries: 1,
      }).catch((err: unknown) => err);
      expect(isRetainedDaPayloadUnavailableError(sourceErr)).toBe(true);
      expect((sourceErr as { availability?: string }).availability).toBe(
        "unreachable",
      );
    } finally {
      await server.close();
    }
  });
});
