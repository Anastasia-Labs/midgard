import { mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import { DEPLOYMENT_PROFILES } from "@al-ft/midgard-core/deployment-profile";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import {
  ALICE_ADDR_BYTES,
  buildTestBlock,
} from "@al-ft/midgard-replica/tests/test-block-builder";
import * as SDK from "@al-ft/midgard-sdk/core";
import { afterEach, describe, expect, it } from "vitest";

import { buildMgNodeConfigFromManifest } from "../src/manifest-config.js";
import { startMgNodeRuntime } from "../src/runtime.js";
import {
  ALICE_ADDR,
  HUB_ORACLE_POLICY_ID,
  makeOutRef,
  MutableTestChainSource,
} from "./support/chain-fixture.js";

const dirs: string[] = [];
const scratch = (prefix: string) => {
  const dir = mkdtempSync(join(tmpdir(), prefix));
  dirs.push(dir);
  return dir;
};
afterEach(() => {
  for (const dir of dirs.splice(0)) {
    rmSync(dir, { recursive: true, force: true });
  }
});

const hash28 = (fill: string) => fill.repeat(28);
const sampleContracts = (withCommittee: boolean) => ({
  hubOracleMint: { scriptHash: hash28("01") },
  stateQueueSpend: { scriptHash: hash28("02") },
  protocolParamsMint: { scriptHash: hash28("13") },
  stateQueueMint: { scriptHash: hash28("03") },
  correctionLockSpend: { scriptHash: hash28("04") },
  fraudProofSpend: { scriptHash: hash28("05") },
  fraudProofMint: { scriptHash: hash28("06") },
  referenceScriptAuthMint: { scriptHash: hash28("07") },
  daVerifierWithdraw: { scriptHash: hash28("08") },
  schedulerMint: { scriptHash: hash28("09") },
  depositMint: { scriptHash: hash28("0a") },
  depositSpend: { scriptHash: hash28("0b") },
  depositHistoryRetentionSpend: { scriptHash: hash28("0c") },
  depositHistoryRetirementWithdraw: { scriptHash: hash28("0d") },
  withdrawalMint: { scriptHash: hash28("0e") },
  withdrawalSpend: { scriptHash: hash28("0f") },
  withdrawalHistoryRetentionSpend: { scriptHash: hash28("10") },
  withdrawalHistoryRetirementWithdraw: { scriptHash: hash28("11") },
  txOrderMint: { scriptHash: hash28("12") },
  txOrderSpend: { scriptHash: hash28("13") },
  ...(withCommittee
    ? {
        availabilityChallengeSpend: { scriptHash: hash28("14") },
        availabilityChallengeMint: { scriptHash: hash28("15") },
        daBondPoolSpend: { scriptHash: hash28("16") },
        daBondPoolMint: { scriptHash: hash28("17") },
      }
    : {}),
});

describe("buildMgNodeConfigFromManifest", () => {
  it("derives committee-v1 mg-node config from deployment manifest, DA manifest, and Shelley genesis", () => {
    const dir = scratch("mg-node-manifest-");
    const manifestPath = join(dir, "contract-deployment-info.json");
    const daManifestPath = join(dir, "da-manifest.json");
    const shelleyPath = join(dir, "shelley-genesis.json");
    const nodeConfigPath = join(dir, "config.json");

    writeFileSync(shelleyPath, JSON.stringify({ networkMagic: 42 }));
    writeFileSync(
      nodeConfigPath,
      JSON.stringify({
        Configuration: {
          Protocol: { ShelleyGenesisFile: "shelley-genesis.json" },
        },
      }),
    );
    writeFileSync(
      daManifestPath,
      JSON.stringify({
        public_retained_da: {
          peer_id: "12D3KooWExample",
          announce_multiaddrs: ["/ip4/127.0.0.1/tcp/7100/p2p/12D3KooWExample"],
        },
      }),
    );
    writeFileSync(
      manifestPath,
      JSON.stringify({
        network: "Custom",
        deploymentProfile: DEPLOYMENT_PROFILES["local-devnet-testing"],
        artifacts: { blueprintHash: "cc".repeat(32) },
        hubOracleOneShot: { txHash: "dd".repeat(32), outputIndex: 1 },
        contracts: sampleContracts(true),
        l1SlotConfig: {
          zeroTime: 1_700_000_000_000,
          zeroSlot: 0,
          slotLength: 1000,
        },
        l1Finality: { confirmationDepth: 6, automaticRecoveryMaxDepth: 120 },
        da: {
          scheme: "committee-v1",
          committee: { threshold: 2, members: [] },
        },
      }),
    );

    const cfg = buildMgNodeConfigFromManifest({
      manifestPath,
      daManifestPath,
      snapshotPeers: ["/dns4/midgard-node/tcp/39002/p2p/12D3KooWOperator"],
      nodeSocketPath: "/tmp/node.socket",
      nodeConfigPath,
      transportBinaryPath: "/usr/local/bin/l1-node-transport",
      l1Origin: `12.${"ee".repeat(32)}`,
      env: {},
    });

    expect(cfg.retention?.maximumAdmissionRangeMs).toBe(
      DEPLOYMENT_PROFILES["local-devnet-testing"].timing
        .max_event_validity_range_ms,
    );
    expect(cfg.network).toBe("Custom");
    expect(cfg.node.networkMagic).toBe(42);
    expect(cfg.releaseDepth).toBe(6);
    expect(cfg.automaticRecoveryMaxDepth).toBe(120);
    expect(cfg.origin).toEqual({
      slot: 12,
      hash: "ee".repeat(32),
      hubOracleOneShotTxHash: "dd".repeat(32),
      hubOracleOneShotIndex: 1,
    });
    expect(cfg.daPeers).toEqual([
      {
        identity: "public-retained-da",
        peerId: "12D3KooWExample",
        multiaddr: "/ip4/127.0.0.1/tcp/7100/p2p/12D3KooWExample",
      },
    ]);
    expect(cfg.snapshotPeers).toEqual([
      {
        identity: "12D3KooWOperator",
        peerId: "12D3KooWOperator",
        multiaddr: "/dns4/midgard-node/tcp/39002/p2p/12D3KooWOperator",
      },
    ]);
    expect(cfg.eventProjection?.lists).toHaveLength(2);
  });

  it("derives celestia-v1 config using env RPC URL and token file", () => {
    const dir = scratch("mg-node-celestia-");
    const manifestPath = join(dir, "contract-deployment-info.json");
    const tokenPath = join(dir, "celestia.token");
    writeFileSync(tokenPath, "secret-jwt-token\n");
    writeFileSync(
      manifestPath,
      JSON.stringify({
        network: "Preprod",
        artifacts: { blueprintHash: "aa".repeat(32) },
        hubOracleOneShot: { txHash: "bb".repeat(32), outputIndex: 0 },
        contracts: sampleContracts(false),
        l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
        da: {
          scheme: "celestia-v1",
          namespaceHex: "00".repeat(29),
          authorityKeyHash: "cc".repeat(28),
          maxBlobBytes: 1_900_000,
          blobEncodingVersion: 1,
        },
      }),
    );

    const cfg = buildMgNodeConfigFromManifest({
      manifestPath,
      nodeSocketPath: "/tmp/node.socket",
      transportBinaryPath: "/usr/local/bin/l1-node-transport",
      env: {
        CELESTIA_RPC_URL: "http://127.0.0.1:26658",
        CELESTIA_AUTH_TOKEN_FILE: tokenPath,
      },
    });

    expect(cfg.node.networkMagic).toBe(1);
    expect(cfg.da?.scheme).toBe("celestia-v1");
    expect(cfg.celestiaRpcUrl).toBe("http://127.0.0.1:26658");
    expect(cfg.celestiaAuthToken).toBe("secret-jwt-token");
  });
});

describe("mg-node ?head=final fail-closed guard and persisted restart hydration", () => {
  it("returns 409 on ?head=final until finalized and hydrates persisted state on restart", async () => {
    const dir = scratch("mg-node-final-");
    const dataDir = join(dir, "node-data");
    const depTx = "d1".repeat(32);
    const depRef = makeOutRef(depTx, 0);
    const b1 = await buildTestBlock({
      prevHeaderHash: SDK.GENESIS_HEADER_HASH,
      preLedger: new Map(),
      endTime: 10_000n,
      actions: [
        {
          kind: "deposit",
          outRef: depRef,
          txHashHex: depTx,
          outputIndex: 0,
          addressBytes: ALICE_ADDR_BYTES,
        },
      ],
    });

    const chain = new MutableTestChainSource();
    chain.addBlock(b1);
    // Start with b1 already in the local ledger store and adopted as an
    // unfinalized ("merged", isFinal: false) confirmed anchor — e.g. right
    // after snapshot bootstrap before L1 reaches releaseDepth.
    chain.setCanonical({
      tipHeight: 100,
      tipSlot: 1_000,
      confirmed: {
        headerHash: b1.headerHash,
        utxosRoot: b1.header.utxosRoot,
        endTimeMs: 10_000n,
        isFinal: false,
      },
      queue: [],
    });

    const runtime1 = await startMgNodeRuntime({
      dataDir,
      source: chain.source(),
      l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
      protocolInfo: {
        hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
        network: "Preprod",
        protocolFees: async () => ({ minFeeA: 0n, minFeeB: 0n }),
        maxSubmitTxCborBytes: MIDGARD_CONSENSUS_LIMITS.maxTxCanonicalCborBytes,
      },
      http: { host: "127.0.0.1", port: 0 },
    });
    try {
      // Seed the ledger store with b1's post-state so adoptConfirmedAnchor
      // adopts b1 directly at headLevel="merged" (no finalized anchor yet).
      await runtime1.ledger.store.admit(
        [...b1.postLedger.entries()].map(([outRefHex, output]) => ({
          outRef: Buffer.from(outRefHex, "hex"),
          output,
        })),
        b1.header.utxosRoot,
      );
      await runtime1.sync();

      const baseUrl1 = `http://127.0.0.1:${runtime1.httpAddress!.port}`;
      const unfinalized = await fetch(
        `${baseUrl1}/utxos?address=${encodeURIComponent(ALICE_ADDR)}&head=final`,
      );
      expect(unfinalized.status).toBe(409);

      const merged = await fetch(
        `${baseUrl1}/utxos?address=${encodeURIComponent(ALICE_ADDR)}&head=merged`,
      );
      expect(merged.status).toBe(200);
      const mergedBody = (await merged.json()) as { utxos: unknown[] };
      expect(mergedBody.utxos).toHaveLength(1);

      chain.setCanonical({
        tipHeight: 150,
        tipSlot: 1_500,
        confirmed: {
          headerHash: b1.headerHash,
          utxosRoot: b1.header.utxosRoot,
          endTimeMs: 10_000n,
          isFinal: true,
        },
        queue: [],
      });
      await runtime1.sync();

      const finalized = await fetch(
        `${baseUrl1}/utxos?address=${encodeURIComponent(ALICE_ADDR)}&head=final`,
      );
      expect(finalized.status).toBe(200);
      const finalizedBody = (await finalized.json()) as { utxos: unknown[] };
      expect(finalizedBody.utxos).toHaveLength(1);
    } finally {
      await runtime1.close();
    }

    // Restart against the same SQLite dataDir WITHOUT polling L1 yet:
    // persisted finalized head must already be hydrated and queryable.
    const runtime2 = await startMgNodeRuntime({
      dataDir,
      source: chain.source(),
      l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
      protocolInfo: {
        hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
        network: "Preprod",
        protocolFees: async () => ({ minFeeA: 0n, minFeeB: 0n }),
        maxSubmitTxCborBytes: MIDGARD_CONSENSUS_LIMITS.maxTxCanonicalCborBytes,
      },
      http: { host: "127.0.0.1", port: 0 },
    });
    try {
      const baseUrl2 = `http://127.0.0.1:${runtime2.httpAddress!.port}`;
      const restarted = await fetch(
        `${baseUrl2}/utxos?address=${encodeURIComponent(ALICE_ADDR)}&head=final`,
      );
      expect(restarted.status).toBe(200);
      const body = (await restarted.json()) as { utxos: unknown[] };
      expect(body.utxos).toHaveLength(1);
    } finally {
      await runtime2.close();
    }
  });
});
