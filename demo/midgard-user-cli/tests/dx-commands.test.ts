import { join } from "node:path";

import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import {
  CML,
  generateSeedPhrase,
  type UTxO,
  walletFromSeed,
} from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { type UserCliDeps } from "../src/deps.js";
import {
  createIntent,
  fileSubmissionStore,
  recordDirectory,
} from "../src/record-store.js";
import { runUserCli } from "../src/run.js";
import { inProcessL2Node, l2Output } from "./support/l2-node.js";
import { tempDirectory } from "./support/user-cli.js";

const SEED = generateSeedPhrase();
const PREPROD_WALLET = walletFromSeed(SEED, { network: "Preprod" });
const HUB_ORACLE = "11".repeat(28);

const makeDeps = (
  homeDir: string,
  overrides: Partial<UserCliDeps> = {},
): {
  readonly deps: UserCliDeps;
  readonly stdout: () => string;
  readonly stderr: () => string;
} => {
  const out: string[] = [];
  const err: string[] = [];
  const unreachable = async (): Promise<never> => {
    throw new Error("unreachable in dx-commands test");
  };
  return {
    deps: {
      env: { USER_SEED: SEED },
      stdout: (t) => out.push(t),
      stderr: (t) => err.push(t),
      homeDir,
      now: Date.now,
      sleep: async () => undefined,
      fetch: unreachable,
      openL1View: unreachable,
      connectNode: unreachable,
      connectL2: unreachable,
      ...overrides,
    },
    stdout: () => out.join(""),
    stderr: () => err.join(""),
  };
};

describe("midgard-user DX commands (config, unified balance, status --list)", () => {
  it("saves and applies user context defaults across commands via config init/show", async () => {
    const home = tempDirectory("dx-config-");
    const initRun = makeDeps(home);
    expect(
      await runUserCli(
        [
          "config",
          "init",
          "--network",
          "Preprod",
          "--wallet-seed-phrase-env",
          "USER_SEED",
          "--node-endpoint",
          "http://127.0.0.1:3001",
          "--json",
        ],
        initRun.deps,
      ),
    ).toBe(0);

    const showRun = makeDeps(home);
    expect(await runUserCli(["config", "show", "--json"], showRun.deps)).toBe(
      0,
    );
    const shown = JSON.parse(showRun.stdout()) as {
      context?: { network?: string; walletSeedPhraseEnv?: string };
    };
    expect(shown.context?.network).toBe("Preprod");
    expect(shown.context?.walletSeedPhraseEnv).toBe("USER_SEED");

    // `address` works with zero flags once context is saved.
    const addrRun = makeDeps(home);
    expect(await runUserCli(["address", "--json"], addrRun.deps)).toBe(0);
    const addrOut = JSON.parse(addrRun.stdout()) as { address: string };
    expect(addrOut.address).toBe(PREPROD_WALLET.address);
  });

  it("reads unified L1 + L2 balance as well as --l1-only and --l2-only", async () => {
    const home = tempDirectory("dx-balance-");
    const l2Node = inProcessL2Node({
      hubOraclePolicyId: HUB_ORACLE,
      outputs: [l2Output(PREPROD_WALLET.address, 1, 7_500_000n)],
      l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
    });
    const fakeL1Utxos: UTxO[] = [
      {
        txHash: "aa".repeat(32),
        outputIndex: 0,
        address: PREPROD_WALLET.address,
        assets: { lovelace: 12_000_000n },
      },
    ];
    const openL1View: UserCliDeps["openL1View"] = async () => ({
      lucid: {
        utxosAt: async () => fakeL1Utxos,
      } as never,
      indexedSlot: async () => 100,
    });

    // Unified L1 + L2
    const both = makeDeps(home, {
      connectL2: async () => l2Node.provider,
      openL1View,
    });
    expect(
      await runUserCli(
        [
          "balance",
          "--node-endpoint",
          "http://127.0.0.1:3001",
          "--l1",
          "blockfrost",
          "--blockfrost-project-id",
          "proj",
          "--wallet-seed-phrase-env",
          "USER_SEED",
          "--json",
        ],
        both.deps,
      ),
    ).toBe(0);
    const bothJson = JSON.parse(both.stdout()) as {
      totalLovelace: string;
      l1?: { totalLovelace: string };
    };
    expect(bothJson.totalLovelace).toBe("7500000");
    expect(bothJson.l1?.totalLovelace).toBe("12000000");

    // --l1-only without --node-endpoint
    const l1Only = makeDeps(home, { openL1View });
    expect(
      await runUserCli(
        [
          "balance",
          "--l1-only",
          "--network",
          "Preprod",
          "--l1",
          "blockfrost",
          "--blockfrost-project-id",
          "proj",
          "--wallet-seed-phrase-env",
          "USER_SEED",
          "--json",
        ],
        l1Only.deps,
      ),
    ).toBe(0);
    const l1Json = JSON.parse(l1Only.stdout()) as {
      totalLovelace: string;
      l1?: { totalLovelace: string };
    };
    expect(l1Json.totalLovelace).toBe("0");
    expect(l1Json.l1?.totalLovelace).toBe("12000000");
  });

  it("lists locally recorded submissions offline via status --list", async () => {
    const home = tempDirectory("dx-status-list-");
    const recordDir = join(home, "records");
    const subDir = recordDirectory(
      recordDir,
      HUB_ORACLE,
      "Deposit",
      "dep-alpha",
    );
    await createIntent(subDir, {
      version: 1,
      kind: "Deposit",
      submissionId: "dep-alpha",
      hubOraclePolicyId: HUB_ORACLE,
      walletAddress: PREPROD_WALLET.address,
      intentHash: "ff".repeat(32),
      intent: { l2Address: PREPROD_WALLET.address, lovelace: "5000000" },
    });
    const inputs = CML.TransactionInputList.new();
    inputs.add(
      CML.TransactionInput.new(
        CML.TransactionHash.from_hex("34".repeat(32)),
        0n,
      ),
    );
    const body = CML.TransactionBody.new(
      inputs,
      CML.TransactionOutputList.new(),
      0n,
    );
    body.set_ttl(500n);
    const tx = CML.Transaction.new(body, CML.TransactionWitnessSet.new(), true);
    const txHash = CML.hash_transaction(body).to_hex();
    const store = fileSubmissionStore(subDir);
    await store.append({
      attempt: 1,
      phase: "Admission",
      nonce: { txHash: "34".repeat(32), outputIndex: 0 },
      publication: null,
      signedTxCbor: tx.to_cbor_hex(),
      txHash,
      ttlSlot: 500,
    });

    const run = makeDeps(home);
    const listCode = await runUserCli(
      ["status", "--list", "--record-dir", recordDir, "--json"],
      run.deps,
    );
    expect(run.stderr()).toBe("");
    expect(listCode).toBe(0);
    const parsed = JSON.parse(run.stdout()) as {
      submissions: {
        submissionId: string;
        kind: string;
        attemptCount: number;
        latestTxHash?: string;
      }[];
    };
    expect(parsed.submissions).toHaveLength(1);
    expect(parsed.submissions[0]?.submissionId).toBe("dep-alpha");
    expect(parsed.submissions[0]?.kind).toBe("Deposit");
    expect(parsed.submissions[0]?.attemptCount).toBe(1);
    expect(parsed.submissions[0]?.latestTxHash).toBe(txHash);
  });

  it("honors MIDGARD_READ_URL, NETWORK, and MIDGARD_DEPLOYMENT_MANIFEST with or without saved context", async () => {
    const home = tempDirectory("dx-env-");
    const contextPath = join(home, "ctx.json");
    const l2Node = inProcessL2Node({
      hubOraclePolicyId: HUB_ORACLE,
      outputs: [l2Output(PREPROD_WALLET.address, 1, 5_000_000n)],
      l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
    });

    // Save a context pointing elsewhere, then override via env vars.
    const initRun = makeDeps(home);
    expect(
      await runUserCli(
        [
          "config",
          "init",
          "--context",
          contextPath,
          "--node-endpoint",
          "http://127.0.0.1:9999",
          "--network",
          "Mainnet",
        ],
        initRun.deps,
      ),
    ).toBe(0);

    // 1. NETWORK env overrides saved context for `address` when no manifest is given.
    const addrRun = makeDeps(home, {
      env: { USER_SEED: SEED, NETWORK: "Preprod" },
    });
    expect(
      await runUserCli(
        [
          "address",
          "--context",
          contextPath,
          "--wallet-seed-phrase-env",
          "USER_SEED",
          "--json",
        ],
        addrRun.deps,
      ),
    ).toBe(0);
    expect((JSON.parse(addrRun.stdout()) as { network: string }).network).toBe(
      "Preprod",
    );

    // 2. MIDGARD_READ_URL overrides saved context and satisfies `balance` without --node-endpoint.
    let connectedEndpoint = "";
    const readRun = makeDeps(home, {
      env: {
        USER_SEED: SEED,
        MIDGARD_READ_URL: "http://127.0.0.1:3002",
        NETWORK: "Preprod",
      },
      connectL2: async (endpoint) => {
        connectedEndpoint = endpoint;
        return l2Node.provider;
      },
    });
    expect(
      await runUserCli(
        [
          "balance",
          "--context",
          contextPath,
          "--wallet-seed-phrase-env",
          "USER_SEED",
          "--json",
        ],
        readRun.deps,
      ),
    ).toBe(0);
    expect(connectedEndpoint).toBe("http://127.0.0.1:3002");
    expect(
      (JSON.parse(readRun.stdout()) as { totalLovelace: string }).totalLovelace,
    ).toBe("5000000");

    // 3. MIDGARD_DEPLOYMENT_MANIFEST is actually loaded in `balance` (fails closed on missing file instead of bypassing).
    const manifestRun = makeDeps(home, {
      env: {
        USER_SEED: SEED,
        MIDGARD_READ_URL: "http://127.0.0.1:3002",
        MIDGARD_DEPLOYMENT_MANIFEST: join(home, "nonexistent-manifest.json"),
      },
      connectL2: async () => l2Node.provider,
    });
    expect(
      await runUserCli(
        [
          "balance",
          "--context",
          contextPath,
          "--wallet-seed-phrase-env",
          "USER_SEED",
        ],
        manifestRun.deps,
      ),
    ).toBe(1);
    expect(manifestRun.stderr()).toMatch(/nonexistent-manifest\.json/u);
  });
});
