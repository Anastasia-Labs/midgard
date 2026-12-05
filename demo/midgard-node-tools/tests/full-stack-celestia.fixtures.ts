import { generateKeyPairSync } from "node:crypto";
import {
  chmod,
  mkdir,
  mkdtemp,
  readFile,
  rm,
  symlink,
  writeFile,
} from "node:fs/promises";
import { createServer, type Server } from "node:http";
import type { AddressInfo } from "node:net";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { fileURLToPath } from "node:url";

import {
  DEPLOYMENT_MANIFEST_L1_FINALITY,
  type DeploymentManifest,
} from "@al-ft/midgard-core/deployment-manifest-identity";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { h28 } from "@al-ft/midgard-test-support/hex";
import { mintingPolicyToId, scriptFromNative } from "@lucid-evolution/lucid";
import { entropyToMnemonic } from "bip39";
import { Effect } from "effect";
import {
  buildFinalizedCelestiaTestManifest,
  makeBlockPayloadEnvelope,
  TEST_CELESTIA_AUTHORITY_KEY_HASH,
  TEST_DISPUTE_BOND_LOVELACE,
  TEST_NAMESPACE_HEX,
} from "mg-sequencer/tests/celestia-init-and-manifest.helpers";
import { loadRealCelestiaMidgardContractsForTest } from "mg-sequencer/tests/helpers/real-midgard-contracts";
import {
  buildFraudProofCatalogueDeploymentInfo,
  fraudProofsToIndexedValidators,
} from "mg-sequencer/transactions/initialization.atomic-protocol-init-reference-scripts-from-publications";

import {
  type CelestiaStackConfig,
  parseStackConfig,
} from "../src/full-stack/config.js";

const REPO_ROOT = fileURLToPath(new URL("../../..", import.meta.url));
const OPERATOR_COMPOSE = join(
  REPO_ROOT,
  "demo/mg-sequencer/scripts/operator-compose.mjs",
);
const EXAMPLE_WATCHER_TEMPLATE = join(
  REPO_ROOT,
  "demo/mg-challenger/watcher-process.example.json",
);
const BLUEPRINT_SOURCE = join(REPO_ROOT, "onchain/aiken/plutus.json");

const dirs: string[] = [];

export async function removeCelestiaStackFixtures(): Promise<void> {
  await Promise.all(
    dirs.splice(0).map((dir) => rm(dir, { recursive: true, force: true })),
  );
}

export async function writeTokenFile(
  path: string,
  token: string,
  mode = 0o600,
): Promise<string> {
  await writeFile(path, `${token}\n`, { mode });
  await chmod(path, mode);
  return path;
}

export async function celestiaConfigFixture(options?: {
  readonly writeUrl?: string;
  readonly readUrls?: string;
  readonly writeToken?: string;
  readonly readToken?: string;
}) {
  const dir = await mkdtemp(join(tmpdir(), "midgard-celestia-stack-"));
  dirs.push(dir);
  const nodeRoot = join(dir, "demo/mg-sequencer");
  await mkdir(join(nodeRoot, "scripts"), { recursive: true });
  await mkdir(join(nodeRoot, "deploymentInfo"), { recursive: true });
  await mkdir(join(dir, "onchain/aiken"), { recursive: true });
  await writeFile(
    join(nodeRoot, "scripts/operator-compose.sh"),
    "#!/bin/sh\nexit 0\n",
  );
  await writeFile(
    join(nodeRoot, "scripts/operator-compose.mjs"),
    `export { OPERATOR_HOST_PORTS } from ${JSON.stringify(OPERATOR_COMPOSE)};\n`,
  );
  await symlink(BLUEPRINT_SOURCE, join(dir, "onchain/aiken/plutus.json"));

  const sample = JSON.parse(
    await readFile(
      new URL(
        "../config/preprod-celestia-mocha-stack.example.json",
        import.meta.url,
      ),
      "utf8",
    ),
  ) as Record<string, any>;
  Object.assign(sample, {
    nodeRoot,
    envFile: join(nodeRoot, ".env"),
    runDirectory: join(dir, "run"),
    timeoutMs: 5_000,
  });
  const template = JSON.parse(await readFile(EXAMPLE_WATCHER_TEMPLATE, "utf8"));
  template.watcherConfig.l1.finality.depth =
    DEPLOYMENT_MANIFEST_L1_FINALITY.confirmationDepth;
  const processTemplate = join(dir, "watcher-process.json");
  await writeFile(processTemplate, JSON.stringify(template));

  Object.assign(sample.watcher, {
    processTemplate,
    releaseDirectory: join(dir, "release"),
    releaseInput: join(dir, "release-input.json"),
    configDirectory: join(dir, "run/watcher"),
    composeEnvFile: join(dir, "watcher.env"),
  });

  const watcherSecrets = {
    WATCHER_ROLLBACK_KEY_FILE: join(dir, "rollback-key"),
    WATCHER_PROVER_KEY_FILE: join(dir, "prover-key"),
  };
  for (const path of Object.values(watcherSecrets))
    await writeFile(path, "a".repeat(64), { mode: 0o600 });
  await writeFile(
    sample.watcher.composeEnvFile,
    [
      ...Object.entries(watcherSecrets).map(([k, v]) => `${k}=${v}`),
      `MIDGARD_L1_CONFIG_DIR=${join(dir, "l1-config")}`,
    ].join("\n"),
  );

  const signingKeyFile = join(dir, "signer.pem");
  await writeFile(
    signingKeyFile,
    generateKeyPairSync("ed25519").privateKey.export({
      format: "pem",
      type: "pkcs8",
    }),
    { mode: 0o600 },
  );
  await writeFile(
    sample.watcher.releaseInput,
    JSON.stringify({
      signingKeyFile,
      programCommitments: {},
      fundingProfiles: [],
    }),
  );

  const writeTokenFilePath = await writeTokenFile(
    join(dir, "celestia-write.token"),
    options?.writeToken ?? "mocha-write-token",
  );
  const readTokenFilePath = await writeTokenFile(
    join(dir, "celestia-read.token"),
    options?.readToken ?? "mocha-read-token",
  );

  const config = parseStackConfig(sample) as CelestiaStackConfig;
  const env: Record<string, string> = {
    NETWORK: "Preprod",
    MIDGARD_DEPLOYMENT_PROFILE: "preprod-testing",
    MIN_FEE_A: "10",
    MIN_FEE_B: "10",
    MIDGARD_POSTGRES_HOST_PORT: "25433",
    MIDGARD_DA_SCHEME: "celestia-v1",
    MIDGARD_CELESTIA_NAMESPACE: TEST_NAMESPACE_HEX,
    MIDGARD_CELESTIA_AUTHORITY_KEY_HASH: TEST_CELESTIA_AUTHORITY_KEY_HASH,
    MIDGARD_DISPUTE_BOND_LOVELACE: String(TEST_DISPUTE_BOND_LOVELACE),
    CELESTIA_RPC_URL: options?.writeUrl ?? "https://mocha-write.example:26658",
    CELESTIA_AUTH_TOKEN_FILE: writeTokenFilePath,
    CELESTIA_READ_URLS:
      options?.readUrls ??
      "https://mocha-read-1.example:26658,https://mocha-read-2.example:26658",
    CELESTIA_READ_AUTH_TOKEN_FILE: readTokenFilePath,
    CELESTIA_RPC_TIMEOUT_MS: "15000",
  };
  Object.values(config.wallets).forEach((wallet, index) => {
    env[wallet.seedEnv] = entropyToMnemonic(
      (index + 1).toString(16).padStart(32, "0"),
    );
  });

  const configPath = join(dir, "stack.json");
  const write = async () => {
    await writeFile(configPath, JSON.stringify(sample));
    await writeFile(
      config.envFile,
      Object.entries(env)
        .map(([k, v]) => `${k}=${v}`)
        .join("\n"),
    );
  };
  await write();
  return {
    dir,
    sample,
    config,
    configPath,
    env,
    watcherSecrets,
    writeTokenFilePath,
    readTokenFilePath,
    write,
  };
}

let cachedCelestiaManifest: DeploymentManifest | undefined;
export async function finalizedCelestiaManifest(): Promise<DeploymentManifest> {
  if (cachedCelestiaManifest) return cachedCelestiaManifest;
  const nonce = { txHash: "11".repeat(32), outputIndex: 0 };
  const authScript = scriptFromNative({
    type: "all",
    scripts: [
      { type: "sig", keyHash: "22".repeat(28) },
      { type: "before", slot: 1_000_000 },
    ],
  });
  const authPolicy: SDKStateQueue.ReferenceScriptAuthPolicy = {
    mintingScript: authScript,
    mintingScriptCBOR: authScript.script,
    policyId: mintingPolicyToId(authScript),
    expiresAtSlot: 1_000_000,
    expiresAtUnixTime: 1_900_000_000_000,
    timelockDurationMs: 600_000,
  };
  const contracts = await loadRealCelestiaMidgardContractsForTest(
    nonce,
    authPolicy,
  );
  const catalogue = await Effect.runPromise(
    buildFraudProofCatalogueDeploymentInfo(
      fraudProofsToIndexedValidators(contracts.fraudProofs),
    ),
  );
  cachedCelestiaManifest = await buildFinalizedCelestiaTestManifest({
    contracts,
    referenceScriptAuth: authPolicy,
    catalogue,
    refDeployAddr:
      "addr_test1qz2fxv2umyhttkxyxp8x0dlpdt3k6cwng5pxj3jhsydzer3jcu5d8ps7zex2k2xt3uqxgjqnnj83ws8lhrn648jjxtwq2ytjqp",
    nonceUtxo: nonce,
    initTxHash: "bb".repeat(32),
  });
  return cachedCelestiaManifest;
}

export function mockWatcherCompose(watcherSecrets: {
  readonly WATCHER_ROLLBACK_KEY_FILE: string;
  readonly WATCHER_PROVER_KEY_FILE: string;
}) {
  const mount = (source: string, target: string) => ({
    type: "bind",
    source,
    target,
  });
  return {
    services: {
      watcher: {
        image: "midgard-watcher:local",
        volumes: [
          mount("/c/p.json", "/etc/midgard/watcher-process.json"),
          mount("/c/r.json", "/etc/midgard/watcher-runtime.json"),
          mount("/c/b", "/etc/midgard/bundles"),
          mount("/l1/ipc", "/ipc"),
          mount("/l1/cfg", "/cardano-config"),
          mount(
            watcherSecrets.WATCHER_ROLLBACK_KEY_FILE,
            "/run/secrets/rollback_key",
          ),
          mount(
            watcherSecrets.WATCHER_PROVER_KEY_FILE,
            "/run/secrets/prover_key",
          ),
          mount("/dev/null", "/run/secrets/availability_key"),
        ],
      },
    },
    volumes: { "watcher-state": { name: "stale" } },
  };
}

export async function testBlockEnvelope() {
  const root = SDK.EMPTY_MERKLE_TREE_ROOT;
  const header: SDK.Header = {
    prevUtxosRoot: root,
    utxosRoot: root,
    withdrawalsRoot: root,
    forcedTransactionsRoot: root,
    transactionsRoot: root,
    depositsRoot: root,
    transitionTraceRoot: root,
    eventToStepRoot: root,
    withdrawalCount: 0n,
    forcedTransactionCount: 0n,
    l2TransactionCount: 0n,
    depositCount: 1n,
    totalEventCount: 1n,
    transitionStepCount: 1n,
    validationTraceCount: 0n,
    validationTracesRoot: root,
    startTime: 10n,
    endTime: 20n,
    blockSlot: 0n,
    expectedNetworkId: 0n,
    minFeeA: 10n,
    minFeeB: 10n,
    prevHeaderHash: h28(90),
    operatorVkey: h28(91),
    protocolVersion: 1n,
  };
  const headerHash = await Effect.runPromise(SDK.hashBlockHeader(header));
  const envelope = await makeBlockPayloadEnvelope(header, headerHash);
  return { headerHash, envelope };
}

export async function startMockStackReadinessServer(
  hubOraclePolicyId: string,
  isNodeStarted: () => boolean,
): Promise<{ readonly server: Server; readonly url: string }> {
  const server = createServer((req, res) => {
    if (req.url === "/readyz") {
      const started = isNodeStarted();
      res.statusCode = started ? 200 : 503;
      res.end(
        JSON.stringify(
          started
            ? { ready: true, reasons: [], settlement: { state: "waiting" } }
            : { ready: false },
        ),
      );
      return;
    }
    res.statusCode = req.url === "/v1/status" ? 200 : 404;
    res.end(
      JSON.stringify({
        liveness: "live",
        readiness: "ready",
        readinessReasons: [],
        hubOraclePolicyId,
        launchScope: { complete: true },
      }),
    );
  });
  await new Promise<void>((resolve) => server.listen(0, "127.0.0.1", resolve));
  return {
    server,
    url: `http://127.0.0.1:${(server.address() as AddressInfo).port}`,
  };
}
