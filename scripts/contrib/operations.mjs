import { existsSync, mkdirSync, realpathSync } from "node:fs";
import { homedir } from "node:os";
import { resolve } from "node:path";
import { createServer } from "node:net";

import { runDirectory } from "./build.mjs";
import {
  atomicJson,
  inputIdentity,
  packageByName,
  outputIdentity,
  sha256,
} from "./files.mjs";
import { runProcess } from "./process.mjs";
import { writeReceipt } from "./receipts.mjs";
import { withResource } from "./resources.mjs";

export const devnetPlan = (root, runId) => {
  if (!/^[a-z0-9][a-z0-9-]{0,47}$/u.test(runId ?? ""))
    throw new Error(
      "--run-id must be a lowercase identifier of 1..48 characters",
    );
  const identity = sha256(`${realpathSync(root)}:${runId}`).slice(0, 8);
  const base = 20000 + 8 * (Number.parseInt(identity, 16) % 5000);
  return {
    schema: "midgard-devnet-allocation/v1",
    root: realpathSync(root),
    runId,
    identity,
    env: {
      MIDGARD_ISOLATED_CHAIN_RUN_ID: `${identity}-${runId}`,
      MIDGARD_ISOLATED_CHAIN_OGMIOS_PORT: String(base),
      MIDGARD_ISOLATED_CHAIN_KUPO_PORT: String(base + 1),
      MIDGARD_ISOLATED_CHAIN_POSTGRES_PORT: String(base + 2),
    },
    scope: "isolated-chain generator only; no deployment or bootstrap",
  };
};

const portAvailable = (port) =>
  new Promise((done, reject) => {
    const server = createServer();
    server.once("error", (error) =>
      reject(
        new Error(
          `port ${port} is unavailable: ${error.code}; choose another run id and inspect its allocation`,
        ),
      ),
    );
    server.listen(port, "127.0.0.1", () => server.close(done));
  });

export const withPorts = async (
  ports,
  action,
  { signal, env = process.env } = {},
) => {
  const unique = [...new Set(ports)].sort((a, b) => a - b);
  if (
    unique.length !== ports.length ||
    unique.some(
      (port) =>
        !Number.isSafeInteger(port) ||
        port < 1024 ||
        port > 65535 ||
        port === 5433 ||
        port === 55433,
    )
  )
    throw new Error(
      "ports must be distinct nonprivileged host ports, excluding shared test/acceptance databases",
    );
  const acquire = (index, ownedEnv) =>
    index === unique.length
      ? action(ownedEnv)
      : withResource(
          `host-port:${unique[index]}`,
          async (portEnv) => {
            await portAvailable(unique[index]);
            return acquire(index + 1, portEnv);
          },
          { signal, env: ownedEnv },
        );
  return acquire(0, env);
};

export const generateDevnet = async (
  root,
  runId,
  { signal, env = process.env } = {},
) => {
  const plan = devnetPlan(root, runId);
  const {
    MIDGARD_ISOLATED_CHAIN_OGMIOS_PORT,
    MIDGARD_ISOLATED_CHAIN_KUPO_PORT,
    MIDGARD_ISOLATED_CHAIN_POSTGRES_PORT,
  } = plan.env;
  const ports = [
    MIDGARD_ISOLATED_CHAIN_OGMIOS_PORT,
    MIDGARD_ISOLATED_CHAIN_KUPO_PORT,
    MIDGARD_ISOLATED_CHAIN_POSTGRES_PORT,
  ].map(Number);
  // The run's assets outlive the contributor run registry, which purges old
  // runs; the receipt and log stay in the registry.
  const devnetRoot = resolve(env.HOME ?? homedir(), ".midgard-devnet");
  const devnetDirectory = resolve(
    devnetRoot,
    plan.env.MIDGARD_ISOLATED_CHAIN_RUN_ID,
  );
  if (existsSync(devnetDirectory))
    throw new Error(
      `devnet run directory ${devnetDirectory} already exists; choose another --run-id or remove it`,
    );
  const pkg = packageByName(root, "midgard-node-tools");
  return withPorts(
    ports,
    async (ownedEnv) => {
      const directory = runDirectory();
      mkdirSync(devnetRoot, { recursive: true });
      const allocation = {
        ...plan,
        env: {
          ...plan.env,
          MIDGARD_ISOLATED_CHAIN_RUN_DIR: devnetDirectory,
        },
      };
      const allocationPath = resolve(directory, "allocation.json");
      atomicJson(allocationPath, allocation);
      const before = inputIdentity(root, pkg.name);
      const step = await runProcess({
        argv: [
          "bash",
          "demo/midgard-node-tools/devnet/isolated-chain/scripts/generate.sh",
        ],
        cwd: root,
        env: { ...ownedEnv, ...allocation.env },
        signal,
        logPath: resolve(directory, "generate.log"),
      });
      const receipt = writeReceipt({
        root,
        pkg,
        directory,
        kind: "devnet-generation",
        before,
        after: inputIdentity(root, pkg.name),
        steps: [step],
      });
      receipt.allocation = allocation;
      receipt.evidenceFiles = [
        {
          path: allocationPath,
          sha256: sha256(JSON.stringify(allocation, null, 2) + "\n"),
        },
      ];
      if (receipt.exitCode === 0) {
        const outputs = outputIdentity(
          devnetRoot,
          plan.env.MIDGARD_ISOLATED_CHAIN_RUN_ID,
        );
        if (!Object.keys(outputs.files).length) {
          receipt.status = "failed";
          receipt.exitCode = 1;
          receipt.reason = "devnet generator produced no assets";
        } else
          receipt.retainedArtifacts = [
            {
              name: "devnet-assets",
              root: devnetRoot,
              directory: plan.env.MIDGARD_ISOLATED_CHAIN_RUN_ID,
              outputs,
            },
          ];
      }
      atomicJson(receipt.path, receipt);
      return receipt;
    },
    { signal, env },
  );
};
