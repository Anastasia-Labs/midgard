/** Shared fakes for the devnet journey tests: a deployment, a CLI and HTTP. */
import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { generateMnemonic } from "bip39";

import type { DeployContext } from "../src/devnet-stack/deploy.js";
import type { ExecResult } from "../src/devnet-stack/exec.js";
import {
  type CliRequest,
  Journey,
  type JourneyOptions,
} from "../src/devnet-stack/journey.js";
import type { HubOracleOneShot } from "../src/devnet-stack/node-env.js";

const dirs: string[] = [];
/** Removes every fake deployment directory; run after each test. */
export const removeFakeContexts = () => {
  for (const dir of dirs.splice(0))
    rmSync(dir, { recursive: true, force: true });
};

export const seeds = {
  operator: generateMnemonic(256),
  userA: generateMnemonic(256),
  userB: generateMnemonic(256),
  userC: generateMnemonic(256),
};

/** Synthetic deployment with a complete, valid service-port inventory. */
export const fakeContext = () => {
  const dir = mkdtempSync(join(tmpdir(), "devnet-journey-"));
  dirs.push(dir);
  return {
    layout: { state: dir, journeyDir: join(dir, "journey"), nodeRoot: dir },
    run: {
      runId: "run1",
      composeProject: "synthetic-journey",
      networkMagic: 42,
      ogmiosPort: 2337,
      kupoPort: 1442,
      postgresPort: 5432,
      postgresUser: "unused",
      postgresPassword: "unused-synthetic",
      postgresDatabase: "unused",
      cardanoImage: "unused",
      postgresImage: "unused",
      portOffset: 0,
    },
    identities: { seeds },
  } as unknown as DeployContext;
};

let transcripts = 0;
export const exited = (code: number, stdout: unknown = ""): ExecResult => ({
  code,
  signal: null,
  stdout:
    typeof stdout === "string"
      ? stdout
      : `log line\n${JSON.stringify(stdout)}\n`,
  stderr: code === 0 ? "" : "boom",
  log: `/transcripts/${(transcripts += 1)}.log`,
});

export type Respond = (request: CliRequest) => ExecResult | Promise<ExecResult>;

/** A CLI runner that answers from a queue and records every request. */
export const scriptedCli = (...responses: Respond[]) => {
  const calls: CliRequest[] = [];
  const runCli = async (request: CliRequest) => {
    calls.push(request);
    const respond = responses.shift();
    if (respond === undefined)
      throw new Error(`unexpected CLI call ${request.label}`);
    return respond(request);
  };
  return { calls, runCli };
};

/** Never answers: the journey process dies while the command runs. */
export const crash: Respond = () => new Promise<ExecResult>(() => {});

export const json = (status: number, body: unknown) =>
  new Response(typeof body === "string" ? body : JSON.stringify(body), {
    status,
  });

export const makeJourney = (
  context: DeployContext,
  options: JourneyOptions = {},
) => {
  const logs: string[] = [];
  const journey = new Journey(context, {} as HubOracleOneShot, [], {
    sleep: async () => {},
    pollMs: 0,
    retryInitialMs: 1,
    retryMaxMs: 2,
    log: (message) => logs.push(message),
    ...options,
  });
  return { journey, logs };
};

export const flush = () => new Promise((resolve) => setTimeout(resolve, 20));

export const argAfter = (request: CliRequest, flag: string) =>
  request.args[request.args.indexOf(flag) + 1];

export const idle = {
  pendingPool: { txs: "0" },
  localResidue: { mempoolTxCount: "0", processedMempoolTxCount: "0" },
  stateQueue: { queueLength: 0, unconfirmedSubmittedBlockTxHash: null },
  pendingBlockFinalizations: { oldestActive: null },
  settlement: {
    state: "waiting",
    inFlightTxs: "0",
    readyWithdrawals: "0",
    readyDeposits: "0",
  },
};

export const utxosResponse = (lovelace: bigint) => ({
  utxos: [
    {
      txHash: "aa".repeat(32),
      outputIndex: 0,
      assets: { lovelace: lovelace.toString() },
    },
  ],
});
