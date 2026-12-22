/**
 * The public stack's user check: every few minutes one L2 self-transfer
 * through the public ingress, as a user would make it with `midgard-user`,
 * followed on `/tx-status` to `accepted` and then `committed`. What it found is
 * served as metrics; the alerts on them are in config/public-alert-rules.yml.
 */
import { createServer } from "node:http";

import {
  runAddress,
  runSend,
  type UserCliDeps,
  type UserNode,
} from "@al-ft/midgard-user-cli";

/** Left out of the transfer for its fee and a change output. */
const CHANGE_LOVELACE = 2_000_000n;
/** Between status reads: a commit takes minutes, an acceptance seconds. */
const ACCEPT_POLL_MS = 1_000;
const COMMIT_POLL_MS = 15_000;
const HELD: readonly string[] = ["accepted", "pending_commit", "committed"];

export type TransferCheckResult = {
  /** From the start of the check, before it reads the wallet. */
  acceptedSeconds?: number;
  committedSeconds?: number;
  /** Why the check failed; absent when the transfer was committed in time. */
  failure?: string;
};

/**
 * Sends the wallet's whole ADA balance to itself, less the change, so each
 * check spends the last one's outputs and the wallet never fragments.
 */
async function sendToSelf(
  options: { nodeEndpoint: string; walletSeedPhraseFile: string },
  node: UserNode,
  deps: UserCliDeps,
) {
  const { address } = await runAddress(
    { ...options, network: "Preprod" },
    deps,
  );
  const balance = (await node.utxosAt(address)).reduce(
    (sum, { assets }) => sum + (assets.lovelace ?? 0n),
    0n,
  );
  if (balance <= 2n * CHANGE_LOVELACE)
    throw new Error(
      `the check wallet ${address} holds ${balance} lovelace on L2; deposit at least 10 ADA to it`,
    );
  return runSend(
    {
      ...options,
      network: "Preprod",
      to: address,
      lovelace: (balance - CHANGE_LOVELACE).toString(),
    },
    deps,
  );
}

/** One check. It never throws, and ends within `timeoutMs`. */
export async function checkTransfer(
  options: {
    nodeEndpoint: string;
    walletSeedPhraseFile: string;
    timeoutMs: number;
  },
  deps: UserCliDeps,
): Promise<TransferCheckResult> {
  const { timeoutMs, ...wallet } = options;
  const started = deps.now();
  const seconds = () => (deps.now() - started) / 1_000;
  const result: TransferCheckResult = {};
  let waitingFor = "the submission";
  let ended = false;
  const follow = async () => {
    const node = await deps.connectNode(wallet.nodeEndpoint);
    const { txHash } = await sendToSelf(wallet, node, deps);
    waitingFor = `${txHash} to be accepted`;
    while (!ended) {
      // A user retries a failed status read; the check does until its deadline.
      const status = await node.txStatus(txHash).catch(() => "unreadable");
      if (ended) return;
      if (status === "rejected") throw new Error(`${txHash} was rejected`);
      if (HELD.includes(status) && result.acceptedSeconds === undefined) {
        result.acceptedSeconds = seconds();
        waitingFor = `${txHash} to be committed`;
      }
      if (status === "committed") {
        result.committedSeconds = seconds();
        return;
      }
      await deps.sleep(
        result.acceptedSeconds === undefined ? ACCEPT_POLL_MS : COMMIT_POLL_MS,
      );
    }
  };
  try {
    await Promise.race([
      follow(),
      deps.sleep(timeoutMs).then(() => {
        throw new Error(
          `gave up after ${timeoutMs / 1_000} s waiting for ${waitingFor}`,
        );
      }),
    ]);
  } catch (error) {
    result.failure = error instanceof Error ? error.message : String(error);
  } finally {
    ended = true;
  }
  return result;
}

/** Serves the last check's result and the failures in a row; before the first
 * check ends it has no samples. */
export function transferCheckMetrics() {
  const values = new Map<string, number>();
  let consecutiveFailures = 0;
  const server = createServer((request, response) => {
    if (request.url !== "/metrics") {
      response.writeHead(404).end();
      return;
    }
    response.writeHead(200, { "content-type": "text/plain; version=0.0.4" });
    response.end(
      [...values]
        .map(([name, value]) => `# TYPE ${name} gauge\n${name} ${value}\n`)
        .join(""),
    );
  });
  return {
    server,
    /** A stage the check did not reach keeps the time it last took. */
    record: (result: TransferCheckResult) => {
      consecutiveFailures =
        result.failure === undefined ? 0 : consecutiveFailures + 1;
      values.set(
        "midgard_transfer_check_consecutive_failures",
        consecutiveFailures,
      );
      if (result.acceptedSeconds !== undefined)
        values.set(
          "midgard_transfer_check_accepted_seconds",
          result.acceptedSeconds,
        );
      if (result.committedSeconds !== undefined)
        values.set(
          "midgard_transfer_check_committed_seconds",
          result.committedSeconds,
        );
    },
  };
}
