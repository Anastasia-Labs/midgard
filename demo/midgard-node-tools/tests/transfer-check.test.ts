/**
 * The public stack's user check against an in-process L2 node that judges the
 * transfer with the node's own validation. The first two cases catch a check
 * that builds a transfer the node refuses, fragments its wallet, or reports a
 * stage it did not see; the others catch one that hangs or reports success when
 * the transfer never lands.
 */
import { mkdtemp, rm, writeFile } from "node:fs/promises";
import type { AddressInfo } from "node:net";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import { defaultUserCliDeps, runAddress } from "@al-ft/midgard-user-cli";
import { entropyToMnemonic } from "bip39";
import { afterAll, beforeAll, describe, expect, it } from "vitest";

import {
  inProcessL2Node,
  l2Output,
} from "../../midgard-user-cli/tests/support/l2-node.js";
import { checkTransfer, transferCheckMetrics } from "../src/transfer-check.js";

let directory: string;
let wallet: { nodeEndpoint: string; walletSeedPhraseFile: string };
let address: string;
beforeAll(async () => {
  directory = await mkdtemp(join(tmpdir(), "midgard-transfer-check-"));
  wallet = {
    nodeEndpoint: "https://node.example.test",
    walletSeedPhraseFile: join(directory, "seed"),
  };
  await writeFile(
    wallet.walletSeedPhraseFile,
    entropyToMnemonic("40".repeat(16)),
    { mode: 0o600 },
  );
  ({ address } = await runAddress(
    { ...wallet, network: "Preprod" },
    defaultUserCliDeps(),
  ));
});
afterAll(() => rm(directory, { recursive: true, force: true }));

/**
 * A check over `holdings`, on a clock that only its polling moves. The node
 * answers each status read with the next of `statuses`, then the last again.
 */
async function check(holdings: bigint[], statuses: string[]) {
  const outputs = holdings.map((lovelace, index) =>
    l2Output(address, 0xa1 + index, lovelace),
  );
  const node = inProcessL2Node({
    hubOraclePolicyId: "ab".repeat(28),
    outputs,
    l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
  });
  let now = 0;
  let deadline: { at: number; pass: () => void } | undefined;
  const result = await checkTransfer(
    { ...wallet, timeoutMs: 60_000 },
    {
      ...defaultUserCliDeps(),
      env: {},
      now: () => now,
      // The first sleep is the deadline; every later one is a poll's.
      sleep: (ms) =>
        new Promise((resolve) => {
          if (deadline === undefined) {
            deadline = { at: ms, pass: resolve };
            return;
          }
          now += ms;
          if (now >= deadline.at) deadline.pass();
          setImmediate(resolve);
        }),
      connectL2: async () => node.provider,
      connectNode: async () => ({
        hubOraclePolicyId: async () => undefined,
        utxoByOutRef: async () => undefined,
        utxosAt: async () =>
          outputs.map(({ txHash, outputIndex, output }) => ({
            txHash,
            outputIndex,
            assets: output.assets,
          })),
        txStatus: async (txHash) => {
          const verdict = await node.provider.getTxStatus(txHash);
          if (verdict.kind !== "accepted") return verdict.kind;
          const status = statuses.length > 1 ? statuses.shift()! : statuses[0]!;
          if (status === "unreadable") throw new Error("connection reset");
          return status;
        },
      }),
    },
  );
  return { result, submitted: node.submitted() };
}

describe("the public stack's transfer check", () => {
  it("times a transfer the node accepts and commits, through failed reads", async () => {
    const { result, submitted } = await check(
      [10_000_000n],
      ["queued", "accepted", "unreadable", "pending_commit", "committed"],
    );
    expect(result).toEqual({ acceptedSeconds: 1, committedSeconds: 46 });
    expect(submitted).toHaveLength(1);
  });
  it("spends every output of its wallet, so the wallet never fragments", async () => {
    const holdings = [4_000_000n, 5_000_000n, 6_000_000n];
    const { result, submitted } = await check(holdings, ["committed"]);
    expect(result).toEqual({ acceptedSeconds: 0, committedSeconds: 0 });
    for (const [index] of holdings.entries())
      expect(submitted[0]).toContain((0xa1 + index).toString(16).repeat(32));
  });
  it.each([
    [
      "a transfer never committed",
      ["accepted"],
      { acceptedSeconds: 0, failure: /gave up after 60 s .* to be committed/ },
    ],
    [
      "a transfer never accepted",
      ["not_found"],
      { failure: /gave up after 60 s .* to be accepted/ },
    ],
    [
      "a transfer the node drops after accepting it",
      ["accepted", "rejected"],
      { acceptedSeconds: 0, failure: /was rejected/ },
    ],
  ])("fails on %s", async (_, statuses, { failure, ...times }) => {
    const { result } = await check([10_000_000n], statuses);
    expect(result).toEqual({
      ...times,
      failure: expect.stringMatching(failure),
    });
  });
  it("fails without submitting when its wallet is not funded", async () => {
    const { result, submitted } = await check([3_000_000n], ["committed"]);
    expect(result.failure).toContain(`${address} holds 3000000 lovelace`);
    expect(submitted).toEqual([]);
  });
  it("counts failures since the last success, and serves the times each stage last took", async () => {
    const metrics = transferCheckMetrics();
    await new Promise<void>((resolve) =>
      metrics.server.listen(0, "127.0.0.1", resolve),
    );
    const { port } = metrics.server.address() as AddressInfo;
    const samples = async () =>
      (await (await fetch(`http://127.0.0.1:${port}/metrics`)).text())
        .split("\n")
        .filter((line) => line !== "" && !line.startsWith("#"));
    try {
      expect(await samples()).toEqual([]);
      metrics.record({ failure: "gave up" });
      metrics.record({ acceptedSeconds: 2, committedSeconds: 40 });
      metrics.record({ failure: "gave up" });
      metrics.record({ acceptedSeconds: 3, failure: "gave up" });
      expect(await samples()).toEqual([
        "midgard_transfer_check_consecutive_failures 2",
        "midgard_transfer_check_accepted_seconds 3",
        "midgard_transfer_check_committed_seconds 40",
      ]);
    } finally {
      metrics.server.close();
    }
  });
});
