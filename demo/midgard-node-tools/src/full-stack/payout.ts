import { L1NodeTransport } from "@al-ft/l1-node-transport";

import { stackPaths } from "./deployment.js";
import { readJsonIfPresent } from "./journal.js";
import { hostL1Node } from "./native-ledger.js";
import {
  includedPayout,
  orderTokenQuery,
  payoutConclusion,
  payoutOutRef,
  type SettlementObservation,
} from "./payout-body.js";
import { poll, type StackProcesses } from "./process.js";

export async function settlementEvidence(
  processes: StackProcesses,
  kind: "deposit" | "withdrawal",
  eventId: string,
) {
  if (!/^[0-9a-f]+$/.test(eventId)) throw new Error("Noncanonical event ID");
  const manifest = (await readJsonIfPresent(
    stackPaths(processes).manifest,
  )) as {
    contracts: {
      depositMint: { scriptHash: string };
      withdrawalMint: { scriptHash: string };
    };
  };
  const orderPolicyId =
    kind === "deposit"
      ? manifest.contracts.depositMint.scriptHash
      : manifest.contracts.withdrawalMint.scriptHash;
  // Both deposit absorption and 1-tx direct withdrawal settlement are judged
  // from the follower's L1 facts: the transaction that burns the event's order
  // token, whoever sent it.
  const query = `SELECT json_build_object('orderToken', (${orderTokenQuery(orderPolicyId, eventId)}))`;
  return (await processes.compose(`settlement-${kind}-observation`, [
    "exec",
    "-T",
    "postgres",
    "psql",
    "-U",
    processes.env.POSTGRES_USER!,
    "-d",
    processes.env.POSTGRES_DB!,
    "-A",
    "-t",
    "-c",
    query,
  ])) as SettlementObservation;
}

/** One bounded read of the payout output reference at the local node's tip. */
async function queryPayoutOutput(
  processes: StackProcesses,
  outRef: { txHash: string; outputIndex: number },
) {
  const transport = new L1NodeTransport({
    ...hostL1Node(processes),
    requestTimeoutMs: 30_000,
    readyTimeoutMs: 30_000,
  });
  try {
    return await transport.query({
      query: "utxo_by_txin",
      txIns: [{ txId: outRef.txHash, index: outRef.outputIndex }],
    });
  } finally {
    await transport.close();
  }
}

/**
 * Waits until the withdrawal is directly settled on L1, by any operator or
 * user, with the exact beneficiary payout output. A provider that cannot
 * answer yet is waited out, never a failure; a retirement transaction that
 * does not carry the exact payout output is refused.
 */
export async function awaitExactPayout(
  processes: StackProcesses,
  eventId: string,
  address: string,
  assets: Record<string, string>,
) {
  return poll(
    "exact canonical withdrawal payout",
    processes.config.timeoutMs,
    async () => {
      const status = await settlementEvidence(processes, "withdrawal", eventId);
      const conclusion = payoutConclusion(status);
      if (conclusion === undefined) return undefined;
      const outRef = payoutOutRef(conclusion, address, assets);
      const answer = await queryPayoutOutput(processes, outRef).catch(
        () => undefined,
      );
      if (answer === undefined) return undefined;
      const output = includedPayout(outRef, answer);
      if (output === undefined) return undefined;
      return {
        eventId,
        txHash: conclusion.txHash,
        outputIndex: output.outputIndex,
        address,
        assets,
      };
    },
  );
}
