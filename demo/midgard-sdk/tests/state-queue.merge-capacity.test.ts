import { Effect } from "effect";
import { expect, it } from "vitest";

import {
  buildMergeToConfirmedStateTxProgram,
  buildMmrAppendWitness,
  computeMmrRoot,
  CORRECTION_LOCK_ASSET_NAME,
  fetchFeeAccountNodesProgram,
  fetchSortedStateQueueUTxOsProgram,
  findFeeAccountNodeByOperator,
  getConfirmedStateFromStateQueueDatum,
  hashBlockHeader,
  type Header,
  MATURITY_DURATION_MS,
  type MidgardValidators,
  PRODUCER_MERGE_PRIORITY_DURATION_MS,
  resolveMergeFeeCreditPlan,
  STATE_QUEUE_ROOT_ASSET_NAME,
  type StateQueueUTxO,
} from "../src/index.js";
import { makeHeader, openHarness } from "./state-queue.merge-harness.js";
import { submitCommitHeaderTx } from "./state-queue.submit-commit-header-tx.js";
import { checkBudget } from "./support/protocol-parameters.js";

type Harness = Awaited<ReturnType<typeof openHarness>>;

const publishReferences = async ({ lucidOp, contracts }: Harness) => {
  const address = await lucidOp.wallet().address();
  let tx = lucidOp.newTx();
  for (const script of [
    contracts.stateQueue.spendingScript,
    contracts.stateQueue.mintingScript,
    contracts.feeAccounts.spendingScript,
    contracts.feeAccounts.mintingScript,
  ]) {
    tx = tx.pay.ToAddressWithData(
      address,
      undefined,
      { lovelace: 100_000_000n },
      script,
    );
  }
  const completed = await tx.complete({ localUPLCEval: true });
  const txHash = await (await completed.sign.withWallet().complete()).submit();
  await lucidOp.awaitTx(txHash);
  const refs = await lucidOp.utxosByOutRef(
    [0, 1, 2, 3].map((outputIndex) => ({ txHash, outputIndex })),
  );
  const at = (index: number) => refs.find((ref) => ref.outputIndex === index)!;
  return {
    stateQueueSpending: at(0),
    stateQueueMinting: at(1),
    feeAccountsSpending: at(2),
    feeAccountsMinting: at(3),
  };
};

// Leave headroom for ledger input order. The active sequencer evaluates
// each real batch, so these regression floors do not cap production.
it.each([
  { mode: "fee-free", count: 144, withdrawals: false },
  { mode: "create-and-credit", count: 104, withdrawals: false },
  { mode: "credit-existing", count: 120, withdrawals: false },
  { mode: "credit-existing", count: 108, withdrawals: true },
] as const)(
  "merges $count commitments with $mode and withdrawals=$withdrawals within signed PV11 limits",
  async ({ mode, count, withdrawals }) => {
    const h = await openHarness();
    const lucid = h.lucidMerge;
    // For an existing account, settle the first header in its own transaction.
    const primer = mode === "credit-existing" ? 1 : 0;
    let anchor = h.root;
    let next = h.h1;
    const headers: Header[] = [];
    const hashes: string[] = [];
    // Leave one node unmerged to exercise the root's outgoing link.
    for (let i = 0; i <= count + primer; i++) {
      const header = {
        ...next,
        totalFees: mode === "fee-free" ? 0n : BigInt(i + 1) * 100_000n,
        ...(withdrawals && i >= primer
          ? {
              withdrawalsRoot: (i + 1).toString(16).padStart(64, "0"),
              withdrawalCount: 1n,
              totalEventCount: 3n,
              transitionStepCount: 3n,
            }
          : {}),
      };
      headers.push(header);
      const hash = await Effect.runPromise(hashBlockHeader(header));
      hashes.push(hash);
      anchor = (
        await submitCommitHeaderTx({
          ...h.base,
          anchor,
          header,
          activeOperatorRefInput: h.setup.activeOperatorRefInput,
        })
      ).block;
      next = makeHeader(
        h.lucidOp,
        h.operator,
        h.transactionsRoot,
        hash,
        header.endTime,
        BigInt(h.emulator.now()) + 120_000n - 1n,
      );
    }
    const referenceScripts = await publishReferences(h);
    const [root, ...nodes] = await Effect.runPromise(
      fetchSortedStateQueueUTxOsProgram(lucid, h.fetchConfig),
    );
    h.emulator.awaitSlot(
      Number(
        (MATURITY_DURATION_MS + PRODUCER_MERGE_PRIORITY_DURATION_MS) / 1000n,
      ) + 150,
    );
    const accounts = () =>
      Effect.runPromise(
        fetchFeeAccountNodesProgram(lucid, {
          feeAccountsAddress: h.contracts.feeAccounts.spendingScriptAddress,
          feeAccountsPolicyId: h.contracts.feeAccounts.policyId,
        }),
      );
    const plan = async () =>
      Effect.runPromise(
        resolveMergeFeeCreditPlan(await accounts(), h.operator),
      );
    const build = (
      confirmedUTxO: StateQueueUTxO,
      blocks: StateQueueUTxO[],
      credit: Awaited<ReturnType<typeof plan>> | undefined,
      events: boolean,
    ) =>
      buildMergeToConfirmedStateTxProgram({
        lucid,
        fetchConfig: h.fetchConfig,
        confirmedUTxO,
        blocks: [blocks[0]!, ...blocks.slice(1)],
        contracts: {
          feeAccounts: h.contracts.feeAccounts,
          stateQueue: {
            ...h.contracts.stateQueue,
            yields: {
              merge: {
                withdrawalScript: h.contracts.mergeYield.spendingScript,
              },
            },
          },
        } as unknown as MidgardValidators,
        validFrom: h.emulator.now() - 60_000,
        correctionLockRefInput: {
          utxo: h.setup.correctionLock,
          datum: "Idle",
          assetName: CORRECTION_LOCK_ASSET_NAME,
        },
        stateQueueMergeYieldRefInput: h.setup.mergeYield,
        referenceScripts,
        feeCredits:
          credit === undefined ? undefined : new Map([[h.operator, credit]]),
        mmrAppendWitness: events ? buildMmrAppendWitness([]) : null,
      });
    if (mode === "fee-free") {
      const skipped = await Effect.runPromise(
        Effect.either(build(root!, [nodes[0]!, nodes[2]!], undefined, false)),
      );
      expect(skipped).toMatchObject({
        _tag: "Left",
        left: {
          cause: {
            details: {
              remote: expect.stringMatching(/failed script execution Withdraw/),
            },
          },
        },
      });
    }
    if (primer) {
      const { tx } = await Effect.runPromise(
        build(root!, [nodes[0]!], await plan(), false),
      );
      await lucid.awaitTx(
        await (await tx.sign.withWallet().complete()).submit(),
      );
    }
    const credit = mode === "fee-free" ? undefined : await plan();
    if (credit) expect(credit.kind).toBe(mode);
    const confirmed = await h.fetchNode(lucid, STATE_QUEUE_ROOT_ASSET_NAME);
    const end = primer + count;
    const { tx } = await Effect.runPromise(
      build(confirmed, nodes.slice(primer, end), credit, withdrawals),
    );
    const signed = await tx.sign.withWallet().complete();
    checkBudget(signed);
    await lucid.awaitTx(await signed.submit());
    const after = await h.fetchNode(lucid, STATE_QUEUE_ROOT_ASSET_NAME);
    const { data } = await Effect.runPromise(
      getConfirmedStateFromStateQueueDatum(after.datum),
    );
    expect(data.headerHash).toBe(hashes[end - 1]);
    expect(data.prevHeaderHash).toBe(hashes[end - 2]);
    expect(after.datum.next).toEqual({ Key: { key: hashes[end] } });
    const events = withdrawals ? headers.slice(primer, end) : [];
    expect(data.eventBlocksCount).toBe(BigInt(events.length));
    expect(data.mmrRoot).toBe(computeMmrRoot(events));
    const account = findFeeAccountNodeByOperator(await accounts(), h.operator);
    if (credit)
      expect(account?.feeAccount?.accrued_lovelace).toBe(
        headers.slice(0, end).reduce((sum, h) => sum + h.totalFees, 0n),
      );
    else expect(account?.feeAccount).toBeUndefined();
  },
  180_000,
);
