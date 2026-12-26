/**
 * Threads over a block whose subject spends an output an earlier event of the
 * same block created: the pre-state step opens the ledger before the
 * subject's own event, so the input resolves there and the thread reaches its
 * terminal exactly as for an input of the predecessor ledger.
 */
import {
  acceptedVerdictSubject,
  forcedVerdictSubject,
} from "@al-ft/midgard-sdk/fraud-proof";
import { describe, expect, it } from "vitest";

import { SPEND_INPUT_SIGNER_MISSING_ID } from "../src/spend-input-signer-missing/spend-input-signer-missing.js";
import { spendSignerEventChain } from "./helpers/spend-input-signer-event-chain.js";
import {
  ACCEPTED_CREATOR,
  chainFinding,
  FORCED_CREATOR,
  openChainThread,
  proveToTerminal,
  spendOf,
} from "./spend-input-signer-missing-lifecycle.event-chain.js";
import {
  newHarness,
  registeredContracts,
} from "./spend-input-signer-missing-lifecycle.registered-contracts.js";
import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";

describe("spendInputSignerMissing over a same-block spend", () => {
  it("convicts a wrongful forced rejection of a signed spend of an output an earlier forced transaction created", async () => {
    const harness = await newHarness();
    const family = await registeredContracts(harness);
    const { chain, evidence, source, run, thread } = await openChainThread({
      harness,
      family,
      events: [FORCED_CREATOR, spendOf(FORCED_CREATOR, true, "forced")],
      evidenceFor: chainFinding,
      label: "forced-chain",
    });
    expect(evidence.subject).toEqual(
      forcedVerdictSubject({
        transactionId: chain.txs[1]!.txId,
        sourceKey: chain.order(1)!,
        rejectionReason: { SpendInputSignerMissing: { input_index: 0n } },
      }),
    );
    expect(evidence.signerPresent).toBe(true);
    const step01 = await run.step01Forced(thread.threadOutRef, evidence, {
      header: source.forcedHeader!,
      membership: source.forcedMembership!,
    });
    const terminal = await proveToTerminal({
      run,
      source,
      evidence,
      threadOutRef: step01.nextThreadOutRef,
    });
    expect(
      (await run.terminal(terminal, evidence)).fraudProofUnit,
    ).toBeTruthy();
    const removal = await run.removal(chain.headerHash);
    expect(removal.result.fraudCategoryId).toBe(SPEND_INPUT_SIGNER_MISSING_ID);
  }, 900_000);

  it("refuses an honest accepted spend of an output an earlier transaction of the block created", async () => {
    const harness = await newHarness();
    const family = await registeredContracts(harness);
    const { evidence, source, run, thread, chain } = await openChainThread({
      harness,
      family,
      events: [ACCEPTED_CREATOR, spendOf(ACCEPTED_CREATOR, true, "normal")],
      // The owner signed, so the block holds no finding. The claim is carried
      // from the same spend in a block that rejected it, where the creator's
      // output and the ledger before the spend are the same.
      evidenceFor: async (honestBlock) => {
        await expect(chainFinding(honestBlock)).rejects.toThrow(
          /produced 0 detections/u,
        );
        const contradicting = await chainFinding(
          await spendSignerEventChain([
            FORCED_CREATOR,
            spendOf(FORCED_CREATOR, true, "forced"),
          ]),
        );
        expect(contradicting.signerPresent).toBe(true);
        const spend = honestBlock.txs[1]!;
        return {
          ...contradicting,
          subject: acceptedVerdictSubject(spend.txId),
          canonicalTransactionCborHex: spend.canonicalCbor.toString("hex"),
        };
      },
      label: "honest-same-block",
    });
    const step01 = await run.step01Accepted(
      thread,
      evidence,
      chain.blockOutRef,
      source.acceptedInclusion!,
    );
    const terminal = await proveToTerminal({
      run,
      source,
      evidence,
      threadOutRef: step01.nextThreadOutRef,
    });
    // The family builder refuses to finalize a terminal that agrees with the
    // block, and the generic finalizer is refused by the validator itself.
    await expect(run.terminal(terminal, evidence)).rejects.toThrow(
      /does not contradict the block/u,
    );
    await expectOnchainRefusal(() => run.finalizeDirect(terminal));
  }, 900_000);
});
