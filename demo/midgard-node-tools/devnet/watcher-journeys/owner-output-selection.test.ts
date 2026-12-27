import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

import {
  decodeMidgardNativeByteListPreimage,
  decodeMidgardNativeTxFullFromCanonicalCbor,
  encodeMidgardAddressText,
  encodeMidgardTxOutput,
} from "@al-ft/midgard-core";
import {
  buildCanonicalBlockFixture,
  outRefCbor,
} from "@al-ft/midgard-fault-proofs/test-support/canonical-block-evidence-fixture";
import {
  CML,
  generateEmulatorAccount,
  walletFromSeed,
} from "@lucid-evolution/lucid";
import { decodeNodeUtxo } from "mg-sequencer/commands/command-utils";
import { describe, expect, it } from "vitest";

import { writeJourneyArtifact } from "./artifacts.js";
import {
  familyOwnerRequirement,
  stackFamilyOwnerRequirement,
} from "./family-owner-requirement.js";
import { journeyForcedOrderSubmission } from "./forced-order.js";
import { prepareJourneyForcedTransaction } from "./forced-transaction.js";
import { buildJourneyHistoryTransaction } from "./history-cases.js";
import {
  fundsOwnerTransfer,
  successorTransfer,
} from "./honest-successor.transfer.js";
import { checkedFixtureBlock } from "./journey-fixture-ledger.test-support.js";
import { buildJourneyScriptForcedFault } from "./script-cases.js";
import { buildJourneyValidationTraceControl } from "./script-validation-trace-case.js";
import { stackNodeFeeSchedule } from "./stack-fee-schedule.test-support.js";
import {
  buildJourneyTransactionControl,
  buildJourneyTransactionFault,
} from "./transaction-cases.js";
import { buildJourneyForcedTransaction } from "./transaction-forced-cases.js";
import {
  ensureWithdrawalOwnerFunding,
  type OwnedOutput,
} from "./withdrawal-owner-funding.js";

const account = generateEmulatorAccount({ lovelace: 1n });
const key = CML.PrivateKey.from_bech32(
  walletFromSeed(account.seedPhrase, { network: "Custom" }).paymentKey,
);
const owner = key.to_public().hash().to_hex();
const ownerAddress = Buffer.concat([
  Buffer.from([0x60]),
  Buffer.from(owner, "hex"),
]);
const ownedOutput = (outRef: Buffer, lovelace: bigint): OwnedOutput => ({
  outRef,
  output: encodeMidgardTxOutput({
    address: ownerAddress,
    value: { lovelace, assets: new Map() },
  }),
});

// The drill's owner after its withdrawn-input families: the uneven split's
// change, at about its minimum ADA, sorts first.
const dust = ownedOutput(outRefCbor(0x01, 0n), 866_310n);
const funding = ownedOutput(outRefCbor(0x02, 0n), 2_000_000n);
const large = ownedOutput(outRefCbor(0x03, 0n), 10_000_000n);

const predecessorHolding = async (outputs: readonly OwnedOutput[]) =>
  checkedFixtureBlock(
    await buildCanonicalBlockFixture({
      transactions: [],
      ...(await stackNodeFeeSchedule()),
      utxos: outputs.map(({ outRef, output }) => ({
        key: outRef,
        value: output,
      })),
    }),
  );

const timed = (
  predecessor: Awaited<ReturnType<typeof predecessorHolding>>,
) => ({
  predecessor,
  ledgerOwnerSeedPhrase: account.seedPhrase,
  operatorVkey: "82".repeat(28),
  endTime: predecessor.header.endTime + 40_000n,
  blockSlot: predecessor.header.blockSlot + 40n,
});
const orderKey = { transactionId: "a1".repeat(32), outputIndex: 0n };

/** The outputs of the owner's a block's accepted transactions spent. */
const spentOf = (
  predecessor: Awaited<ReturnType<typeof predecessorHolding>>,
  block: { postLedgerEntries: readonly { outRef: Buffer }[] },
) =>
  [dust, funding, large]
    .filter(({ outRef }) =>
      predecessor.ledgerEntries.some((entry) => entry.outRef.equals(outRef)),
    )
    .filter(
      ({ outRef }) =>
        !block.postLedgerEntries.some((entry) => entry.outRef.equals(outRef)),
    );

describe("a fixture that spends an output of the ledger owner's, whose first output is dust", () => {
  it("builds a forced-order script family's valid control from the smallest output that funds it", async () => {
    const predecessor = await predecessorHolding([dust, funding, large]);
    const fault = await buildJourneyScriptForcedFault({
      ...timed(predecessor),
      category: "missingRedeemer",
      orderKey,
    });
    expect(fault.control.replay.trace.verdict).toBe("accepted");
    expect(spentOf(predecessor, fault.control)).toEqual([funding]);
  });

  it("builds a forced-order transaction family's valid control from an output that funds it", async () => {
    const predecessor = await predecessorHolding([dust, funding, large]);
    const block = await buildJourneyForcedTransaction({
      ...timed(predecessor),
      category: "minAda",
      orderKey,
      honest: true,
    });
    expect(spentOf(predecessor, block)).toEqual([funding]);
  });

  it("builds a transaction family's fault and control from the same output, one that funds both", async () => {
    const predecessor = await predecessorHolding([dust, funding, large]);
    const control = await buildJourneyTransactionControl({
      ...timed(predecessor),
      category: "mintAuthorization",
    });
    expect(spentOf(predecessor, control)).toEqual([funding]);
    const fault = await buildJourneyTransactionFault({
      ...timed(predecessor),
      category: "mintAuthorization",
    });
    expect(fault.replay.trace.rejectionCode).not.toBe("E_MIN_ADA");
  });

  it("builds the validation-trace dispute's passing mint from an output that funds its reference script", async () => {
    const predecessor = await predecessorHolding([dust, funding, large]);
    const control = await buildJourneyValidationTraceControl(
      timed(predecessor),
    );
    expect(spentOf(predecessor, control)).toHaveLength(1);
    expect(spentOf(predecessor, control)).not.toEqual([dust]);
  });

  it("builds a history family's chained control from an output that funds every transaction in it", async () => {
    const predecessor = await predecessorHolding([dust, funding, large]);
    const block = await buildJourneyHistoryTransaction({
      ...timed(predecessor),
      category: "referenceInputNoIdx",
      honest: true,
    });
    expect(block.replays.map((replay) => replay.trace.verdict)).toEqual([
      "accepted",
      "accepted",
    ]);
  });

  it("tops the owner up before a forced-order family when only dust is left, and the family then builds", async () => {
    const drained = await predecessorHolding([dust]);
    let tail = drained;
    const requirement = familyOwnerRequirement("missingRedeemer", {
      ledgerOwnerSeedPhrase: account.seedPhrase,
      quote: () => {
        throw new Error("A forced-order family withdraws nothing");
      },
    })!;
    const outcome = await ensureWithdrawalOwnerFunding({
      owner,
      readTail: async () => tail,
      requirement: (current) => requirement(current, ownerAddress),
      topUp: async ({ topUpLovelace }) => {
        tail = await predecessorHolding([
          dust,
          ownedOutput(outRefCbor(0x04, 0n), topUpLovelace),
        ]);
      },
      settle: async () => undefined,
      onStage: () => undefined,
    });
    expect(outcome).toBe("topped-up");
    const fault = await buildJourneyScriptForcedFault({
      ...timed(tail),
      category: "missingRedeemer",
      orderKey,
    });
    expect(fault.control.replay.trace.verdict).toBe("accepted");
  });

  describe("on a stack, whose node also commits the owner's transfer", () => {
    const deposit = 20_000_000n;
    const address = encodeMidgardAddressText(ownerAddress);
    const transfer = {
      ledgerOwner: { seedPhrase: account.seedPhrase, address },
      network: "Custom" as const,
      transferLovelace: 10_000_000n,
    };
    /** Funds `category` for an owner holding `initial`. */
    const fund = async (category: string, initial: readonly OwnedOutput[]) => {
      let outputs = [...initial];
      const requirement = stackFamilyOwnerRequirement(category, {
        ledgerOwnerSeedPhrase: account.seedPhrase,
        quote: async () => ({
          orderLovelace: 5_000_000n,
          targetMinimum: 1_000_000n,
        }),
        depositLovelace: deposit,
        fundsTransfer: fundsOwnerTransfer(transfer),
      });
      const outcome = await ensureWithdrawalOwnerFunding({
        owner,
        readTail: () => predecessorHolding(outputs),
        requirement: (tail) => requirement(tail, ownerAddress),
        topUp: async ({ topUpLovelace }) => {
          outputs = [
            ...outputs,
            ownedOutput(outRefCbor(0x04, 0n), topUpLovelace),
          ];
        },
        settle: async () => undefined,
        onStage: () => undefined,
      });
      return { outcome, outputs };
    };
    const single = ownedOutput(outRefCbor(0x05, 0n), deposit);
    /** What an executed forced order leaves the owner: an L2 token. */
    const token: OwnedOutput = {
      outRef: outRefCbor(0x06, 0n),
      output: encodeMidgardTxOutput({
        address: ownerAddress,
        value: {
          lovelace: 6_000_000n,
          assets: new Map([["ab".repeat(28), new Map([["", 1n]])]]),
        },
      }),
    };

    it.each([
      ["networkId", [single], "funded"],
      // The transfer needs its fee and change besides its 10 ADA.
      ["networkId", [large], "topped-up"],
      ["fabricatedDeposit", [large], "topped-up"],
      // The L1 order takes the one output the transfer would spend.
      ["fabricatedWithdrawal", [single], "topped-up"],
      ["fabricatedWithdrawal", [token, single], "topped-up"],
    ] as const)(
      "%s (case %#) is funded first, as needed",
      async (category, initial, outcome) => {
        expect((await fund(category, initial)).outcome).toBe(outcome);
      },
    );

    it("spends another output in the transfer than the family's forced order does", async () => {
      const { outcome, outputs } = await fund("nativeScriptInvalid", [single]);
      expect(outcome).toBe("topped-up");
      const predecessor = await predecessorHolding(outputs);
      const { transaction } = prepareJourneyForcedTransaction(
        timed(predecessor),
      );
      const directory = await mkdtemp(join(tmpdir(), "forced-and-transfer-"));
      try {
        await writeJourneyArtifact(join(directory, "forced-order.json"), {
          submittedTxCbor:
            journeyForcedOrderSubmission(transaction).toString("hex"),
        });
        const { signedTxCbor } = await successorTransfer({
          ...transfer,
          directory,
          nodeEndpoint: "http://127.0.0.1:1",
          ledger: {
            utxos: async () =>
              outputs.map(({ outRef, output }) =>
                decodeNodeUtxo({
                  outref: outRef.toString("hex"),
                  outputCbor: output.toString("hex"),
                }),
              ),
            submitTransfer: () => Promise.reject(new Error("never sent")),
          },
        }).build(predecessor);
        const spends = (cbor: Buffer) =>
          decodeMidgardNativeByteListPreimage(
            decodeMidgardNativeTxFullFromCanonicalCbor(cbor).body
              .spendInputsPreimageCbor,
          ).map((outRef) => outRef.toString("hex"));
        expect(
          [
            ...spends(transaction.canonicalCbor),
            ...spends(Buffer.from(signedTxCbor, "hex")),
          ].sort(),
        ).toEqual(outputs.map(({ outRef }) => outRef.toString("hex")).sort());
      } finally {
        await rm(directory, { recursive: true, force: true });
      }
    });
  });

  it("refuses a forced-order fixture whose owner holds only dust, naming why each output falls short", async () => {
    const predecessor = await predecessorHolding([dust]);
    await expect(
      buildJourneyScriptForcedFault({
        ...timed(predecessor),
        category: "missingRedeemer",
        orderKey,
      }),
    ).rejects.toThrow(/No output of the ledger owner's funds/u);
  });
});
