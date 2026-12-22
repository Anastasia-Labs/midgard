/** The account key: what it depends on, and that Midgard accepts what it signs. */
import {
  decodeMidgardUtxo,
  encodeMidgardTxOutput,
  type MidgardUtxo,
  outRefToCbor,
} from "@al-ft/lucid-midgard";
import {
  inProcessL2Node,
  l2Output,
} from "@al-ft/midgard-user-cli/test-support/l2-node";
import { describe, expect, it } from "vitest";

import { accountMessage } from "../src/web/account-message.js";
import {
  accountFromBackup,
  accountFromSignature,
} from "../src/web/chain/account.js";
import { decodeTransaction } from "../src/web/chain/decode.js";
import { preparePayment } from "../src/web/chain/transfer.js";
import {
  openAccount,
  stakeWallet,
  testConfig,
} from "./support/browser-wallet.js";

const l1SlotConfig = { zeroTime: 0, zeroSlot: 0, slotLength: 1000 };

const TOKEN = `${"cc".repeat(28)}${"dd".repeat(4)}`;
const coinWithTokens = (address: string, lovelace: bigint): MidgardUtxo => {
  const outRef = { txHash: "ee".repeat(32), outputIndex: 0 };
  return decodeMidgardUtxo({
    outRef,
    outRefCbor: outRefToCbor(outRef),
    outputCbor: encodeMidgardTxOutput(address, { lovelace, [TOKEN]: 7n }),
  });
};

const nodeHolding = (address: string, ...lovelace: readonly bigint[]) =>
  inProcessL2Node({
    hubOraclePolicyId: testConfig.hubOraclePolicyId,
    outputs: lovelace.map((amount, index) =>
      l2Output(address, index + 1, amount),
    ),
    l1SlotConfig,
  });

describe("the Midgard account key", () => {
  it("never changes for a wallet: another address would strand its funds", async () => {
    expect((await openAccount(1)).address).toMatchInlineSnapshot(
      `"addr_test1vphuwc8kump6erau5rp5h278w749zykkyv7q0aa9876dlvsxjegy4"`,
    );
  });

  it("is another key for another wallet, website or deployment", async () => {
    const accounts = await Promise.all([
      openAccount(1),
      openAccount(2),
      openAccount(1, { ...testConfig, origin: "https://other.example.org" }),
      openAccount(1, { ...testConfig, hubOraclePolicyId: "cd".repeat(28) }),
    ]);
    expect(new Set(accounts.map(({ address }) => address)).size).toBe(4);
  });

  it("is refused for a signature over other words or by another wallet", async () => {
    const wallet = stakeWallet(1);
    const otherWords = wallet.sign(`${accountMessage(testConfig)}!`);
    const otherWallet = stakeWallet(2).sign(accountMessage(testConfig));
    for (const signed of [
      otherWords,
      otherWallet,
      { signature: "00", key: "00" },
    ])
      await expect(
        accountFromSignature(testConfig, wallet.rewardAddress, signed),
      ).rejects.toThrow("in a way Midgard cannot use");
  });

  it("comes back from its backup", async () => {
    const account = await openAccount(1);
    for (const known of [null, account.address])
      expect(accountFromBackup(` ${account.privateKey}\n`, known)).toEqual(
        account,
      );
    expect(() => accountFromBackup("abandon abandon", null)).toThrow(
      "not a Midgard backup key",
    );
  });

  it("does not replace the wallet's account with another one's backup", async () => {
    const [mine, other] = await Promise.all([openAccount(1), openAccount(2)]);
    expect(() => accountFromBackup(other.privateKey, mine.address)).toThrow(
      "opens another Midgard account",
    );
  });
});

describe("a payment signed by the account key", () => {
  it("passes Midgard's own validation, with the shown fee and amount", async () => {
    const account = await openAccount(1);
    const { address: to } = await openAccount(2);
    const node = nodeHolding(account.address, 40_000_000n);
    const payment = await preparePayment(node.provider, account, {
      to,
      lovelace: 12_500_000n,
      everything: false,
      reserved: new Set<string>(),
    });
    await payment.submit();
    expect(await node.provider.getTxStatus(payment.txHash)).toMatchObject({
      kind: "accepted",
    });
    expect(decodeTransaction(node.submitted()[0]!)).toMatchObject({
      txHash: payment.txHash,
      fee: payment.fee,
      signers: [account.keyHash],
      moved: 12_500_000n,
      outputs: [
        { address: to, lovelace: 12_500_000n, tokens: [] },
        {
          address: account.address,
          lovelace: 27_500_000n - payment.fee,
          tokens: [],
        },
      ],
    });
  });

  it("sends everything as one output less the fee", async () => {
    const account = await openAccount(1);
    const { address: to } = await openAccount(2);
    const node = nodeHolding(account.address, 5_000_000n, 3_000_000n);
    const payment = await preparePayment(node.provider, account, {
      to,
      lovelace: 0n,
      everything: true,
      reserved: new Set<string>(),
    });
    await payment.submit();
    expect(await node.provider.getTxStatus(payment.txHash)).toMatchObject({
      kind: "accepted",
    });
    expect(decodeTransaction(node.submitted()[0]!).outputs).toMatchObject([
      { address: to, lovelace: 8_000_000n - payment.fee, tokens: [] },
    ]);
  });

  it("sends no tokens along with everything", async () => {
    const account = await openAccount(1);
    const { address: to } = await openAccount(2);
    const node = inProcessL2Node({
      hubOraclePolicyId: testConfig.hubOraclePolicyId,
      outputs: [
        l2Output(account.address, 1, 5_000_000n),
        coinWithTokens(account.address, 9_000_000n),
      ],
      l1SlotConfig,
    });
    const payment = await preparePayment(node.provider, account, {
      to,
      lovelace: 0n,
      everything: true,
      reserved: new Set<string>(),
    });
    expect(payment.lovelace).toBe(5_000_000n - payment.fee);
    await payment.submit();
    expect(decodeTransaction(node.submitted()[0]!).outputs).toMatchObject([
      { address: to, lovelace: payment.lovelace, tokens: [] },
    ]);
  });

  it("spends another coin when the change would be too small to keep", async () => {
    const account = await openAccount(1);
    const { address: to } = await openAccount(2);
    const node = nodeHolding(account.address, 10_000_000n, 2_000_000n);
    const payment = await preparePayment(node.provider, account, {
      to,
      lovelace: 9_500_000n,
      everything: false,
      reserved: new Set<string>(),
    });
    await payment.submit();
    expect(await node.provider.getTxStatus(payment.txHash)).toMatchObject({
      kind: "accepted",
    });
  });

  it.each([
    ["more than the balance", 11_000_000n, "do not have enough ADA"],
    ["all but dust", 9_500_000n, "would leave less than 1 ADA"],
    ["dust", 500_000n, "smallest amount"],
  ])("refuses %s in plain words", async (_name, lovelace, message) => {
    const account = await openAccount(1);
    const { address: to } = await openAccount(2);
    const node = nodeHolding(account.address, 10_000_000n);
    await expect(
      preparePayment(node.provider, account, {
        to,
        lovelace,
        everything: false,
        reserved: new Set<string>(),
      }),
    ).rejects.toThrow(message);
  });
});
