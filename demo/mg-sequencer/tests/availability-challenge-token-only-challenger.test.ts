import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { openAvailabilityOperationJournal } from "@al-ft/midgard-core/availability-operation-journal";
import * as SDK from "@al-ft/midgard-sdk/da";
import {
  Emulator,
  generateEmulatorAccountFromPrivateKey,
  Lucid,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it, vi } from "vitest";

import { availabilityValidityWindow } from "../src/commands/availability-challenge.availability-validity-window.js";
import { buildAvailabilityCommandTransaction } from "../src/commands/availability-challenge.build-availability-command-transaction.js";
import { availabilityPreparationAmounts } from "../src/commands/availability-challenge.plan-availability-command-action.js";
import { prepareAvailabilityOpeningInput } from "../src/commands/availability-challenge.prepare-availability-opening-input.js";
import {
  expectPreparation,
  flipped,
  fundChallengerCollateral,
  GOLD,
  label,
  makeTokenOnly,
  OPENING_LOVELACE,
  openTokenWalletFixture,
  outRef,
  smallestTokenChange,
  workflowCollateral,
} from "./availability-challenge-token-only-challenger.fixture.js";
import { TEST_AVAILABILITY_PARAMETERS as parameters } from "./helpers/availability-challenge.js";
import {
  attestAvailability,
  AVAILABILITY_EMULATOR_PARAMETERS,
  availabilityDeployment,
  commitAvailabilityBlock,
  createAvailabilityCommitFixture,
  createAvailabilityEmulatorLucid,
  createAvailabilityFixture,
  openAvailability,
} from "./helpers/availability-challenge-emulator.js";
import {
  blockSizedTip,
  expectLatestAdmissibleAtTip,
  observeEmulatorTip,
} from "./helpers/emulator-observed-tip.js";

describe("token-only DA challenger", () => {
  it("prepares the opening input, collateral and working capital from token coins, then opens, settles and times out, each admissible at a ledger tip that trails the wall clock by more than a minute", async () => {
    const directory = await mkdtemp(join(tmpdir(), "availability-token-only-"));
    const journal = openAvailabilityOperationJournal(
      join(directory, "operations.sqlite"),
    );
    const clock = vi.spyOn(Date, "now");
    try {
      const base = await createAvailabilityCommitFixture();
      const f = await commitAvailabilityBlock(base, { payloadBytes: 1 });
      clock.mockImplementation(() => f.emulator.now());
      const d = availabilityDeployment(f);
      const header = f.target.headerHash;
      await attestAvailability(f);
      const unit = await makeTokenOnly(f, [30_000_000_000n, 5_000_000n]);
      const before = await f.lucid.wallet().getUtxos();
      const context: SDK.DaAvailabilityOperationContext = {
        hubOraclePolicyId: "ab".repeat(28),
        actor: f.challengerKey,
        journal,
        stateQueuePolicyId: d.contracts.stateQueue.policyId,
        minimumConfirmationDepth: 10,
        transactionLimits: SDK.daAvailabilityOperationLimits(
          f.lucid,
          d.parameters,
        ),
        nowMs: () => f.emulator.now(),
        assertActuationCurrent: () => undefined,
        observe: async () => ({ status: "unspent", currentSlot: 0 }),
        submit: (cbor) => f.emulator.submitTx(cbor),
      };
      // A block every 100 slots, and every step built 70 slots after the last
      // one: the observed ledger tip trails the wall clock by more than a
      // minute, the timeout's response deadline included.
      const tip = blockSizedTip(f.lucid, f.emulator, 100);
      const submissions = observeEmulatorTip(f.lucid, f.emulator, tip.tipAt);
      tip.lastBlockSlotsAgo(70);
      const beforeSnapshot = await SDK.fetchDaAvailabilityChallengeSnapshot(
        f.lucid,
        d,
        header,
      );
      const queueTopUp = SDK.daAvailabilityOpenQueueTopUpLovelace(
        f.lucid,
        beforeSnapshot.queue!,
      );
      const expectedOpening = OPENING_LOVELACE + queueTopUp;
      const prepared = await prepareAvailabilityOpeningInput({
        lucid: f.lucid,
        deployment: d,
        snapshot: beforeSnapshot,
        context,
        headerHash: header,
        reservedOutRefs: new Set(journal.reservedOutRefs(f.challengerKey)),
      });
      expect(prepared.status).toBe("submitted");
      expectLatestAdmissibleAtTip(submissions);
      f.emulator.awaitBlock(1);
      const protocol = f.lucid.config().protocolParameters!;
      const amounts = availabilityPreparationAmounts({
        parameters,
        collateralPercentage: protocol.collateralPercentage,
        coinsPerUtxoByte: protocol.coinsPerUtxoByte,
        walletAddress: f.challenger.address,
        // The target is the only block after the root.
        remainingRemovalSteps: 1,
      });
      expect(amounts.openingLovelace).toBe(OPENING_LOVELACE);
      expect(amounts.collateralLovelace).toBe(workflowCollateral(f));
      expect(prepared).toMatchObject({
        openingLovelace: expectedOpening.toString(),
        collateralLovelace: amounts.collateralLovelace.toString(),
        workingCapitalLovelace: amounts.workingCapitalLovelace.toString(),
        feeLovelace: parameters.max_open_fee_lovelace.toString(),
        openingOutRef: `${prepared.txHash}#0`,
        collateralOutRef: `${prepared.txHash}#1`,
        workingCapitalOutRef: `${prepared.txHash}#2`,
      });
      expectPreparation(
        journal.findTransaction(prepared.txHash)!.intent.signedCbor,
        {
          address: f.challenger.address,
          spendable: before,
          reserved: [
            expectedOpening,
            amounts.collateralLovelace,
            amounts.workingCapitalLovelace,
          ],
          unit,
        },
      );

      const options = {
        headerHash: header,
        fundingOutRef: prepared.openingOutRef!,
        collateralOutRef: prepared.collateralOutRef!,
      };
      const snapshotNow = () =>
        SDK.fetchDaAvailabilityChallengeSnapshot(f.lucid, d, header);
      const step = async (
        snapshot: SDK.DaAvailabilityChallengeSnapshot,
        action: SDK.DaAvailabilityTransactionAction,
      ) => {
        tip.lastBlockSlotsAgo(70);
        const built = await buildAvailabilityCommandTransaction(
          f.lucid,
          d,
          {
            daChallengeWindowMs: f.timing.daChallengeWindowMs,
            daVerifierScriptHash: f.contracts.daVerifier.withdrawalScriptHash,
            fetchTransactionCbor: async (txHash) =>
              txHash === f.commitTxHash ? f.commitTxCbor : undefined,
          },
          snapshot,
          action,
          options,
          f.challengerKey,
          new Set(journal.reservedOutRefs(f.challengerKey)),
        );
        // Every step posts the one prepared collateral coin.
        expect(built.collateralOutRefs.map(label)).toEqual([
          prepared.collateralOutRef,
        ]);
        const signed = await built.tx.sign.withWallet().complete();
        expect(await signed.submit()).toBe(built.txId);
        expectLatestAdmissibleAtTip(submissions);
        f.emulator.awaitBlock(1);
        return built;
      };

      const open = await step(await snapshotNow(), "open");
      expect(open.spentOutRefs.map(label)).toContain(prepared.openingOutRef);
      let snapshot = await snapshotNow();
      expect(snapshot.recordDatum?.challenger).toBe(f.challengerKey);
      expect(snapshot.record?.assets.lovelace).toBe(
        parameters.challenge_record_lovelace,
      );
      f.advanceToMs(snapshot.recordDatum!.response_deadline + 1_000n);
      await step(snapshot, "settle");
      snapshot = await snapshotNow();
      await step(snapshot, "timeout");
      expect((await snapshotNow()).queue).toBeUndefined();
      expect(submissions).toHaveLength(4);
      // Collateral is never spent by a valid step; the working capital stays
      // for a longer removal path.
      for (const [ref, lovelace] of [
        [prepared.collateralOutRef!, amounts.collateralLovelace],
        [prepared.workingCapitalOutRef!, amounts.workingCapitalLovelace],
      ] as const)
        expect(
          (await f.lucid.utxosByOutRef([outRef(ref)])).map((u) => u.assets),
        ).toEqual([{ lovelace }]);
    } finally {
      clock.mockRestore();
      journal.close();
      await rm(directory, { recursive: true, force: true });
    }
  }, 300_000);

  it("refuses a preparation a token-only wallet cannot afford with the exact lovelace, and prepares at exactly that amount", async () => {
    const unit = "ab".repeat(28) + GOLD;
    const wallet = async (lovelace: bigint) => {
      const account = generateEmulatorAccountFromPrivateKey({
        lovelace,
        [unit]: 7n,
      });
      const emulator = new Emulator(
        [account],
        AVAILABILITY_EMULATOR_PARAMETERS,
      );
      const lucid = await createAvailabilityEmulatorLucid(emulator);
      lucid.selectWallet.fromPrivateKey(account.privateKey);
      const protocol = lucid.config().protocolParameters!;
      const amounts = availabilityPreparationAmounts({
        parameters,
        collateralPercentage: protocol.collateralPercentage,
        coinsPerUtxoByte: protocol.coinsPerUtxoByte,
        walletAddress: account.address,
        remainingRemovalSteps: 1,
      });
      const reserved = [
        amounts.openingLovelace,
        amounts.collateralLovelace,
        amounts.workingCapitalLovelace,
      ];
      const prepare = () =>
        SDK.buildDaAvailabilityFundingPreparationTx(lucid, {
          outputLovelace: amounts.openingLovelace,
          feeLovelace: amounts.feeLovelace,
          collateralLovelace: amounts.collateralLovelace,
          workingCapitalLovelace: amounts.workingCapitalLovelace,
          validFrom: BigInt(emulator.now()),
          validTo: BigInt(emulator.now() + 60_000),
        });
      return { account, emulator, lucid, protocol, reserved, prepare };
    };
    const refusal = async (w: Awaited<ReturnType<typeof wallet>>) => {
      const error = await w.prepare().then(
        () => undefined,
        (cause: unknown) => cause,
      );
      expect(error).toBeInstanceOf(SDK.DaAvailabilityTransactionError);
      return error as SDK.DaAvailabilityTransactionError;
    };

    const poor = await wallet(10_000_000n);
    const first = await refusal(poor);
    expect(first.reason).toBe("preparation-insufficient-lovelace");
    const required = first.detail!.requiredLovelace!;
    expect(first.detail).toEqual({
      requiredLovelace: required,
      availableLovelace: 10_000_000n,
    });
    // The requirement is the prepared coins, the fee and the smallest change
    // coin that carries the tokens and meets its own minimum ADA.
    const changeLovelace =
      required -
      poor.reserved.reduce((n, l) => n + l, 0n) -
      parameters.max_open_fee_lovelace;
    expect(changeLovelace).toBe(
      smallestTokenChange(
        poor.protocol.coinsPerUtxoByte,
        poor.account.address,
        { [unit]: 7n },
      ),
    );
    expect(first.message).toContain(required.toString());
    expect(first.message).toContain("10000000");

    const short = await refusal(await wallet(required - 1n));
    expect(short.reason).toBe("preparation-insufficient-lovelace");
    expect(short.detail).toEqual({
      requiredLovelace: required,
      availableLovelace: required - 1n,
    });

    const exact = await wallet(required);
    const before = await exact.lucid.wallet().getUtxos();
    const signed = await (await exact.prepare()).sign.withWallet().complete();
    const layout = expectPreparation(signed.toCBOR(), {
      address: exact.account.address,
      spendable: before,
      reserved: exact.reserved,
      unit,
    });
    expect(layout.outputs.slice(3)).toEqual([
      {
        address: exact.account.address,
        assets: { lovelace: changeLovelace, [unit]: 7n },
      },
    ]);
    await signed.submit();
    exact.emulator.awaitBlock(1);
  }, 120_000);

  it("refuses an Open without a prepared input, naming the input and the preparation", async () => {
    const f = await createAvailabilityFixture(1);
    const d = availabilityDeployment(f);
    const attested = await attestAvailability(f);
    const unit = await makeTokenOnly(f, [30_000_000_000n]);
    const [tokenCoin] = await f.lucid.wallet().getUtxos();
    expect(tokenCoin!.assets[unit]).toBe(10n);
    const protocol = f.lucid.config().protocolParameters!;
    const collateralLovelace =
      (parameters.max_open_fee_lovelace *
        BigInt(protocol.collateralPercentage) +
        99n) /
      100n;
    const params = (challengerFunding: UTxO) => ({
      collateralInputs: [tokenCoin!],
      feeLovelace: parameters.max_open_fee_lovelace,
      validFrom: BigInt(f.emulator.now()),
      validTo: BigInt(f.emulator.now() + 60_000),
      commitment: attested.commitment,
      queue: attested.queue,
      challengerFunding,
      challenger: f.challengerKey,
      daChallengeWindowMs: f.timing.daChallengeWindowMs,
    });
    const snapshot = await SDK.fetchDaAvailabilityChallengeSnapshot(
      f.lucid,
      d,
      f.target.headerHash,
    );
    const queueTopUp = SDK.daAvailabilityOpenQueueTopUpLovelace(
      f.lucid,
      snapshot.queue!,
    );
    const requiredOpening = OPENING_LOVELACE + queueTopUp;
    const expected = {
      address: f.challenger.address,
      lovelace: requiredOpening,
      bondLovelace: parameters.challenger_bond_lovelace,
      recordLovelace: parameters.challenge_record_lovelace,
      feeLovelace: parameters.max_open_fee_lovelace,
      ...(queueTopUp === 0n ? {} : { queueTopUpLovelace: queueTopUp }),
      collateralLovelace,
      collateralReturnLovelace: SDK.daAvailabilityPlainCoinMinAda(
        protocol.coinsPerUtxoByte,
        f.challenger.address,
        collateralLovelace,
      ),
    };
    for (const funding of [
      // Exact lovelace, but carrying a token with zero surplus for token change.
      { ...tokenCoin!, assets: { lovelace: requiredOpening, [unit]: 1n } },
      // One lovelace over, leaving unspendable dust change.
      { ...tokenCoin!, assets: { lovelace: requiredOpening + 1n } },
      // Wrong payment owner.
      {
        ...tokenCoin!,
        address: f.responder.address,
        assets: { lovelace: requiredOpening },
      },
      // ADA-only, one lovelace short.
      { ...tokenCoin!, assets: { lovelace: requiredOpening - 1n } },
    ]) {
      const error = await flipped(
        SDK.buildOpenDaAvailabilityChallengeTxProgram(
          f.lucid,
          d,
          params(funding),
        ),
      );
      expect(error.reason).toBe("challenger-funding-not-exact");
      expect(error.detail).toEqual({ opening: expected });
      for (const part of [
        `at least ${requiredOpening.toString()} lovelace`,
        ...(queueTopUp > 0n ? [`queue top-up ${queueTopUp.toString()}`] : []),
        `collateral of exactly ${collateralLovelace.toString()}`,
        "buildDaAvailabilityFundingPreparationTx",
        "availability-challenge prepare",
      ])
        expect(error.message).toContain(part);
    }
  }, 300_000);

  it("opens directly from a surplus token-bearing coin with change and queue min-ADA top-up", async () => {
    const { f, attested, d, queueTopUp, requiredOpening, unit } =
      await openTokenWalletFixture();
    expect(queueTopUp).toBeGreaterThan(0n);
    const [tokenCoin] = await f.lucid.wallet().getUtxos();
    const collateralCoin = await fundChallengerCollateral(f);
    const beforeQueueLovelace = attested.queue.assets.lovelace;
    const built = await Effect.runPromise(
      SDK.buildOpenDaAvailabilityChallengeTxProgram(f.lucid, d, {
        collateralInputs: [collateralCoin],
        feeLovelace: parameters.max_open_fee_lovelace,
        validFrom: BigInt(f.emulator.now()),
        validTo: BigInt(f.emulator.now() + 60_000),
        commitment: attested.commitment,
        queue: attested.queue,
        challengerFunding: tokenCoin!,
        challenger: f.challengerKey,
        daChallengeWindowMs: f.timing.daChallengeWindowMs,
      }),
    );
    const txHash = await (await built.tx.sign.withWallet().complete()).submit();
    f.emulator.awaitBlock(1);
    const outputs = await f.lucid.utxosByOutRef(
      built.expectedOutputs.map((_, outputIndex) => ({ txHash, outputIndex })),
    );
    expect(outputs[0]!.assets.lovelace).toBe(
      parameters.challenge_record_lovelace,
    );
    expect(outputs[1]!.assets.lovelace).toBe(beforeQueueLovelace + queueTopUp);
    expect(outputs.at(-1)).toMatchObject({
      address: f.challenger.address,
      assets: {
        lovelace: tokenCoin!.assets.lovelace - requiredOpening,
        [unit]: 10n,
      },
    });
  }, 300_000);

  it("opens directly from a prepared opening input covering queue min-ADA top-up", async () => {
    const { f, attested, requiredOpening, unit } =
      await openTokenWalletFixture();
    const before = await f.lucid.wallet().getUtxos();
    const collateral = workflowCollateral(f);
    const signed = await (
      await SDK.buildDaAvailabilityFundingPreparationTx(f.lucid, {
        outputLovelace: requiredOpening,
        feeLovelace: parameters.max_open_fee_lovelace,
        collateralLovelace: collateral,
        validFrom: BigInt(f.emulator.now()),
        validTo: BigInt(f.emulator.now() + 60_000),
      })
    ).sign
      .withWallet()
      .complete();
    expectPreparation(signed.toCBOR(), {
      address: f.challenger.address,
      spendable: before,
      reserved: [requiredOpening, collateral],
      unit,
    });
    const txHash = await signed.submit();
    f.emulator.awaitBlock(1);
    const [funding, , change] = await f.lucid.utxosByOutRef(
      [0, 1, 2].map((outputIndex) => ({ txHash, outputIndex })),
    );
    expect(funding!.assets).toEqual({ lovelace: requiredOpening });
    expect(change!.assets[unit]).toBe(10n);
    const landed = await (
      await openAvailability(f, attested, {}, { funding })
    ).submit();
    expect(landed.record.assets.lovelace).toBe(
      parameters.challenge_record_lovelace,
    );
    expect(await f.lucid.utxosByOutRef([funding!])).toEqual([]);
  }, 300_000);
});

describe("an availability command's validity window", () => {
  it("waits for the next block with the tip 190 s behind the L1 clock, rather than take an interval anchored on it", async () => {
    const emulator = new Emulator([]);
    const lucid = await Lucid(emulator, "Custom");
    emulator.awaitSlot(300);
    // A block every 200 slots, the last one 190 slots ago: past the 178 slots
    // the lookahead's interval is admissible for.
    const tip = blockSizedTip(lucid, emulator, 200);
    observeEmulatorTip(lucid, emulator, tip.tipAt);
    tip.lastBlockSlotsAgo(190);
    const lastBlockSlot = emulator.slot - 190;
    const { validFrom, validTo } = await availabilityValidityWindow(
      lucid,
      "test",
    );
    // Taken once the next block lands, not at once.
    const fromSlot = lucid.unixTimeToSlot(Number(validFrom));
    expect(emulator.slot).toBeGreaterThanOrEqual(lastBlockSlot + 200);
    expect(fromSlot + 2).toBeGreaterThan(lastBlockSlot);
    expect(fromSlot + 2).toBeLessThanOrEqual(tip.tipAt(emulator.slot));
    // The full lookahead past the L1 clock read after the wait.
    expect(validTo).toBe(BigInt(emulator.now() + 60_000));
  });
});
