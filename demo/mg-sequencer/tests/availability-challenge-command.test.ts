import * as SDK from "@al-ft/midgard-sdk";
import {
  Constr,
  credentialToAddress,
  Data,
  paymentCredentialOf,
  type UTxO,
} from "@lucid-evolution/lucid";
import { describe, expect, it, vi } from "vitest";

import { buildAvailabilityCommandTransaction } from "../src/commands/availability-challenge.build-availability-command-transaction.js";
import {
  assertAvailabilityCommandRemovalCapital,
  assertAvailabilityTimeoutCollateral,
  availabilityTimeoutCollateralLovelace,
  availabilityTimeoutRentRefundAddress,
  parseAvailabilityOutRef,
  planAvailabilityCommandAction,
  recoverAvailabilityOpenCommitment,
} from "../src/commands/availability-challenge.plan-availability-command-action.js";
import { runAvailabilityChallengeCommand } from "../src/commands/availability-challenge.run-availability-challenge-command.js";
import { makeSyntheticCommitTxCbor } from "./availability-challenge-token-only-challenger.fixture.js";
import { TEST_AVAILABILITY_PARAMETERS as parameters } from "./helpers/availability-challenge.js";
import {
  attestAvailability,
  availabilityDeployment,
  commitAvailabilityBlock,
  createAvailabilityCommitFixture,
} from "./helpers/availability-challenge-emulator.js";

const hash = "11".repeat(28);
const challenge = SDK.buildDaAvailabilityChallengeDatumPlan({
  commitment: SDK.buildDaAvailabilityCommitment({
    deploymentIdentity: "22".repeat(28),
    headerHash: hash,
    payload: Uint8Array.of(1),
    responseGeometry: parameters.response_geometry,
  }),
  challengerFundingOutRef: {
    transactionId: "66".repeat(32),
    outputIndex: 0n,
  },
  challenger: "77".repeat(28),
  openedAt: 1_000n,
  parameters,
});
const lock = (datum: SDK.CorrectionLockDatum): UTxO => ({
  txHash: "88".repeat(32),
  outputIndex: 0,
  address: "correction-lock",
  assets: { lovelace: 3_000_000n },
  datum: Data.to(datum, SDK.CorrectionLockDatum),
});
const snapshot = {
  headerHash: hash,
  recordDatum: challenge.record,
  terminalDatum: challenge.terminalAccumulator,
  correctionLock: lock("Idle"),
};

describe("operational availability commands", () => {
  it("requires the challenger bond, the challenge record and the full current descendant removal reserve", () => {
    const collateral = {
      ...lock("Idle"),
      address: "actor",
      assets: { lovelace: 100_000_000n },
    };
    // Open spends one challenger coin holding exactly the challenger bond, the
    // challenge record lovelace and the fee.
    const opening =
      parameters.challenger_bond_lovelace +
      parameters.challenge_record_lovelace +
      parameters.max_open_fee_lovelace;
    const available = {
      ...collateral,
      txHash: "99".repeat(32),
      assets: {
        lovelace:
          opening + 2n * parameters.max_timeout_fee_lovelace + 1_000_000n,
      },
    };
    const funding = {
      action: "open" as const,
      parameters,
      remainingRemovalSteps: 2,
      minimumChangeLovelace: 1_000_000n,
      walletAddress: "actor",
      walletUtxos: [{ ...available, datum: undefined }, collateral],
      collateral,
      reservedOutRefs: new Set<string>(),
    };
    expect(() =>
      assertAvailabilityCommandRemovalCapital(funding),
    ).not.toThrow();
    expect(() =>
      assertAvailabilityCommandRemovalCapital({
        ...funding,
        remainingRemovalSteps: 3,
      }),
    ).toThrow(/remaining descendant removal path/);
    const withBalance = (lovelace: bigint) => [
      { ...available, datum: undefined, assets: { lovelace } },
      collateral,
    ];
    expect(() =>
      assertAvailabilityCommandRemovalCapital({
        ...funding,
        walletUtxos: withBalance(available.assets.lovelace - 1n),
      }),
    ).toThrow(/remaining descendant removal path/);
    expect(() =>
      assertAvailabilityCommandRemovalCapital({
        ...funding,
        queueTopUpLovelace: 200_000n,
      }),
    ).toThrow(/remaining descendant removal path/);
    expect(() =>
      assertAvailabilityCommandRemovalCapital({
        ...funding,
        queueTopUpLovelace: 200_000n,
        walletUtxos: withBalance(available.assets.lovelace + 200_000n),
      }),
    ).not.toThrow();
    expect(() =>
      assertAvailabilityCommandRemovalCapital({
        ...funding,
        reservedOutRefs: new Set([`${available.txHash}#0`]),
      }),
    ).toThrow(/reserved inputs/);
  });

  it("does not count collateral, foreign outputs or native assets as timeout working capital", () => {
    const collateral: UTxO = {
      txHash: "88".repeat(32),
      outputIndex: 0,
      address: "actor",
      assets: { lovelace: 100_000_000n },
    };
    const reserve = 2n * parameters.max_timeout_fee_lovelace + 1_000_000n;
    const funding = {
      action: "timeout" as const,
      parameters,
      remainingRemovalSteps: 2,
      minimumChangeLovelace: 1_000_000n,
      walletAddress: "actor",
      collateral,
      reservedOutRefs: new Set<string>(),
    };
    expect(() =>
      assertAvailabilityCommandRemovalCapital({
        ...funding,
        walletUtxos: [
          collateral,
          { ...collateral, txHash: "99".repeat(32), address: "foreign" },
          {
            ...collateral,
            txHash: "aa".repeat(32),
            assets: { lovelace: reserve, token: 1n },
          },
        ],
      }),
    ).toThrow(/remaining descendant removal path/);
    expect(() =>
      assertAvailabilityCommandRemovalCapital({
        ...funding,
        walletUtxos: [
          collateral,
          {
            ...collateral,
            txHash: "bb".repeat(32),
            assets: { lovelace: reserve },
          },
        ],
      }),
    ).not.toThrow();
  });

  it("parses exact output references and refuses ambiguous indexes", () => {
    expect(parseAvailabilityOutRef(`${"aa".repeat(32)}#3`)).toEqual({
      txHash: "aa".repeat(32),
      outputIndex: 3,
    });
    for (const value of [
      `${"aa".repeat(32)}#03`,
      `${"aa".repeat(32)}#65536`,
      "unknown#0",
    ])
      expect(() => parseAvailabilityOutRef(value)).toThrow(/canonical/);
  });

  it("refuses invalid journal and missing actor credentials before reading manifests or calling providers", async () => {
    const options = {
      headerHash: hash,
      manifest: "/unread-manifest.json",
      journal: "/tmp/availability.sqlite",
      walletSeedEnv: "AVAILABILITY_ACTOR_SEED",
    };
    await expect(
      runAvailabilityChallengeCommand(
        "status",
        { ...options, journal: "relative.sqlite" },
        {},
      ),
    ).rejects.toThrow(/absolute durable path/);
    await expect(
      runAvailabilityChallengeCommand("open", options, {}),
    ).rejects.toThrow(/actor seed is missing/);
  });

  it("refuses premature timeout and settles expired tranches before the head timeout", () => {
    expect(() =>
      planAvailabilityCommandAction(
        "timeout",
        snapshot,
        Number(challenge.responseDeadline),
      ),
    ).toThrow(/deadline/);
    expect(
      planAvailabilityCommandAction(
        "timeout",
        snapshot,
        Number(challenge.responseDeadline) + 1,
      ),
    ).toBe("settle");
    const terminal = {
      ...snapshot,
      terminalDatum: {
        ...challenge.terminalAccumulator,
        next_tranche_index: 1n,
        has_timed_out_tranche: true,
      },
    };
    const advance = (detached: boolean, timedOut: boolean) =>
      planAvailabilityCommandAction(
        "timeout",
        {
          ...terminal,
          terminalDatum: {
            ...terminal.terminalDatum,
            detached,
            has_timed_out_tranche: timedOut,
          },
        },
        Number(challenge.responseDeadline) + 1,
      );
    expect(advance(false, true)).toBe("timeout");
    expect(() => advance(false, false)).toThrow(/Fully answered/);
    expect(advance(true, true)).toBe("close");
    expect(advance(true, false)).toBe("close");
  });

  it("resumes descendant pruning and head removal only under the matching availability lock", () => {
    const locked = {
      headerHash: hash,
      correctionLock: lock({
        Locked: {
          target_header_hash: hash,
          correction_identity: {
            AvailabilityChallenge: {
              challenge_asset_name: challenge.challengeAssetName,
            },
          },
        },
      }),
    };
    const descendant: SDK.StateQueueUTxO = {
      utxo: lock("Idle"),
      assetName: "00",
      datum: { key: "Empty", next: "Empty", data: new Constr(0, []) },
    };
    expect(
      planAvailabilityCommandAction(
        "timeout",
        { ...locked, descendant },
        10_000,
      ),
    ).toBe("prune");
    expect(planAvailabilityCommandAction("timeout", locked, 10_000)).toBe(
      "remove",
    );
    expect(() =>
      planAvailabilityCommandAction(
        "timeout",
        { ...locked, headerHash: "99".repeat(28) },
        10_000,
      ),
    ).toThrow(/matching active removal lock/);
  });

  it("recovers the Open commitment from the CommitBlockHeader da_verifier withdrawal redeemer", async () => {
    const commitment = challenge.record.commitment;
    const commitmentHash = SDK.daAvailabilityCommitmentHash(commitment);
    const other = SDK.buildDaAvailabilityCommitment({
      deploymentIdentity: "22".repeat(28),
      headerHash: hash,
      payload: Uint8Array.of(2),
      responseGeometry: parameters.response_geometry,
    });
    const daVerifierScriptHash = "ab".repeat(28);
    const good = makeSyntheticCommitTxCbor({
      daVerifierScriptHash,
      headerHash: hash,
      commitment,
    });
    const wrongCommitment = makeSyntheticCommitTxCbor({
      daVerifierScriptHash,
      headerHash: hash,
      commitment: other,
    });
    const wrongHeader = makeSyntheticCommitTxCbor({
      daVerifierScriptHash,
      headerHash: "99".repeat(28),
      commitment,
    });
    const requested: string[] = [];
    const lookup =
      (entries: Readonly<Record<string, string>>) => async (txHash: string) => {
        requested.push(txHash);
        return entries[txHash];
      };
    await expect(
      recoverAvailabilityOpenCommitment({
        commitTxHash: good.txHash,
        daVerifierScriptHash,
        headerHash: hash,
        commitmentHash,
        fetchTransactionCbor: lookup({ [good.txHash]: good.txCbor }),
      }),
    ).resolves.toEqual(commitment);
    expect(requested).toEqual([good.txHash]);
    await expect(
      recoverAvailabilityOpenCommitment({
        commitTxHash: wrongCommitment.txHash,
        daVerifierScriptHash,
        headerHash: hash,
        commitmentHash,
        fetchTransactionCbor: lookup({
          [wrongCommitment.txHash]: wrongCommitment.txCbor,
        }),
      }),
    ).rejects.toThrow();
    await expect(
      recoverAvailabilityOpenCommitment({
        commitTxHash: wrongHeader.txHash,
        daVerifierScriptHash,
        headerHash: hash,
        commitmentHash,
        fetchTransactionCbor: lookup({
          [wrongHeader.txHash]: wrongHeader.txCbor,
        }),
      }),
    ).rejects.toThrow();
    await expect(
      recoverAvailabilityOpenCommitment({
        commitTxHash: good.txHash,
        daVerifierScriptHash,
        headerHash: hash,
        commitmentHash,
        fetchTransactionCbor: lookup({}),
      }),
    ).rejects.toThrow();
    await expect(
      recoverAvailabilityOpenCommitment({
        commitTxHash: good.txHash,
        daVerifierScriptHash,
        headerHash: hash,
        commitmentHash,
        fetchTransactionCbor: () =>
          Promise.reject(new Error("not_initialized")),
      }),
    ).rejects.toThrow(/not_initialized/);
  });

  it("sizes timeout collateral to the ledger percentage of penalty plus the timeout fee cap", () => {
    const requiredLovelace =
      ((parameters.da_slash_penalty_lovelace +
        parameters.max_timeout_fee_lovelace) *
        3n +
        1n) /
      2n;
    expect(
      availabilityTimeoutCollateralLovelace({
        parameters,
        collateralPercentage: 150,
      }),
    ).toBe(requiredLovelace);
    const coin = (lovelace: bigint): UTxO => ({
      txHash: "aa".repeat(32),
      outputIndex: 0,
      address: "actor",
      assets: { lovelace },
    });
    expect(() =>
      assertAvailabilityTimeoutCollateral({
        parameters,
        collateralPercentage: 150,
        collateral: coin(requiredLovelace),
      }),
    ).not.toThrow();
    expect(() =>
      assertAvailabilityTimeoutCollateral({
        parameters,
        collateralPercentage: 150,
        collateral: coin(requiredLovelace - 1n),
      }),
    ).toThrow(/timeout collateral holds/);
  });

  it("returns timeout queue rent to an actor address distinct from the protected challenger output", () => {
    const actor = "77".repeat(28);
    const rent = availabilityTimeoutRentRefundAddress("Preprod", actor);
    expect(rent).not.toBe(
      credentialToAddress("Preprod", { type: "Key", hash: actor }),
    );
    expect(paymentCredentialOf(rent)).toEqual({ type: "Key", hash: actor });
  });

  it("builds Open from the CommitBlockHeader commitment, then settles and times out from the challenge record and the DA bond pool", async () => {
    const base = await createAvailabilityCommitFixture();
    const f = await commitAvailabilityBlock(base, { payloadBytes: 1 });
    const d = availabilityDeployment(f);
    const header = f.target.headerHash;
    const attested = await attestAvailability(f);
    f.lucid.selectWallet.fromPrivateKey(f.challenger.privateKey);
    const fetchedCommitTxHashes: string[] = [];
    const fetchTransactionCbor = async (txHash: string) => {
      fetchedCommitTxHashes.push(txHash);
      return txHash === f.commitTxHash ? f.commitTxCbor : undefined;
    };
    // The command reads wall time; the emulator keeps its own clock.
    const clock = vi
      .spyOn(Date, "now")
      .mockImplementation(() => f.emulator.now());
    try {
      const context = {
        daChallengeWindowMs: f.timing.daChallengeWindowMs,
        daVerifierScriptHash: f.contracts.daVerifier.withdrawalScriptHash,
        fetchTransactionCbor,
      };
      const snapshotNow = () =>
        SDK.fetchDaAvailabilityChallengeSnapshot(f.lucid, d, header);
      let snapshot = await snapshotNow();
      expect(snapshot.recordDatum).toBeUndefined();
      const openingLovelace =
        parameters.challenger_bond_lovelace +
        parameters.challenge_record_lovelace +
        parameters.max_open_fee_lovelace +
        SDK.daAvailabilityOpenQueueTopUpLovelace(f.lucid, snapshot.queue!);
      const funding = (
        await f.submit(
          "prepare command challenger funding",
          f.lucid.newTx().pay.ToAddress(f.challenger.address, {
            lovelace: openingLovelace,
          }),
          true,
        )
      ).find((utxo) => utxo.assets.lovelace === openingLovelace)!;
      const [collateral] = await f.collateralInputs([funding]);
      const label = (utxo: UTxO) => `${utxo.txHash}#${utxo.outputIndex}`;
      const options = {
        headerHash: header,
        collateralOutRef: label(collateral!),
        fundingOutRef: label(funding),
      };
      const build = (
        snapshot: SDK.DaAvailabilityChallengeSnapshot,
        action: SDK.DaAvailabilityTransactionAction,
      ) =>
        buildAvailabilityCommandTransaction(
          f.lucid,
          d,
          context,
          snapshot,
          action,
          options,
          f.challengerKey,
          new Set(),
        );
      const submitBuilt = async (built: SDK.BuiltDaAvailabilityTransaction) => {
        const signed = await built.tx.sign.withWallet().complete();
        expect(await signed.submit()).toBe(built.txId);
        f.emulator.awaitBlock(1);
        return f.lucid.utxosByOutRef(
          built.expectedOutputs.map((_, outputIndex) => ({
            txHash: built.txId,
            outputIndex,
          })),
        );
      };

      await submitBuilt(await build(snapshot, "open"));
      expect(fetchedCommitTxHashes).toEqual([f.commitTxHash]);
      snapshot = await snapshotNow();
      const record = snapshot.recordDatum!;
      expect(record.commitment).toEqual(attested.commitment);
      expect(record.challenger).toBe(f.challengerKey);
      expect(snapshot.record!.assets.lovelace).toBe(
        parameters.challenge_record_lovelace,
      );

      f.advanceToMs(record.response_deadline + 1_000n);
      expect(
        planAvailabilityCommandAction("timeout", snapshot, Date.now()),
      ).toBe("settle");
      await submitBuilt(await build(snapshot, "settle"));
      snapshot = await snapshotNow();
      expect(
        planAvailabilityCommandAction("timeout", snapshot, Date.now()),
      ).toBe("timeout");

      const pool = snapshot.pool!;
      expect(snapshot.poolDatum).toBe("Bonded");
      const timeout = await build(snapshot, "timeout");
      // A fully backed pool's penalty pays the whole exact fee.
      expect(timeout.feeLovelace).toBe(parameters.da_slash_penalty_lovelace);
      const outputs = await submitBuilt(timeout);
      const rentAddress = availabilityTimeoutRentRefundAddress(
        f.lucid.config().network!,
        f.challengerKey,
      );
      expect(outputs.some((utxo) => utxo.address === rentAddress)).toBe(true);
      const challengerPayouts = outputs.filter(
        (utxo) => utxo.address === f.challenger.address,
      );
      expect(challengerPayouts.map((utxo) => utxo.assets)).toEqual([
        {
          lovelace:
            parameters.challenger_bond_lovelace -
            parameters.max_settlement_fee_lovelace +
            parameters.challenge_record_lovelace +
            parameters.da_bond_lovelace -
            parameters.da_slash_penalty_lovelace,
        },
      ]);
      const slashedPool = outputs.find(
        (utxo) => utxo.assets[f.poolUnit] === 1n,
      )!;
      expect(slashedPool.assets).toEqual({
        ...pool.assets,
        lovelace: pool.assets.lovelace - parameters.da_bond_lovelace,
      });
      expect(slashedPool.datum).toBe(pool.datum);
      expect((await snapshotNow()).queue).toBeUndefined();
    } finally {
      clock.mockRestore();
    }
  }, 300_000);
});
