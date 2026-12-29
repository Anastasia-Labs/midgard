import { mkdir, mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

import * as SDK from "@al-ft/midgard-sdk";
import {
  CML,
  Data,
  Emulator,
  generateEmulatorAccount,
  Lucid,
  paymentCredentialOf,
  toUnit,
  type UTxO,
} from "@lucid-evolution/lucid";
import {
  type PublishedDaAttestationOutcome,
  PublishedTransactionExpiredError,
  PublishedTransactionSubmissionError,
} from "mg-challenger/tests/support/published-block-actor";
import { afterEach, expect, it, vi } from "vitest";

import { readJourneyArtifact, writeJourneyArtifact } from "./artifacts.js";
import type { JourneyBlock, JourneyFixtureStage } from "./fixture.js";
import { fixtureJourneyLedgerAt } from "./journey-fixture-ledger.test-support.js";
import {
  createPreparedJourneyFixture,
  createTransactionJourneyFixture,
} from "./staging.create-transaction-journey-fixture.js";
import { type JourneyFaultPreparationInput } from "./staging.decode-journey-retained-block.js";
import { buildRecoveryStageBlocks } from "./staging-recovery.funded-block.test-support.js";
import { stateQueueOutputs } from "./staging-recovery.queue-output.test-support.js";
import { signedAttempt } from "./staging-recovery.signed-attempt.test-support.js";

const actorFactory = vi.hoisted(() => vi.fn());
vi.mock(
  "mg-challenger/tests/support/published-block-actor",
  async (original) => ({
    ...(await original<
      typeof import("mg-challenger/tests/support/published-block-actor")
    >()),
    createPublishedWatcherBlockActor: actorFactory,
  }),
);

const directories: string[] = [];
afterEach(async () => {
  actorFactory.mockReset();
  await Promise.all(
    directories
      .splice(0)
      .map((directory) => rm(directory, { recursive: true, force: true })),
  );
});

/** Real checkpoints, retained payloads and SDK datums; only chain/actor I/O is controlled. */
const openStage = async (funded = false) => {
  const directory = await mkdtemp(join(tmpdir(), "journey-staging-recovery-"));
  directories.push(directory);
  const account = generateEmulatorAccount({ lovelace: 100_000_000n });
  const publisher = generateEmulatorAccount({ lovelace: 100_000_000n });
  const emulator = new Emulator([account, publisher]);
  const lucid = await Lucid(emulator, "Custom");
  lucid.selectWallet.fromSeed(account.seedPhrase);
  const publisherLucid = await Lucid(emulator, "Custom");
  publisherLucid.selectWallet.fromSeed(publisher.seedPhrase);
  const operatorVkey = paymentCredentialOf(account.address).hash;
  const { predecessor, current } = await buildRecoveryStageBlocks({
    operatorVkey,
    address: account.address,
    funded,
  });
  const policyId = "ab".repeat(28);
  const protocolParamsPolicyId = "bc".repeat(28);
  const protocolParamsUnit = SDK.protocolParamsUnit(protocolParamsPolicyId);
  const protocolParamsUtxo: UTxO = {
    txHash: "44".repeat(32),
    outputIndex: 0,
    address: account.address,
    assets: { lovelace: 2_000_000n, [protocolParamsUnit]: 1n },
    datum: Data.to(
      {
        updater_script_hash: "00".repeat(28),
        updater_data: Data.castTo(
          { owners: [operatorVkey], threshold: 1n },
          SDK.MultisigConfig,
        ),
        min_fee_a: 0n,
        min_fee_b: 0n,
        pending_fee_update: null,
        l1_slot_config: { zero_time: 0n, zero_slot: 0n, slot_length: 1_000n },
        protocol_treasury_credential: { ScriptCredential: ["00".repeat(28)] },
        operator_allow_list: null,
      },
      SDK.MidgardProtocolParams,
    ),
  };
  const originalUtxoByUnit = lucid.utxoByUnit.bind(lucid);
  lucid.utxoByUnit = (requestedUnit) =>
    requestedUnit === protocolParamsUnit
      ? Promise.resolve(protocolParamsUtxo)
      : originalUtxoByUnit(requestedUnit);
  const commitTxHash = "22".repeat(32);
  const { unit, queueOutput } = stateQueueOutputs({
    policyId,
    address: account.address,
    commitTxHash,
  });
  const committedDa = "cd".repeat(32);
  const removalTxHash = "55".repeat(32);
  const outputs = new Map<string, UTxO>([
    [unit(predecessor.headerHash), queueOutput(predecessor, committedDa)],
  ]);
  const rootUnit = toUnit(policyId, SDK.STATE_QUEUE_ROOT_ASSET_NAME);
  outputs.set(rootUnit, {
    txHash: "33".repeat(32),
    outputIndex: 0,
    address: account.address,
    assets: { lovelace: 5_000_000n, [rootUnit]: 1n },
    datum: SDK.encodeLinkedListNodeView({
      key: "Empty",
      next: { Key: { key: predecessor.headerHash } },
      data: 0n,
    }),
  });
  let removeWhenRetained = false;
  let inputsLive = false;
  const readOutputs = vi.fn(async (_address: string, requestedUnit: string) => {
    const output = outputs.get(requestedUnit);
    return output === undefined ? [] : [output];
  });
  const retain = vi.fn(async (block: JourneyBlock) => {
    if (removeWhenRetained && block.headerHash === current.headerHash)
      outputs.delete(unit(current.headerHash));
  });
  const actions: string[] = [];
  const actor = {
    operatorVkey,
    operatorActive: vi.fn(async () => false),
    onboardOperator: vi.fn(async () => {
      actions.push("onboard");
    }),
    commit: vi.fn(
      async (
        block: JourneyBlock,
        _anchor?: UTxO,
        _onSigned?: (signed: {
          txHash: string;
          signedCbor: string;
        }) => Promise<void>,
      ) => {
        actions.push("commit");
        outputs.set(unit(block.headerHash), queueOutput(block, committedDa));
        return commitTxHash;
      },
    ),
    attest: vi.fn(
      async (block: JourneyBlock): Promise<PublishedDaAttestationOutcome> => {
        const [output] = await readOutputs(
          account.address,
          unit(block.headerHash),
        );
        if (output !== undefined)
          return { kind: "attested", txHash: output.txHash };
        return {
          kind: "corrected",
          headerHash: block.headerHash,
          removalTxHash,
          removedStateQueueOutRef: `${commitTxHash}#0`,
          fraudProofOutRef: `${"66".repeat(32)}#0`,
        };
      },
    ),
  };
  actorFactory.mockResolvedValue(actor);
  const checkpointPath = join(directory, "staged.json");
  const hubOraclePolicyId = "ef".repeat(28);
  const checkpoint = { hubOraclePolicyId, predecessor, current, commitTxHash };
  // Staging uses only these deployment ports; no launcher or live configuration is involved.
  const context = {
    runDirectory: directory,
    accounts: {
      operator: { seedPhrase: account.seedPhrase },
      publisher: { seedPhrase: publisher.seedPhrase },
      cosigner: { seedPhrase: publisher.seedPhrase },
    },
    provider: {
      getUtxosWithUnit: readOutputs,
      // A signed commit's inputs: unspent while `keepInputsLive` holds.
      getUtxosByOutRef: vi.fn(
        async (outRefs: { txHash: string; outputIndex: number }[]) =>
          inputsLive ? outRefs : [],
      ),
    },
    deployment: {
      manifest: {
        contracts: { hubOracleMint: { scriptHash: hubOraclePolicyId } },
      },
      operatorLucid: lucid,
      publisherLucid,
      chain: {
        now: () => 61_000,
        delaySlots: async () => {},
        awaitLedgerTime: async () => {},
      },
      contracts: {
        stateQueue: { policyId, spendingScriptAddress: account.address },
        protocolParams: {
          policyId: protocolParamsPolicyId,
          spendingScriptAddress: account.address,
        },
      },
    },
  } as unknown as JourneyFixtureStage["context"];
  const fixture = createTransactionJourneyFixture(
    "networkId",
    async () => current,
  );
  const onStage = vi.fn();
  // "unreadable" is a hard reader failure, never permission to rebuild.
  let recoveryStatus:
    | "expired"
    | "invalidated"
    | "included"
    | "pending"
    | "unreadable" = "expired";
  const recoveryReads = vi.fn();
  // What staging had done each time it reported the fault committed.
  const faultCommits: string[][] = [];
  const stageInput = (): JourneyFixtureStage => ({
    context,
    ledgerAt: fixtureJourneyLedgerAt([predecessor, current]),
    directory,
    retain,
    onFaultCommitted: (fault) => {
      if (fault.headerHash === current.headerHash)
        faultCommits.push([...actions]);
    },
    onStage,
    readSignedCommitRecovery: async (attempt) => {
      recoveryReads(attempt);
      if (recoveryStatus === "unreadable")
        throw new Error("Recorded transaction bytes are unreadable");
      return {
        transactionHash: attempt.txHash,
        signedTransactionCborHex: attempt.signedCbor,
        status: recoveryStatus,
        reason:
          recoveryStatus === "expired"
            ? "its inputs are unspent past validity slot " +
              CML.Transaction.from_cbor_hex(attempt.signedCbor).body().ttl()
            : `authenticated ${recoveryStatus}`,
      };
    },
  });
  const stage = (more: Partial<JourneyFixtureStage> = {}) =>
    fixture.stage({ ...stageInput(), ...more });
  return {
    directory,
    // Commits one prerequisite history block through the fault preparation,
    // then stops before any fault is built.
    stageHistory: async () => {
      const stop = new Error("history block committed");
      let history: Awaited<
        ReturnType<JourneyFaultPreparationInput["commitHistoryBlock"]>
      >;
      await expect(
        createPreparedJourneyFixture(
          "networkId",
          async ({ commitHistoryBlock }) => {
            history = await commitHistoryBlock("recovery", async () => current);
            throw stop;
          },
        ).stage(stageInput()),
      ).rejects.toBe(stop);
      return history!;
    },
    actor,
    recoveryReads,
    pinWallet: vi.spyOn(lucid, "overrideUTxOs"),
    pinSuccessorWallet: vi.spyOn(publisherLucid, "overrideUTxOs"),
    actions,
    faultCommits,
    emulator,
    onStage,
    setRecoveryStatus: (status: typeof recoveryStatus) => {
      recoveryStatus = status;
    },
    keepInputsLive: () => {
      inputsLive = true;
    },
    checkpoint,
    checkpointPath,
    current,
    context,
    stage,
    removalTxHash,
    publishTarget: (txHash = commitTxHash) =>
      outputs.set(
        unit(current.headerHash),
        queueOutput(current, committedDa, txHash),
      ),
    removeOnRetention: () => {
      removeWhenRetained = true;
    },
  };
};

it("resumes a committed target without rebuilding the commit", async () => {
  const fixture = await openStage();
  await writeJourneyArtifact(fixture.checkpointPath, fixture.checkpoint);
  fixture.publishTarget();

  const staged = await fixture.stage();
  expect(staged.current.headerHash).toBe(fixture.current.headerHash);
  expect(staged.target).toEqual({
    kind: "attested",
    txHash: fixture.checkpoint.commitTxHash,
  });
  expect(fixture.actor.onboardOperator).not.toHaveBeenCalled();
  expect(fixture.actor.attest).toHaveBeenCalledTimes(1);
  expect(fixture.actor.commit).not.toHaveBeenCalled();
  expect(fixture.actions).toEqual([]);
  expect(await readJourneyArtifact(fixture.checkpointPath)).toEqual(
    fixture.checkpoint,
  );
});

it("starts observation after retaining healthy history and before preparing the fault", async () => {
  const fixture = await openStage();
  await writeJourneyArtifact(fixture.checkpointPath, fixture.checkpoint);
  const stop = new Error("observer startup reached before fault preparation");
  const onHealthyPredecessor = vi.fn(async (headerHash: string) => {
    expect(headerHash).toBe(fixture.checkpoint.predecessor.headerHash);
    expect(fixture.actor.onboardOperator).not.toHaveBeenCalled();
    expect(fixture.actor.commit).not.toHaveBeenCalled();
    expect(fixture.actor.attest).not.toHaveBeenCalled();
    throw stop;
  });
  await expect(fixture.stage({ onHealthyPredecessor })).rejects.toBe(stop);
  expect(onHealthyPredecessor).toHaveBeenCalledOnce();
});

it("authenticates a correction between the commit and the queue lookup", async () => {
  const fixture = await openStage();
  await writeJourneyArtifact(fixture.checkpointPath, fixture.checkpoint);
  fixture.publishTarget();
  fixture.removeOnRetention();

  const staged = await fixture.stage();
  expect(staged.current.headerHash).toBe(fixture.current.headerHash);
  expect(staged.target).toEqual({
    kind: "corrected",
    headerHash: fixture.current.headerHash,
    removalTxHash: fixture.removalTxHash,
    removedStateQueueOutRef: `${fixture.checkpoint.commitTxHash}#0`,
    fraudProofOutRef: `${"66".repeat(32)}#0`,
  });
  expect(fixture.actions).toEqual([]);
  expect(fixture.actor.onboardOperator).not.toHaveBeenCalled();
  expect(fixture.actor.commit).not.toHaveBeenCalled();
  expect(fixture.actor.attest).toHaveBeenCalledWith(
    expect.objectContaining({ headerHash: fixture.current.headerHash }),
  );
  const persisted = {
    ...fixture.checkpoint,
    target: staged.target,
  };
  expect(await readJourneyArtifact(fixture.checkpointPath)).toEqual(persisted);

  // A restart reauthenticates the persisted correction without rebonding.
  const resumed = await fixture.stage();
  expect(resumed.target).toEqual(staged.target);
  expect(fixture.actor.attest).toHaveBeenCalledTimes(2);
  expect(await readJourneyArtifact(fixture.checkpointPath)).toEqual(persisted);
});

it("onboards an unsigned uncommitted target before committing and attesting it", async () => {
  const fixture = await openStage();
  const { commitTxHash: _, ...unsigned } = fixture.checkpoint;
  await writeJourneyArtifact(fixture.checkpointPath, unsigned);

  const staged = await fixture.stage();
  expect(staged.current.headerHash).toBe(fixture.current.headerHash);
  expect(staged.target).toEqual({
    kind: "attested",
    txHash: fixture.checkpoint.commitTxHash,
  });
  expect(fixture.actions).toEqual(["onboard", "commit"]);
  expect(fixture.actor.attest).toHaveBeenCalledTimes(1);
  expect(await readJourneyArtifact(fixture.checkpointPath)).toEqual(
    fixture.checkpoint,
  );
  // Our node's hold watch starts at the fault's commit and again on resume.
  await fixture.stage();
  expect(fixture.faultCommits).toEqual([
    ["onboard", "commit"],
    ["onboard", "commit"],
  ]);
});

it.each([true, false])(
  "reconciles a signed commit before any registration, original output live=%s",
  async (live) => {
    const fixture = await openStage();
    const lucid = fixture.context.deployment.operatorLucid;
    const signed = await (
      await lucid
        .newTx()
        .pay.ToAddress(await lucid.wallet().address(), { lovelace: 5_000_000n })
        .complete({ localUPLCEval: true })
    ).sign
      .withWallet()
      .complete();
    const signedCommit = {
      txHash: signed.toHash(),
      signedCbor: signed.toCBOR(),
    };
    expect(
      CML.hash_transaction(
        CML.Transaction.from_cbor_hex(signedCommit.signedCbor).body(),
      ).to_hex(),
    ).toBe(signedCommit.txHash);
    const { commitTxHash: _, ...unsigned } = fixture.checkpoint;
    await writeJourneyArtifact(fixture.checkpointPath, {
      ...unsigned,
      signedCommit,
    });
    if (live) {
      fixture.setRecoveryStatus("included");
      fixture.publishTarget(signedCommit.txHash);
      await fixture.stage();
      expect(await readJourneyArtifact(fixture.checkpointPath)).toEqual({
        ...unsigned,
        signedCommit,
        commitTxHash: signedCommit.txHash,
      });
    } else {
      fixture.setRecoveryStatus("unreadable");
      await expect(fixture.stage()).rejects.toThrow(
        "Recorded transaction bytes are unreadable",
      );
      expect(await readJourneyArtifact(fixture.checkpointPath)).toEqual({
        ...unsigned,
        signedCommit,
      });
    }
    expect(fixture.actor.onboardOperator).not.toHaveBeenCalled();
    expect(fixture.actor.commit).not.toHaveBeenCalled();
  },
);

it("retires a persisted signed commit that expired unsubmitted and completes the journey from the current state", async () => {
  const fixture = await openStage();
  const lucid = fixture.context.deployment.operatorLucid;
  // Interrupted after persisting the signed bytes, before submission; the
  // validity bound then passes with every input still unspent.
  const signed = await (
    await lucid
      .newTx()
      .pay.ToAddress(await lucid.wallet().address(), { lovelace: 5_000_000n })
      .validTo(fixture.emulator.now() + 5_000)
      .complete({ localUPLCEval: true })
  ).sign
    .withWallet()
    .complete();
  const signedCommit = {
    txHash: signed.toHash(),
    signedCbor: signed.toCBOR(),
  };
  const expiresAtSlot = CML.Transaction.from_cbor_hex(signedCommit.signedCbor)
    .body()
    .ttl();
  expect(expiresAtSlot).toBeDefined();
  fixture.emulator.awaitSlot(Number(expiresAtSlot) + 100);
  expect(lucid.currentSlot()).toBeGreaterThan(Number(expiresAtSlot) + 60);
  fixture.keepInputsLive();
  const { commitTxHash: _, ...unsigned } = fixture.checkpoint;
  await writeJourneyArtifact(fixture.checkpointPath, {
    ...unsigned,
    signedCommit,
  });

  // Resuming completes automatically: the impossible attempt is retired and
  // a fresh commit is built from the current protocol state.
  const staged = await fixture.stage();
  expect(staged.current.headerHash).toBe(fixture.current.headerHash);
  expect(staged.target).toEqual({
    kind: "attested",
    txHash: fixture.checkpoint.commitTxHash,
  });
  expect(fixture.actions).toEqual(["onboard", "commit"]);
  expect(fixture.onStage).toHaveBeenCalledWith(
    expect.stringContaining(
      `fault commit ${signedCommit.txHash} retired: its inputs are unspent past validity slot ${expiresAtSlot}`,
    ),
  );
  expect(await readJourneyArtifact(fixture.checkpointPath)).toEqual({
    ...unsigned,
    commitTxHash: fixture.checkpoint.commitTxHash,
  });

  // A further restart finds the completed commit and never sees the retired bytes.
  await fixture.stage();
  expect(fixture.actor.commit).toHaveBeenCalledTimes(1);
  expect(fixture.actor.onboardOperator).toHaveBeenCalledTimes(1);
});

it("reauthenticates a saved correction after rollback", async () => {
  const fixture = await openStage();
  const saved = {
    ...fixture.checkpoint,
    target: { kind: "corrected", removalTxHash: fixture.removalTxHash },
  };
  await writeJourneyArtifact(fixture.checkpointPath, saved);
  fixture.publishTarget();
  const staged = await fixture.stage();
  expect(staged.target.kind).toBe("attested");
  expect(fixture.actor.attest).toHaveBeenCalledWith(expect.anything());
  expect(await readJourneyArtifact(fixture.checkpointPath)).toEqual(
    fixture.checkpoint,
  );
  expect(fixture.actor.commit).not.toHaveBeenCalled();
  expect(fixture.actions).toEqual([]);
});

it.each(["included", "expired", "invalidated"] as const)(
  "reconciles an initial submission error as %s and completes staging without restart",
  async (status) => {
    const fixture = await openStage();
    const { commitTxHash: _, ...draft } = fixture.checkpoint;
    await writeJourneyArtifact(fixture.checkpointPath, draft);
    const attempt = signedAttempt();
    fixture.setRecoveryStatus(status);
    fixture.actor.commit.mockImplementationOnce(
      async (_block, _anchor, onSigned) => {
        await onSigned!(attempt);
        expect(await readJourneyArtifact(fixture.checkpointPath)).toMatchObject(
          { signedCommit: attempt },
        );
        fixture.pinWallet.mockClear();
        if (status === "included") fixture.publishTarget(attempt.txHash);
        throw new PublishedTransactionSubmissionError(
          attempt.txHash,
          new Error(
            "All inputs are spent. Transaction has probably already been included",
          ),
        );
      },
    );
    const staged = await fixture.stage();
    expect(staged.target.kind).toBe("attested");
    expect(fixture.recoveryReads).toHaveBeenCalledExactlyOnceWith(attempt);
    expect(fixture.pinWallet).not.toHaveBeenCalled();
    expect(fixture.actor.commit).toHaveBeenCalledTimes(
      status === "included" ? 1 : 2,
    );
    const saved = await readJourneyArtifact(fixture.checkpointPath);
    expect(saved).toMatchObject({
      commitTxHash:
        status === "included"
          ? attempt.txHash
          : fixture.checkpoint.commitTxHash,
    });
    if (status !== "included") expect(saved).not.toHaveProperty("signedCommit");
  },
);

it("reconciles a missing-output timeout before replacing a commitment already included", async () => {
  const fixture = await openStage();
  const { commitTxHash: _, ...draft } = fixture.checkpoint;
  await writeJourneyArtifact(fixture.checkpointPath, draft);
  const attempt = signedAttempt();
  fixture.setRecoveryStatus("included");
  fixture.actor.commit.mockImplementationOnce(
    async (_block, _anchor, onSigned) => {
      await onSigned!(attempt);
      fixture.publishTarget(attempt.txHash);
      throw new PublishedTransactionExpiredError(
        "header commit",
        attempt.txHash,
        120_000,
      );
    },
  );
  await fixture.stage();
  expect(fixture.recoveryReads).toHaveBeenCalledExactlyOnceWith(attempt);
  expect(fixture.actor.commit).toHaveBeenCalledOnce();
  expect(await readJourneyArtifact(fixture.checkpointPath)).toMatchObject({
    commitTxHash: attempt.txHash,
  });
});

it("keeps an ambiguous initial attempt through pending observations without rebuilding", async () => {
  const fixture = await openStage();
  const { commitTxHash: _, ...draft } = fixture.checkpoint;
  await writeJourneyArtifact(fixture.checkpointPath, draft);
  const attempt = signedAttempt();
  fixture.recoveryReads
    .mockImplementationOnce(() => fixture.setRecoveryStatus("pending"))
    .mockImplementationOnce(() => fixture.setRecoveryStatus("pending"))
    .mockImplementationOnce(() => {
      fixture.setRecoveryStatus("included");
      fixture.publishTarget(attempt.txHash);
    });
  fixture.actor.commit.mockImplementationOnce(
    async (_block, _anchor, onSigned) => {
      await onSigned!(attempt);
      throw new PublishedTransactionSubmissionError(
        attempt.txHash,
        new Error("response lost"),
      );
    },
  );
  await fixture.stage();
  expect(fixture.recoveryReads).toHaveBeenCalledTimes(3);
  expect(fixture.actor.commit).toHaveBeenCalledOnce();
  expect(await readJourneyArtifact(fixture.checkpointPath)).toMatchObject({
    signedCommit: attempt,
    commitTxHash: attempt.txHash,
  });
});

it.each(["construction", "identity", "unreadable"] as const)(
  "does not convert %s failure into permission to rebuild",
  async (failure) => {
    const fixture = await openStage();
    const { commitTxHash: _, ...draft } = fixture.checkpoint;
    await writeJourneyArtifact(fixture.checkpointPath, draft);
    const attempt = signedAttempt();
    fixture.setRecoveryStatus("unreadable");
    fixture.actor.commit.mockImplementationOnce(
      async (_block, _anchor, onSigned) => {
        if (failure === "construction") throw new Error("cannot construct");
        await onSigned!(attempt);
        if (failure === "identity")
          throw new Error(
            "Submitted header hash differs from its signed transaction",
          );
        throw new PublishedTransactionSubmissionError(
          attempt.txHash,
          new Error("RPC rejected"),
        );
      },
    );
    await expect(fixture.stage()).rejects.toThrow(
      failure === "construction"
        ? "cannot construct"
        : failure === "identity"
          ? "differs"
          : "unreadable",
    );
    expect(fixture.actor.commit).toHaveBeenCalledOnce();
    expect(fixture.recoveryReads).toHaveBeenCalledTimes(
      failure === "unreadable" ? 1 : 0,
    );
    if (failure !== "construction")
      expect(await readJourneyArtifact(fixture.checkpointPath)).toMatchObject({
        signedCommit: attempt,
      });
  },
);

it("reconciles a history submission failure and replaces it from an unpinned wallet", async () => {
  const fixture = await openStage();
  await mkdir(join(fixture.directory, "work/journeys"), { recursive: true });
  await writeJourneyArtifact(
    join(fixture.directory, "work/journeys/head.json"),
    {
      hubOraclePolicyId: fixture.checkpoint.hubOraclePolicyId,
      block: fixture.checkpoint.predecessor,
    },
  );
  const attempt = signedAttempt();
  fixture.setRecoveryStatus("invalidated");
  fixture.actor.commit.mockImplementationOnce(
    async (_block, _anchor, onSigned) => {
      await onSigned!(attempt);
      fixture.pinWallet.mockClear();
      throw new PublishedTransactionSubmissionError(
        attempt.txHash,
        new Error("inputs spent"),
      );
    },
  );
  const history = await fixture.stageHistory();
  expect(history.commitTxHash).toBe(fixture.checkpoint.commitTxHash);
  expect(fixture.recoveryReads).toHaveBeenCalledExactlyOnceWith(attempt);
  expect(fixture.pinWallet).not.toHaveBeenCalled();
  expect(fixture.actor.commit).toHaveBeenCalledTimes(2);
});

it("reconciles a successor submission failure and replaces it from an unpinned wallet", async () => {
  const fixture = await openStage(true);
  await writeJourneyArtifact(fixture.checkpointPath, fixture.checkpoint);
  const staged = await fixture.stage();
  const attempt = signedAttempt();
  fixture.setRecoveryStatus("invalidated");
  fixture.actor.commit.mockImplementationOnce(
    async (_block, _anchor, onSigned) => {
      await onSigned!(attempt);
      fixture.pinSuccessorWallet.mockClear();
      throw new PublishedTransactionSubmissionError(
        attempt.txHash,
        new Error("inputs spent"),
      );
    },
  );
  const successor = await staged.commitHonestSuccessor({
    beforeCommit: async () => {},
  });
  expect(successor.commitTxHash).toBe(fixture.checkpoint.commitTxHash);
  expect(fixture.recoveryReads).toHaveBeenCalledExactlyOnceWith(attempt);
  expect(fixture.pinSuccessorWallet).not.toHaveBeenCalled();
  expect(fixture.actor.commit).toHaveBeenCalledTimes(2);
});

it("does not replace a locally timed-out commit while canonical recovery still sees it pending", async () => {
  const fixture = await openStage();
  const { commitTxHash: _, ...draft } = fixture.checkpoint;
  await writeJourneyArtifact(fixture.checkpointPath, draft);
  const attempt = signedAttempt();
  const commit = fixture.actor.commit.getMockImplementation()!;
  fixture.recoveryReads
    .mockImplementationOnce(() => fixture.setRecoveryStatus("pending"))
    .mockImplementationOnce(() => fixture.setRecoveryStatus("pending"))
    .mockImplementationOnce(() => fixture.setRecoveryStatus("expired"));
  fixture.actor.commit
    .mockImplementationOnce(async (_block, _anchor, onSigned) => {
      await onSigned!(attempt);
      fixture.pinWallet.mockClear();
      // Local TTL + grace has passed, but the node has not yet advanced its
      // canonical boundary and the original still reserves the mempool inputs.
      throw new PublishedTransactionExpiredError(
        "header commit",
        attempt.txHash,
        120_000,
      );
    })
    .mockImplementationOnce(async (...args) => {
      expect(fixture.recoveryReads).toHaveBeenCalledTimes(3);
      expect(fixture.pinWallet).not.toHaveBeenCalled();
      return commit(...args);
    });
  // Our node's work is readied once, on the replayed predecessor, and handed
  // over just before each commit attempt.
  await fixture.stage({
    beforeFaultCommit: async ({ header, ledger }) => {
      fixture.actions.push(`ready ${ledger.root === header.utxosRoot}`);
      return async () => void fixture.actions.push("hand over");
    },
  });
  expect(fixture.actor.commit).toHaveBeenCalledTimes(2);
  expect(fixture.actions.slice(0, 5).join()).toBe(
    "onboard,ready true,hand over,hand over,commit",
  );
  expect(await readJourneyArtifact(fixture.checkpointPath)).not.toHaveProperty(
    "signedCommit",
  );
});
