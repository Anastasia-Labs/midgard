import { existsSync, mkdirSync } from "node:fs";
import { join, resolve } from "node:path";
import { setTimeout as pause } from "node:timers/promises";

import * as SDK from "@al-ft/midgard-sdk";
import { paymentCredentialOf, toUnit } from "@lucid-evolution/lucid";
import { createScalusEvaluator } from "@lucid-evolution/scalus-uplc";
import { Effect } from "effect";
import {
  authenticWatcherDaBondPool,
  deriveWatcherDaBondPoolObservation,
} from "mg-challenger";
import { createPublishedWatcherBlockActor } from "mg-challenger/tests/support/published-block-actor";
import { availabilityDeploymentFromManifest } from "mg-sequencer/commands/availability-challenge-deployment";
import { daBondStatusCommand } from "mg-sequencer/commands/da-bond";
import { daLocalSigners } from "mg-sequencer/da/local-signers";
import { availabilityKupmiosSource } from "mg-sequencer/l1-external/kupmios-availability-source";

import {
  readJourneyArtifact,
  writeJourneyArtifact,
  writeJourneyFile,
} from "./artifacts.js";
import {
  createDaBondPoolCli,
  DaBondCliProcessError,
  spawnDaBondCliProcess,
} from "./da-bond-pool-cli-process.js";
import {
  DA_BOND_POOL_INHERITED_ENV,
  daBondPoolCommitteeExpectedView,
  daBondPoolCommitteeLifecycle,
} from "./da-bond-pool-committee-process.js";
import type {
  DaBondPoolJourneyAlerts,
  DaBondPoolJourneyResume,
  DaBondPoolJourneySnapshot,
  DaBondPoolJourneyStep,
} from "./da-bond-pool-journey.da-bond-pool-journey-port.js";
import { createJourneyBlockCommit } from "./da-bond-pool-live-port.commit-journey-block.js";
import {
  DaBondPoolCommitteeUnavailableError,
  DaBondPoolJourneyQueueNotEmptyError,
  DaBondPoolJourneyResumeMismatchError,
  JOURNEY_DEPLOYMENT_MANIFEST,
  type JourneyBlock,
  type LiveDaBondPoolJourneyPort,
  type LiveDaBondPoolJourneyPortOptions,
  REPOSITORY_ROOT,
  requireResumableQueue,
} from "./da-bond-pool-live-port.commit-within-ledger-validity.js";
import {
  absentBlockStatus,
  findJourneyDaemons,
  readLinuxProcesses,
  requireJourneySeed,
} from "./da-bond-pool-live-port.da-bond-pool-apply-refusal.js";
import { fundJourneyChallenger } from "./da-bond-pool-live-port.fund-challenger.js";
import {
  configureJourneyCommittee,
  prepareJourneyCommitteeRuntime,
} from "./da-bond-pool-live-port.journey-committee.js";
import { openJourneyAvailability } from "./da-bond-pool-live-port.land-availability.js";
import { loadJourneyBondContext } from "./da-bond-pool-live-port.load-bond-context.js";
import {
  ACTION_DEPTH_TIMEOUT_MS,
  COMMIT_FRESH_TIP_MS,
  DaBondJourneySigningMaterialError,
  daBondPoolJourneyDirectory,
  INCLUSION_TIMEOUT_MS,
  JOURNEY_ACCOUNTS_SECRET,
  kupoMatchesEverything,
  type LiveJourneyContext,
  MAX_REMOVAL_STEPS,
  MAX_RESPONSE_TRANSACTIONS,
  MAX_SETTLEMENTS,
  MAX_TRANSIENT_RETRIES,
  outRefOf,
  POLL_MS,
} from "./da-bond-pool-live-port.select-da-bond-pool-challenger-coins.js";
import {
  decodeJourneyTransaction,
  isTransientCanonicalError,
  summarizeDaBondPoolTimeout,
} from "./da-bond-pool-live-port.summarize-da-bond-pool-timeout.js";
import { journeyLucid } from "./journey-lucid.js";
import {
  OGMIOS_MAX_TRANSPORT_OUTAGE_MS,
  readOgmiosTipSlot,
} from "./ledger-tip.js";
import { JOURNEY_ACTION_DEPTH } from "./live-context.js";
import { readThroughTransportFailures } from "./transport-failure.js";

/**
 * Builds the live port. Checks every precondition (no daemon, Kupo indexes
 * everything, root-only queue, owner quorum held) and funds the challenger
 * before returning.
 */
export const createLiveDaBondPoolJourneyPort = async (
  context: LiveJourneyContext,
  options: LiveDaBondPoolJourneyPortOptions = {},
): Promise<LiveDaBondPoolJourneyPort> => {
  const { deployment, accounts, provider, customNetwork, runDirectory } =
    context;
  const { manifest, contracts, chain } = deployment;
  const log =
    options.log ??
    ((line: string) => console.info(`DA bond pool journey: ${line}`));
  // The availability journal needs an absolute, normalized path.
  const artifactDirectory = resolve(
    options.artifactDirectory ?? daBondPoolJourneyDirectory(runDirectory),
  );
  mkdirSync(artifactDirectory, { recursive: true });
  // A resumed run keeps the earlier run's state (journals, committee
  // database and cursor) and writes its evidence apart, so it never
  // overwrites that run's records.
  const evidenceDirectory =
    options.resume === undefined
      ? artifactDirectory
      : join(
          artifactDirectory,
          `resume-${new Date().toISOString().replaceAll(":", "-")}`,
        );
  mkdirSync(evidenceDirectory, { recursive: true });

  // Preconditions that need no chain read.
  const listProcesses = options.listProcesses ?? readLinuxProcesses;
  // The journey daemons must be exactly the adapter's own committee node.
  const checkDaemons = (admitted: ReadonlySet<number>): void => {
    const daemons = findJourneyDaemons(listProcesses(), runDirectory, admitted);
    if (daemons.length > 0)
      throw new Error(
        `Refusing to run the DA bond pool journey while a watcher or DA committee daemon other than its own committee node runs against ${runDirectory}: ${daemons.join("; ")}. Stop the session watcher first: it would contest the journey's challenges, and a committee node holding the payload would answer the withheld block.`,
      );
  };
  checkDaemons(new Set());
  const patternsResponse = await fetch(`${context.kupoUrl}/patterns`, {
    signal: AbortSignal.timeout(20_000),
  });
  if (!patternsResponse.ok)
    throw new Error(
      `Kupo refused its pattern list: HTTP ${patternsResponse.status.toString()}`,
    );
  const patterns: unknown = await patternsResponse.json();
  if (!kupoMatchesEverything(patterns))
    throw new Error(
      `The DA bond pool journey needs Kupo to match "*" (every address); it matches ${JSON.stringify(patterns)}`,
    );

  const accountsSource = join(runDirectory, JOURNEY_ACCOUNTS_SECRET);
  const operatorSeed = requireJourneySeed(accounts, "operator", accountsSource);
  const cosignerSeed = requireJourneySeed(accounts, "cosigner", accountsSource);
  const availabilitySeed = requireJourneySeed(
    accounts,
    "availability",
    accountsSource,
  );
  const daSignerConfig = {
    NETWORK: "Custom" as const,
    L1_OPERATOR_SEED_PHRASE: operatorSeed,
    DA_COSIGNER_SEED_PHRASE: cosignerSeed,
  };
  const seedByRole: Readonly<Record<string, string>> = {
    operator: operatorSeed,
    cosigner: cosignerSeed,
  };
  const localSigners = daLocalSigners(daSignerConfig);

  const newLucid = () =>
    journeyLucid(provider, context, createScalusEvaluator());
  const readLucid = await newLucid();
  const network = readLucid.config().network;
  if (network === undefined || network !== manifest.network)
    throw new Error("Journey Lucid network differs from the deployment");

  // Clock and depth.
  const tipTime = async (): Promise<number> =>
    readLucid.slotToUnixTime(await readOgmiosTipSlot(context.ogmiosUrl));
  const blockHeight = chain.blockHeight;
  if (blockHeight === undefined)
    throw new Error("The journey chain does not report its block height");
  const readBlockHeight = () =>
    readThroughTransportFailures(blockHeight, {
      boundMs: OGMIOS_MAX_TRANSPORT_OUTAGE_MS,
      pause: () => pause(1_000),
    });
  const awaitActionDepth = async (): Promise<void> => {
    const target = (await readBlockHeight()) + JOURNEY_ACTION_DEPTH;
    const deadline = Date.now() + ACTION_DEPTH_TIMEOUT_MS;
    for (;;) {
      const height = await readBlockHeight();
      if (height >= target) return;
      if (Date.now() > deadline)
        throw new Error(
          `The chain stalled at block ${height.toString()} before depth ${JOURNEY_ACTION_DEPTH.toString()}`,
        );
      await pause(1_000);
    }
  };

  // The state queue must hold only its root.
  const sortedQueue = () =>
    SDK.fetchSortedStateQueueUTxOs(readLucid, {
      stateQueueAddress: contracts.stateQueue.spendingScriptAddress,
      stateQueuePolicyId: contracts.stateQueue.policyId,
    });
  const initialQueue = await sortedQueue();
  let resumedB2: JourneyBlock | undefined;
  if (options.resume === undefined) {
    if (initialQueue.length !== 1)
      throw new DaBondPoolJourneyQueueNotEmptyError(initialQueue.length - 1);
  } else {
    const b2Path = join(artifactDirectory, "block-B2.json");
    if (!existsSync(b2Path))
      throw new DaBondPoolJourneyResumeMismatchError(`${b2Path} is missing`);
    resumedB2 = await readJourneyArtifact<JourneyBlock>(b2Path);
    requireResumableQueue(
      initialQueue
        .slice(1)
        .map(({ datum }) =>
          datum.key === "Empty" ? "Empty" : datum.key.Key.key,
        ),
      resumedB2.headerHash,
    );
  }

  const {
    poolValidator,
    parameters,
    journeyParams,
    bondContext,
    refreshBondNow,
    quorum,
  } = await loadJourneyBondContext({
    manifest,
    contracts,
    network,
    readLucid,
    newLucid,
    tipTime,
    localSigners,
    accountsSource,
  });
  const availabilityAddress = accounts.availability.address;

  // The committee node's DA libp2p runtime: fresh libp2p keys and the
  // committee-target runtime manifest from the real
  // `da-libp2p-generate-manifest` process, over the finalized deployment
  // manifest's DA committee. It runs before any transaction of this journey.
  const committeeDirectory = join(artifactDirectory, "committee");
  mkdirSync(committeeDirectory, { recursive: true });
  const manifestPath = join(runDirectory, JOURNEY_DEPLOYMENT_MANIFEST);
  const committeeBin = join(
    REPOSITORY_ROOT,
    "demo/da-committee-node/dist/index.js",
  );
  const cliBin = join(REPOSITORY_ROOT, "demo/mg-sequencer/dist/index.js");
  const owner = join(
    REPOSITORY_ROOT,
    "demo/midgard-mpf-native/native/target/release/architecture-g-owner",
  );
  const missing = [manifestPath, committeeBin, cliBin, owner].filter(
    (path) => !existsSync(path),
  );
  if (missing.length > 0)
    throw new DaBondPoolCommitteeUnavailableError(
      `missing ${missing.join(", ")}`,
    );
  const inheritedEnv = Object.fromEntries(
    DA_BOND_POOL_INHERITED_ENV.flatMap((name) => {
      const value = process.env[name];
      return value === undefined ? [] : [[name, value]];
    }),
  );
  const resumed = options.resume !== undefined;
  const committeeRuntime = await prepareJourneyCommitteeRuntime({
    manifest,
    runDirectory,
    committeeDirectory,
    localSigners,
    cliBin,
    inheritedEnv,
    resumed,
    log,
  });
  // The committee's evidence: its records, logs and settings.
  const committeeEvidenceDirectory = join(evidenceDirectory, "committee");
  mkdirSync(committeeEvidenceDirectory, { recursive: true });

  const { challengerLucid, challengerAddress, challengerKey, plan } =
    await fundJourneyChallenger({
      manifest,
      accounts,
      runDirectory,
      evidenceDirectory,
      parameters,
      operatingLovelace: options.operatingLovelace,
      availabilitySeed,
      newLucid,
      awaitActionDepth,
      log,
    });
  const { committeeNode, cliL1Env } = await configureJourneyCommittee({
    context,
    committeeRuntime,
    committeeDirectory,
    committeeEvidenceDirectory,
    manifestPath,
    committeeBin,
    owner,
    cosignerSeed,
    availabilitySeed,
    challengerKey,
    readLucid,
    newLucid,
    awaitActionDepth,
    checkDaemons,
    expectedView: async () =>
      daBondPoolCommitteeExpectedView(
        await port.poolSnapshot(),
        journeyParams.daBond,
      ),
    resumed,
    log,
  });

  // The da-bond CLI.
  let cliChains = 0;
  const cli = createDaBondPoolCli({
    run: spawnDaBondCliProcess({
      cwd: evidenceDirectory,
      timeoutMs: INCLUSION_TIMEOUT_MS,
      inheritedNames: new Set(DA_BOND_POOL_INHERITED_ENV),
    }),
    command: [process.execPath, cliBin],
    manifestPath,
    env: {
      ...inheritedEnv,
      MIDGARD_CONFIG_MODE: "disabled",
      MIDGARD_DOTENV_MODE: "disabled",
      ...cliL1Env,
    },
    workDirectory: (label) => {
      const directory = join(
        evidenceDirectory,
        "cli",
        `${new Date().toISOString().replaceAll(":", "-")}-${label.replaceAll(" ", "-")}`,
      );
      mkdirSync(directory, { recursive: true });
      return directory;
    },
    // The adapter's own read: the pool output now sits at the transaction.
    confirm: async (txHash) => {
      const deadline = Date.now() + INCLUSION_TIMEOUT_MS;
      for (;;) {
        const holders = await readLucid.utxosAtWithUnit(
          poolValidator.spendingScriptAddress,
          SDK.daBondPoolUnit(poolValidator.policyId),
        );
        if (holders.length === 1 && holders[0]!.txHash === txHash) {
          await awaitActionDepth();
          return true;
        }
        if (Date.now() > deadline) return false;
        await pause(POLL_MS);
      }
    },
    record: async (label, runs) => {
      cliChains += 1;
      await writeJourneyArtifact(
        join(
          evidenceDirectory,
          "cli",
          `${cliChains.toString().padStart(3, "0")}-${label.replaceAll(" ", "-")}.json`,
        ),
        runs,
      );
    },
  });
  mkdirSync(join(evidenceDirectory, "cli"), { recursive: true });

  // The availability command flow, composed from the CLI's steps, on its
  // `--l1 kupmios` source (chain history: unit history, foreign spends).
  const availabilityDeployment = await availabilityDeploymentFromManifest(
    challengerLucid,
    manifest,
  );
  const source = availabilityKupmiosSource({
    lucid: challengerLucid,
    kupoUrl: context.kupoUrl,
    ogmiosUrl: context.ogmiosUrl,
  });
  const retryTransient = async <T>(
    label: string,
    action: () => Promise<T>,
  ): Promise<T> => {
    for (let attempt = 1; ; attempt += 1) {
      try {
        return await action();
      } catch (error) {
        if (
          !isTransientCanonicalError(error) ||
          attempt >= MAX_TRANSIENT_RETRIES
        )
          throw error;
        log(
          `${label}: the canonical source is not ready (${String(error)}); retrying`,
        );
        await pause(POLL_MS);
      }
    }
  };
  // Blocks: commit and attest through the published-block actor. It is built
  // before the journal opens, so no later await can leave the journal open.
  const actor = await createPublishedWatcherBlockActor({
    deployment,
    lucid: deployment.operatorLucid,
    daSignerConfig,
    onStage: (stage) => log(stage),
  });
  const payloadFiles = new Map<string, string>();
  /** A ledger tip fresh enough for a sixty-second backdated lower bound. */
  const awaitFreshTip = async (): Promise<void> => {
    await chain.awaitLedgerTime(chain.now() - COMMIT_FRESH_TIP_MS);
  };
  const { journal, canonicalSnapshot, landAvailability } =
    await openJourneyAvailability({
      manifest,
      provider,
      source,
      retryTransient,
      availabilityDeployment,
      artifactDirectory,
      challengerLucid,
      challengerAddress,
      challengerKey,
      plan,
      payloadFiles,
      awaitFreshTip,
      awaitActionDepth,
      log,
    });

  const blocks = new Map<string, JourneyBlock>(
    resumedB2 === undefined ? [] : [[resumedB2.headerHash, resumedB2]],
  );
  const headerUnit = (headerHash: string) =>
    toUnit(
      contracts.stateQueue.policyId,
      SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX + headerHash,
    );
  const confirmedHeaderHash = async (): Promise<string> => {
    const [root] = await sortedQueue();
    if (root === undefined) throw new Error("The state queue has no root");
    return (
      await Effect.runPromise(
        SDK.getConfirmedStateFromStateQueueDatum(root.datum),
      )
    ).data.headerHash;
  };

  const feePayer = paymentCredentialOf(availabilityAddress).hash;
  const withdrawKeys = [
    ...quorum.map((key) => ({ role: key.role, seed: seedByRole[key.role] })),
    ...(quorum.some((key) => key.keyHash === feePayer)
      ? []
      : [{ role: "fee-payer", seed: availabilitySeed }]),
  ].map(({ role, seed }) => {
    if (seed === undefined)
      throw new DaBondJourneySigningMaterialError(
        [`the ${role} seedPhrase in ${accountsSource}`],
        "It witnesses the pool withdrawal steps.",
      );
    return { role, seed };
  });
  const withdraw = async (
    step: "begin" | "cancel" | "complete",
    complete?: Readonly<{ amount: bigint }>,
  ) => {
    const result = await cli.withdraw({
      step,
      feeAddress: availabilityAddress,
      signers: quorum.map((key) => key.keyHash),
      witnesses: withdrawKeys,
      ...(complete === undefined
        ? {}
        : { complete: { amount: complete.amount, to: availabilityAddress } }),
    });
    log(`withdraw ${step}: ${result.txId}`);
    return result;
  };

  const committeeLifecycle = async (
    phase: "before" | "after",
    step: DaBondPoolJourneyStep,
  ): Promise<void> => {
    const action = daBondPoolCommitteeLifecycle(phase, step);
    if (action === "start") {
      const pid = await committeeNode.start();
      log(
        `committee node started ${phase} step ${step.toString()}: pid ${pid.toString()}`,
      );
    } else if (action === "stop") {
      const exit = await committeeNode.stop();
      log(
        `committee node stopped ${phase} step ${step.toString()}: code ${String(exit.exitCode)}`,
      );
    }
  };

  const resume: DaBondPoolJourneyResume | undefined =
    resumedB2 === undefined
      ? undefined
      : {
          afterStep: 5,
          b2: {
            label: resumedB2.label,
            headerHash: resumedB2.headerHash,
            committedAt: Number(resumedB2.header.endTime),
          },
        };

  const port: LiveDaBondPoolJourneyPort = {
    artifactDirectory: evidenceDirectory,
    ...(resume === undefined ? {} : { resume }),
    hubOraclePolicyId: manifest.contracts.hubOracleMint.scriptHash,
    networkMagic: customNetwork.networkMagic,
    challengerAddress,
    committeeRunning: () => committeeNode.running(),
    dispose: async () => {
      try {
        const exit = await committeeNode.teardown();
        if (exit !== undefined)
          log(
            `committee node stopped: code ${String(exit.exitCode)}, signal ${String(exit.signal)}${exit.killed ? ", killed" : ""}`,
          );
      } finally {
        journal.close();
      }
    },

    // Started before steps 1 and 6, stopped before step 2 and at
    // the end of step 6 (`daBondPoolCommitteeLifecycle`); every stop checks
    // exit 0 on SIGTERM, no daemon left and unchanged submitter UTxOs, so a
    // node that dies or spends fails the step it ran in.
    beforeStep: async (step) => {
      checkDaemons(committeeNode.admitted());
      await committeeLifecycle("before", step);
    },
    afterStep: (step) => committeeLifecycle("after", step),
    // A resumed run starts where the earlier run's checked stop before step
    // 2 left it: the node stopped, B2 Attested, the pool Bonded and backing
    // a bond.
    resumeBeforeStep: async (step) => {
      checkDaemons(committeeNode.admitted());
      if (resume === undefined || step !== 2)
        throw new Error(
          `The DA bond pool journey port resumes only before step 2, not step ${step.toString()}`,
        );
      if (committeeNode.running())
        throw new DaBondPoolJourneyResumeMismatchError(
          "the committee node already runs before step 2",
        );
      const status = await port.blockStatus(resume.b2.headerHash);
      if (status !== "Attested")
        throw new DaBondPoolJourneyResumeMismatchError(
          `B2 ${resume.b2.headerHash} is ${status}, not Attested`,
        );
      const pool = await port.poolSnapshot();
      if (pool.state !== "bonded" || pool.backing < journeyParams.daBond)
        throw new DaBondPoolJourneyResumeMismatchError(
          `the pool is ${pool.state} with backing ${pool.backing.toString()}, not Bonded with a bond of ${journeyParams.daBond.toString()}`,
        );
    },

    params: async () => journeyParams,

    now: tipTime,

    poolSnapshot: async (): Promise<DaBondPoolJourneySnapshot> => {
      const holders = await readLucid.utxosAtWithUnit(
        poolValidator.spendingScriptAddress,
        SDK.daBondPoolUnit(poolValidator.policyId),
      );
      if (holders.length === 0)
        return { state: "missing", lovelace: 0n, backing: 0n };
      await refreshBondNow();
      const status = await daBondStatusCommand(bondContext);
      return {
        state: status.state,
        lovelace: BigInt(status.lovelace),
        backing: BigInt(status.backing),
        ...("unlockAt" in status && status.unlockAt !== undefined
          ? { unlockAt: Number(status.unlockAt) }
          : {}),
        utxoRef: status.poolOutRef,
      };
    },

    observeAlerts: async (): Promise<DaBondPoolJourneyAlerts> => {
      const nowMs = await tipTime();
      const poolAddress = poolValidator.spendingScriptAddress;
      const policyId = poolValidator.policyId;
      const watcher = deriveWatcherDaBondPoolObservation({
        pool: authenticWatcherDaBondPool({
          utxos: await readLucid.utxosAt(poolAddress),
          policyId,
          address: poolAddress,
        }),
        policyId,
        parameters,
        nowMs: BigInt(nowMs),
      });
      const committee = await committeeNode.observe();
      return {
        watcher: {
          underBacked: watcher.alerts.underBacked,
          withdrawing: watcher.alerts.withdrawing,
        },
        committee: {
          readinessReasons: committee.readinessReasons,
          events: committee.events,
          process: committee.process,
        },
      };
    },

    commitBlock: createJourneyBlockCommit({
      context,
      actor,
      source,
      retryTransient,
      readLucid,
      sortedQueue,
      headerUnit,
      blocks,
      evidenceDirectory,
      awaitFreshTip,
      awaitActionDepth,
      log,
    }),

    open: async (headerHash) => {
      checkDaemons(committeeNode.admitted());
      const { txId } = await landAvailability(headerHash, "open", ["open"]);
      const snapshot = await canonicalSnapshot(headerHash);
      const record = snapshot.recordDatum;
      if (record === undefined)
        throw new Error(`Open ${txId} left no challenge record`);
      return { txId, responseDeadline: Number(record.response_deadline) };
    },

    respondAll: async (headerHash) => {
      const block = blocks.get(headerHash);
      if (block === undefined)
        throw new Error(`Block ${headerHash} was not committed by this port`);
      const payloadFile = join(evidenceDirectory, `payload-${headerHash}.cbor`);
      await writeJourneyFile(payloadFile, block.payloadEnvelopeCbor);
      payloadFiles.set(headerHash, payloadFile);
      const txIds: string[] = [];
      for (;;) {
        const snapshot = await canonicalSnapshot(headerHash);
        if (!snapshot.tranches.some(({ datum }) => "Active" in datum))
          return { txIds };
        if (txIds.length >= MAX_RESPONSE_TRANSACTIONS)
          throw new Error(
            `Responding to ${headerHash} took more than ${MAX_RESPONSE_TRANSACTIONS.toString()} publications`,
          );
        txIds.push(
          (await landAvailability(headerHash, "respond", ["publish"])).txId,
        );
      }
    },

    settle: async (headerHash) => {
      const txIds: string[] = [];
      for (;;) {
        const snapshot = await canonicalSnapshot(headerHash);
        const record = snapshot.recordDatum;
        const terminal = snapshot.terminalDatum;
        if (
          record === undefined ||
          terminal === undefined ||
          terminal.next_tranche_index >=
            BigInt(record.commitment.tranche_descriptors.length)
        )
          return { txIds };
        if (txIds.length >= MAX_SETTLEMENTS)
          throw new Error(
            `Settling ${headerHash} took more than ${MAX_SETTLEMENTS.toString()} settlements`,
          );
        txIds.push(
          (await landAvailability(headerHash, "settle", ["settle"])).txId,
        );
      }
    },

    close: async (headerHash) => ({
      txId: (await landAvailability(headerHash, "close", ["close"])).txId,
    }),

    awaitTime: async (posixMs) => chain.awaitLedgerTime(posixMs),

    timeout: async (headerHash) => {
      const { txId, snapshot } = await landAvailability(
        headerHash,
        "timeout",
        ["timeout"],
        (built, planned) => {
          const pool = planned.pool;
          if (pool === undefined)
            throw new Error("Timeout snapshot holds no DA bond pool");
          const expectedFeePart = SDK.planDaBondPoolSlash({
            poolLovelace: pool.assets.lovelace ?? 0n,
            parameters,
          }).feePart;
          if (built.timeoutFeePartLovelace !== expectedFeePart)
            throw new Error(
              `Timeout fee part ${String(built.timeoutFeePartLovelace)} differs from the pool slash plan ${expectedFeePart.toString()}`,
            );
        },
      );
      const record = journal.findTransaction(txId);
      if (record === null)
        throw new Error(`Timeout ${txId} is missing from the journal`);
      const pool = snapshot.pool;
      if (pool === undefined || typeof pool.datum !== "string")
        throw new Error("Timeout snapshot holds no DA bond pool datum");
      const landed = decodeJourneyTransaction(record.intent.signedCbor);
      const summary = summarizeDaBondPoolTimeout({
        txId,
        fee: landed.fee,
        inputs: landed.inputs,
        outputs: landed.outputs,
        pool: {
          outRef: outRefOf(pool),
          address: poolValidator.spendingScriptAddress,
          unit: SDK.daBondPoolUnit(poolValidator.policyId),
          lovelace: pool.assets.lovelace ?? 0n,
          datum: pool.datum,
        },
        challengerAddress,
        ...(snapshot.terminalDatum === undefined
          ? {}
          : {
              challengerRemainingLovelace:
                snapshot.terminalDatum.remaining_challenger_lovelace,
            }),
      });
      await writeJourneyArtifact(
        join(evidenceDirectory, `timeout-${headerHash}.json`),
        summary,
      );
      return summary;
    },

    removeOrPrune: async (headerHash) => {
      const txIds: string[] = [];
      for (;;) {
        const present = await readLucid.utxosAtWithUnit(
          contracts.stateQueue.spendingScriptAddress,
          headerUnit(headerHash),
        );
        if (present.length === 0) return { txIds };
        if (txIds.length >= MAX_REMOVAL_STEPS)
          throw new Error(
            `Removing ${headerHash} took more than ${MAX_REMOVAL_STEPS.toString()} steps`,
          );
        txIds.push(
          (await landAvailability(headerHash, "timeout", ["remove", "prune"]))
            .txId,
        );
      }
    },

    topUp: async (amount) => {
      const result = await cli.topUp({ amount, walletSeed: availabilitySeed });
      log(`top-up ${amount.toString()}: ${result.txId}`);
      return { txId: result.txId, cli: result.cli };
    },

    beginWithdraw: async () => {
      const { txId, cli: evidence, output } = await withdraw("begin");
      const status = output.status as { unlockAt?: unknown } | undefined;
      const unlockAt = Number(status?.unlockAt);
      if (!Number.isSafeInteger(unlockAt))
        throw new DaBondCliProcessError(
          `da-bond assemble for withdraw begin ${txId} printed no status.unlockAt`,
          [evidence.submit],
        );
      return { txId, unlockAt, cli: evidence };
    },

    cancelWithdraw: async () => {
      const { txId, cli: evidence } = await withdraw("cancel");
      return { txId, cli: evidence };
    },

    completeWithdraw: async (amount) => {
      const { txId, cli } = await withdraw("complete", { amount });
      return { txId, cli };
    },
    blockStatus: async (headerHash) => {
      const outputs = await readLucid.utxosAtWithUnit(
        contracts.stateQueue.spendingScriptAddress,
        headerUnit(headerHash),
      );
      if (outputs.length > 1)
        throw new Error(`Header ${headerHash} has multiple queue outputs`);
      const output = outputs[0];
      if (output === undefined)
        return absentBlockStatus(headerHash, await confirmedHeaderHash());
      const { availability_challenge: challenge } = await Effect.runPromise(
        Effect.flatMap(
          SDK.getLinkedListNodeViewFromUTxO(output),
          SDK.getStateQueueNodeFromStateQueueDatum,
        ),
      );
      if (challenge === null) return "Attested";
      return "Challenged" in challenge ? "Challenged" : "Published";
    },
  };
  return port;
};
