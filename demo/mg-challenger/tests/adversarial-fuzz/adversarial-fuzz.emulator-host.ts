import { mkdtemp, realpath, rm, writeFile } from "node:fs/promises";
import { join } from "node:path";
import { performance } from "node:perf_hooks";

import { SELECTED_DEPLOYMENT_PROFILE } from "@al-ft/midgard-core/deployment-profile";
import { resolveProverSigner } from "@al-ft/midgard-fault-proofs/runtime";
import { recordCrossBlockRawEmulator } from "@al-ft/midgard-fault-proofs/test-support/cross-block-raw-emulator";
import type { FraudProofWorkflowTerminal } from "@al-ft/midgard-fault-proofs/workflow/identity";
import {
  FRAUD_PROOF_L1_SOURCE,
  type FraudProofL1Source,
} from "@al-ft/midgard-fault-proofs/workflow/l1-source";
import { watcherSha256CanonicalJson } from "@al-ft/midgard-replica/canonical-json";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import {
  Data,
  type Emulator,
  generateEmulatorAccount,
} from "@lucid-evolution/lucid";
import { publishWorkflowDeployment } from "mg-sequencer/tests/helpers/published-workflow-deployment.publish-workflow-deployment";
import { createPublishedWorkflowDeploymentAccounts } from "mg-sequencer/tests/helpers/published-workflow-deployment.submit-published-initialization";
import { vi } from "vitest";

import { createWatcherFaultProofApplication } from "../../src/fault-proofs/fault-proof-application.create-watcher-fault-proof-readiness-application.js";
import { watcherReplayAvailabilityAuthority } from "../../src/fault-proofs/replayed-ledger.js";
import { parseWatcherConfig } from "../../src/runtime/config.parse-watcher-config.js";
import { createPublishedWatcherBlockActor } from "../support/published-block-actor.create-published-watcher-block-actor.js";
import { createPublishedWatcherDeploymentAuthority } from "../support/published-deployment-authority.js";
import { testStorageRoot } from "../support/test-storage-root.js";
import {
  formatFuzzFailure,
  installVanRossemTelemetryGuard,
  makeExtendedRng,
} from "./adversarial-fuzz.config.js";
import { driveValidationTraceDispute } from "./adversarial-fuzz.emulator-host.dispute.js";
import {
  assertDaHashPreimageFailClosed,
  assertExpectedDecision,
  assertHonestBlocksHealthy,
  assertPostRemovalMultiBlockInvariants,
  buildCaseTelemetry,
  classifyFromObs,
  commitScenarioChain,
} from "./adversarial-fuzz.emulator-host.invariants.js";
import {
  captureStateQueueSnapshot,
  runDaHashPreimageRawScenario,
  selectHeaderObservation,
} from "./adversarial-fuzz.emulator-host.observations.js";
import {
  driveWatcherFaultProof,
  type SubmitHook,
} from "./adversarial-fuzz.emulator-host.restart.js";
import {
  advancePastHistoryProtection,
  buildRawWatcherConfig,
  captureEmulatorSnapshot,
  createEmulatorProvider,
  createScenarioReplayedLedger,
  fundHostWalletsAndTxOrderRef,
  restoreEmulatorSnapshot,
  settleSchedulerAndReadGenesis,
} from "./adversarial-fuzz.emulator-host.setup.js";
import {
  createL1EventMinters,
  makeEmulatorLucid,
} from "./adversarial-fuzz.l1-events.js";
import type {
  AdversarialBuildContext,
  AdversarialScenario,
  BuiltHeaderBlock,
  CaseTelemetry,
} from "./adversarial-fuzz.types.js";

export type AdversarialFuzzHostOptions = Readonly<{
  readonly rootSeed?: number;
}>;

export type AdversarialFuzzHost = Readonly<{
  readonly runScenario: (
    scenario: AdversarialScenario,
  ) => Promise<CaseTelemetry>;
  readonly close: () => Promise<void>;
}>;

const withEmulatorClock = async <T>(
  emulator: Emulator,
  fn: () => Promise<T>,
): Promise<T> => {
  const spy = vi.spyOn(Date, "now").mockImplementation(() => emulator.now());
  try {
    return await fn();
  } finally {
    spy.mockRestore();
  }
};

export const createAdversarialFuzzHost = async (
  options?: AdversarialFuzzHostOptions,
): Promise<AdversarialFuzzHost> => {
  const previousProverKey = process.env.MIDGARD_WATCHER_PROVER_KEY;
  const recorder = recordCrossBlockRawEmulator();
  const accounts = createPublishedWorkflowDeploymentAccounts();
  const deployment = await publishWorkflowDeployment({ accounts });
  const guard = installVanRossemTelemetryGuard();
  const directory = await realpath(
    await mkdtemp(join(testStorageRoot, "adversarial-fuzz-")),
  );
  const cleanup = async (): Promise<void> => {
    guard.restore();
    recorder.restore();
    if (previousProverKey === undefined) {
      delete process.env.MIDGARD_WATCHER_PROVER_KEY;
    } else {
      process.env.MIDGARD_WATCHER_PROVER_KEY = previousProverKey;
    }
    await rm(directory, { recursive: true, force: true });
  };

  try {
    const emulator = deployment.emulator;
    const env = await withEmulatorClock(emulator, async () => {
      await advancePastHistoryProtection(deployment);
      const blockActor = await createPublishedWatcherBlockActor({
        deployment,
        lucid: deployment.operatorLucid,
        daSignerConfig: {
          L1_OPERATOR_SEED_PHRASE: accounts.operator.seedPhrase,
          DA_COSIGNER_SEED_PHRASE: accounts.cosigner.seedPhrase,
          NETWORK: SELECTED_DEPLOYMENT_PROFILE.network,
        },
      });
      await blockActor.onboardOperator();
      const proverAcc = generateEmulatorAccount({ lovelace: 0n });
      const resolvedProver = resolveProverSigner({
        network: deployment.manifest.network,
        walletSeedPhrase: proverAcc.seedPhrase,
      });
      const forcedPublisherSigner = resolveProverSigner({
        network: deployment.manifest.network,
        walletSeedPhrase: accounts.operator.seedPhrase,
      });
      const txOrderMintRefUtxo = await fundHostWalletsAndTxOrderRef(
        deployment,
        resolvedProver.address,
        blockActor.address,
        forcedPublisherSigner.address,
      );
      const forcedLucid = await makeEmulatorLucid(
        deployment,
        createEmulatorProvider(emulator, () => undefined),
      );
      forcedPublisherSigner.selectWallet(forcedLucid);
      const l1Minters = createL1EventMinters({
        deployment,
        txOrderMintRefUtxo,
        forcedPublisherLucid: forcedLucid,
      });
      const genesis = await settleSchedulerAndReadGenesis(deployment);
      const depAuthority = await createPublishedWatcherDeploymentAuthority({
        deployment,
        directory,
        fundingProfiles: [],
        programCommitments: {
          "computation-thread-policy-v1": watcherSha256CanonicalJson({
            computationThreadPolicyId:
              deployment.contracts.computationThread.policyId,
          }),
        },
      });
      const rawWatcherConfig = buildRawWatcherConfig(deployment, directory);
      const configPath = join(directory, "watcher.json");
      await writeFile(configPath, JSON.stringify(rawWatcherConfig));
      return {
        actor: blockActor,
        proverAccount: proverAcc,
        proverSigner: resolvedProver,
        forcedPublisherLucid: forcedLucid,
        minters: l1Minters,
        ...genesis,
        authority: depAuthority,
        watcherConfigPath: configPath,
        watcherConfig: parseWatcherConfig(rawWatcherConfig),
        baseSnapshot: captureEmulatorSnapshot(emulator),
      };
    });

    const baseRowCount = recorder.rows.length;
    const baseSignedKeys = new Set(recorder.signedCbors.keys());
    const baseAcceptedKeys = new Set(recorder.acceptedTransactions.keys());
    const restoreBaseState = (): void => {
      restoreEmulatorSnapshot(emulator, env.baseSnapshot);
      env.forcedPublisherLucid.clearUTxOOverride();
      recorder.rows.length = baseRowCount;
      for (const k of [...recorder.signedCbors.keys()]) {
        if (!baseSignedKeys.has(k)) recorder.signedCbors.delete(k);
      }
      for (const k of [...recorder.acceptedTransactions.keys()]) {
        if (!baseAcceptedKeys.has(k)) recorder.acceptedTransactions.delete(k);
      }
    };

    const availabilityAuthority = watcherReplayAvailabilityAuthority(
      env.authority.deploymentAuthority.deploymentIdentity,
    );
    const geometry = SDKDa.availabilityResponseGeometry(
      deployment.manifest.availabilityChallenge!.responseGeometry,
    );
    const daResponseGeometry = {
      chunkByteLength: Number(geometry.chunk_byte_length),
      trancheByteLength: Number(geometry.tranche_byte_length),
      maxTrancheCount: Number(geometry.max_tranche_count),
    };
    let activeSubmitHook: SubmitHook | undefined;
    const setSubmitHook = (hook: SubmitHook | undefined): void => {
      activeSubmitHook = hook;
    };
    const emulatorProvider = createEmulatorProvider(
      emulator,
      () => activeSubmitHook,
    );
    const l1Source: FraudProofL1Source = {
      sourceVersion: FRAUD_PROOF_L1_SOURCE,
      snapshotAuthority: () => recorder.authority,
    };
    const hubOraclePolicyId =
      env.authority.deploymentAuthority.deploymentIdentity.hubOraclePolicyId;

    const runScenario = async (
      scenario: AdversarialScenario,
    ): Promise<CaseTelemetry> =>
      await withEmulatorClock(emulator, async () => {
        const startedAt = performance.now();
        let mutationSummary: string | undefined;
        let captureActive = false;
        try {
          restoreBaseState();
          process.env.MIDGARD_WATCHER_PROVER_KEY = env.proverAccount.seedPhrase;
          const ctx: AdversarialBuildContext = {
            rng: makeExtendedRng(scenario.seed),
            seed: scenario.seed,
            operatorVkey: env.actor.operatorVkey,
            genesisHeaderHash: env.genesisHeaderHash,
            genesisUtxosRoot: env.genesisUtxosRoot,
            genesisEndTime: env.genesisEndTime,
            l1SlotConfig: deployment.manifest.l1SlotConfig,
            nowMs: () => emulator.now(),
            blockSlotFor: (ms) =>
              BigInt(deployment.operatorLucid.unixTimeToSlot(Number(ms))),
            advanceToMs: async (ms) => {
              await deployment.chain.awaitLedgerTime(ms);
            },
            ...env.minters,
          };
          const built = await scenario.build(ctx);
          // Seed this isolated scenario's fee schedule on the restored NFT.
          if (built.protocolFees) {
            const unit = SDK.protocolParamsUnit(
              deployment.contracts.protocolParams.policyId,
            );
            const output = Object.values(emulator.ledger).find(
              ({ utxo }) => utxo.assets[unit] === 1n,
            )!.utxo;
            const params = Data.from(output.datum!, SDK.MidgardProtocolParams);
            output.datum = Data.to(
              {
                ...params,
                min_fee_a: built.protocolFees.minFeeA,
                min_fee_b: built.protocolFees.minFeeB,
              },
              SDK.MidgardProtocolParams,
            );
          }
          mutationSummary = built.mutationSummary;
          const honestBlocks = built.honestBlocks ?? [];
          const commitChain: readonly BuiltHeaderBlock[] = [
            built.predecessor,
            ...honestBlocks.map((e) => e.block),
            built.candidate,
            ...(built.descendantBlocks ?? []),
          ];
          await commitScenarioChain({
            deployment,
            commitBlock: (block, anchorUtxo) =>
              env.actor.commit(block, anchorUtxo),
            rootUnit: env.rootUnit,
            commitChain,
          });

          const stateQueueSnapshot = await captureStateQueueSnapshot({
            deployment,
            deploymentAuthority: env.authority.deploymentAuthority,
          });
          const obsFor = (targetHeaderHash: string) =>
            selectHeaderObservation(stateQueueSnapshot, targetHeaderHash);
          const observations = await obsFor(built.candidate.headerHash);
          const createFreshApplication = async () =>
            createWatcherFaultProofApplication({
              watcherConfig: env.watcherConfig,
              l1: { provider: emulatorProvider, source: () => l1Source },
              replayedLedger: await createScenarioReplayedLedger({
                deployment,
                built,
                daResponseGeometry,
                availabilityAuthority,
                daBindingsByHeaderHash: observations.daBindingsByHeaderHash,
              }),
              deploymentAuthority: env.authority.deploymentAuthority,
              infrastructure: {
                manifestPath: env.authority.manifestPath,
                blueprintPath: env.authority.blueprintPath,
                deploymentInfoPath: env.authority.deploymentInfoPath,
              },
              fundingProfileOverlay: env.authority.fundingProfileOverlay,
            });

          let activeApplication = await createFreshApplication();
          const finishTelemetry = (
            classifiedDecision: CaseTelemetry["classifiedDecision"],
            classifiedCategory: CaseTelemetry["classifiedCategory"],
            restarted: boolean,
          ): CaseTelemetry => {
            const proofTxs = guard.endCapture();
            captureActive = false;
            return buildCaseTelemetry({
              scenario,
              built,
              proofTxs,
              classifiedDecision,
              classifiedCategory,
              restarted,
              durationMs: Math.round(performance.now() - startedAt),
            });
          };

          try {
            await assertHonestBlocksHealthy({
              application: activeApplication,
              honestBlocks,
              obsFor,
            });

            guard.beginCapture(scenario.id);
            captureActive = true;
            if (scenario.mode === "da_hash_preimage_raw") {
              await assertDaHashPreimageFailClosed(
                activeApplication,
                hubOraclePolicyId,
                built.candidate.headerHash,
                observations,
              );
              const leaves = built.rawTransactionsLeaves;
              if (!leaves?.length) {
                throw new Error(
                  "da_hash_preimage_raw omitted rawTransactionsLeaves",
                );
              }
              const terminal = await runDaHashPreimageRawScenario({
                deployment,
                provider: emulatorProvider,
                proverSigner: env.proverSigner,
                l1Source,
                observation: observations.observation,
                rawTransactionsLeaves: leaves,
                proofMaterials: activeApplication.proofMaterials,
              });
              await assertPostRemovalMultiBlockInvariants(
                deployment,
                activeApplication,
                built,
                "daHashPreimage",
                terminal,
              );
              return finishTelemetry("fault_detected", "daHashPreimage", false);
            }

            const rawDecision = await classifyFromObs(
              activeApplication,
              observations,
            );
            const decision = assertExpectedDecision(
              scenario,
              built,
              rawDecision,
            );
            if (decision === null) {
              return finishTelemetry(rawDecision.decision, null, false);
            }

            const common = {
              deployment,
              application: activeApplication,
              decision,
              observations,
              hubOraclePolicyId,
              watcherConfigPath: env.watcherConfigPath,
              ...(scenario.restartAfterTx === undefined
                ? {}
                : { restartAfterTx: scenario.restartAfterTx }),
              setSubmitHook,
              createFreshApplication,
              onApplicationReplaced: (app: typeof activeApplication) => {
                activeApplication = app;
              },
            };
            let terminal: FraudProofWorkflowTerminal;
            let restarted = false;
            if (
              decision.category === "validationTraceDispute" ||
              scenario.mode === "validation_trace_dispute"
            ) {
              ({ terminal, activeApplication, restarted } =
                await driveValidationTraceDispute({
                  ...common,
                  built,
                  operatorVkey: env.actor.operatorVkey,
                  ...(scenario.disputeDefense
                    ? { disputeDefense: scenario.disputeDefense }
                    : {}),
                }));
            } else {
              ({ terminal, activeApplication, restarted } =
                await driveWatcherFaultProof({
                  ...common,
                  headerHash: built.candidate.headerHash,
                }));
            }

            await assertPostRemovalMultiBlockInvariants(
              deployment,
              activeApplication,
              built,
              decision.category,
              terminal,
            );
            return finishTelemetry(
              decision.decision,
              decision.category,
              restarted,
            );
          } finally {
            setSubmitHook(undefined);
            if (captureActive) {
              guard.endCapture();
              captureActive = false;
            }
            await activeApplication.close();
          }
        } catch (error) {
          const rootSeed = scenario.rootSeed ?? options?.rootSeed;
          throw new Error(
            formatFuzzFailure({
              id: scenario.id,
              family: scenario.family,
              direction: scenario.direction,
              seed: scenario.seed,
              ...(rootSeed === undefined ? {} : { rootSeed }),
              reproFilter: scenario.id,
              ...(mutationSummary === undefined ? {} : { mutationSummary }),
              detail:
                error instanceof Error
                  ? (error.stack ?? error.message)
                  : String(error),
            }),
          );
        }
      });

    return Object.freeze({ runScenario, close: cleanup });
  } catch (error) {
    await cleanup();
    throw error;
  }
};
