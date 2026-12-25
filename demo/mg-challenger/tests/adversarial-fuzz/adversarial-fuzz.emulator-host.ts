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
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { generateEmulatorAccount, Lucid } from "@lucid-evolution/lucid";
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
  assertHonestBlocksHealthy,
  assertPostRemovalMultiBlockInvariants,
  classifyFromObs,
  commitScenarioChain,
  summarizeProofTelemetry,
} from "./adversarial-fuzz.emulator-host.invariants.js";
import {
  buildStateQueueObservations,
  runDaHashPreimageRawScenario,
} from "./adversarial-fuzz.emulator-host.observations.js";
import {
  driveWatcherFaultProof,
  driveWatcherFaultProofWithRestart,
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
import { createL1EventMinters } from "./adversarial-fuzz.l1-events.js";
import type {
  AdversarialBuildContext,
  AdversarialScenario,
  BuiltHeaderBlock,
  CaseTelemetry,
} from "./adversarial-fuzz.types.js";

export type AdversarialFuzzHost = Readonly<{
  readonly runScenario: (
    scenario: AdversarialScenario,
  ) => Promise<CaseTelemetry>;
  readonly close: () => Promise<void>;
}>;

export const createAdversarialFuzzHost =
  async (): Promise<AdversarialFuzzHost> => {
    const previousProverKey = process.env.MIDGARD_WATCHER_PROVER_KEY;
    const recorder = recordCrossBlockRawEmulator();
    const accounts = createPublishedWorkflowDeploymentAccounts();
    const deployment = await publishWorkflowDeployment({ accounts });
    const guard = installVanRossemTelemetryGuard();
    const dateNowSpy = vi
      .spyOn(Date, "now")
      .mockImplementation(() => deployment.emulator.now());
    const directory = await realpath(
      await mkdtemp(join(testStorageRoot, "adversarial-fuzz-")),
    );
    const cleanup = async (): Promise<void> => {
      dateNowSpy.mockRestore();
      guard.restore();
      recorder.restore();
      if (previousProverKey === undefined)
        delete process.env.MIDGARD_WATCHER_PROVER_KEY;
      else process.env.MIDGARD_WATCHER_PROVER_KEY = previousProverKey;
      await rm(directory, { recursive: true, force: true });
    };

    try {
      await advancePastHistoryProtection(deployment);
      const actor = await createPublishedWatcherBlockActor({
        deployment,
        lucid: deployment.operatorLucid,
        daSignerConfig: {
          L1_OPERATOR_SEED_PHRASE: accounts.operator.seedPhrase,
          DA_COSIGNER_SEED_PHRASE: accounts.cosigner.seedPhrase,
          NETWORK: SELECTED_DEPLOYMENT_PROFILE.network,
        },
      });
      await actor.onboardOperator();
      const proverAccount = generateEmulatorAccount({ lovelace: 0n });
      const proverSigner = resolveProverSigner({
        network: deployment.manifest.network,
        walletSeedPhrase: proverAccount.seedPhrase,
      });
      const forcedPublisherSigner = resolveProverSigner({
        network: deployment.manifest.network,
        walletSeedPhrase: accounts.operator.seedPhrase,
      });
      const txOrderMintRefUtxo = await fundHostWalletsAndTxOrderRef(
        deployment,
        proverSigner.address,
        actor.address,
        forcedPublisherSigner.address,
      );
      const { rootUnit, genesisHeaderHash, genesisUtxosRoot, genesisEndTime } =
        await settleSchedulerAndReadGenesis(deployment);
      const authority = await createPublishedWatcherDeploymentAuthority({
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
      const watcherConfigPath = join(directory, "watcher.json");
      await writeFile(watcherConfigPath, JSON.stringify(rawWatcherConfig));
      const watcherConfig = parseWatcherConfig(rawWatcherConfig);

      const emulator = deployment.emulator;
      const baseSnapshot = captureEmulatorSnapshot(emulator);
      const baseRowCount = recorder.rows.length;
      const baseSignedKeys = new Set(recorder.signedCbors.keys());
      const baseAcceptedKeys = new Set(recorder.acceptedTransactions.keys());
      const restoreBaseState = (): void => {
        restoreEmulatorSnapshot(emulator, baseSnapshot);
        recorder.rows.length = baseRowCount;
        for (const k of [...recorder.signedCbors.keys()]) {
          if (!baseSignedKeys.has(k)) recorder.signedCbors.delete(k);
        }
        for (const k of [...recorder.acceptedTransactions.keys()]) {
          if (!baseAcceptedKeys.has(k)) recorder.acceptedTransactions.delete(k);
        }
      };

      const availabilityAuthority = watcherReplayAvailabilityAuthority(
        authority.deploymentAuthority.deploymentIdentity,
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
        authority.deploymentAuthority.deploymentIdentity.hubOraclePolicyId;

      const runScenario = async (
        scenario: AdversarialScenario,
      ): Promise<CaseTelemetry> => {
        const startedAt = performance.now();
        let mutationSummary: string | undefined;
        let captureActive = false;
        const scenarioDateSpy = vi
          .spyOn(Date, "now")
          .mockImplementation(() => emulator.now());
        try {
          restoreBaseState();
          process.env.MIDGARD_WATCHER_PROVER_KEY = proverAccount.seedPhrase;
          const forcedPublisherLucid = await Lucid(
            createEmulatorProvider(emulator, () => undefined),
            deployment.manifest.network,
            deployment.manifest.network === "Custom"
              ? { slotConfig: deployment.manifest.l1SlotConfig }
              : {},
          );
          forcedPublisherSigner.selectWallet(forcedPublisherLucid);
          const minters = createL1EventMinters({
            deployment,
            txOrderMintRefUtxo,
            forcedPublisherLucid,
          });
          const ctx: AdversarialBuildContext = {
            rng: makeExtendedRng(scenario.seed),
            seed: scenario.seed,
            operatorVkey: actor.operatorVkey,
            genesisHeaderHash,
            genesisUtxosRoot,
            genesisEndTime,
            l1SlotConfig: deployment.manifest.l1SlotConfig,
            nowMs: () => emulator.now(),
            blockSlotFor: (ms) =>
              BigInt(deployment.operatorLucid.unixTimeToSlot(Number(ms))),
            advanceToMs: async (ms) => {
              await deployment.chain.awaitLedgerTime(ms);
            },
            ...minters,
          };
          const built = await scenario.build(ctx);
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
            commitBlock: (block, anchorUtxo) => actor.commit(block, anchorUtxo),
            rootUnit,
            commitChain,
          });

          const obsFor = (targetHeaderHash: string) =>
            buildStateQueueObservations({
              deployment,
              deploymentAuthority: authority.deploymentAuthority,
              targetHeaderHash,
            });
          const observations = await obsFor(built.candidate.headerHash);
          const createFreshApplication = async () =>
            createWatcherFaultProofApplication({
              watcherConfig,
              l1: { provider: emulatorProvider, source: () => l1Source },
              replayedLedger: await createScenarioReplayedLedger({
                deployment,
                built,
                publishCandidateToDa: true,
                daResponseGeometry,
                availabilityAuthority,
                daBindingsByHeaderHash: observations.daBindingsByHeaderHash,
              }),
              deploymentAuthority: authority.deploymentAuthority,
              infrastructure: {
                manifestPath: authority.manifestPath,
                blueprintPath: authority.blueprintPath,
                deploymentInfoPath: authority.deploymentInfoPath,
              },
              fundingProfileOverlay: authority.fundingProfileOverlay,
            });

          let activeApplication = await createFreshApplication();
          const finishTelemetry = (
            classifiedDecision: CaseTelemetry["classifiedDecision"],
            classifiedCategory: CaseTelemetry["classifiedCategory"],
            restarted: boolean,
          ): CaseTelemetry => {
            const proofTxs = guard.endCapture();
            captureActive = false;
            if (classifiedCategory === null && proofTxs.length !== 0) {
              throw new Error(
                `Expected 0 proof txs for healthy block, got ${proofTxs.length.toString()}`,
              );
            }
            if (classifiedCategory !== null && proofTxs.length < 1) {
              throw new Error(
                `Expected >= 1 proof tx for ${classifiedCategory}`,
              );
            }
            return {
              id: scenario.id,
              family: scenario.family,
              direction: scenario.direction,
              seed: scenario.seed,
              classifiedDecision,
              classifiedCategory,
              proofTxCount: proofTxs.length,
              ...summarizeProofTelemetry(proofTxs, scenario.id),
              durationMs: Math.round(performance.now() - startedAt),
              ...(restarted ? { restarted: true } : {}),
              ...(built.oracleVerdict === undefined
                ? {}
                : { oracleValid: built.oracleVerdict.valid }),
              ...(scenario.scaleTag === undefined
                ? {}
                : { scaleTag: scenario.scaleTag }),
            };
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
                proverSigner,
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

            const decision = await classifyFromObs(
              activeApplication,
              observations,
            );
            const expectHealthy =
              built.oracleVerdict !== undefined
                ? built.oracleVerdict.valid ||
                  built.oracleVerdict.unansweredByDesign === true
                : scenario.expectHealthy === true;
            if (expectHealthy) {
              if (decision.decision !== "healthy") {
                throw new Error(
                  `Expected healthy${built.oracleVerdict ? ` (oracle: ${built.oracleVerdict.reason})` : ""}, got decision=${decision.decision} category=${decision.decision === "fault_detected" ? decision.category : "none"}`,
                );
              }
              return finishTelemetry(decision.decision, null, false);
            }
            if (decision.decision !== "fault_detected") {
              const oracleDetail =
                built.oracleVerdict === undefined
                  ? ""
                  : ` oracle="${built.oracleVerdict.reason}" mutation="${built.mutationSummary}" seed=${scenario.seed.toString()}`;
              throw new Error(
                `Expected fault_detected, got decision=${decision.decision}${decision.decision === "unprovable" ? ` reason=${decision.reason} violation=${decision.violationId}` : ""}${oracleDetail}`,
              );
            }
            if (
              scenario.expectedCategories.length > 0 &&
              !scenario.expectedCategories.includes(decision.category)
            ) {
              throw new Error(
                `Category ${decision.category} not in expected [${scenario.expectedCategories.join(", ")}]`,
              );
            }

            const common = {
              deployment,
              application: activeApplication,
              decision,
              hubOraclePolicyId,
              watcherConfigPath,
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
                  observations,
                  operatorVkey: actor.operatorVkey,
                  ...(scenario.disputeDefense
                    ? { disputeDefense: scenario.disputeDefense }
                    : {}),
                  ...(scenario.restartAfterTx === undefined
                    ? {}
                    : { restartAfterTx: scenario.restartAfterTx }),
                  setSubmitHook,
                  createFreshApplication,
                }));
            } else if (
              scenario.restartAfterTx !== undefined &&
              scenario.restartAfterTx > 0
            ) {
              ({ terminal, activeApplication, restarted } =
                await driveWatcherFaultProofWithRestart({
                  ...common,
                  observations,
                  headerHash: built.candidate.headerHash,
                  restartAfterTx: scenario.restartAfterTx,
                  setSubmitHook,
                  createFreshApplication,
                }));
            } else {
              terminal = await driveWatcherFaultProof({
                ...common,
                headerHash: built.candidate.headerHash,
              });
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
          throw new Error(
            formatFuzzFailure({
              id: scenario.id,
              family: scenario.family,
              direction: scenario.direction,
              seed: scenario.seed,
              ...(mutationSummary === undefined ? {} : { mutationSummary }),
              detail:
                error instanceof Error
                  ? (error.stack ?? error.message)
                  : String(error),
            }),
          );
        } finally {
          scenarioDateSpy.mockRestore();
        }
      };

      return Object.freeze({ runScenario, close: cleanup });
    } catch (error) {
      await cleanup();
      throw error;
    }
  };
