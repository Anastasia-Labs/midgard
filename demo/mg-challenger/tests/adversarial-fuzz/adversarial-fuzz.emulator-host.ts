import { mkdtemp, realpath, rm, writeFile } from "node:fs/promises";
import { join } from "node:path";
import { performance } from "node:perf_hooks";

import { DEPLOYMENT_MANIFEST_L1_FINALITY } from "@al-ft/midgard-core/deployment-manifest-identity";
import { SELECTED_DEPLOYMENT_PROFILE } from "@al-ft/midgard-core/deployment-profile";
import { resolveProverSigner } from "@al-ft/midgard-fault-proofs/runtime";
import { recordCrossBlockRawEmulator } from "@al-ft/midgard-fault-proofs/test-support/cross-block-raw-emulator";
import {
  FRAUD_PROOF_L1_SOURCE,
  type FraudProofL1Source,
} from "@al-ft/midgard-fault-proofs/workflow/l1-source";
import { watcherSha256CanonicalJson } from "@al-ft/midgard-replica/canonical-json";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import {
  generateEmulatorAccount,
  type Provider,
  toUnit,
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
import {
  buildStateQueueObservations,
  driveWatcherFaultProof,
  runDaHashPreimageRawScenario,
} from "./adversarial-fuzz.emulator-host.observations.js";
import {
  advancePastHistoryProtection,
  assertPostRemovalInvariants,
  buildRawWatcherConfig,
  captureEmulatorSnapshot,
  createScenarioReplayedLedger,
  ensureCommitWindow,
  fundHostWalletsAndTxOrderRef,
  restoreEmulatorSnapshot,
  settleSchedulerAndReadGenesis,
  summarizeProofTelemetry,
} from "./adversarial-fuzz.emulator-host.setup.js";
import { createL1EventMinters } from "./adversarial-fuzz.l1-events.js";
import type {
  AdversarialBuildContext,
  AdversarialScenario,
  CaseTelemetry,
  SinglePartyFaultCategory,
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
      if (previousProverKey === undefined) {
        delete process.env.MIDGARD_WATCHER_PROVER_KEY;
      } else {
        process.env.MIDGARD_WATCHER_PROVER_KEY = previousProverKey;
      }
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
      const txOrderMintRefUtxo = await fundHostWalletsAndTxOrderRef(
        deployment,
        proverSigner.address,
        actor.address,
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

      const baseSnapshot = captureEmulatorSnapshot(deployment.emulator);
      const baseRowCount = recorder.rows.length;
      const baseSignedKeys = new Set(recorder.signedCbors.keys());
      const baseAcceptedKeys = new Set(recorder.acceptedTransactions.keys());

      const restoreBaseState = (): void => {
        restoreEmulatorSnapshot(deployment.emulator, baseSnapshot);
        recorder.rows.length = baseRowCount;
        for (const key of [...recorder.signedCbors.keys()]) {
          if (!baseSignedKeys.has(key)) recorder.signedCbors.delete(key);
        }
        for (const key of [...recorder.acceptedTransactions.keys()]) {
          if (!baseAcceptedKeys.has(key)) {
            recorder.acceptedTransactions.delete(key);
          }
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
      const emulator = deployment.emulator;
      // Delegate through a plain Provider object so Lucid keeps Preprod's
      // manifest slotConfig instead of overwriting it with Emulator's live slot.
      const emulatorProvider: Provider = {
        getProtocolParameters: () => emulator.getProtocolParameters(),
        getUtxos: (addressOrCredential) =>
          emulator.getUtxos(addressOrCredential),
        getUtxosWithUnit: (addressOrCredential, unit) =>
          emulator.getUtxosWithUnit(addressOrCredential, unit),
        getUtxoByUnit: (unit) => emulator.getUtxoByUnit(unit),
        getUtxosByOutRef: (outRefs) => emulator.getUtxosByOutRef(outRefs),
        getDelegation: (rewardAddress) => emulator.getDelegation(rewardAddress),
        getDatum: (datumHash) => emulator.getDatum(datumHash),
        awaitTx: (txHash) => emulator.awaitTx(txHash),
        submitTx: (tx) => emulator.submitTx(tx),
        evaluateTx: (tx, additionalUTxOs) =>
          emulator.evaluateTx(tx, additionalUTxOs),
      };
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
          .mockImplementation(() => deployment.emulator.now());
        try {
          restoreBaseState();
          process.env.MIDGARD_WATCHER_PROVER_KEY = proverAccount.seedPhrase;
          const minters = createL1EventMinters({
            deployment,
            txOrderMintRefUtxo,
          });
          const ctx: AdversarialBuildContext = {
            rng: makeExtendedRng(scenario.seed),
            seed: scenario.seed,
            operatorVkey: actor.operatorVkey,
            genesisHeaderHash,
            genesisUtxosRoot,
            genesisEndTime,
            l1SlotConfig: deployment.manifest.l1SlotConfig,
            nowMs: () => deployment.emulator.now(),
            blockSlotFor: (unixTimeMs) =>
              BigInt(
                deployment.operatorLucid.unixTimeToSlot(Number(unixTimeMs)),
              ),
            advanceToMs: async (targetUnixTimeMs) => {
              await deployment.chain.awaitLedgerTime(targetUnixTimeMs);
            },
            mintDeposit: minters.mintDeposit,
            mintWithdrawal: minters.mintWithdrawal,
            mintForcedTxOrder: minters.mintForcedTxOrder,
          };
          const built = await scenario.build(ctx);
          mutationSummary = built.mutationSummary;

          const [liveRoot] = await deployment.operatorLucid.utxosAtWithUnit(
            deployment.contracts.stateQueue.spendingScriptAddress,
            rootUnit,
          );
          if (liveRoot === undefined) {
            throw new Error("State queue root UTxO missing before commit");
          }
          await ensureCommitWindow(deployment, built.predecessor);
          await actor.commit(built.predecessor, liveRoot);
          const predUnit = toUnit(
            deployment.contracts.stateQueue.policyId,
            SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX +
              built.predecessor.headerHash,
          );
          const [predUtxo] = await deployment.operatorLucid.utxosAtWithUnit(
            deployment.contracts.stateQueue.spendingScriptAddress,
            predUnit,
          );
          if (predUtxo === undefined) {
            throw new Error("Committed predecessor state_queue UTxO missing");
          }
          await ensureCommitWindow(deployment, built.candidate);
          await actor.commit(built.candidate, predUtxo);
          deployment.emulator.awaitBlock(
            DEPLOYMENT_MANIFEST_L1_FINALITY.confirmationDepth + 1,
          );
          const minProofTimeMs = Number(built.candidate.header.endTime) + 5_000;
          if (deployment.emulator.now() < minProofTimeMs) {
            await deployment.chain.awaitLedgerTime(minProofTimeMs);
          }

          const observations = await buildStateQueueObservations({
            deployment,
            deploymentAuthority: authority.deploymentAuthority,
            targetHeaderHash: built.candidate.headerHash,
          });
          const replayedLedger = await createScenarioReplayedLedger({
            deployment,
            built,
            publishCandidateToDa: scenario.mode !== "da_hash_preimage_raw",
            daResponseGeometry,
            availabilityAuthority,
            daBindingsByHeaderHash: observations.daBindingsByHeaderHash,
          });
          const application = createWatcherFaultProofApplication({
            watcherConfig,
            l1: { provider: emulatorProvider, source: () => l1Source },
            replayedLedger,
            deploymentAuthority: authority.deploymentAuthority,
            infrastructure: {
              manifestPath: authority.manifestPath,
              blueprintPath: authority.blueprintPath,
              deploymentInfoPath: authority.deploymentInfoPath,
            },
            fundingProfileOverlay: authority.fundingProfileOverlay,
          });
          try {
            guard.beginCapture(scenario.id);
            captureActive = true;
            if (scenario.mode === "da_hash_preimage_raw") {
              const leaves = built.rawTransactionsLeaves;
              if (leaves === undefined || leaves.length === 0) {
                throw new Error(
                  "da_hash_preimage_raw scenario omitted rawTransactionsLeaves",
                );
              }
              const terminal = await runDaHashPreimageRawScenario({
                deployment,
                provider: emulatorProvider,
                proverSigner,
                l1Source,
                observation: observations.observation,
                rawTransactionsLeaves: leaves,
                proofMaterials: application.proofMaterials,
              });
              await assertPostRemovalInvariants(
                deployment,
                application,
                built.candidate.headerHash,
                "daHashPreimage",
                terminal,
              );
              const proofTxs = guard.endCapture();
              captureActive = false;
              if (proofTxs.length < 1) {
                throw new Error(
                  "Expected >= 1 proof transaction for daHashPreimage",
                );
              }
              return {
                id: scenario.id,
                family: scenario.family,
                direction: scenario.direction,
                seed: scenario.seed,
                classifiedDecision: "fault_detected",
                classifiedCategory: "daHashPreimage",
                proofTxCount: proofTxs.length,
                ...summarizeProofTelemetry(proofTxs, scenario.id),
                durationMs: Math.round(performance.now() - startedAt),
              };
            }

            const decision = await application.classifyHeader({
              observation: observations.observation,
              stateQueueObservation: observations.stateQueueObservation,
              header: observations.header,
              authenticatedObservationDigest:
                observations.authenticatedObservationDigest,
              ...(observations.predecessor === undefined
                ? {}
                : { predecessor: observations.predecessor }),
            });
            if (scenario.expectHealthy) {
              if (decision.decision !== "healthy") {
                throw new Error(
                  `Expected healthy classification, got decision=${decision.decision} category=${decision.decision === "fault_detected" ? decision.category : "none"}`,
                );
              }
              const proofTxs = guard.endCapture();
              captureActive = false;
              return {
                id: scenario.id,
                family: scenario.family,
                direction: scenario.direction,
                seed: scenario.seed,
                classifiedDecision: decision.decision,
                classifiedCategory: null,
                proofTxCount: proofTxs.length,
                ...summarizeProofTelemetry(proofTxs, scenario.id),
                durationMs: Math.round(performance.now() - startedAt),
              };
            }
            if (decision.decision !== "fault_detected") {
              throw new Error(
                `Expected fault_detected classification, got decision=${decision.decision}${decision.decision === "unprovable" ? ` reason=${decision.reason} violation=${decision.violationId}` : ""}`,
              );
            }
            if (
              scenario.expectedCategories.length > 0 &&
              !scenario.expectedCategories.includes(
                decision.category as SinglePartyFaultCategory,
              )
            ) {
              throw new Error(
                `Classified category ${decision.category} not in expected [${scenario.expectedCategories.join(", ")}]`,
              );
            }
            const terminal = await driveWatcherFaultProof({
              deployment,
              application,
              decision,
              hubOraclePolicyId,
              headerHash: built.candidate.headerHash,
              watcherConfigPath,
            });
            await assertPostRemovalInvariants(
              deployment,
              application,
              built.candidate.headerHash,
              decision.category,
              terminal,
            );
            const proofTxs = guard.endCapture();
            captureActive = false;
            if (proofTxs.length < 1) {
              throw new Error(
                `Expected >= 1 proof transaction for ${decision.category}`,
              );
            }
            return {
              id: scenario.id,
              family: scenario.family,
              direction: scenario.direction,
              seed: scenario.seed,
              classifiedDecision: decision.decision,
              classifiedCategory: decision.category,
              proofTxCount: proofTxs.length,
              ...summarizeProofTelemetry(proofTxs, scenario.id),
              durationMs: Math.round(performance.now() - startedAt),
            };
          } finally {
            if (captureActive) {
              guard.endCapture();
              captureActive = false;
            }
            await application.close();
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
