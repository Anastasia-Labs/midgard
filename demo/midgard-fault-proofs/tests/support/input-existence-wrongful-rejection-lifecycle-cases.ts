import {
  computeHash28,
  computeMidgardNativeTxId,
  encodeMidgardSpendInputItem,
} from "@al-ft/midgard-core";
import {
  deriveMidgardForcedTxProofSource,
  encodeMidgardForcedTxCanonical,
  materializeMidgardForcedTxFromCanonical,
} from "@al-ft/midgard-core/codec/forced";
import * as SDK from "@al-ft/midgard-sdk/core";
import { buildCanonicalMidgardLedgerEntryOutputMaterial } from "@al-ft/midgard-validation/ledger-output-descriptor";
import { Data, getAddressDetails, type UTxO } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { inputExistenceForcedArtifacts } from "../../src/input-existence/forced-artifact.js";
import { inputExistenceForcedSteps } from "../../src/input-existence/forced-step.js";
import type { InputExistenceKind } from "../../src/input-existence/kind.js";
import { forcedInputExistenceMaterial } from "../../src/input-existence/reopen-forced.js";
import {
  inputExistenceWrongfulRejection,
  type PreparedInputExistenceWrongfulRejection,
} from "../../src/input-existence/wrongful-rejection.js";
import { submitRemoveFraudulentBlock } from "../../src/remove-fraudulent-block.submit-remove-fraudulent-block.js";
import { buildInit } from "../../src/submit-init.submit-init.js";
import {
  buildCountedRoot,
  commitCountedRoot,
  keyValuePhasProof,
  keyValuePhasRootWithCount,
} from "../../src/transition-trace/phas.js";
import { buildCatalogueDeploymentInfo } from "./emulator/catalogue.js";
import { alignUnixTimeToEmulatorSlotBoundary } from "./emulator/emulator-context.js";
import { makeFaultProofEmulatorHarness } from "./emulator/harness.js";
import { withCommitSlot } from "./emulator/header-fixtures.js";
import { captureEmulatorSubmission } from "./emulator/measurement.js";
import { publishRemovalReferenceScripts } from "./emulator/reference-scripts.publish-fault-proof-witness-reference-scripts.js";
import { publishPlainReferenceScriptUtxo } from "./emulator/reference-scripts.publish-operator-lifecycle-reference-scripts.js";
import { buildRemovalDeploymentInfo } from "./emulator/removal-deployment.build-removal-deployment-info.js";
import { submitSetupTx } from "./emulator/setup-tx.js";
import { deepProofChunks } from "./input-existence-deep-chunks.js";
import { submitFamilyCancel } from "./linear-fault-cancel.js";
import { makeReferenceNativeTx } from "./no-reference-input-native.js";
import { submitRawInputExistenceStep } from "./raw-input-existence-step.js";
import { pinStepTranscript } from "./step-transcript.js";
import { buildInvalidForcedTransitionTraceFixture } from "./submit-init/forced-transitions.js";
import {
  buildAndSubmit,
  certifyFieldCarriage,
  publishFieldCarriage,
} from "./submit-steps.js";
import { syntheticDeepMembershipProof } from "./synthetic-deep-proof.js";

/**
 * Registers an input-existence family's wrongful-rejection lifecycle: every
 * committed index, the deepest proof shape and an honest rejection, from setup
 * through cancellation at each boundary to removal of the fraudulent block.
 */
export const registerInputExistenceWrongfulRejectionLifecycle = (
  family: InputExistenceKind,
  { pinTranscript = false } = {},
) => {
  const { write, admit } = inputExistenceForcedArtifacts(family);
  const { fieldPlan, submit } = inputExistenceForcedSteps(family);
  const { forcedSourceMaterial } = inputExistenceWrongfulRejection(family);
  const reference = family.fieldIndex === 1;
  describe(`${family.category} wrongful rejection registered lifecycle`, () => {
    it.each([
      { count: 1, index: 0n, deep: false },
      { count: 1, index: -1n, deep: false },
      { count: 1, index: 1n, deep: false },
      { count: 819, index: 818n, deep: true },
      { count: 1, index: 0n, deep: false, honest: true },
    ])(
      "proves $count inputs at $index deep=$deep",
      async (scenario) => {
        if (pinTranscript) pinStepTranscript();
        const { count, index, deep } = scenario;
        const honest = "honest" in scenario;
        const harness = await makeFaultProofEmulatorHarness({
          contractOptions: {
            ...(reference
              ? { realNoReferenceInput: true }
              : { realNonExistentInput: true }),
            alwaysFraudProofCatalogue: true,
          },
        });
        const contracts = {
          hubOraclePolicyId: harness.contracts.hubOracle.policyId,
          steps: harness.contracts.fraudProofContracts[family.category].steps,
          computationThread: harness.contracts.computationThread,
          fraudProof: harness.contracts.fraudProof,
        };
        const catalogue = await buildCatalogueDeploymentInfo(
          harness.contracts.fraudProofs,
        );
        const categoryId = catalogue.categories[family.category].categoryId;
        const captures = async <T>(name: string, action: () => Promise<T>) => {
          const captured = await captureEmulatorSubmission(
            harness.emulator,
            action,
          ).catch((error) => {
            throw new Error(`stage ${name}: ${String(error)}`);
          });
          return captured.result;
        };
        const references: UTxO[] = [];
        for (const [stepIndex, step] of contracts.steps.entries())
          references.push(
            (
              await captures(`publish-step-${stepIndex}`, () =>
                publishPlainReferenceScriptUtxo({
                  lucid: harness.proverLucid,
                  script: step.spendingScript,
                  label: `no-input step ${stepIndex}`,
                }),
              )
            ).utxo,
          );
        const referenceScripts = {
          steps: references,
          computationThreadMint:
            harness.witnessReferenceScripts.computationThreadMint!,
          fraudProofMint: harness.witnessReferenceScripts.fraudProofMint!,
        };
        const credential = getAddressDetails(
          await harness.funderLucid.wallet().address(),
        ).paymentCredential;
        if (credential?.type !== "Key") throw new Error("operator absent");
        const base = await buildInvalidForcedTransitionTraceFixture({
          operatorVkey: credential.hash,
          now:
            alignUnixTimeToEmulatorSlotBoundary(
              harness.funderLucid,
              harness.emulator.now() + 120_000,
            ) - 1,
        });
        const inputs = Array.from({ length: count }, (_, i) =>
          encodeMidgardSpendInputItem({
            txId: Buffer.alloc(32, 0x55),
            outputIndex: i,
          }),
        );
        const native = materializeMidgardForcedTxFromCanonical(
          reference
            ? makeReferenceNativeTx({
                spendInputCbors: [],
                referenceInputCbors: inputs,
                fee: 0n,
              })
            : makeReferenceNativeTx({ spendInputCbors: inputs, fee: 0n }),
        );
        const source = deriveMidgardForcedTxProofSource(native);
        const leaf = {
          tx_id: computeMidgardNativeTxId(native).toString("hex"),
          submitted_source: {
            compact_cbor: source.compactCbor.toString("hex"),
            witness_set_compact_cbor:
              source.witnessSetCompactCbor.toString("hex"),
            field_preimage_lengths_cbor:
              source.fieldPreimageLengthsCbor.toString("hex"),
          },
          verdict: {
            ForcedTxInvalid: {
              reason: {
                InputNotFound: {
                  source_kind: family.sourceKind,
                  input_index: index,
                },
              },
            },
          },
        } as const;
        const eventKey = base.eventKey;
        const forcedKey = eventKey.ForcedTransactionEventKey.tx_order_id;
        const target = inputs[Math.max(0, Math.min(count - 1, Number(index)))]!;
        const descriptor = buildCanonicalMidgardLedgerEntryOutputMaterial({
          outRef: target,
          outputCbor: Buffer.from(
            "a200581d70aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa018200a0",
            "hex",
          ),
        }).descriptorCbor;
        const ledger = await keyValuePhasRootWithCount([
          { key: target, value: descriptor },
        ]);
        const deepLedger = deep
          ? syntheticDeepMembershipProof({
              key: target,
              value: descriptor,
              branchLevels: 64,
            })
          : null;
        const ledgerRoot = honest
          ? SDK.EMPTY_MERKLE_TREE_ROOT
          : (deepLedger?.transactionsPhasRoot ?? ledger.root);
        const membership = async <K, V>(
          domain: SDK.RootDomain,
          key: K,
          value: V,
          keyCbor: string,
          valueCbor: string,
        ): Promise<SDK.RootMembershipProof<K, V>> => {
          const keyBytes = Buffer.from(keyCbor, "hex"),
            valueBytes = Buffer.from(valueCbor, "hex");
          const root = await buildCountedRoot(domain, [
            { key: keyBytes, value: valueBytes },
          ]);
          const ladder = deep
            ? syntheticDeepMembershipProof({
                key: keyBytes,
                value: valueBytes,
                branchLevels: 64,
              })
            : null;
          return {
            domain,
            root:
              ladder === null
                ? root.root
                : await commitCountedRoot({
                    domain,
                    phasRoot: ladder.transactionsPhasRoot,
                    count: 1n,
                  }),
            phas_root: ladder?.transactionsPhasRoot ?? root.phasRoot,
            count: 1n,
            key,
            value,
            proof:
              ladder === null
                ? await keyValuePhasProof(
                    { ...root, root: root.phasRoot },
                    keyBytes,
                    valueBytes,
                  )
                : Data.from(ladder.proofCbor, SDK.Proof),
          };
        };
        const forcedMembership = await membership(
          SDK.ROOT_DOMAINS.forcedTransactionsV1,
          forcedKey,
          leaf,
          Data.to(forcedKey, SDK.OutputReference),
          Data.to(leaf, SDK.ForcedInclusionTxV1),
        );
        const eventValue = {
          step_index: 0n,
          phase: "ForcedTransaction" as const,
        };
        const eventMembership = await membership(
          SDK.ROOT_DOMAINS.eventToStep,
          eventKey,
          eventValue,
          Data.to(eventKey, SDK.EventKey),
          Data.to(eventValue, SDK.EventToStepValue),
        );
        const transition: SDK.TransitionStep = {
          schema_version: 1n,
          step_index: 0n,
          event_key: eventKey,
          phase: "ForcedTransaction",
          pre_utxos_root: ledgerRoot,
          post_utxos_root: ledgerRoot,
        };
        const transitionMembership = await membership(
          SDK.ROOT_DOMAINS.transitionTrace,
          0n,
          transition,
          Data.to(0n),
          Data.to(transition, SDK.TransitionStep),
        );
        const header = withCommitSlot(harness.contracts.l1SlotConfig, {
          ...base.header,
          forcedTransactionsRoot: forcedMembership.root,
          eventToStepRoot: eventMembership.root,
          transitionTraceRoot: transitionMembership.root,
          utxosRoot: ledgerRoot,
        });
        const forcedSource = {
          header,
          membership: forcedMembership,
        };
        const fullTransactionCbor =
          encodeMidgardForcedTxCanonical(native).toString("hex");
        const material = forcedSourceMaterial(
          forcedSource,
          fullTransactionCbor,
        );
        const prepared: PreparedInputExistenceWrongfulRejection = {
          headerHash: computeHash28(SDK.encodeHeaderCbor(header)).toString(
            "hex",
          ),
          forcedSource,
          fullTransactionCbor,
          ...material,
          eventMembership,
          transitionMembership,
          ledgerMembership:
            material.selectedInput === null
              ? null
              : {
                  value: descriptor.toString("hex"),
                  proof:
                    deepLedger === null
                      ? await keyValuePhasProof(ledger, target, descriptor)
                      : Data.from(deepLedger.proofCbor, SDK.Proof),
                },
        };
        const artifact = write(prepared);
        if (honest) await expect(admit(artifact)).rejects.toThrow(/root/);
        else
          expect(await admit(JSON.parse(JSON.stringify(artifact)))).toEqual(
            prepared,
          );
        for (const changed of [
          { ...artifact, headerHash: "00".repeat(28) },
          { ...artifact, transaction: "00" },
          {
            ...artifact,
            event: Data.to(
              {
                ...eventMembership,
                key: {
                  ForcedTransactionEventKey: {
                    tx_order_id: {
                      ...forcedKey,
                      outputIndex: forcedKey.outputIndex + 1n,
                    },
                  },
                },
              },
              SDK.EventToStepMembershipProof,
            ),
          },
          {
            ...artifact,
            transition: Data.to(
              {
                ...transitionMembership,
                value: { ...transition, pre_utxos_root: "11".repeat(32) },
              },
              SDK.IndexedTraceProof,
            ),
          },
          {
            ...artifact,
            source: Data.to(
              {
                ...forcedSource,
                membership: {
                  ...forcedMembership,
                  value: {
                    ...leaf,
                    verdict: {
                      ForcedTxInvalid: {
                        reason: {
                          InputNotFound: {
                            source_kind: 1n - family.sourceKind,
                            input_index: index,
                          },
                        },
                      },
                    },
                  },
                },
              } as never,
              family.forcedSourceSchema as never,
            ),
          },
        ])
          await expect(admit(changed)).rejects.toThrow();
        const setup = await submitSetupTx({
          lucid: harness.funderLucid,
          contracts: harness.contracts,
          nonceUtxo: harness.nonceUtxo,
          catalogue,
          header,
        });
        const plan = fieldPlan(prepared, harness.proverSigner.paymentKeyHash);
        if (deep) {
          expect(plan.plan.tier).toBe("Certified");
          expect(
            native.body[
              reference
                ? "referenceInputsPreimageCbor"
                : "spendInputsPreimageCbor"
            ].length,
          ).toBe(32763);
        }
        const chunks =
          plan.plan.tier === "Inline"
            ? []
            : await captures("field-publications", () =>
                publishFieldCarriage({
                  lucid: harness.proverLucid,
                  signer: harness.proverSigner,
                  planned: plan,
                  publisherAddress: harness.proverSigner.proofMaterialsAddress,
                  label: `${family.name} field`,
                }),
              );
        let certificates: typeof references = [];
        if (plan.plan.tier === "Certified") {
          const reference = await publishPlainReferenceScriptUtxo({
            lucid: harness.proverLucid,
            script: harness.contracts.fieldPreimageCertificate.mintingScript,
            label: `${family.name} certificate`,
          });
          const certified = await captures("field-certification", () =>
            certifyFieldCarriage({
              lucid: harness.proverLucid,
              network: "Custom",
              signer: harness.proverSigner,
              planned: plan,
              certificatePolicyId:
                harness.contracts.fieldPreimageCertificate.policyId,
              certificateMintingScript:
                harness.contracts.fieldPreimageCertificate.mintingScript,
              certificateReferenceScriptUtxo: reference.utxo,
              chunkUtxos: chunks,
              compactCbor: leaf.submitted_source.compact_cbor,
              witnessSetCompactCbor:
                leaf.submitted_source.witness_set_compact_cbor,
            }),
          );
          certificates = [certified.certificateUtxo];
        }
        const common = {
          blueprint: harness.realBlueprint,
          network: "Custom" as const,
          witnessReferenceScripts: harness.witnessReferenceScripts,
          lucid: harness.proverLucid,
          contracts,
          categoryId,
          signer: harness.proverSigner,
        };
        const rawStep = (
          threadOutRef: string,
          evidence: PreparedInputExistenceWrongfulRejection,
          stepIndex: 0 | 1 | 2 | 3,
        ) =>
          submitRawInputExistenceStep({
            ...common,
            threadOutRef,
            stepIndex,
            referenceScripts,
            prepared: forcedInputExistenceMaterial(
              evidence,
              family.fieldIndex,
              harness.proverSigner.paymentKeyHash,
            ),
          });
        const init = async (label: string) => {
          const result = await captures(label, () =>
            buildAndSubmit(buildInit, {
              lucid: harness.proverLucid,
              witnessReferenceScripts: harness.witnessReferenceScripts,
              blueprint: harness.realBlueprint,
              deploymentInfo: buildRemovalDeploymentInfo(
                harness.contracts,
                catalogue,
              ),
              network: "Custom",
              signer: harness.proverSigner,
              fraudCategory: family.category,
              fraudulentBlockOutRef: setup.fraudulentBlockOutRef,
              awaitConfirmation: true,
            }),
          );
          return `${result.txHash}#${result.firstStepOutputIndex}`;
        };
        if (honest) {
          let thread = await init("honest-init");
          for (const stepIndex of [0, 1, 2] as const)
            thread = (
              await captures(`honest-step-${stepIndex}`, () =>
                rawStep(thread, prepared, stepIndex),
              )
            ).nextThreadOutRef;
          await expect(rawStep(thread, prepared, 3)).rejects.toThrow(
            /script execution|validator|eval/i,
          );
          await captures("honest-cancel", () =>
            submitFamilyCancel(family.name, {
              lucid: harness.proverLucid,
              contracts: contracts as never,
              categoryId,
              signer: harness.proverSigner,
              threadOutRef: thread,
              referenceScriptUtxo: references[3],
              witnessReferenceScripts: harness.witnessReferenceScripts,
            }),
          );
          return;
        }
        const chunked = deep ? await deepProofChunks(harness, prepared) : [];
        const advance = async (
          threadOutRef: string,
          stepIndex: 0 | 1 | 2 | 3,
          label: string,
        ) =>
          captures(label, async () =>
            buildAndSubmit(submit, {
              ...common,
              threadOutRef,
              stepIndex,
              prepared: await admit(JSON.parse(JSON.stringify(artifact))),
              referenceScripts,
              fieldCarriageUtxos:
                stepIndex === 1 ? [...chunks, ...certificates] : [],
              certificatePolicyId:
                harness.contracts.fieldPreimageCertificate.policyId,
              publishedProofChunks: chunked[stepIndex] ?? [],
            }),
          );
        if (!deep)
          for (const boundary of [0, 1, 2, 3] as const) {
            let thread = await init(`cancel-${boundary}-init`);
            for (let step = 0; step < boundary; step++)
              thread = (
                await advance(
                  thread,
                  step as 0 | 1 | 2,
                  `cancel-${boundary}-step-${step}`,
                )
              ).nextThreadOutRef!;
            await captures(`cancel-${boundary}`, () =>
              submitFamilyCancel(family.name, {
                lucid: harness.proverLucid,
                contracts: contracts as never,
                categoryId,
                signer: harness.proverSigner,
                threadOutRef: thread,
                referenceScriptUtxo: references[boundary],
                witnessReferenceScripts: harness.witnessReferenceScripts,
              }),
            );
          }
        let thread = await init("init");
        for (const step of [0, 1, 2] as const) {
          if (!deep && index === 0n) {
            const changed =
              step === 0
                ? {
                    ...prepared,
                    forcedSource: {
                      ...forcedSource,
                      membership: {
                        ...forcedMembership,
                        key: {
                          ...forcedKey,
                          outputIndex: forcedKey.outputIndex + 1n,
                        },
                      },
                    },
                  }
                : step === 1
                  ? {
                      ...prepared,
                      eventMembership: {
                        ...eventMembership,
                        value: { ...eventMembership.value, step_index: 1n },
                      },
                    }
                  : {
                      ...prepared,
                      transitionMembership: {
                        ...transitionMembership,
                        value: {
                          ...transition,
                          pre_utxos_root: "22".repeat(32),
                        },
                      },
                    };
            await expect(rawStep(thread, changed, step)).rejects.toThrow(
              /script execution|validator|eval/i,
            );
          }
          thread = (await advance(thread, step, `step-${step + 1}`))
            .nextThreadOutRef!;
        }
        if (!deep && index === 0n)
          await expect(
            rawStep(
              thread,
              {
                ...prepared,
                ledgerMembership: { value: "00", proof: [] },
              },
              3,
            ),
          ).rejects.toThrow(/script execution|validator|eval/i);
        const terminal = await advance(thread, 3, "step-4");
        expect(terminal.fraudProofUnit).toBeTruthy();
        const removal = await publishRemovalReferenceScripts({
          lucid: harness.proverLucid,
          contracts: harness.contracts,
        });
        const now = BigInt(harness.emulator.now());
        await captures("remove", () =>
          submitRemoveFraudulentBlock({
            lucid: harness.proverLucid,
            blueprint: harness.realBlueprint,
            deploymentInfo: buildRemovalDeploymentInfo(
              harness.contracts,
              catalogue,
              { removalReferenceScripts: removal.published },
            ),
            network: "Custom",
            signer: harness.proverSigner,
            fraudCategory: family.category,
            fraudulentHeaderHash: setup.headerHash,
            requireReferenceScripts: true,
            stateQueueMutationLeaseCoordinator: {
              acquire: async () => ({
                token: "no-input-lease",
                source: "emulator",
                renew: async () => {},
                release: async () => {},
                fail: async () => {},
              }),
            },
            validFrom: now > 120000n ? now - 120000n : 0n,
            validTo: now + 300_000n,
          }),
        );
      },
      180_000,
    );
  });
};
