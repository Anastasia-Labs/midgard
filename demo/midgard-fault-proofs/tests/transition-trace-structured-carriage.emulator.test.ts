import { DEPLOYMENT_MANIFEST_L1_FINALITY } from "@al-ft/midgard-core/deployment-manifest-identity";
import * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKUsers from "@al-ft/midgard-sdk/users";
import {
  credentialToAddress,
  getAddressDetails,
  scriptFromNative,
  scriptHashToCredential,
  toUnit,
  type UTxO,
  validatorToScriptHash,
} from "@lucid-evolution/lucid";
import { describe, expect, it, vi } from "vitest";

import { TRANSITION_TRACE_COMPLETE_CANONICAL_REPLAY } from "../src/workflow/complete-replay.create-complete-canonical-replay-union.js";
import { authenticatedStateQueueObservationDigest } from "../src/workflow/header-classifier.authenticated-state-queue-observation-digest.js";
import { classifyHeader } from "../src/workflow/header-classifier.classify-header.js";
import {
  createHeaderClassifier,
  headerDecisionReplayContext,
} from "../src/workflow/header-classifier.create-header-classifier.js";
import * as orchestrator from "../src/workflow/orchestrator.js";
import { economicsPolicy } from "./support/raw-l1-terminal-fixture.output.js";

const hooks = vi.hoisted(() => ({
  binding: undefined as unknown,
  authority: undefined as unknown,
}));
vi.mock("../src/workflow/deployment-manifest-binding.js", async (load) => ({
  ...(await load<
    typeof import("../src/workflow/deployment-manifest-binding.js")
  >()),
  bindFraudProofWorkflowDeployment: async () => hooks.binding,
}));
vi.mock("../src/workflow/family-l1-observation.js", async (load) => {
  const actual =
    await load<typeof import("../src/workflow/family-l1-observation.js")>();
  return {
    ...actual,
    createFraudProofFamilyL1ObservationPort: (
      input: Parameters<
        typeof actual.createFraudProofFamilyL1ObservationPort
      >[0],
    ) =>
      actual.createFraudProofFamilyRawL1ObservationPort({
        ...input,
        authority: hooks.authority as Parameters<
          typeof actual.createFraudProofFamilyRawL1ObservationPort
        >[0]["authority"],
      }),
  };
});

import { unsafeCreateTransitionTraceEventAuthorityFromRawForTest } from "../src/transition-trace/l1-events.js";
import { TRANSITION_TRACE_FINAL_REFERENCE_SCRIPT_ENTRIES } from "../src/transition-trace/submit.make-transition-trace-route-spend-redeemer.js";
import { TRANSITION_TRACE_WORKFLOW_DATUM_SCHEMAS } from "../src/transition-trace/workflow.manifest-bound-transition-trace-workflow-config.js";
import {
  createManifestBoundTransitionTraceWorkflow,
  runOrResumeManifestBoundTransitionTraceWorkflow,
} from "../src/transition-trace/workflow.run-or-resume-manifest-bound-transition-trace-workflow.js";
import {
  computeFraudProofReleaseEconomicsPolicyDigest,
  FRAUD_PROOF_RELEASE_ECONOMICS_POLICY_SCHEMA_VERSION,
} from "../src/workflow/release-economics-policy.js";
import {
  computeFraudProofReleaseFinalityPolicyDigest,
  FRAUD_PROOF_RELEASE_FINALITY_POLICY_SCHEMA_VERSION,
} from "../src/workflow/release-finality-policy.js";
import { recordCrossBlockRawEmulator } from "./support/cross-block-raw-emulator.js";
import { alignUnixTimeToEmulatorSlotBoundary } from "./support/emulator/emulator-context.js";
import {
  awaitHeaderCommitWindow,
  FAMILY_HISTORY_HEADER_LEAD_MS,
  prepareFamilyHistory,
} from "./support/emulator/family-history.js";
import { makeFaultProofEmulatorHarness } from "./support/emulator/harness.js";
import {
  publishFraudProofChainReferenceScripts,
  publishPlainReferenceScriptUtxo,
  publishRemovalReferenceScripts,
} from "./support/emulator/reference-scripts.js";
import { buildRemovalDeploymentInfo } from "./support/emulator/removal-deployment.build-removal-deployment-info.js";
import {
  submitSecondHeaderTx,
  submitSetupTx,
} from "./support/emulator/setup-tx.js";
import { fixtureLedgerAt } from "./support/fixture-ledger.js";
import { installedWorkflowEmulatorClock } from "./support/installed-workflow.advance-emulator-observation.js";
import {
  transitionTraceDepositRetainedFixture,
  transitionTraceTimingRetainedFixture,
} from "./support/transition-trace-retained.js";
import { publishTransitionTraceYields } from "./support/transition-trace-yields.js";
import { createTestWorkflowProcess } from "./support/workflow-process.js";

const HISTORY_BOUNDS = {
  inlineLimitBytes: 512n,
  maxPayloadBytes: 14_000n,
  maxPayloadNodes: 512n,
};
const DEPLOYMENT = "11".repeat(28);
const finalityPolicy = DEPLOYMENT_MANIFEST_L1_FINALITY;

const runWorkflowWithStructuredCarriage = async ({
  datumBytes,
  timing,
}: {
  readonly datumBytes: number;
  readonly timing: "outside" | null;
}) => {
  const recorder = recordCrossBlockRawEmulator();
  let clock: ReturnType<typeof vi.spyOn> | undefined;
  let registrySpy: ReturnType<typeof vi.spyOn> | undefined;
  try {
    hooks.authority = recorder.authority;
    const h = await makeFaultProofEmulatorHarness({
      contractOptions: {
        realTransitionTrace: true,
        eventHistoryBounds: HISTORY_BOUNDS,
        alwaysFraudProofCatalogue: true,
      },
    });
    const { proverLucid: lucid } = h;
    const dummyScript = scriptFromNative({
      type: "all",
      scripts: [{ type: "sig", keyHash: h.proverSigner.paymentKeyHash }],
    });
    const dummyHash = validatorToScriptHash(dummyScript);
    const history = await prepareFamilyHistory(h, HISTORY_BOUNDS);
    const contracts = {
      ...history.contracts,
      txOrder: {
        ...history.contracts.txOrder,
        mintingScript: dummyScript,
        mintingScriptCBOR: dummyScript.script,
        policyId: dummyHash,
        spendingScript: dummyScript,
        spendingScriptCBOR: dummyScript.script,
        spendingScriptHash: dummyHash,
        spendingScriptAddress: credentialToAddress(
          "Custom",
          scriptHashToCredential(dummyHash),
        ),
      },
    };
    const chain = await publishFraudProofChainReferenceScripts({
      lucid,
      steps: contracts.fraudProofContracts.transitionTrace.steps,
      entryNames: [
        "fraudProofTransitionTrace",
        ...TRANSITION_TRACE_FINAL_REFERENCE_SCRIPT_ENTRIES,
      ],
      familyLabel: "transition-trace",
    });
    const yields = await publishTransitionTraceYields(lucid, contracts);
    const removal = await publishRemovalReferenceScripts({ lucid, contracts });
    const fieldCertificate = await publishPlainReferenceScriptUtxo({
      lucid,
      script: contracts.fieldPreimageCertificate.mintingScript,
      label: "transition-trace field certificate",
    });
    const now =
      alignUnixTimeToEmulatorSlotBoundary(
        h.funderLucid,
        h.emulator.now() + FAMILY_HISTORY_HEADER_LEAD_MS,
      ) - 1;
    const nonce = history.nonce("Deposit");
    const id = {
      transactionId: nonce.txHash,
      outputIndex: BigInt(nonce.outputIndex),
    };
    const info: SDK.DepositInfo = {
      l2_address: {
        paymentCredential: { PublicKeyCredential: ["aa".repeat(28)] },
        stakeCredential: null,
      },
      l2_network_id: 0n,
      l2_datum: datumBytes === 0 ? null : "ab".repeat(datumBytes),
    };
    const payload: SDKUsers.EventHistoryPayload = {
      DepositPayload: { event: { id, info } },
    };
    const originalAssets = { lovelace: 90_000_000n };
    const operator = getAddressDetails(
      await h.funderLucid.wallet().address(),
    ).paymentCredential!;
    const fixture =
      timing !== null
        ? await transitionTraceTimingRetainedFixture({
            operatorVkey: operator.hash,
            now,
            payload,
            companion: payload,
            originalAssets,
            omitted: false,
          })
        : await transitionTraceDepositRetainedFixture({
            operatorVkey: operator.hash,
            now,
            event: { id, info },
            originalAssets,
            honest: false,
          });
    await submitSetupTx({
      lucid: h.funderLucid,
      contracts,
      nonceUtxo: h.nonceUtxo,
      catalogue: h.catalogue,
      header: fixture.predecessor.header,
      beforeHeaderCommit: async (hub) => {
        await history.admit(
          hub,
          payload,
          {
            ...fixture.current.header,
            endTime:
              timing === "outside"
                ? fixture.current.header.startTime
                : fixture.current.header.startTime + 1_000n,
          },
          { lovelace: 95_000_000n },
        );
        awaitHeaderCommitWindow(h.emulator, fixture.predecessor.header);
      },
    });
    awaitHeaderCommitWindow(h.emulator, fixture.current.header);
    await submitSecondHeaderTx({
      lucid: h.funderLucid,
      contracts,
      header: fixture.current.header,
    });
    if (timing !== null) {
      const eligibleAt = Number(fixture.current.header.endTime) + 2_000;
      if (h.emulator.now() < eligibleAt)
        h.emulator.awaitSlot(Math.ceil((eligibleAt - h.emulator.now()) / 1000));
    }
    clock = vi.spyOn(Date, "now").mockImplementation(() => h.emulator.now());
    const deploymentInfo = buildRemovalDeploymentInfo(contracts, h.catalogue, {
      removalReferenceScripts: removal.published,
      fraudProofReferenceScripts: { ...chain, ...yields },
    });
    const referenceScripts: Record<string, UTxO> = {
      ...Object.fromEntries(
        Object.entries({ ...chain, ...yields }).map(([k, pub]) => [
          k,
          pub.utxo,
        ]),
      ),
      stateQueueSpend: removal.published.stateQueueSpend,
      computationThreadMint: h.witnessReferenceScripts.computationThreadMint!,
      fraudProofMint: h.witnessReferenceScripts.fraudProofMint!,
      phasMembershipWithdraw: h.witnessReferenceScripts.phasMembershipWithdraw!,
      fieldPreimageCertificateMint: fieldCertificate.utxo,
    };
    const definition = {
      category: "transitionTrace" as const,
      categoryId: "00000004",
      headerHash: fixture.current.headerHash,
      proverCredential: h.proverSigner.paymentKeyHash,
      stateQueue: {
        policyId: contracts.stateQueue.policyId,
        address: contracts.stateQueue.spendingScriptAddress,
      },
      computationThread: {
        policyId: contracts.computationThread.policyId,
        steps: contracts.fraudProofContracts.transitionTrace.steps.map(
          (step, index) => ({
            role: `computation_thread_step_${String(index + 1).padStart(2, "0")}`,
            address: step.spendingScriptAddress,
            datumSchema: TRANSITION_TRACE_WORKFLOW_DATUM_SCHEMAS[index]!,
          }),
        ),
      },
      proofToken: {
        policyId: contracts.fraudProof.policyId,
        address: contracts.fraudProof.spendingScriptAddress,
      },
      operatorDirectory: {
        activePolicyId: contracts.activeOperators.policyId,
        activeAddress: contracts.activeOperators.spendingScriptAddress,
        retiredPolicyId: contracts.retiredOperators.policyId,
        retiredAddress: contracts.retiredOperators.spendingScriptAddress,
      },
      schedulerAddress: contracts.scheduler.spendingScriptAddress,
    };
    hooks.binding = {
      hubOraclePolicyId: DEPLOYMENT,
      definition,
      blueprint: h.realBlueprint,
      blueprintJson: JSON.stringify(h.realBlueprint),
      deploymentInfo,
      network: "Custom",
      contractEntries: {
        protocolParamsMint: { scriptHash: contracts.protocolParams.policyId },
      },
      resolvedContracts: {
        hubOraclePolicyId: contracts.hubOracle.policyId,
        contracts: contracts.fraudProofContracts,
      },
      fieldPreimageCertificate: contracts.fieldPreimageCertificate,
      referenceScriptsByContract: Object.fromEntries(
        Object.entries(referenceScripts).map(([name, utxo]) => [
          name,
          {
            outRef: `${utxo.txHash}#${utxo.outputIndex}`,
            scriptHash: validatorToScriptHash(utxo.scriptRef!),
          },
        ]),
      ),
      releaseFinality: {
        schemaVersion: FRAUD_PROOF_RELEASE_FINALITY_POLICY_SCHEMA_VERSION,
        hubOraclePolicyId: DEPLOYMENT,
        blueprintHash: "bb".repeat(32),
        policyDigest:
          computeFraudProofReleaseFinalityPolicyDigest(finalityPolicy),
        policy: finalityPolicy,
      },
      releaseEconomics: {
        schemaVersion: FRAUD_PROOF_RELEASE_ECONOMICS_POLICY_SCHEMA_VERSION,
        blueprintHash: "bb".repeat(32),
        policyDigest:
          computeFraudProofReleaseEconomicsPolicyDigest(economicsPolicy),
        policy: economicsPolicy,
      },
    };
    const archive = new Map(
      [fixture.predecessor, fixture.current].map((item) => [
        item.headerHash,
        item,
      ]),
    );
    const makeLease = (token: string) => ({
      token,
      source: "emulator",
      renew: vi.fn(async () => undefined),
      release: vi.fn(async () => undefined),
      fail: vi.fn(async (_r: string) => undefined),
    });
    const leases = new Map<string, ReturnType<typeof makeLease>>();
    const stateQueueMutationLeaseCoordinator = {
      acquire: async () => {
        const lease = makeLease(`lease-${leases.size}`);
        leases.set(lease.token, lease);
        return lease;
      },
      resume: async ({ token }: { token: string; source: string }) =>
        leases.get(token)!,
    };
    const baseConfig = {
      manifest: {},
      blueprintJson: JSON.stringify(h.realBlueprint),
      deploymentInfo,
      headerHash: fixture.current.headerHash,
      lucid,
      signer: h.proverSigner,
      referenceScripts,
      l1Source: {} as never,
      stateQueueMutationLeaseCoordinator,
      useStructuredCarriage: true,
    };
    const sources = [
      {
        sourceId: "retained",
        fetchPayloadByHeaderHash: async (headerHash: string) => ({
          ok: true as const,
          sourceId: "retained",
          sourcePeerId: "peer-1",
          attempts: [],
          payloadEnvelopeCbor: archive.get(headerHash)!.payloadEnvelopeCbor,
          provenance: {
            trustClass: "public_or_permissionless_da" as const,
            sourceId: "retained/peer-1",
            grade: "security" as const,
          },
        }),
      },
    ];
    const workflowClock = installedWorkflowEmulatorClock(h.emulator);
    workflowClock.awaitReleaseDepth();
    let workflow = await createManifestBoundTransitionTraceWorkflow(baseConfig);
    const classifier = await createHeaderClassifier({
      hubOraclePolicyId: DEPLOYMENT,
      replayer: TRANSITION_TRACE_COMPLETE_CANONICAL_REPLAY,
      releaseFinalityAuthority: workflow.releaseFinalityAuthority,
      transitionTraceEventAuthority:
        unsafeCreateTransitionTraceEventAuthorityFromRawForTest({
          binding: workflow.binding,
          authority: recorder.authority,
        }),
    });
    const observation = await workflow.l1.observeHeader({
      headerHash: fixture.current.headerHash,
    });
    const decision = await classifyHeader({
      classifier,
      observation,
      authenticatedObservationDigest:
        await authenticatedStateQueueObservationDigest({
          observation,
          minimumConfirmationDepth: finalityPolicy.confirmationDepth,
        }),
      sources,
      predecessorLedgerAt: fixtureLedgerAt(sources, [...archive.values()]),
    });
    expect(decision.decision).toBe("fault_detected");
    const replayContext = headerDecisionReplayContext(decision);
    const config = {
      ...baseConfig,
      ...(replayContext === undefined ? {} : { replayContext }),
    };
    workflow = await createManifestBoundTransitionTraceWorkflow(config);
    const objective = {
      category: "transitionTrace",
      headerHash: fixture.current.headerHash,
    } as const;
    let current = createTestWorkflowProcess();
    const registry = orchestrator.createFraudProofWorkflowRegistry;
    registrySpy = vi
      .spyOn(orchestrator, "createFraudProofWorkflowRegistry")
      .mockImplementation((input) =>
        registry({
          ...input,
          adapters: input.adapters.map((adapter) => current.recording(adapter)),
        }),
      );
    let result = await runOrResumeManifestBoundTransitionTraceWorkflow({
      workflow,
      sources,
      run: current.run(objective),
    });
    let hops = 0;
    while (
      hops < 40 &&
      result.kind !== "completed" &&
      result.kind !== "no_fault_detected"
    ) {
      hops++;
      await workflowClock.advance(result);
      workflow = await createManifestBoundTransitionTraceWorkflow(config);
      current = createTestWorkflowProcess();
      result = await runOrResumeManifestBoundTransitionTraceWorkflow({
        workflow,
        sources,
        run: current.run(objective),
      });
    }
    expect(
      await workflowClock.kind(result),
      "reason" in result ? result.reason : undefined,
    ).toBe("completed");
    expect(
      await lucid.utxosAtWithUnit(
        contracts.fraudProof.spendingScriptAddress,
        toUnit(
          contracts.fraudProof.policyId,
          "00000004" + fixture.current.headerHash,
        ),
      ),
    ).toHaveLength(1);
  } finally {
    clock?.mockRestore();
    registrySpy?.mockRestore();
    recorder.restore();
    vi.unstubAllGlobals();
  }
};

describe("transition_trace Wave-1 StructuredCarriage workflow emulator", () => {
  it("completes 12 KB L1-event workflow (compact Constr 1 [hash28, wTag]) end-to-end with restarts under Arm 1 StructuredCarriage", async () => {
    await runWorkflowWithStructuredCarriage({
      datumBytes: 12_000,
      timing: "outside",
    });
  }, 180_000);

  it("completes yield deposit workflow (proof_commitment = Constr 1 [structCommit32]) end-to-end with restarts under Arm 1 StructuredCarriage", async () => {
    await runWorkflowWithStructuredCarriage({ datumBytes: 0, timing: null });
  }, 180_000);
});
