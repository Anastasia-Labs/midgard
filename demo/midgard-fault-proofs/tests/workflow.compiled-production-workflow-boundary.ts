import "./workflow.resumable-workflow.js";

import {
  credentialToAddress,
  type UTxO,
  validatorToScriptHash,
} from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { parseArgs } from "../src/bin.js";
import { proofMaterialsAddress } from "../src/funding/proof-materials-address.js";
import { sealManifestBoundNetworkIdRuntime } from "../src/network-id/workflow-adapter.seal-manifest-bound-network-id-runtime.js";
import { WORKFLOW_ACTUATION_PERMIT } from "../src/workflow/actuation-permit.create-workflow-reconciliation-permit-controller.js";
import {
  MissingWorkflowAdaptersError,
  WORKFLOW_ADAPTER_REGISTRATIONS,
} from "../src/workflow/adapters.js";
import { runFraudProofWorkflowCli } from "../src/workflow/cli.js";
import { requireManifestBoundReferenceScriptUtxo } from "../src/workflow/deployment-manifest-binding.assert-deployment-info-matches-manifest.js";
import { createTestWorkflowProcess } from "./support/workflow-process.js";
import { HUB_ORACLE_POLICY_ID } from "./workflow.make-adapter.js";

describe("compiled production workflow boundary", () => {
  // The signer's identities: proof-materials-address.test.ts.
  it("rejects substituted reference-script identities", () => {
    const paymentKeyHash = "a7".repeat(28);
    const address = credentialToAddress("Preview", {
      type: "Key",
      hash: paymentKeyHash,
    });

    const scriptRef = {
      type: "Native" as const,
      script: `8200581c${"b9".repeat(28)}`,
    };
    const exact = {
      txHash: "a8".repeat(32),
      outputIndex: 2,
      address,
      assets: { lovelace: 2_000_000n },
      scriptRef,
    } satisfies UTxO;
    const binding = {
      referenceScriptsByContract: {
        fraudProofNetworkId: {
          outRef: `${exact.txHash}#2`,
          scriptHash: validatorToScriptHash(scriptRef),
        },
      },
    };
    expect(() =>
      requireManifestBoundReferenceScriptUtxo({
        binding,
        contractName: "fraudProofNetworkId",
        utxo: exact,
      }),
    ).not.toThrow();
    expect(() =>
      requireManifestBoundReferenceScriptUtxo({
        binding,
        contractName: "fraudProofNetworkId",
        utxo: { ...exact, outputIndex: 3 },
      }),
    ).toThrow("differs from finalized manifest identity");
    expect(() =>
      requireManifestBoundReferenceScriptUtxo({
        binding,
        contractName: "unpublishedSharedWitness",
        utxo: exact,
      }),
    ).toThrow("has no published reference-script identity");
  });

  it("seals every network-id runtime reference role and overrides hostile inline removal", () => {
    const paymentKeyHash = "a7".repeat(28);
    const address = credentialToAddress("Preview", {
      type: "Key",
      hash: paymentKeyHash,
    });
    const scriptRef = {
      type: "Native" as const,
      script: `8200581c${"b9".repeat(28)}`,
    };
    const roleNames = [
      "fraudProofNetworkId",
      "fraudProofNetworkIdStep02",
      "fieldPreimageCertificateMint",
      "computationThreadMint",
      "fraudProofMint",
      "phasMembershipWithdraw",
      "chunkedVerifyWithdraw",
      "pexcludesWithdraw",
    ] as const;
    const references = Object.fromEntries(
      roleNames.map((role, index) => [
        role,
        {
          txHash: (index + 1).toString(16).padStart(64, "0"),
          outputIndex: index,
          address,
          assets: { lovelace: 2_000_000n },
          scriptRef,
        } satisfies UTxO,
      ]),
    ) as unknown as Record<(typeof roleNames)[number], UTxO>;
    const binding = {
      network: "Preview" as const,
      referenceScriptsByContract: Object.fromEntries(
        roleNames.map((role) => [
          role,
          {
            outRef: `${references[role].txHash}#${references[role].outputIndex.toString()}`,
            scriptHash: validatorToScriptHash(scriptRef),
          },
        ]),
      ),
    };
    const base = {
      binding,
      signer: {
        source: "test",
        address,
        proofMaterialsAddress: proofMaterialsAddress("Preview", paymentKeyHash),
        paymentKeyHash,
        selectWallet: () => {},
      },
      stepReferenceScripts: [
        references.fraudProofNetworkId,
        references.fraudProofNetworkIdStep02,
      ] as const,
      fieldPreimageCertificateReferenceScript:
        references.fieldPreimageCertificateMint,
      witnessReferenceScripts: {
        computationThreadMint: references.computationThreadMint,
        fraudProofMint: references.fraudProofMint,
        phasMembershipWithdraw: references.phasMembershipWithdraw,
        chunkedVerifyWithdraw: references.chunkedVerifyWithdraw,
        pexcludesWithdraw: references.pexcludesWithdraw,
      },
      removal: {
        stateQueueMutationLeaseCoordinator: {
          acquire: async () => {
            throw new Error("not called by pure runtime seal");
          },
        },
      },
    };
    const hostileRemoval = {
      ...base.removal,
      requireReferenceScripts: false,
    } as typeof base.removal;
    const sealed = sealManifestBoundNetworkIdRuntime({
      ...base,
      removal: hostileRemoval,
    });
    expect(sealed.removal.requireReferenceScripts).toBe(true);
    expect([
      ...sealed.stepReferenceScripts,
      sealed.fieldPreimageCertificateReferenceScript,
      sealed.witnessReferenceScripts.computationThreadMint,
      sealed.witnessReferenceScripts.fraudProofMint,
      sealed.witnessReferenceScripts.phasMembershipWithdraw,
      sealed.witnessReferenceScripts.chunkedVerifyWithdraw,
      sealed.witnessReferenceScripts.pexcludesWithdraw,
    ]).toEqual(roleNames.map((role) => references[role]));

    const substituted = {
      ...references.fraudProofNetworkId,
      outputIndex: 99,
    };
    const hostileInputs = [
      {
        ...base,
        stepReferenceScripts: [
          substituted,
          base.stepReferenceScripts[1],
        ] as const,
      },
      {
        ...base,
        stepReferenceScripts: [
          base.stepReferenceScripts[0],
          substituted,
        ] as const,
      },
      { ...base, fieldPreimageCertificateReferenceScript: substituted },
      {
        ...base,
        witnessReferenceScripts: {
          ...base.witnessReferenceScripts,
          computationThreadMint: substituted,
        },
      },
      {
        ...base,
        witnessReferenceScripts: {
          ...base.witnessReferenceScripts,
          fraudProofMint: substituted,
        },
      },
      {
        ...base,
        witnessReferenceScripts: {
          ...base.witnessReferenceScripts,
          phasMembershipWithdraw: substituted,
        },
      },
      {
        ...base,
        witnessReferenceScripts: {
          ...base.witnessReferenceScripts,
          chunkedVerifyWithdraw: substituted,
        },
      },
      {
        ...base,
        witnessReferenceScripts: {
          ...base.witnessReferenceScripts,
          pexcludesWithdraw: substituted,
        },
      },
    ] as const;
    for (const hostile of hostileInputs) {
      expect(() => sealManifestBoundNetworkIdRuntime(hostile)).toThrow(
        "differs from finalized manifest identity",
      );
    }
  });

  it("deep-freezes registry rows", () => {
    const first = WORKFLOW_ADAPTER_REGISTRATIONS[0]!;
    expect(Object.isFrozen(first)).toBe(true);
    expect(Reflect.set(first, "status", "ready")).toBe(false);
    expect(first.status).toBe("missing");
  });

  it("parses run/resume workflow identity flags in the compiled CLI", () => {
    const argv = [
      "node",
      "midgard-fault-proofs",
      "resume-workflow",
      "--fraud-category",
      "doubleSpend",
      "--hub-oracle-policy-id",
      HUB_ORACLE_POLICY_ID,
      "--header-hash",
      "f8".repeat(28),
      "--workflow-runtime-config",
      "/etc/midgard/fraud-proof-runtime-v1.json",
    ];
    expect(parseArgs(argv)).toMatchObject({
      command: "resume-workflow",
      fraudCategory: "doubleSpend",
      hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
      headerHash: "f8".repeat(28),
      workflowRuntimeConfigPath: "/etc/midgard/fraud-proof-runtime-v1.json",
    });
  });

  it("fails closed on a missing adapter before accepting evidence", async () => {
    const headerHash = "f8".repeat(28);
    await expect(
      runFraudProofWorkflowCli({
        category: "invalidRange",
        hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
        headerHash,
        decisionDigest: "f9".repeat(32),
        actuationPermit: {
          permitVersion: WORKFLOW_ACTUATION_PERMIT,
        },
        // The CLI demands the permit and the objective's wallet wiring
        // before it looks at adapters, so both are present: this test is
        // about the missing-adapter refusal, not the refusal that precedes
        // it.
        objectiveWallet: createTestWorkflowProcess().objectiveWallet({
          category: "invalidRange",
          headerHash,
        }),
        runtimeConfigPath: "/etc/midgard/fraud-proof-runtime-v1.json",
      }),
    ).rejects.toBeInstanceOf(MissingWorkflowAdaptersError);
  });
});
