import { inspect } from "node:util";

import { decodeMidgardFieldPreimage } from "@al-ft/midgard-core";
import {
  encodeMidgardForcedTxCanonical as forcedFullBytes,
  materializeMidgardForcedTxFromCanonical as forcedView,
} from "@al-ft/midgard-core/codec/forced";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import { Constr, Data, type UTxO } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { planFaultProofFieldOpening } from "../src/field-opening.plan-fault-proof-field-opening.js";
import { submitRemoveFraudulentBlock } from "../src/remove-fraudulent-block.submit-remove-fraudulent-block.js";
import { buildResolvedInit } from "../src/submit-init.submit-resolved-init.js";
import {
  buildEventToStepMembershipProof,
  buildForcedTransactionLeafMembershipProof,
  buildIndexedTraceProof,
} from "../src/transition-trace/witnesses.build-source-membership-proof.js";
import {
  admitValueConservationArtifact,
  VALUE_CONSERVATION_ARTIFACT,
  type ValueConservationArtifact,
} from "../src/value-not-preserved/artifact.js";
import { VALUE_NOT_PRESERVED_CATEGORY_LABEL } from "../src/value-not-preserved/contracts.js";
import { flattenMidgardValueAssets } from "../src/value-not-preserved/evidence.js";
import { conservationForcedSource } from "../src/value-not-preserved/source-plan.js";
import {
  buildConservationAction,
  buildConservationCancel,
  conservationStep,
} from "../src/value-not-preserved/submit-union.js";
import { planConservationFold } from "../src/value-not-preserved/union-plan.plan-conservation-fold.js";
import {
  ConservationClaim,
  ConservationTerminalArgs,
} from "../src/value-not-preserved/union-schemas.js";
import { network } from "./support/emulator/blueprints.js";
import {
  alignUnixTimeToEmulatorSlotBoundary,
  funderPaymentKeyHash,
} from "./support/emulator/emulator-context.js";
import { captureEmulatorSubmission } from "./support/emulator/measurement.js";
import { expectProofFit } from "./support/emulator/proof-fit.js";
import { publishRemovalReferenceScripts } from "./support/emulator/reference-scripts.publish-fault-proof-witness-reference-scripts.js";
import { publishPlainReferenceScriptUtxo } from "./support/emulator/reference-scripts.publish-operator-lifecycle-reference-scripts.js";
import { buildRemovalDeploymentInfo } from "./support/emulator/removal-deployment.build-removal-deployment-info.js";
import { submitSetupTx } from "./support/emulator/setup-tx.submit-setup-tx.js";
import { buildDecodingBlockFixture } from "./support/native-script-decoding-emulator.build-decoding-block-fixture.js";
import { buildAndSubmit } from "./support/submit-steps.js";
import {
  buildValueNotPreservedFixture,
  vnpOutput,
  vnpOutRef,
  vnpValue,
} from "./support/value-not-preserved-emulator.build-value-not-preserved-fixture.js";
import { makeValueNotPreservedEmulatorHarness } from "./support/value-not-preserved-emulator.commit-header-after-anchor-block.js";

const ADA_INFLATION_LOVELACE = 100_000_000n;
const INPUT_LOVELACE = 5_000_000n;
const FEE_LOVELACE = 1_000_000n;
const BALANCED_OUTPUT_LOVELACE = INPUT_LOVELACE - FEE_LOVELACE;

const FORCED_ACCEPTED_ADA_CLAIM: ConservationClaim = {
  ForcedAcceptedImbalance: {
    asset: "AdaAsset",
    direction: "ClaimedAssetInflated",
  },
};

const replaceStateClaim = (stateCbor: string, claimData: Data): string => {
  const decoded = Data.from(stateCbor);
  if (!(decoded instanceof Constr)) return stateCbor;
  // ConservationFold { balance, continuation }: balance is Constr 0 [txId, claim, ...]
  if (decoded.fields.length === 2 && decoded.fields[0] instanceof Constr) {
    const balance = decoded.fields[0];
    const nextBalance = new Constr(
      balance.index,
      balance.fields.map((field, index) => (index === 1 ? claimData : field)),
    );
    return Data.to(
      new Constr(decoded.index, [nextBalance, decoded.fields[1]!]),
    );
  }
  // ConservationSource / ConservationEvent: claim sits at field index 1
  return Data.to(
    new Constr(
      decoded.index,
      decoded.fields.map((field, index) => (index === 1 ? claimData : field)),
    ),
  );
};

const runForcedAcceptedScenario = async ({
  inflatedLovelace,
  expectConviction,
}: {
  readonly inflatedLovelace: bigint;
  readonly expectConviction: boolean;
}): Promise<void> => {
  const harness = await makeValueNotPreservedEmulatorHarness({
    alwaysFraudProofCatalogue: false,
  });
  const record = async <T>(
    label: string,
    operation: () => Promise<T>,
  ): Promise<T> => {
    const capture = await captureEmulatorSubmission(
      harness.emulator,
      async () => {
        try {
          return await operation();
        } catch (cause) {
          throw new Error(`${label}: ${inspect(cause, { depth: 10 })}`);
        }
      },
    );
    for (const measurement of capture.measurements) {
      expectProofFit({
        stage: label,
        measurement,
        maxTxExMem: harness.emulator.protocolParameters.maxTxExMem,
        maxTxExSteps: harness.emulator.protocolParameters.maxTxExSteps,
      });
    }
    return capture.result;
  };

  // Verify wire tag of ConservationClaim.ForcedAcceptedImbalance is Constr 2 [asset, direction].
  const encodedClaim = Data.from(
    Data.to(FORCED_ACCEPTED_ADA_CLAIM, ConservationClaim),
  );
  expect(encodedClaim).toBeInstanceOf(Constr);
  expect((encodedClaim as Constr<Data>).index).toBe(2);

  const fixture = await buildValueNotPreservedFixture({
    spentInputs: [
      { input: vnpOutRef("11", 0), spentValue: vnpValue(INPUT_LOVELACE) },
    ],
    outputs: [
      vnpOutput({
        value: vnpValue(BALANCED_OUTPUT_LOVELACE + inflatedLovelace),
      }),
    ],
    fee: FEE_LOVELACE,
  });
  const orderKey = { transactionId: "dd".repeat(32), outputIndex: 0n };
  const block = await buildDecodingBlockFixture({
    operatorVkey: await funderPaymentKeyHash(harness.funderLucid),
    startTime: BigInt(
      alignUnixTimeToEmulatorSlotBoundary(
        harness.funderLucid,
        harness.emulator.now() + 120_000,
      ) - 1,
    ),
    priorLedgerRoot: fixture.ledger.rootHex,
    subject: {
      kind: "forced",
      nativeTx: fixture.nativeTx,
      orderKey,
      verdict: "ForcedTxValid",
    },
  });
  const eventKey: SDK.EventKey = {
    ForcedTransactionEventKey: { tx_order_id: orderKey },
  };
  const eventMembership = await buildEventToStepMembershipProof({
    reconstruction: block.reconstruction,
    eventKey,
  });
  const traceMembership = await buildIndexedTraceProof({
    reconstruction: block.reconstruction,
    stepIndex: eventMembership.value.step_index,
  });
  const forcedMembership = await buildForcedTransactionLeafMembershipProof({
    reconstruction: block.reconstruction,
    eventKey,
  });
  const transactionCbor = forcedFullBytes(
    forcedView(fixture.nativeTx),
  ).toString("hex");
  const fields = {
    0: fixture.spendInputsPreimageCbor.toString("hex"),
    2: fixture.outputsPreimageCbor.toString("hex"),
    5: fixture.nativeTx.body.mintPreimageCbor.toString("hex"),
  };
  const spentInputs = await Promise.all(
    fixture.ledger.spentInputs.map(async (spent) => ({
      descriptorCbor: spent.descriptorCbor,
      proof: Data.from(
        (
          await fixture.ledger.trie.prove(
            Buffer.from(
              SDKFraudProof.encodeMidgardTxInputCanonical(spent.input),
            ),
          )
        ).toString("hex"),
        SDK.Proof,
      ),
      assets: flattenMidgardValueAssets(spent.spentValue),
    })),
  );
  const source = conservationForcedSource({
    header: block.header,
    membership: forcedMembership,
    transactionCbor,
    claim: FORCED_ACCEPTED_ADA_CLAIM,
  });
  expect(source.actions[0]!.position).toBe("entry");
  expect(source.actions[0]!.nextPosition).toBe("unionForcedSource");
  expect(source.actions[1]!.position).toBe("unionForcedSource");
  expect(source.actions[1]!.nextPosition).toBe("unionEvent");

  const planningClaim: ConservationClaim = expectConviction
    ? FORCED_ACCEPTED_ADA_CLAIM
    : "ForcedConservation";
  let plan = await planConservationFold({
    contracts: harness.family,
    source: { ...source.source, claim: planningClaim },
    eventMembership,
    traceMembership,
    nativeTxCompactCbor: source.nativeTxCompactCbor,
    fields,
    spentInputs,
  });
  expect(plan.finalBalance.lovelace_delta).toBe(-inflatedLovelace);
  expect(plan.finalBalance.asset_delta_root).toBe("00".repeat(32));

  if (!expectConviction) {
    // Re-stamp the balanced fold with ForcedAcceptedImbalance so every step
    // before union_terminal advances on-chain and union_terminal itself refuses.
    const forcedAccData = Data.from(
      Data.to(FORCED_ACCEPTED_ADA_CLAIM, ConservationClaim),
    );
    plan = {
      ...plan,
      actions: plan.actions.map((action) => ({
        ...action,
        inputState: replaceStateClaim(action.inputState, forcedAccData),
        outputState:
          action.outputState === null
            ? null
            : replaceStateClaim(action.outputState, forcedAccData),
        ...(action.position === "unionTerminal"
          ? {
              args: Data.to(
                {
                  ...Data.from(action.args, ConservationTerminalArgs),
                  witness: null,
                },
                ConservationTerminalArgs,
              ),
            }
          : {}),
      })),
    };
  }

  const artifact: ValueConservationArtifact = {
    schemaVersion: VALUE_CONSERVATION_ARTIFACT,
    headerCbor: Data.to(block.header, SDK.Header),
    transactionCbor,
    claimCbor: Data.to(FORCED_ACCEPTED_ADA_CLAIM, ConservationClaim),
    forcedMembershipCbor: Data.to(
      forcedMembership,
      SDK.ForcedTransactionSourceMembershipProof,
    ),
    acceptedSourceCbor: null,
    acceptedPhasRoot: null,
    acceptedProofCbor: null,
    eventCbor: Data.to(eventMembership, SDK.EventToStepMembershipProof),
    transitionCbor: Data.to(traceMembership, SDK.IndexedTraceProof),
    inputs: fixture.ledger.spentInputs.map((spent, index) => ({
      outputCbor: spent.outputCbor,
      proofCbor: Data.to(spentInputs[index]!.proof, SDK.Proof),
    })),
  };

  if (expectConviction) {
    const admitted = await admitValueConservationArtifact(
      JSON.parse(JSON.stringify(artifact)),
      harness.family,
    );
    expect(admitted.actions).toStrictEqual([
      ...source.actions,
      ...plan.actions,
    ]);
  } else {
    await expect(
      admitValueConservationArtifact(artifact, harness.family),
    ).rejects.toThrow("claimed imbalance is absent");
  }

  const setup = await submitSetupTx({
    lucid: harness.funderLucid,
    contracts: harness.contracts,
    nonceUtxo: harness.nonceUtxo,
    catalogue: harness.catalogue,
    header: block.header,
  });
  const actions = [...source.actions, ...plan.actions];
  const references = new Map<string, UTxO>();
  for (const action of actions) {
    if (references.has(action.position)) continue;
    const publication = await record(`reference:${action.position}`, async () =>
      publishPlainReferenceScriptUtxo({
        lucid: harness.proverLucid,
        script: conservationStep(harness.family, action.position)
          .spendingScript,
        label: `value conservation forced accepted ${action.position}`,
      }),
    );
    references.set(action.position, publication.utxo);
  }
  const init = await record("initialize", async () =>
    buildAndSubmit(buildResolvedInit, {
      label: VALUE_NOT_PRESERVED_CATEGORY_LABEL,
      lucid: harness.proverLucid,
      blueprint: harness.realBlueprint,
      network,
      contracts: harness.family,
      category: harness.category,
      catalogue: {
        policyId: harness.contracts.fraudProofCatalogue.policyId,
        spendingScriptAddress:
          harness.contracts.fraudProofCatalogue.spendingScriptAddress,
        root: harness.catalogue.root,
      },
      signer: harness.proverSigner,
      fraudulentBlockOutRef: setup.fraudulentBlockOutRef,
      witnessReferenceScripts: harness.witnessReferenceScripts,
    }),
  );

  const fieldsReady = new Map<
    0 | 2 | 5,
    {
      planned: ReturnType<typeof planFaultProofFieldOpening>;
      carriageUtxos: readonly UTxO[];
    }
  >();
  for (const fieldIndex of [0, 2, 5] as const) {
    const planned = planFaultProofFieldOpening({
      anchorSourceKind: 1n,
      fieldIndex,
      anchorTxId: source.source.transaction_id,
      nativeTxCompactCbor: source.nativeTxCompactCbor,
      itemCbors: decodeMidgardFieldPreimage(
        Buffer.from(fields[fieldIndex], "hex"),
      ),
      owner: harness.proverSigner.paymentKeyHash,
      label: "value conservation forced accepted",
    });
    expect(planned.plan.tier).toBe("Inline");
    fieldsReady.set(fieldIndex, { planned, carriageUtxos: [] });
  }

  let threadOutRef = init.nextThreadOutRef;
  for (let index = 0; index < actions.length; index++) {
    const action = actions[index]!;
    if (!expectConviction && action.position === "unionTerminal") {
      await expect(
        buildAndSubmit(buildConservationAction, {
          lucid: harness.proverLucid,
          contracts: harness.family,
          categoryId: harness.category.categoryId,
          headerHash: setup.headerHash,
          signer: harness.proverSigner,
          threadOutRef,
          action,
          referenceScriptUtxo: references.get(action.position)!,
          witnessReferenceScripts: harness.witnessReferenceScripts,
        }),
      ).rejects.toThrow();
      await record("honest-forced-valid:cancel-terminal", () =>
        buildAndSubmit(buildConservationCancel, {
          lucid: harness.proverLucid,
          contracts: harness.family,
          categoryId: harness.category.categoryId,
          signer: harness.proverSigner,
          threadOutRef,
          referenceScriptUtxo: references.get(action.position)!,
          witnessReferenceScripts: harness.witnessReferenceScripts,
        }),
      );
      const proofUnit =
        harness.family.fraudProof.policyId +
        harness.category.categoryId +
        setup.headerHash;
      expect(
        (
          await harness.proverLucid.utxosAt(
            harness.family.fraudProof.spendingScriptAddress,
          )
        ).some((utxo) => utxo.assets[proofUnit] === 1n),
      ).toBe(false);
      return;
    }
    const result = await record(`${index}:${action.position}`, async () =>
      buildAndSubmit(buildConservationAction, {
        lucid: harness.proverLucid,
        contracts: harness.family,
        categoryId: harness.category.categoryId,
        headerHash: setup.headerHash,
        signer: harness.proverSigner,
        threadOutRef,
        action,
        referenceScriptUtxo: references.get(action.position)!,
        ...(action.fieldIndex === undefined
          ? {}
          : { field: fieldsReady.get(action.fieldIndex)! }),
        witnessReferenceScripts: harness.witnessReferenceScripts,
      }),
    );
    if (result.kind === "advanced") threadOutRef = result.nextThreadOutRef;
    else expect(index).toBe(actions.length - 1);
  }

  const removalReferences = await record("removal:references", async () =>
    publishRemovalReferenceScripts({
      lucid: harness.proverLucid,
      contracts: harness.contracts,
    }),
  );
  const removal = await record("remove", async () =>
    submitRemoveFraudulentBlock({
      lucid: harness.proverLucid,
      blueprint: harness.realBlueprint,
      deploymentInfo: buildRemovalDeploymentInfo(
        harness.contracts,
        harness.catalogue,
        { removalReferenceScripts: removalReferences.published },
      ),
      network,
      signer: harness.proverSigner,
      fraudCategory: "valueNotPreserved",
      fraudulentHeaderHash: setup.headerHash,
      awaitConfirmation: true,
      requireReferenceScripts: true,
      validFrom: BigInt(harness.emulator.now() - 120_000),
      validTo: BigInt(harness.emulator.now() + 300_000),
    }),
  );
  expect(removal.transactions).toHaveLength(1);
  const proofUnit =
    harness.family.fraudProof.policyId +
    harness.category.categoryId +
    setup.headerHash;
  expect(
    (
      await harness.proverLucid.utxosAt(
        harness.family.fraudProof.spendingScriptAddress,
      )
    ).some((utxo) => utxo.assets[proofUnit] === 1n),
  ).toBe(true);
};

describe("value_not_preserved ForcedAcceptedImbalance (ForcedTxValid) emulator", () => {
  it("convicts an adversarial ForcedTxValid transaction minting 100,000,000 lovelace (100 ADA) out of thin air end-to-end", async () => {
    await runForcedAcceptedScenario({
      inflatedLovelace: ADA_INFLATION_LOVELACE,
      expectConviction: true,
    });
  }, 600_000);

  it("refuses to convict an honest balanced ForcedTxValid transaction at union_terminal", async () => {
    await runForcedAcceptedScenario({
      inflatedLovelace: 0n,
      expectConviction: false,
    });
  }, 600_000);
});
