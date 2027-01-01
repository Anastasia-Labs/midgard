/** Thread steps a funded stranger builds directly against the chain for the
 * direct purpose families: the honest successor state, still naming the
 * honest prover as `fraud_prover`, signed only with the stranger's key. */
import { outRefLabel } from "@al-ft/midgard-core";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import {
  type BuildTxWithRedeemer,
  Data,
  generateEmulatorAccount,
  Lucid,
  type LucidEvolution,
  type Script,
  type UTxO,
} from "@lucid-evolution/lucid";
import { expect } from "vitest";

import type { DirectPurposeTransition } from "../../src/direct-purpose-family/custody.js";
import {
  type DirectPurposeRole,
  directPurposeRoleValidator,
} from "../../src/direct-purpose-family/family.js";
import type { DirectPurposeCustody } from "../../src/direct-purpose-family/submit.js";
import { faultProofFieldOpening } from "../../src/field-opening.publish-fault-proof-field-carriage.js";
import {
  getCompiledScript,
  phasMembershipRewardAddress,
  type ResolvedProverSigner,
  resolveProverSigner,
} from "../../src/runtime.js";
import { PHAS_MEMBERSHIP_WITHDRAW_TITLE } from "../../src/step-support.js";
import { buildForcedTransactionLeafMembershipProof } from "../../src/transition-trace/witnesses.build-source-membership-proof.js";
import { computationThreadOutputPredicate } from "../../src/tx-layout.js";
import {
  type DirectWalkHarness,
  type DirectWalkScenario,
  type RoleReference,
  roleReferenceLookup,
} from "./direct-walk-emulator.js";
import { network } from "./emulator/blueprints.js";

/** The honest prover's harness and scenario, its role references, and the
 * stranger's wallet. */
type StrangerScene = {
  readonly harness: DirectWalkHarness;
  readonly scenario: DirectWalkScenario;
  readonly reference: (role: DirectPurposeRole) => UTxO;
  readonly strangerLucid: LucidEvolution;
  readonly strangerSigner: ResolvedProverSigner;
};

const STRANGER_FUNDING_LOVELACE = 1_000_000_000n;

/** A funded wallet other than the prover's, and the role reference lookup. */
export const fundedStranger = async (
  harness: DirectWalkHarness,
  references: ReadonlyMap<DirectPurposeRole, RoleReference>,
) => {
  const stranger = generateEmulatorAccount({ lovelace: 0n });
  const strangerLucid = await Lucid(harness.emulator, "Custom");
  const strangerSigner = resolveProverSigner({
    network,
    walletSeedPhrase: stranger.seedPhrase,
  });
  strangerSigner.selectWallet(strangerLucid);
  const funding = await harness.funderLucid
    .newTx()
    .pay.ToAddress(strangerSigner.address, {
      lovelace: STRANGER_FUNDING_LOVELACE,
    })
    .pay.ToAddress(strangerSigner.address, {
      lovelace: STRANGER_FUNDING_LOVELACE,
    })
    .complete();
  await harness.funderLucid.awaitTx(
    await (await funding.sign.withWallet().complete()).submit(),
  );
  expect(strangerSigner.paymentKeyHash).not.toBe(
    harness.proverSigner.paymentKeyHash,
  );
  return {
    reference: roleReferenceLookup(references),
    strangerLucid,
    strangerSigner,
  };
};

/**
 * Forced step-01, built by the stranger: it opens the forced leaf under the
 * challenged header and pays the bound source to the next role, naming the
 * honest prover as the thread's `fraud_prover`.
 */
export const strangerStep01 = async (
  s: StrangerScene,
  thread: UTxO,
  unit: string,
) => {
  const { harness, scenario, strangerLucid, strangerSigner } = s;
  const { material } = scenario;
  const eventKey = material.eventKey;
  if (!("ForcedTransactionEventKey" in eventKey))
    throw new Error("stranger step-01: subject is not forced");
  const membership = await buildForcedTransactionLeafMembershipProof({
    reconstruction: scenario.block.reconstruction,
    eventKey,
  });
  const next = harness.direct.steps[1]!;
  const nextDatum = Data.to(
    {
      fraud_prover: harness.proverSigner.paymentKeyHash,
      data: material.sourceBound,
    },
    SDKFraudProof.DirectBindEventDatum,
  );
  const redeemer = ((ctx) =>
    Data.to(
      {
        Continue: [
          {
            source: {
              ForcedSource: {
                input_index: SDK.requireInputIndex(ctx, thread, "step 01"),
                output_index: SDK.requireUniqueOutputIndex(
                  ctx.outputs,
                  computationThreadOutputPredicate({
                    address: next.spendingScriptAddress,
                    datum: nextDatum,
                    unit,
                  }),
                  "step 01 output",
                ),
                header: material.sourceBound.header,
                membership: SDK.forcedLeafMembershipV1(membership),
              },
            },
          },
        ],
      },
      SDKFraudProof.DirectStep01Redeemer,
    )) satisfies BuildTxWithRedeemer;
  const tx = await strangerLucid
    .newTx()
    .collectFrom([thread], redeemer)
    .readFrom([s.reference("step01")])
    .pay.ToContract(
      next.spendingScriptAddress,
      { kind: "inline", value: nextDatum },
      thread.assets,
    )
    .addSignerKey(strangerSigner.paymentKeyHash)
    .complete({ localUPLCEval: true });
  const signed = await tx.sign.withWallet().complete();
  await strangerLucid.awaitTx(await signed.submit());
};

/**
 * A planned custody transition, built by the stranger: the honest successor
 * datum and redeemer, the same opened fields read by reference, signed only
 * with the stranger's key.
 */
export const strangerTransition = async (
  s: StrangerScene,
  custody: DirectPurposeCustody,
  thread: UTxO,
  transition: DirectPurposeTransition,
) => {
  const { harness, strangerLucid, strangerSigner } = s;
  const contracts = harness.direct;
  const next = directPurposeRoleValidator(
    custody.family,
    contracts,
    transition.next,
  );
  const membershipScript: Script = {
    type: "PlutusV3",
    script: getCompiledScript(
      harness.realBlueprint,
      PHAS_MEMBERSHIP_WITHDRAW_TITLE,
    ),
  };
  const membershipRewardAddress = phasMembershipRewardAddress(
    network,
    membershipScript,
  );
  const carriage = [
    ...new Map(
      transition.fields
        .flatMap((field) => custody.carriage(field))
        .map((utxo) => [outRefLabel(utxo), utxo]),
    ).values(),
  ];
  const redeemer = ((ctx) =>
    transition.redeemer({
      indices: {
        input_index: SDK.requireInputIndex(ctx, thread, transition.label),
        output_index: SDK.requireUniqueOutputIndex(
          ctx.outputs,
          computationThreadOutputPredicate({
            address: next.spendingScriptAddress,
            datum: transition.datum,
            unit: custody.unit,
          }),
          transition.label,
        ),
      },
      open: (field) =>
        faultProofFieldOpening({
          planned: custody.plan(field).openingPlan,
          referenceInputs: ctx.referenceInputs,
          certificatePolicyId: contracts.fieldPreimageCertificatePolicyId,
          label: `stranger ${transition.label} field ${field.toString()}`,
        }),
      ctx,
      thread,
      unit: custody.unit,
      nextAddress: next.spendingScriptAddress,
    })) satisfies BuildTxWithRedeemer;
  let tx = strangerLucid
    .newTx()
    .collectFrom([thread], redeemer)
    .readFrom([
      s.reference(transition.role),
      ...carriage,
      ...(transition.membership === undefined
        ? []
        : [harness.witnessReferenceScripts.phasMembershipWithdraw!]),
    ])
    .pay.ToContract(
      next.spendingScriptAddress,
      { kind: "inline", value: transition.datum },
      thread.assets,
    )
    .addSignerKey(strangerSigner.paymentKeyHash);
  if (transition.membership !== undefined)
    tx = tx.withdraw(
      membershipRewardAddress,
      0n,
      transition.membership.redeemer,
    );
  const completed = await tx.complete({ localUPLCEval: true });
  const signed = await completed.sign.withWallet().complete();
  await strangerLucid.awaitTx(await signed.submit());
};
