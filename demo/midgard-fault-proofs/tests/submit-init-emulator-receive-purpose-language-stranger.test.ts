/**
 * `receivePurposeLanguage` steps against a party that is not the thread's
 * prover.
 *
 * Continuing a fault-proof thread requires its prover. Each row lets an
 * honest prover open a thread over a convicting subject: a forced rejection
 * recording ReceivePurposePlutusV3Forbidden at a non-receive coordinate, or
 * an accepted transaction executing a PlutusV3 receive purpose with a
 * redeemer. A funded stranger then
 * builds the thread's next step directly against the chain: the same
 * successor state, with the honest prover still named as the thread's
 * `fraud_prover`, signed only with the stranger's key. The step validator
 * refuses it, and the honest prover's own step still lands on the untouched
 * thread.
 */
import { outRefLabel } from "@al-ft/midgard-core";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import {
  Data,
  generateEmulatorAccount,
  Lucid,
  type UTxO,
} from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import type { DirectPurposeRole } from "../src/direct-purpose-family/family.js";
import { buildDirectPurposeInit } from "../src/direct-purpose-family/init.js";
import { buildDirectPurposeStep01Forced } from "../src/direct-purpose-family/step01.js";
import {
  RECEIVE_PURPOSE_LANGUAGE_DIRECT_WALK,
  RECEIVE_PURPOSE_LANGUAGE_FAMILY,
} from "../src/receive-purpose-language/index.js";
import { resolveProverSigner } from "../src/runtime.js";
import {
  strangerStep01,
  strangerTransition,
} from "./support/direct-purpose-stranger.js";
import {
  makeDirectWalkHarness,
  publishDirectWalkRoles,
} from "./support/direct-walk-emulator.js";
import { network } from "./support/emulator/blueprints.js";
import { expectSingleUtxoWithUnit } from "./support/emulator/emulator-context.js";
import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import {
  honestForcedObserverShape,
  type MissingRedeemerSource,
  type MissingRedeemerSubjectShape,
  plutusScript,
  setupMissingRedeemerScenario,
} from "./support/missing-redeemer-emulator.subject.js";
import {
  driveReceivePurposeLanguageThread,
  receivePurposeLanguageVerdict,
} from "./support/receive-purpose-language-emulator.js";
import { submitDirectPurposeTransition } from "./support/submit-steps.direct-purpose.js";
import { buildAndSubmit } from "./support/submit-steps.js";

const STRANGER_FUNDING_LOVELACE = 1_000_000_000n;

const SIGNED_BY_PROVER = /fraud_prover \|> has_signed\(extra_signatories\)/u;

/** A forced rejection recording the arm at an observer coordinate. */
const FORCED_CONTRADICTION = {
  shape: honestForcedObserverShape(5),
  source: { kind: "forced", verdict: receivePurposeLanguageVerdict(2n, 0n) },
} as const satisfies {
  shape: MissingRedeemerSubjectShape;
  source: MissingRedeemerSource;
};

/** An accepted transaction executing a PlutusV3 receive with a redeemer. */
const ACCEPTED_FORBIDDEN = {
  shape: {
    observers: [],
    receives: [{ script: plutusScript(3), redeemer: true }],
  },
  source: { kind: "normal" },
} as const satisfies {
  shape: MissingRedeemerSubjectShape;
  source: MissingRedeemerSource;
};

/** An honest prover's harness and committed subject, and a funded stranger. */
const scene = async (subject: {
  readonly shape: MissingRedeemerSubjectShape;
  readonly source: MissingRedeemerSource;
}) => {
  const harness = await makeDirectWalkHarness(
    RECEIVE_PURPOSE_LANGUAGE_DIRECT_WALK,
  );
  const references = await publishDirectWalkRoles(
    harness,
    RECEIVE_PURPOSE_LANGUAGE_DIRECT_WALK,
  );
  const scenario = await setupMissingRedeemerScenario({
    harness,
    shape: subject.shape,
    source: subject.source,
  });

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
  const reference = (role: DirectPurposeRole) => {
    const found = references.get(role);
    if (found === undefined) throw new Error(`${role} reference absent`);
    return found.utxo;
  };
  return {
    harness,
    references,
    reference,
    scenario,
    strangerLucid,
    strangerSigner,
  };
};

type Scene = Awaited<ReturnType<typeof scene>>;

const threadAt = (s: Scene, address: string, unit: string) =>
  expectSingleUtxoWithUnit(s.harness.proverLucid, address, unit);

const REFUSED_BY: Partial<Record<DirectPurposeRole, string>> = {
  familyEntry: "fraud_proofs/receive_purpose_language/family_entry",
  receiveStart: "fraud_proofs/direct_script_derivation/receive_start",
  sourceLookup: "fraud_proofs/receive_purpose_language/lookup",
  claimedRedeemerGrammar:
    "fraud_proofs/direct_script_derivation/claimed_redeemer_grammar",
  claimedRedeemerScan:
    "fraud_proofs/direct_script_derivation/claimed_redeemer_scan",
};

describe("receive-purpose-language steps refuse a party other than the thread's prover", () => {
  it("refuses a stranger's forced step-01, then takes the prover's", async () => {
    const s = await scene(FORCED_CONTRADICTION);
    const { harness, scenario } = s;
    const init = await buildAndSubmit(buildDirectPurposeInit, {
      family: RECEIVE_PURPOSE_LANGUAGE_FAMILY,
      lucid: harness.proverLucid,
      blueprint: harness.realBlueprint,
      network,
      contracts: harness.direct,
      category: harness.category,
      catalogue: {
        policyId: harness.contracts.fraudProofCatalogue.policyId,
        spendingScriptAddress:
          harness.contracts.fraudProofCatalogue.spendingScriptAddress,
        root: harness.catalogue.root,
      },
      signer: harness.proverSigner,
      fraudulentBlockOutRef: scenario.setup.fraudulentBlockOutRef,
      witnessReferenceScripts: harness.witnessReferenceScripts,
    });
    const unit = init.computationThreadUnit;
    const firstStep = harness.direct.steps[0]!.spendingScriptAddress;
    const thread = await threadAt(s, firstStep, unit);
    expect(outRefLabel(thread)).toBe(init.nextThreadOutRef);

    await expectOnchainRefusal(() => strangerStep01(s, thread, unit), {
      refusedBy: "fraud_proofs/direct_script_derivation/step_01",
      check: SIGNED_BY_PROVER,
    });

    // The thread is where the prover left it, and the prover's own step lands.
    expect(outRefLabel(await threadAt(s, firstStep, unit))).toBe(
      outRefLabel(thread),
    );
    const step01 = await buildAndSubmit(buildDirectPurposeStep01Forced, {
      family: RECEIVE_PURPOSE_LANGUAGE_FAMILY,
      lucid: harness.proverLucid,
      contracts: harness.direct,
      categoryId: harness.category.categoryId,
      signer: harness.proverSigner,
      threadOutRef: outRefLabel(thread),
      material: scenario.material,
      referenceScriptUtxo: s.reference("step01"),
      reconstruction: scenario.block.reconstruction,
    });
    const advanced = await threadAt(
      s,
      harness.direct.steps[1]!.spendingScriptAddress,
      unit,
    );
    expect(outRefLabel(advanced)).toBe(step01.nextThreadOutRef);
  }, 1_200_000);

  it("refuses a stranger's family-entry, receive, lookup and claimed-scan steps, then convicts with the prover's", async () => {
    const s = await scene(ACCEPTED_FORBIDDEN);
    const { harness } = s;
    const contested = new Set(Object.keys(REFUSED_BY) as DirectPurposeRole[]);
    const run = await driveReceivePurposeLanguageThread({
      harness,
      scenario: s.scenario,
      references: s.references,
      transitions: () => [],
    });
    expect(run.prepared.convicts).toBe(true);
    const planned = run.prepared.transitions;

    let thread: UTxO = run.thread;
    const refused: DirectPurposeRole[] = [];
    for (const transition of planned) {
      // The first transition of each contested role.
      if (
        contested.has(transition.role) &&
        !refused.includes(transition.role)
      ) {
        const before = outRefLabel(thread);
        await expectOnchainRefusal(
          () => strangerTransition(s, run.custody, thread, transition),
          { refusedBy: REFUSED_BY[transition.role]!, check: SIGNED_BY_PROVER },
        );
        expect(outRefLabel(await threadAt(s, thread.address, run.unit))).toBe(
          before,
        );
        refused.push(transition.role);
      }
      thread = (
        await submitDirectPurposeTransition(run.custody, thread, transition)
      ).thread;
    }
    expect(refused).toStrictEqual([
      "familyEntry",
      "receiveStart",
      "sourceLookup",
      "claimedRedeemerGrammar",
      "claimedRedeemerScan",
    ]);

    const outcome = await run.terminal(true, thread);
    expect(outcome.fraudulentHeaderHash).toBe(s.scenario.setup.headerHash);
    const token = await expectSingleUtxoWithUnit(
      harness.proverLucid,
      harness.direct.fraudProof.spendingScriptAddress,
      outcome.fraudProofUnit,
    );
    expect(
      Data.from(token.datum!, SDKFraudProof.FraudProofTokenDatum),
    ).toStrictEqual({
      fraud_prover: harness.proverSigner.paymentKeyHash,
    });
  }, 1_200_000);
});
