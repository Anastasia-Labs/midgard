import { SELECTED_DEPLOYMENT_PROFILE } from "@al-ft/midgard-core/deployment-profile";
import {
  FRAUD_PROOF_CATALOGUE_CATEGORY_IDS,
  readProtocolParams,
} from "@al-ft/midgard-sdk/core";
import {
  generateSeedPhrase,
  Lucid,
  paymentCredentialOf,
} from "@lucid-evolution/lucid";
import { Effect, Either } from "effect";
import { runWithoutFollower } from "mg-sequencer/tests/helpers/intent-journal";
import {
  registerAndActivateOperatorProgram,
  registerOperatorProgram,
} from "mg-sequencer/transactions/register-active-operator.activate-registered-operator-program";
import {
  OperatorRegistrationRefusal,
  requireListedOperator,
} from "mg-sequencer/transactions/register-active-operator.to-lifecycle-result";
import { describe, expect, it } from "vitest";

import { buildResolvedInit } from "../src/submit-init.submit-resolved-init.js";
import {
  CURATED_EMULATOR_SEEDS,
  curatedKeyHash,
} from "./support/curated-emulator.js";
import { network } from "./support/emulator/blueprints.js";
import {
  alignUnixTimeToEmulatorSlotBoundary,
  emulatorAccountFromSeed,
} from "./support/emulator/emulator-context.js";
import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import {
  makeHeader,
  withPlaceholderDeposit,
} from "./support/emulator/header-fixtures.js";
import { publishFaultProofWitnessReferenceScripts } from "./support/emulator/reference-scripts.publish-fault-proof-witness-reference-scripts.js";
import { onboardEmulatorOperator } from "./support/emulator/setup-tx.onboard-emulator-operator.js";
import { submitSetupTx } from "./support/emulator/setup-tx.submit-setup-tx.js";
import { updateProtocolParams } from "./support/emulator/update-protocol-params.js";
import { buildProvedFixtureDeploymentContext } from "./support/submit-init/deployment.js";
import { buildProvedDoubleSpendFixture } from "./support/submit-init/double-spend.js";
import {
  expectRemovedFraudProofState,
  submitRemovalForFixture,
} from "./support/submit-init/removal.js";
import { EMULATOR_HEADER_CLOCK_HEADROOM_MS } from "./support/submit-init/successor.js";
import { buildAndSubmit } from "./support/submit-steps.js";

type DeploymentContext = Awaited<
  ReturnType<typeof buildProvedFixtureDeploymentContext>
>;

/** A wallet funded from the context's funder, at its base address. */
const fundedWallet = async (context: DeploymentContext, seedPhrase: string) => {
  const address = emulatorAccountFromSeed(0n, seedPhrase).address;
  const funding = await context.funderLucid
    .newTx()
    .pay.ToAddress(address, { lovelace: 3_000_000_000n })
    .complete();
  await context.funderLucid.awaitTx(
    await (await funding.sign.withWallet().complete()).submit(),
  );
  const lucid = await Lucid(context.emulator, "Custom");
  lucid.selectWallet.fromSeed(seedPhrase);
  return lucid;
};

describe("preprod-emulator-curated operator allow-list and catalogue", () => {
  it("registers only a listed operator, and refuses a thread claimed with another category's catalogue membership proof", async () => {
    const context = await buildProvedFixtureDeploymentContext(0n, false, {
      funder: CURATED_EMULATOR_SEEDS.operator,
      prover: generateSeedPhrase(),
    });
    const { realBlueprint, emulator, funderLucid, contracts, catalogue } =
      context;
    const witnessReferenceScripts =
      await publishFaultProofWitnessReferenceScripts({
        lucid: context.proverLucid,
        realBlueprint,
        computationThreadMintingScript:
          contracts.computationThread.mintingScript,
        fraudProofMintingScript: contracts.fraudProof.mintingScript,
      });
    const headerStartTime =
      alignUnixTimeToEmulatorSlotBoundary(
        funderLucid,
        emulator.now() + 120_000,
      ) - 1;
    const operatorKeyHash = curatedKeyHash(CURATED_EMULATOR_SEEDS.operator);
    expect(paymentCredentialOf(await funderLucid.wallet().address()).hash).toBe(
      operatorKeyHash,
    );
    const header = {
      ...withPlaceholderDeposit(makeHeader(operatorKeyHash, headerStartTime)),
      endTime:
        BigInt(headerStartTime) + BigInt(EMULATOR_HEADER_CLOCK_HEADROOM_MS),
    };
    if (context.nonceUtxo === undefined)
      throw new Error("the deployment context minted no hub-oracle nonce");
    // Registration, positive: the setup registers and activates the header's
    // operator, the listed key, through the real registered-operators Register.
    const setup = await submitSetupTx({
      lucid: funderLucid,
      contracts,
      nonceUtxo: context.nonceUtxo,
      catalogue,
      header,
    });

    // Registration, negative: the same journey for a key the list omits,
    // signed by that key, is refused by the builder and, past it, by the
    // validator.
    const outsiderSeed = generateSeedPhrase();
    const outsiderLucid = await fundedWallet(context, outsiderSeed);
    const onboardOutsider = (skipOffchainAllowListCheck?: boolean) =>
      onboardEmulatorOperator({
        lucid: outsiderLucid,
        contracts,
        operatorKeyHash: curatedKeyHash(outsiderSeed),
        skipOffchainAllowListCheck,
        // Reached only once the registration has landed.
        awaitActivation: () => {
          throw new Error("the unlisted operator's registration landed");
        },
      });
    // The helper reports the builder's refusal by its message.
    await expect(onboardOutsider()).rejects.toThrow(
      /not on the deployment's operators allow-list/u,
    );
    // The node's register and register-and-activate commands refuse the key
    // using the live list while the node keeps following the chain.
    for (const program of [
      registerOperatorProgram,
      registerAndActivateOperatorProgram,
    ]) {
      const outcome = await runWithoutFollower(
        Effect.either(program(outsiderLucid, contracts, 0n, outsiderLucid)),
      );
      expect(Either.isLeft(outcome) && outcome.left).toBeInstanceOf(
        OperatorRegistrationRefusal,
      );
    }
    await expectOnchainRefusal(() => onboardOutsider(true));
    const { operatorAllowList } = await readProtocolParams(
      funderLucid,
      contracts.protocolParams.policyId,
    );
    expect(operatorAllowList).toEqual([operatorKeyHash]);

    const doubleSpend = catalogue.categories.doubleSpend;
    const initContracts = (firstStep: {
      readonly spendingScriptAddress: string;
      readonly spendingScriptHash: string;
    }) => ({
      steps: [firstStep] as const,
      computationThread: contracts.computationThread,
      hubOraclePolicyId: contracts.hubOracle.policyId,
      stateQueuePolicyId: contracts.stateQueue.policyId,
    });
    const catalogueReference = {
      policyId: contracts.fraudProofCatalogue.policyId,
      spendingScriptAddress:
        contracts.fraudProofCatalogue.spendingScriptAddress,
      root: catalogue.root,
    };
    // Thread init, negative: the curated catalogue, like the public one,
    // holds every category. A family's thread opens only with that family's
    // own membership proof; the prover claims a catalogued family, with its
    // own category ID and first-step hash, under another category's proof.
    // An excluded category, having no proof of its own, is refused the same
    // way.
    expect(SELECTED_DEPLOYMENT_PROFILE.excluded_fraud_proof_categories).toEqual(
      [],
    );
    const claimed = contracts.fraudProofs.unusedRedeemer;
    expect(catalogue.categories.unusedRedeemer).toMatchObject({
      categoryId: FRAUD_PROOF_CATALOGUE_CATEGORY_IDS.unusedRedeemer,
      scriptHash: claimed.spendingScriptHash,
    });
    await expectOnchainRefusal(() =>
      buildAndSubmit(buildResolvedInit, {
        lucid: context.proverLucid,
        blueprint: realBlueprint,
        network,
        label: "curated init",
        contracts: initContracts(claimed),
        category: {
          categoryId: FRAUD_PROOF_CATALOGUE_CATEGORY_IDS.unusedRedeemer,
          scriptHash: claimed.spendingScriptHash,
          membershipProofCbor: doubleSpend.membershipProofCbor,
        },
        catalogue: catalogueReference,
        signer: context.proverSigner,
        fraudulentBlockOutRef: setup.fraudulentBlockOutRef,
        witnessReferenceScripts,
        awaitConfirmation: true,
      }),
    );

    // Governance update: once added to the live on-chain allow-list, both the
    // sequencer's admission check and full on-chain registration + activation
    // succeed for the previously unlisted operator.
    const outsider = curatedKeyHash(outsiderSeed);
    await updateProtocolParams(funderLucid, contracts, {
      operator_allow_list: [operatorKeyHash, outsider].sort(),
    });
    const admitted = await Effect.runPromise(
      requireListedOperator(
        outsiderLucid,
        contracts.protocolParams.policyId,
        outsider,
      ),
    );
    expect(admitted.protocolParamsRefInput).toBeDefined();
    const onboarded = await onboardEmulatorOperator({
      lucid: outsiderLucid,
      contracts,
      operatorKeyHash: outsider,
      awaitActivation: (activationTime) => {
        const deltaMs = Number(activationTime) - emulator.now();
        if (deltaMs > 0) emulator.awaitSlot(Math.ceil(deltaMs / 1000) + 1);
      },
    });
    expect(onboarded.activeNodeUnit).toContain(outsider);
  }, 600_000);

  it("initialises a thread for a key no profile names, and its double-spend proof convicts", async () => {
    const fixture = await buildProvedDoubleSpendFixture({
      seeds: {
        funder: CURATED_EMULATOR_SEEDS.operator,
        prover: generateSeedPhrase(),
      },
    });
    expect(
      Object.values(SELECTED_DEPLOYMENT_PROFILE.allow_lists).flat(),
    ).not.toContain(fixture.proverPaymentKeyHash);
    const removal = await submitRemovalForFixture(fixture);
    expect(removal.transactions.map((tx) => tx.removedHeaderHash)).toEqual([
      fixture.headerHash,
    ]);
    await expectRemovedFraudProofState(fixture);
  }, 600_000);
});
