import {
  FRAUD_PROOF_CATALOGUE_ASSET_NAME,
  type FraudProofCatalogueCategoryDeploymentInfo,
  FraudProofComputationThreadRedeemer,
  FraudProofComputationThreadStepDatum,
  HUB_ORACLE_ASSET_NAME,
  type MidgardValidators,
  type ParsedFaultProofBlueprint,
  Proof,
  type ReferenceScriptAuthPolicy,
  requireOwnMintPurpose,
  requireReferenceInputIndex,
  requireUniqueOutputIndex,
} from "@al-ft/midgard-sdk";
import { withExactRequestReuse } from "@al-ft/midgard-test-support/evaluator-reuse";
import {
  type BuildTxWithRedeemer,
  credentialToAddress,
  Data,
  Emulator,
  type EmulatorAccount,
  generateEmulatorAccount,
  Lucid,
  type Script,
  scriptHashToCredential,
  toUnit,
  type UTxO,
} from "@lucid-evolution/lucid";

import { fetchUtxoByOutRef } from "../../../src/runtime.require-fault-proof-step-reference-script.js";
import { requireSingletonUtxo } from "../../../src/runtime.resolve-category-deployment-contracts.js";
import {
  phasMembershipRewardAddress,
  resolveFraudulentHeaderHash,
} from "../../../src/runtime.resolve-fraudulent-header-hash.js";
import {
  parseOutRef,
  resolveProverSigner,
} from "../../../src/runtime.resolve-prover-signer.js";
import { type FabricatedDepositContracts } from "../../../src/submit-fabricated-deposit-step-01.js";
import { type FabricatedWithdrawalContracts } from "../../../src/submit-fabricated-withdrawal-step-01.js";
import { computationThreadOutputPredicate } from "../../../src/tx-layout.js";
import {
  type FaultProofWitnessReferenceScripts,
  witnessMintingPolicyCarriage,
  witnessWithdrawalValidatorCarriage,
} from "../../../src/witness-reference-scripts.js";
import {
  alwaysSucceedsBlueprintPath,
  type Blueprint,
  getCompiledScript,
  network,
  readEmulatorBlueprint,
  realBlueprintPath,
} from "./blueprints.js";
import {
  buildCatalogueDeploymentInfo,
  encodeCatalogueMembershipRedeemer,
} from "./catalogue.js";
import { buildMinimalFaultProofContracts } from "./contracts.js";
import {
  alignEmulatorToWholeSecond,
  fundedProverEmulatorAccount,
  registerChunkedVerifyRewardAccount,
  registerPhasMembershipRewardAccount,
} from "./emulator-context.js";
import {
  captureHarnessSnapshot,
  harnessSnapshotKey,
  loadOrCreateHarnessSnapshot,
  restoreHarnessSnapshot,
} from "./harness-snapshot.js";
import { EMULATOR_DEPLOYMENT_L1_SLOT_CONFIG } from "./header-fixtures.js";
import { EMULATOR_PROTOCOL_PARAMETERS } from "./protocol-parameters.js";
import {
  createReferenceScriptPublisher,
  type ReferenceScriptPublisher,
  referenceScriptPublisherAccount,
} from "./reference-script-publisher.js";
import {
  type MinAdaYieldReferenceScripts,
  type OperatorLifecycleReferenceScripts,
  publishFaultProofWitnessReferenceScripts,
  publishHarnessFaultProofReferenceScripts,
  publishMinAdaYieldReferenceScripts,
  publishOperatorLifecycleReferenceScripts,
} from "./reference-scripts.js";

/**
 * Init transaction for a fabricated family: mints the computation
 * thread under the family's canonical catalogue category and locks it at
 * step-01.
 *
 * This mirrors the generic tail of `src/submit-init.ts` exactly — catalogue,
 * hub-oracle and fraudulent-block reference inputs, the PHAS membership
 * withdrawal carrying the category proof, and the `Init` mint redeemer.
 */
export const submitFabricatedFamilyInit = async ({
  lucid,
  realBlueprint,
  contracts,
  catalogueRoot,
  category,
  family,
  familyLabel,
  signer,
  fraudulentBlockOutRef,
  witnessReferenceScripts,
}: {
  readonly lucid: Awaited<ReturnType<typeof Lucid>>;
  readonly realBlueprint: Blueprint;
  readonly contracts: Pick<
    MidgardValidators,
    "fraudProofCatalogue" | "hubOracle"
  >;
  readonly catalogueRoot: string;
  readonly category: FraudProofCatalogueCategoryDeploymentInfo;
  readonly family: FabricatedDepositContracts | FabricatedWithdrawalContracts;
  readonly familyLabel: string;
  readonly signer: ReturnType<typeof resolveProverSigner>;
  readonly fraudulentBlockOutRef: string;
  /** Required published witness reference scripts for this transaction. */
  readonly witnessReferenceScripts?: FaultProofWitnessReferenceScripts;
}): Promise<{
  readonly txHash: string;
  readonly fraudulentHeaderHash: string;
  readonly computationThreadAssetName: string;
  readonly computationThreadUnit: string;
  readonly firstStepAddress: string;
  readonly threadOutRef: string;
}> => {
  const [catalogueUtxo, hubOracleUtxo, fraudulentBlockUtxo] = await Promise.all(
    [
      requireSingletonUtxo({
        lucid,
        address: contracts.fraudProofCatalogue.spendingScriptAddress,
        unit: toUnit(
          contracts.fraudProofCatalogue.policyId,
          FRAUD_PROOF_CATALOGUE_ASSET_NAME,
        ),
        label: `${familyLabel} init fraud-proof catalogue`,
      }),
      requireSingletonUtxo({
        lucid,
        address: credentialToAddress(
          network,
          scriptHashToCredential(contracts.hubOracle.policyId),
        ),
        unit: toUnit(contracts.hubOracle.policyId, HUB_ORACLE_ASSET_NAME),
        label: `${familyLabel} init hub oracle`,
      }),
      fetchUtxoByOutRef({
        lucid,
        outRef: parseOutRef(
          fraudulentBlockOutRef,
          `${familyLabel} fraudulent block out-ref`,
        ),
        label: `${familyLabel} fraudulent block UTxO`,
      }),
    ],
  );
  const fraudulentHeaderHash = resolveFraudulentHeaderHash({
    stateQueuePolicyId: family.stateQueuePolicyId,
    fraudulentBlockUtxo,
  });
  const computationThreadAssetName = `${family.categoryId}${fraudulentHeaderHash}`;
  const computationThreadUnit = toUnit(
    family.computationThread.policyId,
    computationThreadAssetName,
  );
  const phasMembershipScript: Script = {
    type: "PlutusV3",
    script: getCompiledScript(realBlueprint, "phas.membership.withdraw"),
  };
  const phasRewardAddress = phasMembershipRewardAddress(
    network,
    phasMembershipScript,
  );
  const firstStepAddress = family.steps[0].spendingScriptAddress;
  const firstStepDatum = Data.to(
    { fraud_prover: signer.paymentKeyHash, data: null },
    FraudProofComputationThreadStepDatum,
  );
  const firstStepOutputMatches = computationThreadOutputPredicate({
    address: firstStepAddress,
    datum: firstStepDatum,
    unit: computationThreadUnit,
  });
  let firstStepOutputIndex: bigint | undefined;
  const computationThreadMintRedeemer = ((ctx) => {
    requireOwnMintPurpose(
      ctx,
      family.computationThread.policyId,
      `${familyLabel} init computation-thread mint`,
    );
    const outputIndex = requireUniqueOutputIndex(
      ctx.outputs,
      firstStepOutputMatches,
      `${familyLabel} init first step`,
    );
    firstStepOutputIndex = outputIndex;
    return Data.to(
      {
        Init: {
          first_step_output_index: outputIndex,
          fraud_category_id: category.categoryId,
          fraud_category: category.scriptHash,
          fraud_category_membership_proof: Data.from(
            category.membershipProofCbor,
            Proof,
          ),
          fraud_proof_catalogue_ref_input_index: requireReferenceInputIndex(
            ctx,
            catalogueUtxo,
            `${familyLabel} init fraud-proof catalogue`,
          ),
          hub_oracle_ref_input_index: requireReferenceInputIndex(
            ctx,
            hubOracleUtxo,
            `${familyLabel} init hub oracle`,
          ),
          fraudulent_block_ref_input_index: requireReferenceInputIndex(
            ctx,
            fraudulentBlockUtxo,
            `${familyLabel} init fraudulent block`,
          ),
        },
      },
      FraudProofComputationThreadRedeemer,
    );
  }) satisfies BuildTxWithRedeemer;

  signer.selectWallet(lucid);
  // Witness scripts resolve from published reference
  // scripts wherever the scenario requires them; missing entries fail closed.
  const computationThreadMintCarriage = witnessMintingPolicyCarriage({
    script: family.computationThread.mintingScript,
    referenceUtxo: witnessReferenceScripts?.computationThreadMint,
    label: `${familyLabel} init computation-thread mint`,
  });
  const phasMembershipCarriage = witnessWithdrawalValidatorCarriage({
    script: phasMembershipScript,
    referenceUtxo: witnessReferenceScripts?.phasMembershipWithdraw,
    label: `${familyLabel} init phas membership withdrawal`,
  });
  const chainedTx = lucid
    .newTx()
    .readFrom([
      catalogueUtxo,
      hubOracleUtxo,
      fraudulentBlockUtxo,
      ...computationThreadMintCarriage.referenceInputs,
      ...phasMembershipCarriage.referenceInputs,
    ])
    .withdraw(
      phasRewardAddress,
      0n,
      encodeCatalogueMembershipRedeemer({
        root: catalogueRoot,
        categoryId: category.categoryId,
        categoryScriptHash: category.scriptHash,
        membershipProofCbor: category.membershipProofCbor,
      }),
    )
    .mintAssets({ [computationThreadUnit]: 1n }, computationThreadMintRedeemer)
    .pay.ToContract(
      firstStepAddress,
      { kind: "inline", value: firstStepDatum },
      { [computationThreadUnit]: 1n },
    )
    .addSignerKey(signer.paymentKeyHash);
  const unsigned = await phasMembershipCarriage
    .attach(computationThreadMintCarriage.attach(chainedTx))
    .complete({ localUPLCEval: true });
  if (firstStepOutputIndex === undefined) {
    throw new Error(
      `BuildTxWithRedeemer did not resolve ${familyLabel} init output index.`,
    );
  }
  const signed = await unsigned.sign.withWallet().complete();
  const txHash = await signed.submit();
  await lucid.awaitTx(txHash);

  return {
    txHash,
    fraudulentHeaderHash,
    computationThreadAssetName,
    computationThreadUnit,
    firstStepAddress,
    threadOutRef: `${txHash}#${firstStepOutputIndex.toString()}`,
  };
};

export type FaultProofEmulatorHarness = {
  readonly realBlueprint: ParsedFaultProofBlueprint;
  readonly alwaysBlueprint: ParsedFaultProofBlueprint;
  readonly emulator: Emulator;
  readonly funderAccount: EmulatorAccount;
  readonly funderLucid: Awaited<ReturnType<typeof Lucid>>;
  readonly proverLucid: Awaited<ReturnType<typeof Lucid>>;
  readonly proverSigner: ReturnType<typeof resolveProverSigner>;
  /** Where the prover publishes proof material: its proof-materials address. */
  readonly proverCarriage: {
    readonly lucid: Awaited<ReturnType<typeof Lucid>>;
    readonly address: string;
  };
  readonly nonceUtxo: UTxO;
  readonly contracts: Awaited<
    ReturnType<typeof buildMinimalFaultProofContracts>
  > & {
    readonly referenceScriptAuth: ReferenceScriptAuthPolicy;
    readonly referenceScriptPublisher: ReferenceScriptPublisher;
    readonly operatorLifecycleReferenceScripts: OperatorLifecycleReferenceScripts;
    readonly minAdaYieldReferenceScripts?: MinAdaYieldReferenceScripts;
  };
  readonly catalogue: Awaited<ReturnType<typeof buildCatalogueDeploymentInfo>>;
  readonly witnessReferenceScripts: FaultProofWitnessReferenceScripts;
  readonly faultProofReferenceScripts: Awaited<
    ReturnType<typeof publishHarnessFaultProofReferenceScripts>
  >;
};

/** The journey preamble every fault-proof emulator suite opens with; eligible
 * default calls share a per-run deploy-prefix snapshot (`harness-snapshot.ts`). */
export const makeFaultProofEmulatorHarness = async ({
  contractOptions = {},
  accounts,
  proverLovelace = 20_000_000_000n,
  emulatorTimeMs,
  registerAdditionalRewardAccounts,
  lucidOptions,
  referenceScriptAuthTimelockMs: authMs,
}: {
  readonly contractOptions?: Parameters<
    typeof buildMinimalFaultProofContracts
  >[3];
  readonly accounts?: {
    readonly funder: EmulatorAccount;
    readonly prover: EmulatorAccount;
    readonly publisher: EmulatorAccount;
  };
  readonly proverLovelace?: bigint;
  readonly emulatorTimeMs?: number;
  readonly lucidOptions?: Parameters<typeof Lucid>[2];
  readonly referenceScriptAuthTimelockMs?: number;
  readonly registerAdditionalRewardAccounts?: (
    funderLucid: Awaited<ReturnType<typeof Lucid>>,
    realBlueprint: Blueprint,
  ) => Promise<void>;
} = {}): Promise<FaultProofEmulatorHarness> => {
  const canSnapshot =
    accounts === undefined &&
    emulatorTimeMs === undefined &&
    lucidOptions === undefined &&
    (registerAdditionalRewardAccounts === undefined ||
      registerAdditionalRewardAccounts === registerChunkedVerifyRewardAccount);
  const buildFresh = async () => {
    const realBlueprint = readEmulatorBlueprint(realBlueprintPath);
    const alwaysBlueprint = readEmulatorBlueprint(alwaysSucceedsBlueprintPath);
    const funder =
      accounts?.funder ??
      generateEmulatorAccount({ lovelace: 40_000_000_000n });
    const prover =
      accounts?.prover ?? fundedProverEmulatorAccount(proverLovelace);
    const publisher = referenceScriptPublisherAccount(accounts?.publisher);
    const emulator = new Emulator(
      [funder, prover, publisher],
      EMULATOR_PROTOCOL_PARAMETERS,
    );
    if (emulatorTimeMs !== undefined) emulator.time = emulatorTimeMs;
    alignEmulatorToWholeSecond(emulator);
    const options =
      lucidOptions?.evaluator === undefined
        ? lucidOptions
        : {
            ...lucidOptions,
            evaluator: withExactRequestReuse(lucidOptions.evaluator),
          };
    const funderLucid = await Lucid(emulator, "Custom", options);
    const proverLucid = await Lucid(emulator, "Custom", options);
    // Keep at least 60 slots of headroom above slot 0 now that reference
    // scripts are placed directly instead of advancing ~75–115 blocks.
    emulator.awaitBlock(3);
    funderLucid.selectWallet.fromSeed(funder.seedPhrase);
    const proverSigner = resolveProverSigner({
      network,
      walletSeedPhrase: prover.seedPhrase,
    });
    proverSigner.selectWallet(proverLucid);

    await registerPhasMembershipRewardAccount(funderLucid, realBlueprint);
    await registerAdditionalRewardAccounts?.(funderLucid, realBlueprint);
    const { nonceUtxo, referenceScriptAuth, referenceScriptPublisher } =
      await createReferenceScriptPublisher(
        funderLucid,
        publisher,
        emulator,
        authMs,
      );
    const baseContracts = {
      ...(await buildMinimalFaultProofContracts(
        realBlueprint,
        alwaysBlueprint,
        nonceUtxo,
        {
          l1SlotConfig: EMULATOR_DEPLOYMENT_L1_SLOT_CONFIG,
          ...contractOptions,
          referenceScriptAuthPolicyId: referenceScriptAuth.policyId,
        },
      )),
      referenceScriptAuth,
      referenceScriptPublisher,
    };
    const operatorLifecycleReferenceScripts =
      await publishOperatorLifecycleReferenceScripts({
        lucid: proverLucid,
        contracts: baseContracts,
      });
    const stagedContracts = {
      ...baseContracts,
      operatorLifecycleReferenceScripts,
    };
    const catalogue = await buildCatalogueDeploymentInfo(
      stagedContracts.fraudProofs,
    );
    const witnessReferenceScripts =
      await publishFaultProofWitnessReferenceScripts({
        lucid: proverLucid,
        realBlueprint,
        computationThreadMintingScript:
          stagedContracts.computationThread.mintingScript,
        fraudProofMintingScript: stagedContracts.fraudProof.mintingScript,
        includeChunkedVerify: true,
        includePexcludes: true,
      });
    const contractsWithWitnesses = {
      ...stagedContracts,
      faultProofWitnessReferenceScripts: witnessReferenceScripts,
    };
    const minAdaYieldReferenceScripts =
      contractsWithWitnesses.minAda === undefined
        ? undefined
        : await publishMinAdaYieldReferenceScripts({
            lucid: proverLucid,
            contracts: contractsWithWitnesses,
          });
    const contracts = {
      ...contractsWithWitnesses,
      ...(minAdaYieldReferenceScripts === undefined
        ? {}
        : { minAdaYieldReferenceScripts }),
    };
    const faultProofReferenceScripts =
      await publishHarnessFaultProofReferenceScripts({
        lucid: proverLucid,
        contracts,
      });
    return {
      accounts: { funder, prover, publisher },
      harness: {
        realBlueprint,
        alwaysBlueprint,
        emulator,
        funderAccount: funder,
        funderLucid,
        proverLucid,
        proverSigner,
        proverCarriage: {
          lucid: proverLucid,
          address: proverSigner.proofMaterialsAddress,
        },
        nonceUtxo,
        contracts,
        catalogue,
        witnessReferenceScripts,
        faultProofReferenceScripts,
      },
    };
  };
  if (!canSnapshot) return (await buildFresh()).harness;
  const key = harnessSnapshotKey({
    contractOptions: contractOptions as Record<string, unknown>,
    proverLovelace,
    chunkedVerify: registerAdditionalRewardAccounts !== undefined,
    authMs,
  });
  const snapshot = await loadOrCreateHarnessSnapshot(key, async () => {
    const built = await buildFresh();
    return captureHarnessSnapshot(built.harness, built.accounts);
  });
  return await restoreHarnessSnapshot(snapshot);
};
