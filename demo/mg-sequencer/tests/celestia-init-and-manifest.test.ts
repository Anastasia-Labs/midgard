import {
  DEPLOYMENT_MANIFEST_COMMITTEE_ONLY_CONTRACTS,
  verifyFinalizedDeploymentManifest,
} from "@al-ft/midgard-core/deployment-manifest-identity";
import { SELECTED_DEPLOYMENT_PROFILE } from "@al-ft/midgard-core/deployment-profile";
import {
  CelestiaDaBackend,
  HttpCelestiaRpcAdapter,
  userNamespaceV0,
} from "@al-ft/midgard-da";
import { MockCelestiaServer } from "@al-ft/midgard-da/testing";
import { parseContractDeploymentDisputeBondLovelace } from "@al-ft/midgard-fault-proofs/inspect-contracts";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import {
  CML,
  Data,
  paymentCredentialOf,
  toUnit,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import { verifyDeploymentManifestAgainstConfig } from "../src/commands/contract-deployment-info.build-deployment-manifest.js";
import { IntentJournalWithoutFollower } from "../src/services/intent-journal.js";
import { assertDeploymentManifestMatchesConfig } from "../src/services/midgard-contracts.assert-deployment-manifest-matches-config.js";
import { midgardContractsFromDeploymentManifest } from "../src/services/midgard-contracts.midgard-contracts-from-deployment-manifest.js";
import {
  buildFraudProofCatalogueDeploymentInfo,
  fraudProofsToIndexedValidators,
} from "../src/transactions/initialization.atomic-protocol-init-reference-scripts-from-publications.js";
import { ensureAtomicProtocolInitReferenceScriptsProgram } from "../src/transactions/initialization.derive-operator-da-params.js";
import {
  buildAtomicProtocolInitTxProgram,
  fetchProtocolDeploymentStatus,
} from "../src/transactions/initialization.fetch-protocol-deployment-status.js";
import {
  activateOperatorProgram,
  registerOperatorProgram,
} from "../src/transactions/register-active-operator.activate-registered-operator-program.js";
import { ensureEventHistoryRewardAccountsRegisteredProgram } from "../src/transactions/script-reward-registration.js";
import { coSignCommitExtraSigners } from "../src/workers/commit-block-header/build-unsigned-tx.types.js";
import {
  appointFirstActiveOperator,
  AUTHORITY_SEED,
  buildFinalizedCelestiaTestManifest,
  initPreprodEmulator,
  makeBlockPayloadEnvelope,
  OP_SEED,
  PREPROD_SLOTS,
  TEST_CELESTIA_AUTHORITY_KEY_HASH,
  TEST_DISPUTE_BOND_LOVELACE,
  TEST_NAMESPACE,
} from "./celestia-init-and-manifest.helpers.js";
import { runWithoutFollower } from "./helpers/intent-journal.js";
import { loadRealCelestiaMidgardContractsForTest } from "./helpers/real-midgard-contracts.js";
import {
  EMULATOR_PROTOCOL_PARAMETERS,
  EMULATOR_REQUIRED_BOND_LOVELACE,
} from "./initialization-emulator.init-emulator-lucid.js";

describe("celestia-v1 emulator lifecycle: atomic init, manifest, operator activation, and commit", () => {
  it("initializes, finalizes + restores manifest, activates operator, and commits a Celestia block under real UPLC", async () => {
    const { emulator, lucid, refLucid, nonceUtxo, referenceScriptAuth } =
      await initPreprodEmulator();
    const contracts = await loadRealCelestiaMidgardContractsForTest(
      { txHash: nonceUtxo.txHash, outputIndex: nonceUtxo.outputIndex },
      referenceScriptAuth,
      2_000n,
      PREPROD_SLOTS,
      TEST_DISPUTE_BOND_LOVELACE,
      TEST_CELESTIA_AUTHORITY_KEY_HASH,
    );
    const catalogue = await Effect.runPromise(
      buildFraudProofCatalogueDeploymentInfo(
        fraudProofsToIndexedValidators(contracts.fraudProofs),
      ),
    );

    // 1. Publish celestia-v1 init reference scripts and execute atomic init (zero committee config).
    const referenceScripts = await runWithoutFollower(
      ensureAtomicProtocolInitReferenceScriptsProgram(refLucid, contracts),
    );
    expect(referenceScripts.daParamsGovernorMinting).toBeUndefined();
    expect(referenceScripts.daBondPoolMinting).toBeUndefined();
    await runWithoutFollower(
      ensureEventHistoryRewardAccountsRegisteredProgram(lucid, contracts),
    );

    emulator.awaitSlot(120);
    const initTx = await Effect.runPromise(
      buildAtomicProtocolInitTxProgram(
        lucid,
        contracts,
        {
          HUB_ORACLE_ONE_SHOT_TX_HASH: nonceUtxo.txHash,
          HUB_ORACLE_ONE_SHOT_OUTPUT_INDEX: nonceUtxo.outputIndex,
          L1_OPERATOR_SEED_PHRASE: OP_SEED,
          NETWORK: "Preprod",
        },
        catalogue.root,
        undefined,
        referenceScripts,
      ).pipe(Effect.provide(IntentJournalWithoutFollower)),
    );
    const signedInit = await (
      await initTx.complete({ localUPLCEval: true })
    ).sign
      .withWallet()
      .complete();
    expect(signedInit.toCBOR().length / 2).toBeLessThanOrEqual(
      EMULATOR_PROTOCOL_PARAMETERS.maxTxSize,
    );
    expect(
      CML.Transaction.from_cbor_hex(signedInit.toCBOR())
        .witness_set()
        .plutus_v3_scripts()
        ?.len() ?? 0,
    ).toBe(0);
    const initTxHash = await signedInit.submit();
    await lucid.awaitTx(initTxHash);

    const status = await Effect.runPromise(
      fetchProtocolDeploymentStatus(
        {
          lucid,
          viewSlot: Effect.sync(() => lucid.currentSlot()),
          hubOraclePolicyId: Effect.succeed(contracts.hubOracle.policyId),
        },
        {
          nonce: {
            txHash: nonceUtxo.txHash,
            outputIndex: nonceUtxo.outputIndex,
          },
          initAttempts: [{ txHash: initTxHash }],
        },
      ),
    );
    expect(status).toMatchObject({ status: "complete", nonce: "spent" });
    expect(
      (
        await lucid.rewardAccountAt(
          SDK.scriptRewardAddress(
            "Preprod",
            contracts.daVerifier.withdrawalScript,
          ),
        )
      ).registered,
    ).toBe(true);
    const latestAfterInit = await Effect.runPromise(
      SDKStateQueue.fetchLatestCommittedBlockProgram(lucid, {
        stateQueueAddress: contracts.stateQueue.spendingScriptAddress,
        stateQueuePolicyId: contracts.stateQueue.policyId,
      }),
    );
    expect(latestAfterInit.datum.key).toEqual("Empty");

    // 2. Author finalized celestia-v1 manifest (binding real published init ref UTxOs), verify config/bond checks, and restore contracts.
    const refDeployAddr = await refLucid.wallet().address();
    const publishedRefUtxos = await refLucid.wallet().getUtxos();
    const manifest = await buildFinalizedCelestiaTestManifest({
      contracts,
      referenceScriptAuth,
      catalogue,
      refDeployAddr,
      nonceUtxo,
      initTxHash,
      publishedUtxos: publishedRefUtxos,
    });
    expect(verifyFinalizedDeploymentManifest(manifest)).toBe(manifest);
    expect(manifest.referenceScripts["hub-oracle minting"]).toMatchObject({
      status: "confirmed",
      outRef: `${referenceScripts.hubOracleMinting.txHash}#${referenceScripts.hubOracleMinting.outputIndex.toString()}`,
    });
    expect(manifest.availabilityChallenge).toBeNull();
    for (const key of DEPLOYMENT_MANIFEST_COMMITTEE_ONLY_CONTRACTS) {
      expect(manifest.contracts[key]).toBeUndefined();
    }
    expect(parseContractDeploymentDisputeBondLovelace(manifest)).toBe(
      TEST_DISPUTE_BOND_LOVELACE,
    );

    const baseVerifyConfig = {
      network: SELECTED_DEPLOYMENT_PROFILE.network,
      referenceScriptDeployAddress: refDeployAddr,
      hubOracleOneShotTxHash: nonceUtxo.txHash,
      hubOracleOneShotOutputIndex: nonceUtxo.outputIndex,
      economicsProfile: SELECTED_DEPLOYMENT_PROFILE.economics.profile,
    };
    expect(
      verifyDeploymentManifestAgainstConfig(manifest, baseVerifyConfig).ok,
    ).toBe(true);
    const schemeDrift = verifyDeploymentManifestAgainstConfig(manifest, {
      ...baseVerifyConfig,
      daScheme: "committee-v1",
    });
    expect(schemeDrift.ok).toBe(false);
    expect(schemeDrift.mismatches).toEqual([
      "da.scheme manifest=celestia-v1 config=committee-v1",
    ]);
    const otherNamespaceHex = userNamespaceV0(Buffer.from("other")).toString(
      "hex",
    );
    const namespaceDrift = verifyDeploymentManifestAgainstConfig(manifest, {
      ...baseVerifyConfig,
      daScheme: "celestia-v1",
      celestiaNamespaceHex: otherNamespaceHex,
    });
    expect(namespaceDrift.ok).toBe(false);
    expect(namespaceDrift.mismatches).toEqual([
      expect.stringMatching(/^da\.namespaceHex manifest=/u),
    ]);
    const authorityDrift = verifyDeploymentManifestAgainstConfig(manifest, {
      ...baseVerifyConfig,
      daScheme: "celestia-v1",
      celestiaAuthorityKeyHash: "ff".repeat(28),
    });
    expect(authorityDrift.ok).toBe(false);
    expect(authorityDrift.mismatches).toEqual([
      expect.stringMatching(/^da\.authorityKeyHash manifest=/u),
    ]);

    const assertCfg = {
      NETWORK: SELECTED_DEPLOYMENT_PROFILE.network,
      L1_REFERENCE_SCRIPT_DEPLOY_ADDRESS: refDeployAddr,
      HUB_ORACLE_ONE_SHOT_TX_HASH: nonceUtxo.txHash,
      HUB_ORACLE_ONE_SHOT_OUTPUT_INDEX: nonceUtxo.outputIndex,
      DEPLOYMENT_ECONOMICS_PROFILE:
        SELECTED_DEPLOYMENT_PROFILE.economics.profile,
      OPERATOR_REQUIRED_BOND_LOVELACE: BigInt(
        SELECTED_DEPLOYMENT_PROFILE.economics.requiredBondLovelace,
      ),
      OPERATOR_SLASHING_PENALTY_LOVELACE: BigInt(
        SELECTED_DEPLOYMENT_PROFILE.economics.slashingPenaltyLovelace,
      ),
    };
    expect(() =>
      assertDeploymentManifestMatchesConfig(
        manifest,
        "celestia.json",
        assertCfg,
      ),
    ).not.toThrow();
    expect(() =>
      assertDeploymentManifestMatchesConfig(manifest, "celestia.json", {
        ...assertCfg,
        MIDGARD_DA_SCHEME: "committee-v1",
      }),
    ).toThrow(/da\.scheme manifest=celestia-v1 config=committee-v1/u);
    expect(() =>
      assertDeploymentManifestMatchesConfig(manifest, "celestia.json", {
        ...assertCfg,
        MIDGARD_DA_SCHEME: "celestia-v1",
        MIDGARD_CELESTIA_NAMESPACE: otherNamespaceHex,
      }),
    ).toThrow(/da\.namespaceHex/u);
    expect(() =>
      assertDeploymentManifestMatchesConfig(manifest, "celestia.json", {
        ...assertCfg,
        MIDGARD_DA_SCHEME: "celestia-v1",
        MIDGARD_CELESTIA_AUTHORITY_KEY_HASH: "ff".repeat(28),
      }),
    ).toThrow(/da\.authorityKeyHash/u);

    const restored = midgardContractsFromDeploymentManifest(
      "Preprod",
      manifest,
      "celestia.json",
    );
    expect(restored.daScheme).toBe("celestia-v1");
    expect(restored.daParamsGovernor).toBeUndefined();
    expect(restored.daBondPool).toBeUndefined();
    expect(restored.availabilityChallenge).toBeUndefined();
    expect(restored.correctionLock.spendingScriptHash).toBe(
      contracts.correctionLock.spendingScriptHash,
    );
    expect(restored.stateQueue.policyId).toBe(contracts.stateQueue.policyId);
    expect(restored.daVerifier.withdrawalScriptHash).toBe(
      contracts.daVerifier.withdrawalScriptHash,
    );

    // 3. Register + activate operator, appoint first shift, and commit a real Celestia block (both polarities).
    await runWithoutFollower(
      registerOperatorProgram(
        lucid,
        restored,
        EMULATOR_REQUIRED_BOND_LOVELACE,
        refLucid,
      ),
    );
    emulator.awaitSlot(180);
    await runWithoutFollower(
      activateOperatorProgram(
        lucid,
        restored,
        EMULATOR_REQUIRED_BOND_LOVELACE,
        refLucid,
      ),
    );
    const operatorKeyHash = paymentCredentialOf(
      await lucid.wallet().address(),
    ).hash;
    const activeNodeUnit = toUnit(
      restored.activeOperators.policyId,
      SDK.ACTIVE_OPERATOR_NODE_ASSET_NAME_PREFIX + operatorKeyHash,
    );
    const [hubOracleUtxo] = await lucid.utxosAtWithUnit(
      restored.hubOracle.spendingScriptAddress,
      toUnit(restored.hubOracle.policyId, SDK.HUB_ORACLE_ASSET_NAME),
    );
    await appointFirstActiveOperator({
      emulator,
      lucid,
      contracts: restored,
      operatorKeyHash,
      activeNodeUnit,
    });

    const server = new MockCelestiaServer();
    await server.start();
    try {
      const celestia = new CelestiaDaBackend({
        deploymentIdentity: restored.hubOracle.policyId,
        verifierScriptHash: restored.daVerifier.withdrawalScriptHash,
        authorityKeyHash: TEST_CELESTIA_AUTHORITY_KEY_HASH,
        namespace: TEST_NAMESPACE,
        rpc: new HttpCelestiaRpcAdapter({ url: server.url }),
      });
      const rootDatum = await Effect.runPromise(
        SDKStateQueue.getConfirmedStateFromStateQueueDatum(
          latestAfterInit.datum,
        ),
      );
      emulator.awaitSlot(65);
      const validFrom = emulator.now();
      const validTo = validFrom + 60_000;
      const newHeader: SDK.Header = {
        prevUtxosRoot: rootDatum.data.utxoRoot,
        utxosRoot: rootDatum.data.utxoRoot,
        withdrawalsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
        transactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
        ...SDK.EMPTY_HEADER_TRANSITION_COMMITMENTS,
        depositsRoot: "d5".repeat(32),
        transitionTraceRoot: "d5".repeat(32),
        eventToStepRoot: "d5".repeat(32),
        depositCount: 1n,
        totalEventCount: 1n,
        transitionStepCount: 1n,
        startTime: rootDatum.data.endTime,
        endTime: BigInt(validTo) - 1n,
        blockSlot:
          BigInt(PREPROD_SLOTS.zeroSlot) +
          (BigInt(validTo) - BigInt(PREPROD_SLOTS.zeroTime)) /
            BigInt(PREPROD_SLOTS.slotLength) -
          1n,
        expectedNetworkId: 0n,
        minFeeA: 44n,
        minFeeB: 155381n,
        prevHeaderHash: rootDatum.data.headerHash,
        operatorVkey: operatorKeyHash,
        protocolVersion: 1n,
      };
      const newHeaderHash = SDKStateQueue.stateQueueHeaderHash(newHeader);
      const proof = await celestia.publish({
        headerHash: newHeaderHash,
        payloadEnvelopeCbor: await makeBlockPayloadEnvelope(
          newHeader,
          newHeaderHash,
        ),
      });
      expect(proof.daCommitment).toHaveLength(40);

      const refUtxos = await refLucid.wallet().getUtxos();
      const findRef = (role: string): UTxO => {
        const unit = SDKStateQueue.referenceScriptAuthUnit(
          restored.referenceScriptAuth.policyId,
          role,
        );
        const found = refUtxos.find((u) => u.assets[unit] === 1n);
        if (found === undefined) throw new Error(`Missing ref script ${role}`);
        return found;
      };
      const [currentScheduler] = await lucid.utxosAtWithUnit(
        restored.scheduler.spendingScriptAddress,
        toUnit(restored.scheduler.policyId, SDK.SCHEDULER_ASSET_NAME),
      );
      const [correctionLockUtxo] = await lucid.utxosAtWithUnit(
        restored.correctionLock.spendingScriptAddress,
        toUnit(restored.hubOracle.policyId, SDK.CORRECTION_LOCK_ASSET_NAME),
      );
      const [activeOperatorInput] = await lucid.utxosAtWithUnit(
        restored.activeOperators.spendingScriptAddress,
        activeNodeUnit,
      );
      const baseCommitArgs = {
        lucid,
        contracts: restored,
        latestBlock: latestAfterInit,
        updatedNodeDatum: {
          ...latestAfterInit.datum,
          next: { Key: { key: newHeaderHash } },
        },
        newHeader,
        validFrom,
        validTo,
        witness: {
          operatorKeyHash,
          schedulerRefInput: currentScheduler!,
          hubOracleRefInput: hubOracleUtxo!,
          correctionLockRefInput: {
            utxo: correctionLockUtxo!,
            datum: "Idle" as const,
            assetName: SDK.CORRECTION_LOCK_ASSET_NAME,
          },
          activeOperatorInput: activeOperatorInput! as UTxO & {
            readonly datum: string;
          },
          activeOperatorsSpendingScript:
            restored.activeOperators.spendingScript,
          activeOperatorsSpendingScriptRef: findRef(
            "active-operators spending",
          ),
          stateQueueSpendingScriptRef: findRef("state-queue spending"),
          stateQueueMintingScriptRef: findRef("state-queue minting"),
          stateQueueCommitYieldScriptRef: findRef(
            "state-queue commit withdrawal",
          ),
          daVerifierScriptRef: findRef("da-verifier withdrawal"),
          operatorWalletInputs: await lucid.wallet().getUtxos(),
        },
      };

      // Negative polarity 1: malformed 32-byte commitment is rejected by da_verifier.celestia.withdraw.
      await expect(
        Effect.runPromise(
          SDKStateQueue.buildCommitBlockHeaderTxProgram({
            ...baseCommitArgs,
            daCommitProof: {
              ...proof,
              daCommitment: Buffer.alloc(32, 0xaa),
              encodeVerifierRedeemer: () =>
                SDK.encodeCelestiaDaVerifierRedeemer({
                  headerHash: newHeaderHash,
                  daCommitmentHex: "aa".repeat(32),
                }),
            },
          }),
        ),
      ).rejects.toThrow(
        new RegExp(
          `EvaluatorError: Reward\\[\\d+\\] failed[\\s\\S]*${restored.daVerifier.withdrawalScriptHash}`,
          "u",
        ),
      );

      // Negative polarity 2: valid 40-byte commitment without celestia_authority in required_signers is rejected.
      await expect(
        Effect.runPromise(
          SDKStateQueue.buildCommitBlockHeaderTxProgram({
            ...baseCommitArgs,
            daCommitProof: {
              ...proof,
              extraRequiredSigners: undefined,
            },
          }),
        ),
      ).rejects.toThrow(
        new RegExp(
          `EvaluatorError: Reward\\[\\d+\\] failed[\\s\\S]*${restored.daVerifier.withdrawalScriptHash}`,
          "u",
        ),
      );

      // Positive polarity: valid 40-byte Celestia commitment with distinct celestia_authority co-signer passes real UPLC and lands on-chain.
      const builtCommit = await Effect.runPromise(
        SDKStateQueue.buildCommitBlockHeaderTxProgram({
          ...baseCommitArgs,
          daCommitProof: proof,
        }),
      );
      await expect(
        Effect.runPromise(
          coSignCommitExtraSigners({
            txBuilder: builtCommit.tx,
            extraRequiredSigners: proof.extraRequiredSigners,
            operatorKeyHash,
            network: "Preprod",
            celestiaAuthoritySeedPhrase: "",
          }),
        ),
      ).rejects.toThrow(/MIDGARD_CELESTIA_AUTHORITY_SEED_PHRASE/u);
      await expect(
        Effect.runPromise(
          coSignCommitExtraSigners({
            txBuilder: builtCommit.tx,
            extraRequiredSigners: proof.extraRequiredSigners,
            operatorKeyHash,
            network: "Preprod",
            celestiaAuthoritySeedPhrase: OP_SEED,
          }),
        ),
      ).rejects.toThrow(/not required celestia_authority/u);
      await Effect.runPromise(
        coSignCommitExtraSigners({
          txBuilder: builtCommit.tx,
          extraRequiredSigners: proof.extraRequiredSigners,
          operatorKeyHash,
          network: "Preprod",
          celestiaAuthoritySeedPhrase: AUTHORITY_SEED,
        }),
      );
      await lucid.awaitTx(
        await (await builtCommit.tx.sign.withWallet().complete()).submit(),
      );

      const committed = await Effect.runPromise(
        SDKStateQueue.fetchLatestCommittedBlockProgram(lucid, {
          stateQueueAddress: restored.stateQueue.spendingScriptAddress,
          stateQueuePolicyId: restored.stateQueue.policyId,
        }),
      );
      expect(committed.datum.key).toEqual({ Key: { key: newHeaderHash } });
      const committedNode = Data.castFrom(
        committed.datum.data,
        SDK.StateQueueNode,
      );
      expect(committedNode.da_commitment).toBe(
        proof.daCommitment.toString("hex"),
      );
      expect(committedNode.availability_challenge).toBeNull();
    } finally {
      await server.close();
    }
  }, 120_000);
});
