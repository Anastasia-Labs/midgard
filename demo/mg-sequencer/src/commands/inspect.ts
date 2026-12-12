import { readFileSync } from "node:fs";

import { SELECTED_DEPLOYMENT_PROFILE } from "@al-ft/midgard-core/deployment-profile";
import { outRefLabel } from "@al-ft/midgard-core/out-ref";
import { proofMaterialsAddress } from "@al-ft/midgard-fault-proofs/funding/proof-materials-address";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKOperators from "@al-ft/midgard-sdk/operators";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { SqlClient } from "@effect/sql";
import {
  Data,
  getAddressDetails,
  walletFromSeed,
} from "@lucid-evolution/lucid";
import { Effect, Option } from "effect";

import * as Services from "../services/index.js";
import { readLandedStateQueueInspectSummary } from "../services/landed-state-queue.js";
import {
  decodeFieldPreimageCertificateOwner,
  type DeploymentInspectReport,
  type FieldPreimageCertificateSummary,
  type InspectDeploymentInput,
  safeUtxosAt,
  sumLovelace,
  summarizeWallet,
} from "./inspect.helpers.js";

export {
  decodeFieldPreimageCertificateOwner,
  type DeploymentInspectReport,
  FIELD_PREIMAGE_CERT_ASSET_NAME,
  type FieldPreimageCertificateSummary,
  type InspectDeploymentInput,
  type PermanentlyLockedFloorBreakdown,
  type WalletBalanceSummary,
} from "./inspect.helpers.js";

export const inspectDeploymentProgram = (
  input: InspectDeploymentInput = {},
): Effect.Effect<
  DeploymentInspectReport,
  Error,
  Services.NodeConfig | Services.MidgardContracts | Services.Lucid
> =>
  Effect.gen(function* () {
    const nodeConfig = yield* Services.NodeConfig;
    const contracts = yield* Services.MidgardContracts;
    const lucidService = yield* Services.Lucid;
    const lucid = lucidService.api;
    const nowMs = input.nowMs ?? Date.now();

    let manifestDaScheme: "committee-v1" | "celestia-v1" =
      contracts.daBondPool === undefined ? "celestia-v1" : "committee-v1";
    let manifestRefAuthPolicy = contracts.referenceScriptAuth.policyId;
    if (input.manifestPath) {
      const parsed = JSON.parse(readFileSync(input.manifestPath, "utf8")) as {
        da?: { scheme?: "committee-v1" | "celestia-v1" };
        referenceScriptAuthPolicy?: { policyId?: string };
      };
      if (parsed.da?.scheme) manifestDaScheme = parsed.da.scheme;
      if (parsed.referenceScriptAuthPolicy?.policyId) {
        manifestRefAuthPolicy = parsed.referenceScriptAuthPolicy.policyId;
      }
    }
    const authPolicyLower = manifestRefAuthPolicy.toLowerCase();

    const readStateQueueSummary = Effect.gen(function* () {
      const maybeSql = yield* Effect.serviceOption(SqlClient.SqlClient);
      if (Option.isSome(maybeSql)) {
        const dbRead = yield* readLandedStateQueueInspectSummary().pipe(
          Effect.provideService(SqlClient.SqlClient, maybeSql.value),
          Effect.option,
        );
        if (Option.isSome(dbRead) && dbRead.value.kind === "ok") {
          return {
            rootLovelace: dbRead.value.rootLovelace,
            totalNodes: dbRead.value.totalNodes,
            unmergedBlockCount: dbRead.value.unmergedBlockCount,
            challengedBlockCount: dbRead.value.challengedBlockCount,
            fraudulentBlockCount: dbRead.value.fraudulentBlockCount,
          };
        }
      }
      const targeted =
        yield* SDKStateQueue.fetchStateQueueTargetedSummaryProgram(lucid, {
          stateQueueAddress: contracts.stateQueue.spendingScriptAddress,
          stateQueuePolicyId: contracts.stateQueue.policyId,
        });
      return {
        rootLovelace: targeted.rootUtxo.assets.lovelace ?? 0n,
        totalNodes: targeted.totalNodes,
        unmergedBlockCount: targeted.unmergedBlockCount,
        challengedBlockCount: targeted.challengedBlockCount,
        fraudulentBlockCount: targeted.fraudulentBlockCount,
      };
    });

    const [stateQueueSummary, directory, feeAccountNodes] = yield* Effect.all(
      [
        readStateQueueSummary,
        SDKOperators.fetchOperatorDirectoryCoreProgram(lucid, contracts),
        SDK.fetchFeeAccountNodesProgram(lucid, {
          feeAccountsAddress: contracts.feeAccounts.spendingScriptAddress,
          feeAccountsPolicyId: contracts.feeAccounts.policyId,
        }),
      ],
      { concurrency: "unbounded" },
    );

    const proverAddress =
      input.proverAddress ??
      (input.proverSeedEnv && process.env[input.proverSeedEnv]?.trim()
        ? walletFromSeed(process.env[input.proverSeedEnv]!.trim(), {
            network: nodeConfig.NETWORK,
          }).address
        : undefined);
    const proverKeyHash = proverAddress
      ? getAddressDetails(proverAddress).paymentCredential?.hash
      : undefined;
    const proverMaterialsAddr = proverKeyHash
      ? proofMaterialsAddress(nodeConfig.NETWORK, proverKeyHash)
      : undefined;

    const [
      reserveUtxos,
      refScriptUtxos,
      daPoolUtxos,
      daParamsUtxos,
      availabilityUtxos,
      fieldCertUtxos,
      depositUtxos,
      withdrawalUtxos,
      catalogueUtxos,
      proverMaterialUtxos,
    ] = yield* Effect.tryPromise({
      try: () =>
        Promise.all([
          safeUtxosAt(lucid, contracts.reserve.spendingScriptAddress),
          safeUtxosAt(lucid, lucidService.referenceScriptsAddress),
          safeUtxosAt(lucid, contracts.daBondPool?.spendingScriptAddress),
          safeUtxosAt(lucid, contracts.daParamsGovernor?.spendingScriptAddress),
          safeUtxosAt(
            lucid,
            contracts.availabilityChallenge?.spendingScriptAddress,
          ),
          safeUtxosAt(
            lucid,
            contracts.fieldPreimageCertificate.spendingScriptAddress,
          ),
          safeUtxosAt(lucid, contracts.deposit.spendingScriptAddress),
          safeUtxosAt(lucid, contracts.withdrawal.spendingScriptAddress),
          safeUtxosAt(
            lucid,
            contracts.fraudProofCatalogue.spendingScriptAddress,
          ),
          safeUtxosAt(lucid, proverMaterialsAddr),
        ]),
      catch: (cause) =>
        new Error(`Failed querying L1 deployment UTxOs: ${String(cause)}`),
    });

    const walletCandidates: { role: string; address: string }[] = [
      { role: "operator", address: lucidService.operatorMainAddress },
      { role: "merge", address: lucidService.operatorMergeAddress },
      {
        role: "reference",
        address: lucidService.referenceScriptsWalletAddress,
      },
    ];
    if (nodeConfig.L1_SETTLEMENT_SEED_PHRASE?.trim()) {
      walletCandidates.push({
        role: "settlement",
        address: walletFromSeed(nodeConfig.L1_SETTLEMENT_SEED_PHRASE.trim(), {
          network: nodeConfig.NETWORK,
        }).address,
      });
    }
    if (proverAddress) {
      walletCandidates.push({ role: "prover", address: proverAddress });
    }
    for (const extra of input.extraWalletSeedEnvs ?? []) {
      const seed = process.env[extra.envName]?.trim();
      if (seed) {
        walletCandidates.push({
          role: extra.role,
          address: walletFromSeed(seed, { network: nodeConfig.NETWORK })
            .address,
        });
      }
    }
    const wallets = yield* Effect.tryPromise({
      try: () =>
        Promise.all(
          walletCandidates.map(({ role, address }) =>
            summarizeWallet(lucid, role, address),
          ),
        ),
      catch: (cause) =>
        new Error(`Failed reading role wallet balances: ${String(cause)}`),
    });

    const challengedBlockCount = stateQueueSummary.challengedBlockCount;
    const fraudulentBlockCount = stateQueueSummary.fraudulentBlockCount;

    const registered = directory.registered
      .filter((n) => n.datum.key !== "Empty")
      .map((n) => ({
        keyHash: n.datum.key === "Empty" ? "" : n.datum.key.Key.key,
        lovelace: (n.utxo.assets.lovelace ?? 0n).toString(),
      }));
    const active = directory.active
      .filter((n) => n.datum.key !== "Empty" && n.active !== null)
      .map((n) => ({
        keyHash: n.datum.key === "Empty" ? "" : n.datum.key.Key.key,
        lovelace: (n.utxo.assets.lovelace ?? 0n).toString(),
      }));
    const retired = directory.retired
      .filter((n) => n.datum.key !== "Empty" && n.retired !== null)
      .map((n) => {
        const unlockMs = Number(n.retired!.bond_unlock_time);
        return {
          keyHash: n.datum.key === "Empty" ? "" : n.datum.key.Key.key,
          lovelace: (n.utxo.assets.lovelace ?? 0n).toString(),
          bondUnlockTimeIso: new Date(unlockMs).toISOString(),
          recoverableNow: nowMs > unlockMs,
        };
      });

    const poolFloorLovelace = BigInt(
      SELECTED_DEPLOYMENT_PROFILE.da_bond.da_bond_pool_floor_lovelace,
    );
    const poolUnit =
      contracts.daBondPool === undefined
        ? undefined
        : `${contracts.daBondPool.policyId}${SDKDa.DA_BOND_POOL_ASSET_NAME}`;
    const poolUtxo =
      poolUnit === undefined
        ? undefined
        : daPoolUtxos.find((u) => (u.assets[poolUnit] ?? 0n) === 1n);

    let daBondPoolReport: DeploymentInspectReport["daBondPool"] = {
      present: false,
    };
    let daPoolWithdrawableNow = 0n;
    let daPoolWaiting = 0n;
    let daPoolFloorLocked = 0n;
    if (poolUtxo !== undefined && poolUtxo.datum) {
      const datum = Data.from(poolUtxo.datum, SDKDa.DaBondPoolDatum);
      const total = poolUtxo.assets.lovelace ?? 0n;
      const backing =
        total > poolFloorLovelace ? total - poolFloorLovelace : 0n;
      daPoolFloorLocked = total > poolFloorLovelace ? poolFloorLovelace : total;
      const isWithdrawing =
        typeof datum === "object" && datum !== null && "Withdrawing" in datum;
      const unlockMs = isWithdrawing
        ? Number(datum.Withdrawing.unlock_at)
        : undefined;
      const unlockReadyNow = unlockMs !== undefined && nowMs >= unlockMs;
      if (unlockReadyNow) daPoolWithdrawableNow = backing;
      else daPoolWaiting = backing;
      daBondPoolReport = {
        present: true,
        outRef: outRefLabel(poolUtxo),
        status: isWithdrawing ? "Withdrawing" : "Bonded",
        ...(unlockMs === undefined
          ? {}
          : { unlockAtIso: new Date(unlockMs).toISOString() }),
        unlockReadyNow,
        totalLovelace: total.toString(),
        withdrawableBackingLovelace: backing.toString(),
        permanentlyLockedFloorLovelace: daPoolFloorLocked.toString(),
      };
    }

    const deploymentRefScriptUtxos = refScriptUtxos.filter(
      (u) =>
        u.scriptRef !== undefined &&
        u.scriptRef !== null &&
        Object.keys(u.assets).some(
          (unit) =>
            unit !== "lovelace" &&
            (u.assets[unit] ?? 0n) > 0n &&
            unit.slice(0, 56).toLowerCase() === authPolicyLower,
        ),
    );
    const deploymentRefScriptLovelace = sumLovelace(deploymentRefScriptUtxos);
    const fieldCertificates: FieldPreimageCertificateSummary[] =
      fieldCertUtxos.map((u) => {
        const ownerKeyHash = decodeFieldPreimageCertificateOwner(u.datum);
        return {
          outRef: outRefLabel(u),
          lovelace: (u.assets.lovelace ?? 0n).toString(),
          ...(ownerKeyHash === undefined ? {} : { ownerKeyHash }),
        };
      });

    const reserveLovelace = sumLovelace(reserveUtxos);
    const availabilityLovelace = sumLovelace(availabilityUtxos);
    const fieldCertLovelace = sumLovelace(fieldCertUtxos);
    const depositLovelace = sumLovelace(depositUtxos);
    const withdrawalLovelace = sumLovelace(withdrawalUtxos);
    const proverMaterialsLovelace = sumLovelace(proverMaterialUtxos);

    const feeAccountRoots = feeAccountNodes.filter(
      (n) => n.datum.key === "Empty",
    );
    const feeAccountRootLovelace = sumLovelace(
      feeAccountRoots.map((n) => n.utxo),
    );
    const feeAccountItems = feeAccountNodes
      .filter((n) => n.datum.key !== "Empty" && n.feeAccount !== null)
      .map((n) => ({
        keyHash: n.datum.key === "Empty" ? "" : n.datum.key.Key.key,
        accruedLovelace: n.feeAccount!.accrued_lovelace.toString(),
        minAdaLovelace: (n.utxo.assets.lovelace ?? 0n).toString(),
      }));
    const totalAccruedFeesLovelace = feeAccountItems.reduce(
      (sum, item) => sum + BigInt(item.accruedLovelace),
      0n,
    );
    const totalFeeAccountNodesMinAdaLovelace = feeAccountItems.reduce(
      (sum, item) => sum + BigInt(item.minAdaLovelace),
      0n,
    );

    const hubOracleLovelace = directory.hubOracle.utxo.assets.lovelace ?? 0n;
    const linkedListRootsLovelace =
      stateQueueSummary.rootLovelace +
      sumLovelace([
        ...directory.registered
          .filter((n) => n.datum.key === "Empty")
          .map((n) => n.utxo),
        ...directory.active
          .filter((n) => n.datum.key === "Empty")
          .map((n) => n.utxo),
        ...directory.retired
          .filter((n) => n.datum.key === "Empty")
          .map((n) => n.utxo),
        ...feeAccountRoots.map((n) => n.utxo),
        directory.scheduler.utxo,
      ]);
    const daParamsGovernorLovelace = sumLovelace(daParamsUtxos);
    const fraudProofCatalogueLovelace = sumLovelace(catalogueUtxos);
    // Script stake registrations (~20-30 withdrawal scripts x 2 ADA each) cannot
    // be deregistered without validator UnregisterStake support.
    const estimatedScriptStakeDepositsLovelace = 40_000_000n;
    const totalEstimatedFloorLovelace =
      hubOracleLovelace +
      linkedListRootsLovelace +
      daParamsGovernorLovelace +
      daPoolFloorLocked +
      fraudProofCatalogueLovelace +
      estimatedScriptStakeDepositsLovelace;

    const sumStr = (items: readonly { readonly lovelace: string }[]) =>
      items.reduce((sum, item) => sum + BigInt(item.lovelace), 0n);

    const reclaimableNowLovelace =
      sumStr(wallets) +
      deploymentRefScriptLovelace +
      proverMaterialsLovelace +
      fieldCertLovelace +
      sumStr(retired.filter((r) => r.recoverableNow)) +
      daPoolWithdrawableNow;
    const waitingTimelockOrActionLovelace =
      sumStr(registered) +
      sumStr(active) +
      sumStr(retired.filter((r) => !r.recoverableNow)) +
      daPoolWaiting +
      reserveLovelace +
      availabilityLovelace +
      depositLovelace +
      withdrawalLovelace +
      totalFeeAccountNodesMinAdaLovelace;

    return {
      inspectedAtIso: new Date(nowMs).toISOString(),
      network: nodeConfig.NETWORK,
      profile: SELECTED_DEPLOYMENT_PROFILE.name,
      hubOraclePolicyId: contracts.hubOracle.policyId,
      daScheme: manifestDaScheme,
      stateQueue: {
        totalNodes: stateQueueSummary.totalNodes,
        unmergedBlockCount: stateQueueSummary.unmergedBlockCount,
        challengedBlockCount,
        fraudulentBlockCount,
      },
      operators: { registered, active, retired },
      reserve: {
        utxoCount: reserveUtxos.length,
        lovelace: reserveLovelace.toString(),
      },
      feeAccounts: {
        rootPresent: feeAccountRoots.length > 0,
        rootLovelace: feeAccountRootLovelace.toString(),
        totalAccruedLovelace: totalAccruedFeesLovelace.toString(),
        totalLockedMinAdaLovelace:
          totalFeeAccountNodesMinAdaLovelace.toString(),
        accounts: feeAccountItems,
      },
      daBondPool: daBondPoolReport,
      referenceScripts: {
        address: lucidService.referenceScriptsAddress,
        authPolicyId: manifestRefAuthPolicy,
        totalUtxoCount: refScriptUtxos.length,
        deploymentAuthUtxoCount: deploymentRefScriptUtxos.length,
        deploymentAuthLovelace: deploymentRefScriptLovelace.toString(),
      },
      vestigialArtifacts: {
        availabilityChallenges: {
          utxoCount: availabilityUtxos.length,
          lovelace: availabilityLovelace.toString(),
        },
        fieldPreimageCertificates: {
          utxoCount: fieldCertUtxos.length,
          lovelace: fieldCertLovelace.toString(),
          certificates: fieldCertificates,
        },
        pendingDeposits: {
          utxoCount: depositUtxos.length,
          lovelace: depositLovelace.toString(),
        },
        pendingWithdrawals: {
          utxoCount: withdrawalUtxos.length,
          lovelace: withdrawalLovelace.toString(),
        },
        ...(proverMaterialsAddr === undefined
          ? {}
          : {
              proverProofMaterials: {
                address: proverMaterialsAddr,
                utxoCount: proverMaterialUtxos.length,
                lovelace: proverMaterialsLovelace.toString(),
              },
            }),
      },
      wallets,
      adaAccounting: {
        reclaimableNowLovelace: reclaimableNowLovelace.toString(),
        waitingTimelockOrActionLovelace:
          waitingTimelockOrActionLovelace.toString(),
        permanentlyLockedFloor: {
          hubOracleLovelace: hubOracleLovelace.toString(),
          linkedListRootsLovelace: linkedListRootsLovelace.toString(),
          daParamsGovernorLovelace: daParamsGovernorLovelace.toString(),
          daBondPoolFloorLovelace: daPoolFloorLocked.toString(),
          fraudProofCatalogueLovelace: fraudProofCatalogueLovelace.toString(),
          estimatedScriptStakeDepositsLovelace:
            estimatedScriptStakeDepositsLovelace.toString(),
          totalEstimatedFloorLovelace: totalEstimatedFloorLovelace.toString(),
          note: "Protocol-level immutable roots (hub oracle, linked-list roots, catalogue, DA params governor, DA bond pool floor, and script stake deposits) cannot be spent on-chain.",
        },
      },
    };
  });
