import { readFileSync } from "node:fs";

import { formatUnknownError } from "@al-ft/midgard-core/error-format";
import { getAddressDetails, walletFromSeed } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import * as Services from "../services/index.js";
import type { IntentJournal } from "../services/intent-journal.js";
import { stripOperatorWalletScriptRefsProgram } from "../transactions/operator-wallet-script-ref-strip.js";
import * as OperatorCommands from "../transactions/operators/commands.js";
import {
  liveReferenceScriptDeployment,
  referenceScriptSweepLimitsFromProtocolParameters,
} from "../transactions/reference-script-sweep.reference-script-fee.js";
import { sweepRetiredReferenceScriptsProgram } from "../transactions/reference-script-sweep.sweep-retired-reference-scripts-program.js";
import * as ContractDeploymentInfo from "./contract-deployment-info.js";
import { inspectDeploymentProgram } from "./inspect.js";
import {
  buildDaBondPoolPhase,
  retireOwnedFieldCertificates,
  runWalletConsolidationPhase,
  sweepProofMaterialsToTreasury,
  type TeardownInput,
  type TeardownPhaseResult,
  type TeardownResult,
} from "./teardown.actions.js";
import { runOperatorFeeAccountTeardownPhase } from "./teardown.fee-accounts.js";

export type {
  TeardownInput,
  TeardownPhaseResult,
  TeardownPhaseStatus,
  TeardownResult,
} from "./teardown.actions.js";

export const teardownDeploymentProgram = (
  input: TeardownInput,
): Effect.Effect<
  TeardownResult,
  Error,
  | Services.NodeConfig
  | Services.MidgardContracts
  | Services.Lucid
  | IntentJournal
> =>
  Effect.gen(function* () {
    const nodeConfig = yield* Services.NodeConfig;
    const contracts = yield* Services.MidgardContracts;
    const lucidService = yield* Services.Lucid;
    const liveHubOracle = contracts.hubOracle.policyId.toLowerCase();

    if (input.execute) {
      if (input.confirmHubOracle?.trim().toLowerCase() !== liveHubOracle) {
        return yield* Effect.fail(
          new Error(
            `teardown --execute requires --confirm-hub-oracle ${liveHubOracle}`,
          ),
        );
      }
      if (
        nodeConfig.NETWORK === "Mainnet" &&
        input.confirmMainnet !== true &&
        process.env.MIDGARD_CONFIRM_MAINNET !== "1"
      ) {
        return yield* Effect.fail(
          new Error(
            "Refusing teardown --execute on Mainnet without --confirm-mainnet (or MIDGARD_CONFIRM_MAINNET=1)",
          ),
        );
      }
    }

    const inventory = yield* inspectDeploymentProgram({
      ...(input.manifestPath === undefined
        ? {}
        : { manifestPath: input.manifestPath }),
      ...(input.proverSeedEnv === undefined
        ? {}
        : { proverSeedEnv: input.proverSeedEnv }),
      ...(input.extraWalletSeedEnvs === undefined
        ? {}
        : { extraWalletSeedEnvs: input.extraWalletSeedEnvs }),
    });

    const phases: TeardownPhaseResult[] = [];
    const proverSeed = input.proverSeedEnv
      ? process.env[input.proverSeedEnv]?.trim()
      : undefined;

    // Phase 1: Prover proof materials address sweep (zero Plutus, zero timelock).
    const pm = inventory.vestigialArtifacts.proverProofMaterials;
    if (pm === undefined || pm.utxoCount === 0) {
      phases.push({
        phase: "1.prover-proof-materials",
        status: "skipped",
        lovelace: "0",
        detail:
          pm === undefined
            ? "No --prover-seed-env supplied; skipped proof-materials sweep"
            : "Prover proof-materials address is already empty",
      });
    } else if (!input.execute || !proverSeed) {
      phases.push({
        phase: "1.prover-proof-materials",
        status: "ready",
        lovelace: pm.lovelace,
        detail: `${pm.utxoCount.toString()} proof-material UTxO(s) at ${pm.address} ready to sweep to ${input.treasuryAddress}`,
      });
    } else {
      const txHashes = yield* Effect.tryPromise({
        try: () =>
          sweepProofMaterialsToTreasury(
            lucidService.api,
            proverSeed,
            input.treasuryAddress,
          ),
        catch: (cause) =>
          new Error(`Proof-materials sweep failed: ${String(cause)}`),
      });
      phases.push({
        phase: "1.prover-proof-materials",
        status: "executed",
        lovelace: pm.lovelace,
        detail: `Swept ${pm.utxoCount.toString()} proof-material UTxO(s) in ${txHashes.length.toString()} tx(s)`,
        txHashes,
      });
    }

    // Phase 2: Owner-discretionary field-preimage certificates retire.
    const certs = inventory.vestigialArtifacts.fieldPreimageCertificates;
    const certSigners = [
      ...(proverSeed ? [proverSeed] : []),
      nodeConfig.L1_OPERATOR_SEED_PHRASE,
    ];
    const ownedKeyHashes = new Set(
      certSigners.map(
        (seed) =>
          getAddressDetails(
            walletFromSeed(seed, { network: nodeConfig.NETWORK }).address,
          ).paymentCredential?.hash ?? "",
      ),
    );
    const ownedCerts = certs.certificates.filter(
      (c) => c.ownerKeyHash !== undefined && ownedKeyHashes.has(c.ownerKeyHash),
    );
    const ownedCertLovelace = ownedCerts.reduce(
      (sum, c) => sum + BigInt(c.lovelace),
      0n,
    );
    if (ownedCerts.length === 0) {
      phases.push({
        phase: "2.field-preimage-certificates",
        status: "skipped",
        lovelace: "0",
        detail:
          certs.utxoCount === 0
            ? "No field-preimage certificates on-chain"
            : `${certs.utxoCount.toString()} certificate(s) on-chain belong to other keys`,
      });
    } else if (!input.execute) {
      phases.push({
        phase: "2.field-preimage-certificates",
        status: "ready",
        lovelace: ownedCertLovelace.toString(),
        detail: `${ownedCerts.length.toString()} owned field-preimage certificate(s) ready to burn & reclaim min-ADA`,
      });
    } else {
      const txHashes: string[] = [];
      for (const seed of certSigners) {
        const retiredHashes = yield* Effect.tryPromise({
          try: () =>
            retireOwnedFieldCertificates(
              lucidService.api,
              seed,
              contracts,
              input.treasuryAddress,
            ),
          catch: (cause) =>
            new Error(
              `Field-preimage certificate retire failed: ${String(cause)}`,
            ),
        });
        txHashes.push(...retiredHashes);
      }
      phases.push({
        phase: "2.field-preimage-certificates",
        status: "executed",
        lovelace: ownedCertLovelace.toString(),
        detail: `Retired ${txHashes.length.toString()} field-preimage certificate(s)`,
        txHashes,
      });
    }

    // Phase 3: Operator bond lifecycle exit / recovery for this operator wallet.
    const ownOperatorKeyHash =
      getAddressDetails(lucidService.operatorMainAddress).paymentCredential
        ?.hash ?? "";
    const ownReg = inventory.operators.registered.find(
      (o) => o.keyHash === ownOperatorKeyHash,
    );
    const ownActive = inventory.operators.active.find(
      (o) => o.keyHash === ownOperatorKeyHash,
    );
    const ownRetired = inventory.operators.retired.find(
      (o) => o.keyHash === ownOperatorKeyHash,
    );
    if (ownReg !== undefined) {
      if (!input.execute) {
        phases.push({
          phase: "3.operator-bond",
          status: "ready",
          lovelace: ownReg.lovelace,
          detail: "Operator is registered; ready to run deregister-operator",
        });
      } else {
        const res = yield* OperatorCommands.deregisterOperatorCommand.pipe(
          Effect.mapError(
            (e) => new Error(`deregister-operator failed: ${String(e)}`),
          ),
        );
        phases.push({
          phase: "3.operator-bond",
          status: "executed",
          lovelace: ownReg.lovelace,
          detail: "Deregistered operator and recovered bond",
          txHashes: res.deregisterTxHash ? [res.deregisterTxHash] : [],
        });
      }
    } else if (ownActive !== undefined) {
      if (!input.execute) {
        phases.push({
          phase: "3.operator-bond",
          status: "ready",
          lovelace: ownActive.lovelace,
          detail:
            "Operator is active; will retire-operator (bond unlocks after maturity timelock; rerun teardown after unlock)",
        });
      } else {
        const res = yield* OperatorCommands.retireOperatorCommand.pipe(
          Effect.mapError(
            (e) =>
              new Error(`retire-operator failed: ${formatUnknownError(e)}`),
          ),
        );
        phases.push({
          phase: "3.operator-bond",
          status: "executed",
          lovelace: ownActive.lovelace,
          detail:
            "Retired active operator; rerun teardown after retirement bond unlock to recover bond",
          txHashes: [res.txHash],
        });
      }
    } else if (ownRetired !== undefined) {
      if (!ownRetired.recoverableNow) {
        phases.push({
          phase: "3.operator-bond",
          status: "waiting_timelock",
          lovelace: ownRetired.lovelace,
          detail: `Retired operator bond is timelocked until ${ownRetired.bondUnlockTimeIso}`,
          unlockAtIso: ownRetired.bondUnlockTimeIso,
        });
      } else if (!input.execute) {
        phases.push({
          phase: "3.operator-bond",
          status: "ready",
          lovelace: ownRetired.lovelace,
          detail:
            "Retired operator bond is past unlock; ready to run recover-operator-bond",
        });
      } else {
        const res = yield* OperatorCommands.recoverOperatorBondCommand.pipe(
          Effect.mapError(
            (e) =>
              new Error(
                `recover-operator-bond failed: ${formatUnknownError(e)}`,
              ),
          ),
        );
        phases.push({
          phase: "3.operator-bond",
          status: "executed",
          lovelace: ownRetired.lovelace,
          detail: "Recovered retired operator bond",
          txHashes: [res.txHash],
        });
      }
    } else {
      phases.push({
        phase: "3.operator-bond",
        status: "skipped",
        lovelace: "0",
        detail: "This operator key has no active, registered, or retired bond",
      });
    }

    // Phase 3b: Operator L2 fee account sweep & closure.
    const ownFeeAccount = inventory.feeAccounts.accounts.find(
      (a) => a.keyHash === ownOperatorKeyHash,
    );
    const feeAccountPhase = yield* runOperatorFeeAccountTeardownPhase({
      ownFeeAccount,
      execute: input.execute,
    });
    phases.push(feeAccountPhase);

    // Phase 4: DA Bond Pool (committee-v1 multi-sig quorum).
    phases.push(buildDaBondPoolPhase(inventory, input.treasuryAddress));

    const loadSweepLimits = () =>
      Effect.tryPromise({
        try: () =>
          ContractDeploymentInfo.cardanoProtocolParametersIdentityFromLedger(
            ContractDeploymentInfo.ledgerProtocolParametersReader(lucidService),
          ),
        catch: (cause) =>
          new Error(`Failed reading protocol parameters: ${String(cause)}`),
      }).pipe(
        Effect.map(({ snapshot }) =>
          referenceScriptSweepLimitsFromProtocolParameters(snapshot),
        ),
      );

    // Phase 5: Reference-script wallet sweep.
    const refCount = inventory.referenceScripts.deploymentAuthUtxoCount;
    const refLovelace = inventory.referenceScripts.deploymentAuthLovelace;
    const remainingActive =
      inventory.operators.active.length -
      (input.execute && ownActive !== undefined ? 1 : 0);
    const remainingFeeAccounts =
      inventory.feeAccounts.accounts.length -
      (input.execute &&
      ownFeeAccount !== undefined &&
      feeAccountPhase.status === "executed"
        ? 1
        : 0);
    const liveBlocked =
      (inventory.stateQueue.unmergedBlockCount > 0 ||
        remainingActive > 0 ||
        feeAccountPhase.status === "blocked" ||
        remainingFeeAccounts > 0) &&
      input.force !== true;
    if (refCount === 0) {
      phases.push({
        phase: "5.reference-scripts",
        status: "skipped",
        lovelace: "0",
        detail: "No deployment reference-script UTxOs remain to sweep",
      });
    } else if (liveBlocked) {
      phases.push({
        phase: "5.reference-scripts",
        status: "blocked",
        lovelace: refLovelace,
        detail: `${refCount.toString()} reference-script UTxO(s) held until ${inventory.stateQueue.unmergedBlockCount.toString()} queued block(s) merge, ${remainingActive.toString()} active operator(s) retire, and ${remainingFeeAccounts.toString()} operator fee account(s) close (or pass --force)`,
      });
    } else if (!input.execute) {
      phases.push({
        phase: "5.reference-scripts",
        status: "ready",
        lovelace: refLovelace,
        detail: `${refCount.toString()} deployment reference-script UTxO(s) ready to sweep in confirmed batches`,
      });
    } else {
      let authPolicyId = inventory.referenceScripts.authPolicyId;
      let authPolicyScriptHex: string | undefined;
      if (input.manifestPath) {
        const parsed = JSON.parse(readFileSync(input.manifestPath, "utf8")) as {
          referenceScriptAuthPolicy?: {
            policyId?: string;
            nativeScript?: { cborHex?: string };
          };
        };
        if (parsed.referenceScriptAuthPolicy?.policyId) {
          authPolicyId = parsed.referenceScriptAuthPolicy.policyId;
        }
        authPolicyScriptHex =
          parsed.referenceScriptAuthPolicy?.nativeScript?.cborHex;
      }
      yield* lucidService.switchToReferenceScriptWallet;
      const limits = yield* loadSweepLimits();
      const sweepRes = yield* sweepRetiredReferenceScriptsProgram({
        lucid: lucidService.referenceScriptsApi,
        referenceScriptsAddress: lucidService.referenceScriptsAddress,
        live: liveReferenceScriptDeployment(contracts),
        limits,
        options: {
          retiredAuthPolicyId: authPolicyId,
          ...(authPolicyScriptHex === undefined
            ? {}
            : {
                retiredAuthPolicyScript: {
                  type: "Native" as const,
                  script: authPolicyScriptHex.trim().toLowerCase(),
                },
              }),
          execute: true,
          acknowledgeRetirement: true,
          allowLiveDeploymentTeardown: true,
        },
      }).pipe(
        Effect.mapError(
          (e) => new Error(`Reference-script sweep failed: ${String(e)}`),
        ),
      );
      phases.push({
        phase: "5.reference-scripts",
        status: "executed",
        lovelace: refLovelace,
        detail: `Swept ${sweepRes.submitted.reduce((s, b) => s + b.inputCount, 0).toString()} reference-script UTxO(s) in ${sweepRes.submitted.length.toString()} batch(es)`,
        txHashes: sweepRes.submitted.map((b) => b.txHash),
      });
    }

    // Phase 6: Strip accidental script refs on operator/merge/settlement wallets.
    const walletsWithScriptRefs = inventory.wallets.filter(
      (w) =>
        ["operator", "merge", "settlement"].includes(w.role) &&
        w.scriptRefUtxoCount > 0,
    );
    if (walletsWithScriptRefs.length === 0) {
      phases.push({
        phase: "6.strip-wallet-script-refs",
        status: "skipped",
        lovelace: "0",
        detail:
          "No operator/merge/settlement wallet UTxOs carry reference scripts",
      });
    } else if (!input.execute) {
      phases.push({
        phase: "6.strip-wallet-script-refs",
        status: "ready",
        lovelace: "0",
        detail: `${walletsWithScriptRefs.map((w) => `${w.role}(${w.scriptRefUtxoCount.toString()})`).join(", ")} carry script refs ready to strip`,
      });
    } else {
      const limits = yield* loadSweepLimits();
      const txHashes: string[] = [];
      for (const w of walletsWithScriptRefs) {
        if (w.role === "operator") {
          yield* lucidService.switchToOperatorsMainWallet;
        } else if (w.role === "merge") {
          yield* lucidService.switchToOperatorsMergingWallet;
        } else if (nodeConfig.L1_SETTLEMENT_SEED_PHRASE?.trim()) {
          lucidService.api.selectWallet.fromSeed(
            nodeConfig.L1_SETTLEMENT_SEED_PHRASE.trim(),
          );
        } else {
          continue;
        }
        const stripRes = yield* stripOperatorWalletScriptRefsProgram({
          lucid: lucidService.api,
          contracts,
          referenceScriptsWalletAddress:
            lucidService.referenceScriptsWalletAddress,
          limits,
          options: { execute: true },
        }).pipe(
          Effect.mapError(
            (e) => new Error(`Script-ref strip failed: ${String(e)}`),
          ),
        );
        txHashes.push(...stripRes.submitted.map((b) => b.txHash));
      }
      phases.push({
        phase: "6.strip-wallet-script-refs",
        status: "executed",
        lovelace: "0",
        detail: `Stripped script refs across ${walletsWithScriptRefs.length.toString()} wallet(s)`,
        txHashes,
      });
    }

    // Phase 7: Role wallet ADA consolidation to --treasury-address.
    phases.push(
      yield* runWalletConsolidationPhase({
        input,
        inventory,
        nodeConfig,
        lucid: lucidService.api,
        ...(proverSeed === undefined ? {} : { proverSeed }),
      }),
    );

    return {
      dryRun: !input.execute,
      hubOraclePolicyId: contracts.hubOracle.policyId,
      treasuryAddress: input.treasuryAddress,
      inventory,
      phases,
    };
  });
