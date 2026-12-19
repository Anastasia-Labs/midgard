import {
  proofMaterialsAddress,
  spendProofMaterials,
} from "@al-ft/midgard-fault-proofs/funding/proof-materials-address";
import {
  type Assets,
  Constr,
  Data,
  getAddressDetails,
  type LucidEvolution,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import type * as Services from "../services/index.js";
import {
  decodeFieldPreimageCertificateOwner,
  type DeploymentInspectReport,
  FIELD_PREIMAGE_CERT_ASSET_NAME,
} from "./inspect.js";

export type TeardownPhaseStatus =
  | "ready"
  | "executed"
  | "skipped"
  | "waiting_timelock"
  | "blocked"
  | "manual_quorum";

export type TeardownPhaseResult = Readonly<{
  phase: string;
  status: TeardownPhaseStatus;
  lovelace: string;
  detail: string;
  txHashes?: readonly string[];
  nextCommand?: string;
  unlockAtIso?: string;
}>;

export type TeardownResult = Readonly<{
  dryRun: boolean;
  hubOraclePolicyId: string;
  treasuryAddress: string;
  inventory: DeploymentInspectReport;
  phases: readonly TeardownPhaseResult[];
}>;

export type TeardownInput = Readonly<{
  treasuryAddress: string;
  manifestPath?: string;
  proverSeedEnv?: string;
  extraWalletSeedEnvs?: readonly Readonly<{ role: string; envName: string }>[];
  execute: boolean;
  confirmHubOracle?: string;
  confirmMainnet?: boolean;
  force?: boolean;
  skipWalletConsolidation?: boolean;
}>;

export const PROOF_MATERIALS_BATCH_SIZE = 40;
export const MIN_CONSOLIDATION_LOVELACE = 2_000_000n;

export const sweepProofMaterialsToTreasury = async (
  lucid: LucidEvolution,
  proverSeed: string,
  treasuryAddress: string,
): Promise<readonly string[]> => {
  lucid.selectWallet.fromSeed(proverSeed);
  const proverAddress = await lucid.wallet().address();
  const proverKeyHash =
    getAddressDetails(proverAddress).paymentCredential?.hash;
  if (!proverKeyHash) throw new Error("Prover wallet must have a payment key");
  const materialsAddress = proofMaterialsAddress(
    lucid.config().network!,
    proverKeyHash,
  );
  const utxos = await lucid.utxosAt(materialsAddress);
  if (utxos.length === 0) return [];
  const txHashes: string[] = [];
  for (let i = 0; i < utxos.length; i += PROOF_MATERIALS_BATCH_SIZE) {
    const batch = utxos.slice(i, i + PROOF_MATERIALS_BATCH_SIZE);
    const tx = spendProofMaterials(
      lucid.newTx().collectFrom(batch),
      proverKeyHash,
    );
    const completed = await tx.complete({
      changeAddress: treasuryAddress,
      localUPLCEval: true,
    });
    const signed = await completed.sign.withWallet().complete();
    const txHash = await signed.submit();
    await lucid.awaitTx(txHash);
    txHashes.push(txHash);
  }
  return txHashes;
};

export const retireOwnedFieldCertificates = async (
  lucid: LucidEvolution,
  ownerSeed: string,
  contracts: Services.MidgardContracts,
  treasuryAddress: string,
): Promise<readonly string[]> => {
  lucid.selectWallet.fromSeed(ownerSeed);
  const ownerAddress = await lucid.wallet().address();
  const ownerKeyHash = getAddressDetails(ownerAddress).paymentCredential?.hash;
  if (!ownerKeyHash) return [];
  const certScript = contracts.fieldPreimageCertificate;
  const certUtxos = (
    await lucid.utxosAt(certScript.spendingScriptAddress)
  ).filter(
    (u) => decodeFieldPreimageCertificateOwner(u.datum) === ownerKeyHash,
  );
  if (certUtxos.length === 0) return [];
  const certUnit = `${certScript.policyId}${FIELD_PREIMAGE_CERT_ASSET_NAME}`;
  const retireMintRedeemer = Data.to(new Constr(1, []));
  const txHashes: string[] = [];
  for (const certUtxo of certUtxos) {
    const burnQty = certUtxo.assets[certUnit] ?? 0n;
    if (burnQty <= 0n) continue;
    const completed = await lucid
      .newTx()
      .collectFrom([certUtxo], Data.void())
      .mintAssets({ [certUnit]: -burnQty }, retireMintRedeemer)
      .attach.SpendingValidator({
        type: "PlutusV3",
        script: certScript.spendingScriptCBOR,
      })
      .attach.MintingPolicy({
        type: "PlutusV3",
        script: certScript.mintingScriptCBOR,
      })
      .addSignerKey(ownerKeyHash)
      .complete({
        changeAddress: treasuryAddress,
        localUPLCEval: true,
      });
    const signed = await completed.sign.withWallet().complete();
    const txHash = await signed.submit();
    await lucid.awaitTx(txHash);
    txHashes.push(txHash);
  }
  return txHashes;
};

export const consolidateWalletToTreasury = async (
  lucid: LucidEvolution,
  seed: string,
  treasuryAddress: string,
): Promise<{ readonly txHash?: string; readonly lovelace: bigint }> => {
  lucid.selectWallet.fromSeed(seed);
  const sourceAddress = await lucid.wallet().address();
  if (sourceAddress === treasuryAddress) return { lovelace: 0n };
  const utxos: readonly UTxO[] = await lucid.utxosAt(sourceAddress);
  const spendable = utxos.filter(
    (u) => u.scriptRef === undefined || u.scriptRef === null,
  );
  const totalLovelace = spendable.reduce(
    (sum, u) => sum + (u.assets.lovelace ?? 0n),
    0n,
  );
  if (spendable.length === 0 || totalLovelace < MIN_CONSOLIDATION_LOVELACE) {
    return { lovelace: 0n };
  }
  const nativeTotals: Assets = {};
  for (const u of spendable) {
    for (const [unit, qty] of Object.entries(u.assets)) {
      if (unit !== "lovelace" && qty > 0n) {
        nativeTotals[unit] = (nativeTotals[unit] ?? 0n) + qty;
      }
    }
  }
  let tx = lucid.newTx().collectFrom([...spendable]);
  if (Object.keys(nativeTotals).length > 0) {
    tx = tx.pay.ToAddress(treasuryAddress, nativeTotals);
  }
  const completed = await tx.complete({
    changeAddress: treasuryAddress,
    coinSelection: false,
    presetWalletInputs: [...spendable],
    localUPLCEval: true,
  });
  const signed = await completed.sign.withWallet().complete();
  const txHash = await signed.submit();
  await lucid.awaitTx(txHash);
  return { txHash, lovelace: totalLovelace };
};

export const buildDaBondPoolPhase = (
  inventory: DeploymentInspectReport,
  treasuryAddress: string,
): TeardownPhaseResult => {
  if (!inventory.daBondPool.present) {
    return {
      phase: "4.da-bond-pool",
      status: "skipped",
      lovelace: "0",
      detail: "No DA bond pool present (celestia-v1 or uninitialized)",
    };
  }
  if (BigInt(inventory.daBondPool.withdrawableBackingLovelace) <= 0n) {
    return {
      phase: "4.da-bond-pool",
      status: "skipped",
      lovelace: "0",
      detail: `DA bond pool is already at its permanently locked ${inventory.daBondPool.permanentlyLockedFloorLovelace} lovelace floor`,
    };
  }
  if (inventory.daBondPool.status === "Bonded") {
    return {
      phase: "4.da-bond-pool",
      status: "manual_quorum",
      lovelace: inventory.daBondPool.withdrawableBackingLovelace,
      detail:
        "DA bond pool requires DA-owner quorum: run begin -> witness -> assemble, then wait for unlock delay and run complete --max",
      nextCommand:
        "mg-sequencer da-bond withdraw begin --fee-address <addr> --signers <pkh1,pkh2,...> --build-unsigned da-begin.json",
    };
  }
  const completeCmd = `mg-sequencer da-bond withdraw complete --max --to ${treasuryAddress} --fee-address <addr> --signers <pkh1,pkh2,...> --build-unsigned da-complete.json`;
  if (!inventory.daBondPool.unlockReadyNow) {
    return {
      phase: "4.da-bond-pool",
      status: "waiting_timelock",
      lovelace: inventory.daBondPool.withdrawableBackingLovelace,
      detail: `DA bond pool withdrawal unlocks at ${inventory.daBondPool.unlockAtIso ?? "unknown"}`,
      ...(inventory.daBondPool.unlockAtIso
        ? { unlockAtIso: inventory.daBondPool.unlockAtIso }
        : {}),
      nextCommand: completeCmd,
    };
  }
  return {
    phase: "4.da-bond-pool",
    status: "manual_quorum",
    lovelace: inventory.daBondPool.withdrawableBackingLovelace,
    detail:
      "DA bond pool withdrawal is UNLOCKED and ready to complete with owner quorum (--max)",
    nextCommand: completeCmd,
  };
};

export const runWalletConsolidationPhase = (params: {
  readonly input: TeardownInput;
  readonly inventory: DeploymentInspectReport;
  readonly nodeConfig: Readonly<{
    L1_OPERATOR_SEED_PHRASE: string;
    L1_OPERATOR_SEED_PHRASE_FOR_MERGE_TX: string;
    L1_REFERENCE_SCRIPT_SEED_PHRASE: string;
    L1_SETTLEMENT_SEED_PHRASE?: string;
  }>;
  readonly lucid: LucidEvolution;
  readonly proverSeed?: string;
}): Effect.Effect<TeardownPhaseResult, Error> =>
  Effect.gen(function* () {
    const { input, inventory, nodeConfig, lucid, proverSeed } = params;
    const consolidatableWallets: { role: string; seed: string }[] = [
      { role: "operator", seed: nodeConfig.L1_OPERATOR_SEED_PHRASE },
      { role: "merge", seed: nodeConfig.L1_OPERATOR_SEED_PHRASE_FOR_MERGE_TX },
      { role: "reference", seed: nodeConfig.L1_REFERENCE_SCRIPT_SEED_PHRASE },
      ...(nodeConfig.L1_SETTLEMENT_SEED_PHRASE?.trim()
        ? [
            {
              role: "settlement",
              seed: nodeConfig.L1_SETTLEMENT_SEED_PHRASE.trim(),
            },
          ]
        : []),
      ...(proverSeed ? [{ role: "prover", seed: proverSeed }] : []),
      ...(input.extraWalletSeedEnvs ?? [])
        .map((e) => ({
          role: e.role,
          seed: process.env[e.envName]?.trim() ?? "",
        }))
        .filter((e) => e.seed.length > 0),
    ];
    const remainingFreeLovelace = inventory.wallets
      .filter((w) => w.address !== input.treasuryAddress)
      .reduce((sum, w) => sum + BigInt(w.lovelace), 0n);
    if (
      input.skipWalletConsolidation === true ||
      remainingFreeLovelace < MIN_CONSOLIDATION_LOVELACE
    ) {
      return {
        phase: "7.consolidate-role-wallets",
        status: "skipped",
        lovelace: "0",
        detail:
          input.skipWalletConsolidation === true
            ? "Skipped by --skip-wallet-consolidation"
            : "Role wallets hold less than 2 ADA outside treasury",
      };
    }
    if (!input.execute) {
      return {
        phase: "7.consolidate-role-wallets",
        status: "ready",
        lovelace: remainingFreeLovelace.toString(),
        detail: `${consolidatableWallets.length.toString()} configured role wallet(s) ready to consolidate to ${input.treasuryAddress}`,
      };
    }
    const txHashes: string[] = [];
    let sweptTotal = 0n;
    for (const wallet of consolidatableWallets) {
      const res = yield* Effect.tryPromise({
        try: () =>
          consolidateWalletToTreasury(
            lucid,
            wallet.seed,
            input.treasuryAddress,
          ),
        catch: (cause) =>
          new Error(
            `Consolidation failed for ${wallet.role} wallet: ${String(cause)}`,
          ),
      });
      if (res.txHash) {
        txHashes.push(res.txHash);
        sweptTotal += res.lovelace;
      }
    }
    return {
      phase: "7.consolidate-role-wallets",
      status: txHashes.length > 0 ? "executed" : "skipped",
      lovelace: sweptTotal.toString(),
      detail:
        txHashes.length > 0
          ? `Consolidated ${txHashes.length.toString()} role wallet(s) to ${input.treasuryAddress}`
          : "No role wallets had spendable balance above minimum consolidation threshold",
      txHashes,
    };
  });
