import { writeFileSync } from "node:fs";
import { join } from "node:path";

import type { EventHistoryContractPair } from "@al-ft/midgard-sdk/users";
import { fromText, type UTxO } from "@lucid-evolution/lucid";

import {
  type bootstrapClaimEmulator,
  manifestEntry,
} from "./claim-payout.emulator.js";
import {
  manifestIdentityInput,
  tempDirectory,
  writeSeedFile,
} from "./support/user-cli.js";

export const writeClaimManifest = (
  ctx: Awaited<ReturnType<typeof bootstrapClaimEmulator>>,
) => {
  const {
    user,
    nonce,
    issuer,
    hubPolicy,
    stateQueueScript,
    stateQueuePolicy,
    settlementScript,
    settlementPolicy,
    pair,
    txOrder,
    reserve,
    depListRef,
    depRetireRef,
    wdListRef,
    wdRetireRef,
    reserveSpendRef,
    reserveWithdrawRef,
  } = ctx;
  // Write identity-valid deployment manifest
  const dir = tempDirectory("claim-payout");
  const refEntry = (role: string, scriptHash: string, utxo: UTxO) => ({
    status: "confirmed" as const,
    roleUnit: `${hubPolicy}${fromText(role)}`,
    scriptHash,
    outRef: `${utxo.txHash}#${String(utxo.outputIndex)}`,
  });
  const manifestRecipe = (
    r: EventHistoryContractPair["deposit"]["recipe"],
  ) => ({
    kind: r.kind,
    hubPolicyId: r.hubPolicyId,
    initializationNonce: {
      txHash: r.initializationNonce.transactionId,
      outputIndex: Number(r.initializationNonce.outputIndex),
    },
    protectionDurationMs: r.protectionDurationMs.toString(),
    bounds: {
      inlineLimitBytes: r.inlineLimitBytes.toString(),
      maxPayloadBytes: r.maxPayloadBytes.toString(),
      maxPayloadNodes: r.maxPayloadNodes.toString(),
    },
  });
  const manifest = manifestIdentityInput({
    network: "Custom",
    hubOracleOneShot: {
      txHash: nonce!.txHash,
      outputIndex: nonce!.outputIndex,
      outRef: `${nonce!.txHash}#${String(nonce!.outputIndex)}`,
      status: "consumed_by_init",
    },
    contracts: {
      hubOracleMint: manifestEntry(issuer, hubPolicy),
      registeredOperatorsMint: manifestEntry(issuer, hubPolicy),
      registeredOperatorsSpend: manifestEntry(issuer, hubPolicy),
      activeOperatorsMint: manifestEntry(issuer, hubPolicy),
      activeOperatorsSpend: manifestEntry(issuer, hubPolicy),
      retiredOperatorsMint: manifestEntry(issuer, hubPolicy),
      retiredOperatorsSpend: manifestEntry(issuer, hubPolicy),
      schedulerMint: manifestEntry(issuer, hubPolicy),
      schedulerSpend: manifestEntry(issuer, hubPolicy),
      fraudProofCatalogueMint: manifestEntry(issuer, hubPolicy),
      fraudProofCatalogueSpend: manifestEntry(issuer, hubPolicy),
      fraudProofMint: manifestEntry(issuer, hubPolicy),
      fraudProofSpend: manifestEntry(issuer, hubPolicy),
      depositMint: manifestEntry(
        pair.deposit.list.mintingScript,
        pair.deposit.list.policyId,
        { eventHistoryRecipe: manifestRecipe(pair.deposit.recipe) },
      ),
      depositSpend: manifestEntry(
        pair.deposit.list.spendingScript,
        pair.deposit.list.spendingScriptHash,
      ),
      depositHistoryRetentionSpend: manifestEntry(
        pair.deposit.retention.spendingScript,
        pair.deposit.retention.spendingScriptHash,
      ),
      depositHistoryRetirementWithdraw: manifestEntry(
        pair.deposit.retirement.withdrawalScript,
        pair.deposit.retirement.withdrawalScriptHash,
      ),
      withdrawalMint: manifestEntry(
        pair.withdrawal.list.mintingScript,
        pair.withdrawal.list.policyId,
        { eventHistoryRecipe: manifestRecipe(pair.withdrawal.recipe) },
      ),
      withdrawalSpend: manifestEntry(
        pair.withdrawal.list.spendingScript,
        pair.withdrawal.list.spendingScriptHash,
      ),
      withdrawalHistoryRetentionSpend: manifestEntry(
        pair.withdrawal.retention.spendingScript,
        pair.withdrawal.retention.spendingScriptHash,
      ),
      withdrawalHistoryRetirementWithdraw: manifestEntry(
        pair.withdrawal.retirement.withdrawalScript,
        pair.withdrawal.retirement.withdrawalScriptHash,
      ),
      txOrderMint: manifestEntry(txOrder.mintingScript, txOrder.policyId),
      txOrderSpend: manifestEntry(
        txOrder.spendingScript,
        txOrder.spendingScriptHash,
      ),
      stateQueueMint: manifestEntry(stateQueueScript, stateQueuePolicy),
      stateQueueSpend: manifestEntry(stateQueueScript, stateQueuePolicy),
      settlementMint: manifestEntry(settlementScript, settlementPolicy),
      settlementSpend: manifestEntry(settlementScript, settlementPolicy),
      reserveSpend: manifestEntry(
        reserve.spendingScript,
        reserve.spendingScriptHash,
      ),
      reserveWithdraw: manifestEntry(
        reserve.withdrawalScript,
        reserve.withdrawalScriptHash,
      ),
    },
    referenceScripts: {
      "deposit minting": refEntry(
        "deposit minting",
        pair.deposit.list.policyId,
        depListRef,
      ),
      "deposit spending": refEntry(
        "deposit spending",
        pair.deposit.list.spendingScriptHash,
        depListRef,
      ),
      "deposit history retirement": refEntry(
        "deposit history retirement",
        pair.deposit.retirement.withdrawalScriptHash,
        depRetireRef,
      ),
      "withdrawal minting": refEntry(
        "withdrawal minting",
        pair.withdrawal.list.policyId,
        wdListRef,
      ),
      "withdrawal spending": refEntry(
        "withdrawal spending",
        pair.withdrawal.list.spendingScriptHash,
        wdListRef,
      ),
      "withdrawal history retirement": refEntry(
        "withdrawal history retirement",
        pair.withdrawal.retirement.withdrawalScriptHash,
        wdRetireRef,
      ),
      "reserve spending": refEntry(
        "reserve spending",
        reserve.spendingScriptHash,
        reserveSpendRef,
      ),
      "reserve observer": refEntry(
        "reserve observer",
        reserve.withdrawalScriptHash,
        reserveWithdrawRef,
      ),
    },
  });
  const manifestPath = join(dir, "manifest.json");
  writeFileSync(manifestPath, JSON.stringify(manifest));
  const seedFile = writeSeedFile(dir, user.seedPhrase);

  return { dir, manifestPath, seedFile };
};
