/**
 * `midgard-user claim-payout`: permissionless L1 withdrawal payout completion.
 * Reads the initialized payout UTxO directly from L1 via the user's own
 * Kupmios/Blockfrost provider (no operator Postgres required), funds any
 * remaining balance from spendable reserve UTxOs, and concludes the payout to
 * the target L1 address.
 */
import { midgardBlake2b256 } from "@al-ft/midgard-core/codec/hash";
import { outRefLabel } from "@al-ft/midgard-core/out-ref";
import * as SDKCore from "@al-ft/midgard-sdk/core";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import {
  type Assets,
  Data,
  type LucidEvolution,
  type OutRef,
  toUnit,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { type UserCliDeps } from "./deps.js";
import { resolveL1Access } from "./l1-view.js";
import { loadPayoutDeployment, type PayoutDeployment } from "./manifest.js";
import { parseSubmissionId, refuse } from "./options.js";
import { readAttempts } from "./record-store.js";
import { resolveSeedPhrase, seedSourceOf } from "./seed.js";
import {
  type CommonOptions,
  manifestPathOf,
  recordDirectoryOf,
} from "./submission.js";

export type ClaimPayoutOptions = Omit<CommonOptions, "submissionId"> & {
  readonly submissionId?: string;
  readonly withdrawalEventId?: string;
  readonly walletSeedPhraseEnv?: string;
  readonly walletSeedPhraseFile?: string;
  readonly dryRun?: boolean;
};

export type ClaimPayoutResult = Readonly<{
  withdrawalEventId: string;
  payoutUnit: string;
  phase: "not_initialized" | "partially_funded" | "funded" | "concluded";
  dryRun: boolean;
  payoutOutRef?: string;
  remainingAssets: Readonly<Record<string, string>>;
  fundingTxHashes: readonly string[];
  concludeTxHash?: string;
}>;

const subtractAssets = (
  target: Readonly<Assets>,
  current: Readonly<Assets>,
): Record<string, bigint> => {
  const out: Record<string, bigint> = {};
  for (const [unit, qty] of Object.entries(target)) {
    const have = current[unit] ?? 0n;
    if (qty > have) out[unit] = qty - have;
  }
  return out;
};

const isSpendableReserveUtxo = (utxo: UTxO): boolean =>
  utxo.datum == null && utxo.datumHash == null && utxo.scriptRef == null;

const selectContributingReserveUtxo = (
  reserveUtxos: readonly UTxO[],
  needed: Readonly<Record<string, bigint>>,
): UTxO | undefined => {
  const candidates = reserveUtxos.filter(
    (utxo) =>
      isSpendableReserveUtxo(utxo) &&
      Object.entries(needed).some(
        ([unit, qty]) => qty > 0n && (utxo.assets[unit] ?? 0n) > 0n,
      ),
  );
  if (candidates.length === 0) return undefined;
  // Prefer pure-ADA UTxOs when only lovelace is needed, otherwise largest contributing match.
  const onlyLovelaceNeeded = Object.keys(needed).every((u) => u === "lovelace");
  return [...candidates].sort((a, b) => {
    if (onlyLovelaceNeeded) {
      const aPure = Object.keys(a.assets).every((u) => u === "lovelace")
        ? 1
        : 0;
      const bPure = Object.keys(b.assets).every((u) => u === "lovelace")
        ? 1
        : 0;
      if (aPure !== bPure) return bPure - aPure;
    }
    const aLov = a.assets.lovelace ?? 0n;
    const bLov = b.assets.lovelace ?? 0n;
    return aLov > bLov ? -1 : aLov < bLov ? 1 : 0;
  })[0];
};

const resolveRefScript = async (
  lucid: LucidEvolution,
  outRef: OutRef | undefined,
): Promise<UTxO | undefined> => {
  if (!outRef) return undefined;
  const [utxo] = await lucid.utxosByOutRef([outRef]);
  return utxo !== undefined && utxo.scriptRef != null ? utxo : undefined;
};

const minimalContractsForPayout = (
  deployment: PayoutDeployment,
): SDKCore.MidgardValidators =>
  ({
    hubOracle: deployment.hubOracle,
    payout: deployment.payout,
    reserve: deployment.reserve,
  }) as unknown as SDKCore.MidgardValidators;

export const runClaimPayout = async (
  options: ClaimPayoutOptions,
  deps: UserCliDeps,
): Promise<ClaimPayoutResult> => {
  const deployment = await loadPayoutDeployment(manifestPathOf(options, deps));
  let eventIdHex = options.withdrawalEventId?.trim().toLowerCase();
  if (!eventIdHex) {
    if (!options.submissionId) {
      return refuse(
        "Pass --withdrawal-event-id <hex> or --submission-id <id> (to read eventId from your saved withdrawal record).",
      );
    }
    const subId = parseSubmissionId(options.submissionId);
    const dir = recordDirectoryOf(
      { ...options, submissionId: subId },
      deps,
      deployment.hubOraclePolicyId,
      "Withdrawal",
      subId,
    );
    const attempts = await readAttempts(dir);
    const latest = attempts.at(-1);
    if (!latest) {
      return refuse(
        `No recorded withdrawal attempts for --submission-id ${JSON.stringify(subId)} under ${dir}.`,
      );
    }
    eventIdHex = SDKUsers.outputReferenceToPlutusDataCbor(latest.nonce);
  }
  if (!/^[0-9a-f]+$/u.test(eventIdHex) || eventIdHex.length % 2 !== 0) {
    return refuse(
      `--withdrawal-event-id must be even-length hex CBOR, got ${JSON.stringify(eventIdHex)}.`,
    );
  }

  const assetName = midgardBlake2b256([
    Buffer.from(eventIdHex, "hex"),
  ]).toString("hex");
  const payoutUnit = toUnit(deployment.payout.policyId, assetName);
  const access = resolveL1Access(options, deps.env, deployment.network);
  const view = await deps.openL1View({
    access,
    network: deployment.network,
    slotConfig: deployment.slotConfig,
  });
  const lucid = view.lucid;
  if (options.dryRun !== true) {
    const seedPhrase = resolveSeedPhrase(seedSourceOf(options), deps.env);
    lucid.selectWallet.fromSeed(seedPhrase);
  }

  const readPayoutUtxo = async (): Promise<UTxO | undefined> => {
    const utxos = await lucid.utxosAt(deployment.payout.spendingScriptAddress);
    return utxos.find((u) => (u.assets[payoutUnit] ?? 0n) === 1n);
  };

  let payoutUtxo = await readPayoutUtxo();
  if (!payoutUtxo) {
    return {
      withdrawalEventId: eventIdHex,
      payoutUnit,
      phase: "not_initialized",
      dryRun: options.dryRun === true,
      remainingAssets: {},
      fundingTxHashes: [],
    };
  }

  const computeRemaining = (utxo: UTxO): Record<string, bigint> => {
    if (!utxo.datum) {
      return refuse(
        `Payout UTxO ${outRefLabel(utxo)} is missing its inline PayoutDatum.`,
      );
    }
    const datum = Data.from(utxo.datum, SDKCore.PayoutDatum);
    const target = SDKUsers.valueToAssets(datum.l2_value);
    const current: Assets = {};
    for (const [unit, qty] of Object.entries(utxo.assets)) {
      if (unit === payoutUnit) continue;
      current[unit] = qty;
    }
    return subtractAssets(target, current);
  };

  let remaining = computeRemaining(payoutUtxo);
  const remainingStrings = (r: Readonly<Record<string, bigint>>) =>
    Object.fromEntries(
      Object.entries(r).map(([unit, qty]) => [unit, qty.toString()]),
    );
  if (options.dryRun === true) {
    return {
      withdrawalEventId: eventIdHex,
      payoutUnit,
      phase:
        Object.keys(remaining).length === 0 ? "funded" : "partially_funded",
      dryRun: true,
      payoutOutRef: outRefLabel(payoutUtxo),
      remainingAssets: remainingStrings(remaining),
      fundingTxHashes: [],
    };
  }

  const contracts = minimalContractsForPayout(deployment);
  const [
    payoutSpendingRef,
    payoutMintingRef,
    reserveSpendingRef,
    reserveWithdrawalRef,
  ] = await Promise.all([
    resolveRefScript(lucid, deployment.referenceScriptOutRefs.payoutSpending),
    resolveRefScript(lucid, deployment.referenceScriptOutRefs.payoutMinting),
    resolveRefScript(lucid, deployment.referenceScriptOutRefs.reserveSpending),
    resolveRefScript(
      lucid,
      deployment.referenceScriptOutRefs.reserveWithdrawal,
    ),
  ]);
  const referenceScripts = {
    ...(payoutSpendingRef ? { payoutSpending: payoutSpendingRef } : {}),
    ...(payoutMintingRef ? { payoutMinting: payoutMintingRef } : {}),
    ...(reserveSpendingRef ? { reserveSpending: reserveSpendingRef } : {}),
    ...(reserveWithdrawalRef
      ? { reserveWithdrawal: reserveWithdrawalRef }
      : {}),
  };

  const fundingTxHashes: string[] = [];
  for (
    let step = 0;
    step < 16 && Object.keys(remaining).length > 0;
    step += 1
  ) {
    const reserveUtxos = await lucid.utxosAt(
      deployment.reserve.spendingScriptAddress,
    );
    const chosen = selectContributingReserveUtxo(reserveUtxos, remaining);
    if (!chosen) {
      return refuse(
        `Reserve has no spendable UTxO contributing to remaining payout assets: ${JSON.stringify(remainingStrings(remaining))}.`,
      );
    }
    const built = await Effect.runPromise(
      SDKUsers.buildAddReserveFundsToPayoutTxProgram(lucid, contracts, {
        payoutInput: payoutUtxo,
        reserveInput: chosen,
        referenceScripts,
      }),
    );
    const signed = await built.tx.sign.withWallet().complete();
    const txHash = await signed.submit();
    await lucid.awaitTx(txHash);
    fundingTxHashes.push(txHash);
    payoutUtxo = await readPayoutUtxo();
    if (!payoutUtxo) {
      return {
        withdrawalEventId: eventIdHex,
        payoutUnit,
        phase: "concluded",
        dryRun: false,
        remainingAssets: {},
        fundingTxHashes,
      };
    }
    remaining = computeRemaining(payoutUtxo);
  }

  if (Object.keys(remaining).length > 0) {
    return {
      withdrawalEventId: eventIdHex,
      payoutUnit,
      phase: "partially_funded",
      dryRun: false,
      payoutOutRef: outRefLabel(payoutUtxo),
      remainingAssets: remainingStrings(remaining),
      fundingTxHashes,
    };
  }

  const concludeBuilt = await Effect.runPromise(
    SDKUsers.buildConcludePayoutTxProgram(lucid, contracts, {
      payoutInput: payoutUtxo,
      referenceScripts,
    }),
  );
  const concludeSigned = await concludeBuilt.tx.sign.withWallet().complete();
  const concludeTxHash = await concludeSigned.submit();
  await lucid.awaitTx(concludeTxHash);
  return {
    withdrawalEventId: eventIdHex,
    payoutUnit,
    phase: "concluded",
    dryRun: false,
    payoutOutRef: outRefLabel(payoutUtxo),
    remainingAssets: {},
    fundingTxHashes,
    concludeTxHash,
  };
};

export const formatClaimPayout = (result: ClaimPayoutResult): string => {
  const lines = [
    `withdrawal event: ${result.withdrawalEventId}`,
    `payout unit: ${result.payoutUnit}`,
    `phase: ${result.phase}${result.dryRun ? " (dry-run)" : ""}`,
  ];
  if (result.payoutOutRef) lines.push(`payout outRef: ${result.payoutOutRef}`);
  if (result.fundingTxHashes.length > 0) {
    lines.push(`funding txs: ${result.fundingTxHashes.join(", ")}`);
  }
  if (result.concludeTxHash) {
    lines.push(`conclude tx: ${result.concludeTxHash}`);
  }
  const rem = Object.entries(result.remainingAssets);
  if (rem.length > 0) {
    lines.push(`remaining: ${rem.map(([u, q]) => `${q} ${u}`).join(", ")}`);
  }
  return `${lines.join("\n")}\n`;
};
