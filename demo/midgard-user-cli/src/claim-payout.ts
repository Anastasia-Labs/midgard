/**
 * `midgard-user claim-payout`: permissionless 1-tx direct L1 withdrawal
 * settlement (or invalid-withdrawal refund), with automatic targeted deposit
 * absorption and reactive reserve consolidation when needed.
 *
 * Works with zero sequencer dependency via `--node-endpoint <url>` OR 100%
 * offline from `--da-payload-file <cbor>` (with the block's
 * `--committed-header` and `--header-hash`) / `--proof-file <json>` plus the
 * user's own L1 provider (Kupmios or Blockfrost).
 */
import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import { outRefLabel } from "@al-ft/midgard-core/out-ref";
import * as SDKCore from "@al-ft/midgard-sdk/core";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import { type Assets, type LucidEvolution } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  assetsToStrings,
  ensureReserveReadyForDeficit,
  resolveClaimReferenceScripts,
  submitWithdrawalSettlementTx,
} from "./claim-payout-actions.js";
import {
  formatWithdrawalValidity,
  type InvalidWithdrawalValidity,
  loadDaPayloadFile,
  loadProofFile,
} from "./claim-payout-files.js";
import {
  type ClaimProofSources,
  fetchConfirmedStateUtxo,
  resolveWithdrawalProof,
  verifyAndBuildMembershipProof,
  verifyBlockProofAgainstConfirmedState,
  withdrawalInfoCborWithValidity,
} from "./claim-payout-proof.js";
import { type UserCliDeps } from "./deps.js";
import { requireKupoCoverage, resolveL1Access } from "./l1-view.js";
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
  readonly nodeEndpoint?: string;
  readonly daPayloadFile?: string;
  readonly committedHeader?: string;
  readonly headerHash?: string;
  readonly proofFile?: string;
  readonly walletSeedPhraseEnv?: string;
  readonly walletSeedPhraseFile?: string;
  readonly dryRun?: boolean;
};

export type ClaimPayoutPhase =
  | "already_settled"
  | "awaiting_finality"
  | "ready_direct_settle"
  | "ready_refund_invalid"
  | "needs_reserve_liquidity"
  | "settled"
  | "refunded";

export type ClaimPayoutResult = Readonly<{
  withdrawalEventId: string;
  phase: ClaimPayoutPhase;
  dryRun: boolean;
  withdrawalOutRef?: string;
  settlementHeaderHash?: string;
  validity?: string;
  deficitAssets: Readonly<Record<string, string>>;
  missingReserveAssets?: Readonly<Record<string, string>>;
  absorbedDepositTxHashes: readonly string[];
  consolidationTxHashes: readonly string[];
  settleTxHash?: string;
}>;

const minimalContractsForClaim = (
  deployment: PayoutDeployment,
): SDKCore.MidgardValidators =>
  ({
    hubOracle: deployment.hubOracle,
    registeredOperators: deployment.registeredOperators,
    activeOperators: deployment.activeOperators,
    retiredOperators: deployment.retiredOperators,
    scheduler: deployment.scheduler,
    stateQueue: deployment.stateQueue,
    fraudProofCatalogue: deployment.fraudProofCatalogue,
    fraudProof: deployment.fraudProof,
    eventHistory: deployment.contracts.eventHistory,
    deposit: deployment.contracts.deposit,
    withdrawal: deployment.contracts.withdrawal,
    txOrder: deployment.txOrder,
    reserve: deployment.reserve,
    feeAccounts: deployment.feeAccounts,
  }) as unknown as SDKCore.MidgardValidators;

const resolveEventIdHex = async (
  options: ClaimPayoutOptions,
  deps: UserCliDeps,
  hubOraclePolicyId: string,
): Promise<string> => {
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
      hubOraclePolicyId,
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
  return eventIdHex;
};

const loadProofSources = async (
  options: ClaimPayoutOptions,
  deps: UserCliDeps,
  hubOraclePolicyId: string,
): Promise<ClaimProofSources> => {
  const hasDa =
    options.daPayloadFile !== undefined && options.daPayloadFile.trim() !== "";
  const hasProof =
    options.proofFile !== undefined && options.proofFile.trim() !== "";
  if (hasDa && hasProof) {
    return refuse(
      "Pass at most one of --da-payload-file or --proof-file (they are mutually exclusive).",
    );
  }
  const hasNode =
    options.nodeEndpoint !== undefined && options.nodeEndpoint.trim() !== "";
  if (!hasDa && !hasProof && !hasNode) {
    return refuse(
      "Provide a proof source: --node-endpoint <url>, --da-payload-file <path>, or --proof-file <path>.",
    );
  }
  if (
    hasDa &&
    (options.committedHeader === undefined || options.headerHash === undefined)
  ) {
    return refuse(
      "--da-payload-file needs --committed-header <path> and --header-hash <hex>: the block's header CBOR from its state-queue node on L1, and that header's hash.",
    );
  }
  const daPayload = hasDa
    ? await loadDaPayloadFile({
        daPayloadPath: options.daPayloadFile!.trim(),
        committedHeaderPath: options.committedHeader!.trim(),
        headerHash: options.headerHash!,
      })
    : undefined;
  const proofFile = hasProof
    ? await loadProofFile(options.proofFile!.trim())
    : undefined;
  let node = undefined;
  if (hasNode && !hasDa && !hasProof) {
    node = await deps.connectNode(options.nodeEndpoint!.trim());
    const reported = await node.hubOraclePolicyId();
    if (reported !== undefined && reported !== hubOraclePolicyId) {
      return refuse(
        `--node-endpoint serves hubOraclePolicyId ${reported}, which does not match deployment manifest ${hubOraclePolicyId}.`,
      );
    }
  }
  return {
    ...(node === undefined ? {} : { node }),
    ...(daPayload === undefined ? {} : { daPayload }),
    ...(proofFile === undefined ? {} : { proofFile }),
  };
};

const fetchCoinsPerUtxoByte = async (
  lucid: LucidEvolution,
): Promise<bigint> => {
  const params = await lucid.config().provider?.getProtocolParameters();
  return BigInt(
    params?.coinsPerUtxoByte ?? MIDGARD_CONSENSUS_LIMITS.coinsPerUtxoByte,
  );
};

export const runClaimPayout = async (
  options: ClaimPayoutOptions,
  deps: UserCliDeps,
): Promise<ClaimPayoutResult> => {
  const deployment = await loadPayoutDeployment(manifestPathOf(options, deps));
  const eventHistory = deployment.contracts.eventHistory;
  if (!eventHistory) {
    return refuse("Deployment manifest is missing eventHistory contracts.");
  }
  const eventIdHex = await resolveEventIdHex(
    options,
    deps,
    deployment.hubOraclePolicyId,
  );
  const sources = await loadProofSources(
    options,
    deps,
    deployment.hubOraclePolicyId,
  );
  const access = resolveL1Access(options, deps.env, deployment.network);
  const seedPhrase =
    options.dryRun === true
      ? undefined
      : resolveSeedPhrase(seedSourceOf(options), deps.env);
  const view = await deps.openL1View({
    access,
    network: deployment.network,
    slotConfig: deployment.slotConfig,
    ...(seedPhrase === undefined ? {} : { seedPhrase }),
  });
  const lucid = view.lucid;
  if (access.kind === "kupmios") {
    const walletAddress =
      seedPhrase === undefined ? undefined : await lucid.wallet().address();
    await requireKupoCoverage(deps.fetch, access.kupoUrl, [
      ...(walletAddress === undefined
        ? []
        : [{ role: "wallet address", address: walletAddress }]),
      {
        role: "withdrawal history list",
        address: eventHistory.withdrawal.list.spendingScriptAddress,
      },
      {
        role: "withdrawal retention",
        address: eventHistory.withdrawal.retention.spendingScriptAddress,
      },
      {
        role: "deposit history list",
        address: eventHistory.deposit.list.spendingScriptAddress,
      },
      {
        role: "deposit retention",
        address: eventHistory.deposit.retention.spendingScriptAddress,
      },
      {
        role: "state queue",
        address: deployment.stateQueue.spendingScriptAddress,
      },
      {
        role: "reserve",
        address: deployment.reserve.spendingScriptAddress,
      },
    ]);
  }

  const withdrawalHistory = eventHistory.withdrawal;
  const withdrawalOrders = await Effect.runPromise(
    SDKUsers.fetchWithdrawalUTxOsProgram(lucid, {
      policyId: withdrawalHistory.list.policyId,
      address: withdrawalHistory.list.spendingScriptAddress,
      retentionAddress: withdrawalHistory.retention.spendingScriptAddress,
      inlineLimitBytes: withdrawalHistory.recipe.inlineLimitBytes,
    }),
  );
  const withdrawal = withdrawalOrders.find(
    (candidate) => candidate.idCbor.toString("hex") === eventIdHex,
  );
  if (!withdrawal) {
    return {
      withdrawalEventId: eventIdHex,
      phase: "already_settled",
      dryRun: options.dryRun === true,
      deficitAssets: {},
      absorbedDepositTxHashes: [],
      consolidationTxHashes: [],
    };
  }

  const targetAssets = SDKUsers.valueToAssets(
    withdrawal.event.info.body.l2_value,
  );
  const deficit: Assets = SDKUsers.normalizeAssets(
    SDKUsers.subtractAssets(targetAssets, withdrawal.originalAssets),
  );
  const withdrawalOutRef = outRefLabel(withdrawal.utxo);

  const confirmed = await fetchConfirmedStateUtxo(lucid, deployment.stateQueue);
  if (!confirmed) {
    return {
      withdrawalEventId: eventIdHex,
      phase: "awaiting_finality",
      dryRun: options.dryRun === true,
      withdrawalOutRef,
      deficitAssets: assetsToStrings(deficit),
      absorbedDepositTxHashes: [],
      consolidationTxHashes: [],
    };
  }

  const resolvedProof = await resolveWithdrawalProof(
    eventIdHex,
    sources,
    confirmed.state,
  );
  if (!resolvedProof) {
    return {
      withdrawalEventId: eventIdHex,
      phase: "awaiting_finality",
      dryRun: options.dryRun === true,
      withdrawalOutRef,
      deficitAssets: assetsToStrings(deficit),
      absorbedDepositTxHashes: [],
      consolidationTxHashes: [],
    };
  }

  const validity = resolvedProof.proof.validity ?? "WithdrawalIsValid";
  const validityLabel = formatWithdrawalValidity(validity);
  verifyBlockProofAgainstConfirmedState({
    confirmedState: confirmed.state,
    blockProof: resolvedProof.blockProof,
    sourceLabel: resolvedProof.label,
  });

  const validityOverride: InvalidWithdrawalValidity | undefined =
    validity === "WithdrawalIsValid" ? undefined : validity;
  const membershipProof = await verifyAndBuildMembershipProof({
    domain: "WithdrawalsRootDomain",
    expectedRootHex: resolvedProof.blockProof.withdrawalsRoot,
    keyCborHex: eventIdHex,
    valueCborHex: withdrawalInfoCborWithValidity(
      withdrawal.infoCbor.toString("hex"),
      validityOverride,
    ),
    phasRoot: resolvedProof.proof.phasRoot,
    count: resolvedProof.proof.count,
    proof: resolvedProof.proof.proof,
    sourceLabel: resolvedProof.label,
  });

  const contracts = minimalContractsForClaim(deployment);

  if (options.dryRun === true) {
    if (validityOverride !== undefined) {
      return {
        withdrawalEventId: eventIdHex,
        phase: "ready_refund_invalid",
        dryRun: true,
        withdrawalOutRef,
        settlementHeaderHash: resolvedProof.proof.headerHash,
        validity: validityLabel,
        deficitAssets: {},
        absorbedDepositTxHashes: [],
        consolidationTxHashes: [],
      };
    }
    const coinsPerUtxoByte = await fetchCoinsPerUtxoByte(lucid);
    const reserveUtxos = await lucid.utxosAt(
      deployment.reserve.spendingScriptAddress,
    );
    const selection = SDKUsers.selectReserveFundingInputs(
      reserveUtxos,
      deficit,
      coinsPerUtxoByte,
    );
    return {
      withdrawalEventId: eventIdHex,
      phase:
        selection.ok || selection.reason === "needs_consolidation"
          ? "ready_direct_settle"
          : "needs_reserve_liquidity",
      dryRun: true,
      withdrawalOutRef,
      settlementHeaderHash: resolvedProof.proof.headerHash,
      validity: validityLabel,
      deficitAssets: assetsToStrings(deficit),
      ...(selection.ok === false && selection.reason === "insufficient_assets"
        ? { missingReserveAssets: assetsToStrings(selection.missingAssets) }
        : {}),
      absorbedDepositTxHashes: [],
      consolidationTxHashes: [],
    };
  }

  const refs = await resolveClaimReferenceScripts(lucid, deployment);
  const prep =
    validityOverride !== undefined
      ? { absorbedDepositTxHashes: [], consolidationTxHashes: [] }
      : await ensureReserveReadyForDeficit({
          lucid,
          deployment,
          eventHistory,
          contracts,
          deficit,
          coinsPerUtxoByte: await fetchCoinsPerUtxoByte(lucid),
          now: deps.now,
          confirmedRefInput: confirmed.utxo,
          confirmedStateEndTime: confirmed.state.endTime,
          refs,
        });
  const settleTxHash = await submitWithdrawalSettlementTx({
    lucid,
    contracts,
    withdrawal,
    confirmedRefInput: confirmed.utxo,
    blockProof: resolvedProof.blockProof,
    membershipProof,
    nowMs: deps.now(),
    ...(validityOverride === undefined ? {} : { validityOverride }),
    withdrawalRefs: refs.withdrawalRefs,
  });

  return {
    withdrawalEventId: eventIdHex,
    phase: validityOverride !== undefined ? "refunded" : "settled",
    dryRun: false,
    withdrawalOutRef,
    settlementHeaderHash: resolvedProof.proof.headerHash,
    validity: validityLabel,
    deficitAssets:
      validityOverride !== undefined ? {} : assetsToStrings(deficit),
    absorbedDepositTxHashes: prep.absorbedDepositTxHashes,
    consolidationTxHashes: prep.consolidationTxHashes,
    settleTxHash,
  };
};

export const formatClaimPayout = (result: ClaimPayoutResult): string => {
  const lines = [
    `withdrawal event: ${result.withdrawalEventId}`,
    `phase: ${result.phase}${result.dryRun ? " (dry-run)" : ""}`,
  ];
  if (result.withdrawalOutRef) {
    lines.push(`withdrawal outRef: ${result.withdrawalOutRef}`);
  }
  if (result.settlementHeaderHash) {
    lines.push(`settlement block: ${result.settlementHeaderHash}`);
  }
  if (result.validity) {
    lines.push(`validity: ${result.validity}`);
  }
  const deficitEntries = Object.entries(result.deficitAssets);
  if (deficitEntries.length > 0) {
    lines.push(
      `reserve deficit: ${deficitEntries.map(([u, q]) => `${q} ${u}`).join(", ")}`,
    );
  }
  const missingEntries = Object.entries(result.missingReserveAssets ?? {});
  if (missingEntries.length > 0) {
    lines.push(
      `missing reserve assets: ${missingEntries.map(([u, q]) => `${q} ${u}`).join(", ")}`,
    );
  }
  if (result.absorbedDepositTxHashes.length > 0) {
    lines.push(
      `absorbed deposit txs: ${result.absorbedDepositTxHashes.join(", ")}`,
    );
  }
  if (result.consolidationTxHashes.length > 0) {
    lines.push(
      `reserve consolidation txs: ${result.consolidationTxHashes.join(", ")}`,
    );
  }
  if (result.settleTxHash) {
    lines.push(`settle tx: ${result.settleTxHash}`);
  }
  return `${lines.join("\n")}\n`;
};
