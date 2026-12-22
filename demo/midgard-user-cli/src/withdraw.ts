/**
 * `midgard-user withdraw`: withdraw one committed L2 output to L1, or with
 * `--all` every one at the wallet's address.
 *
 * The first run reads the output from the node: the node must serve this
 * deployment, the output must exist, its producing L2 transaction must be
 * committed (a deposit or genesis output has none and reads `not_found`), and
 * its owner must be the signing wallet's key. The output's value is recorded
 * as CBOR in the intent, so a rerun rebuilds the identical signed body without
 * contacting the node.
 */
import {
  deriveBridgedL1PolicyId,
  isPolicyIdHex,
} from "@al-ft/midgard-core/bridged-assets";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import { type Assets, CML, Data } from "@lucid-evolution/lucid";

import { type UserCliDeps } from "./deps.js";
import { resolveL1Access } from "./l1-view.js";
import { loadUserDeployment } from "./manifest.js";
import {
  cardanoDatumCbor,
  parseAddress,
  parseAddressData,
  parseL2OutRef,
  parseOptionalDataHex,
  parseOptionalLovelace,
  parseSubmissionId,
  refuse,
} from "./options.js";
import { readIntent, requireSameIntent } from "./record-store.js";
import { resolveSeedPhrase, seedSourceOf, walletOf } from "./seed.js";
import {
  manifestPathOf,
  recordDirectoryOf,
  runSubmission,
  type SubmitOptions,
} from "./submission.js";
import {
  mapWithdrawableAssetsToL1,
  nonAdaPolicyIds,
  readSelectedOutput,
  requireMatchingNode,
  resolveBridgedPolicyMap,
  withdrawalBodyCbor,
} from "./withdrawal-request.js";

export type WithdrawOptions = SubmitOptions & {
  readonly l2OutRef?: string;
  readonly all?: boolean;
  readonly selectLovelace?: string;
  readonly l1Policy?: readonly string[];
  readonly l1Address: string;
  readonly l1Datum?: string;
  readonly refundAddress?: string;
  readonly refundDatum?: string;
  readonly lovelace?: string;
  readonly nodeEndpoint: string;
};

const parseExtraL1Policies = (
  raw: readonly string[] | undefined,
): ReadonlyMap<string, string> => {
  const map = new Map<string, string>();
  for (const entry of raw ?? []) {
    const normalized = entry.trim().toLowerCase();
    if (!isPolicyIdHex(normalized)) {
      refuse(
        `Invalid --l1-policy "${entry}": expected a 28-byte (56 hex char) L1 policy ID.`,
      );
    }
    map.set(deriveBridgedL1PolicyId(normalized), normalized);
  }
  return map;
};

const recordedValueCbor = (intent: Readonly<Record<string, unknown>>) => {
  const valueCbor = intent.l2ValueCbor;
  try {
    if (typeof valueCbor !== "string") throw new Error("missing");
    Data.from(valueCbor, SDK.Value);
    return valueCbor;
  } catch {
    return refuse("The recorded withdrawal intent has no valid l2ValueCbor.");
  }
};

type PreloadedWithdrawal = Readonly<{
  deployment: Awaited<ReturnType<typeof loadUserDeployment>>;
  seedPhrase: string;
  wallet: ReturnType<typeof walletOf>;
  access: ReturnType<typeof resolveL1Access>;
  valueCbor: string;
}>;

const submitWithdraw = async (
  options: WithdrawOptions,
  deps: UserCliDeps,
  preloaded?: PreloadedWithdrawal,
): Promise<SDKUsers.UserSubmissionOutcome> => {
  const submissionId = parseSubmissionId(options.submissionId);
  if (options.l2OutRef === undefined) {
    return refuse(
      "Pass --l2-out-ref <txHash#index>, --select-lovelace <n>, or --all.",
    );
  }
  const l2OutRef = parseL2OutRef(options.l2OutRef);
  const extraL1Policies =
    preloaded === undefined
      ? parseExtraL1Policies(options.l1Policy)
      : new Map<string, string>();
  const l1Datum = parseOptionalDataHex(options.l1Datum, "--l1-datum");
  const refundDatum = parseOptionalDataHex(
    options.refundDatum,
    "--refund-datum",
  );
  const lovelace = parseOptionalLovelace(options.lovelace, "--lovelace");
  const seedPhrase =
    preloaded?.seedPhrase ?? resolveSeedPhrase(seedSourceOf(options), deps.env);
  const deployment =
    preloaded?.deployment ??
    (await loadUserDeployment(manifestPathOf(options, deps)));
  const { network } = deployment;
  const l1Address = parseAddress(options.l1Address, "--l1-address", network);
  const refundAddress =
    options.refundAddress === undefined
      ? l1Address
      : parseAddress(options.refundAddress, "--refund-address", network);
  const refundAddressData = parseAddressData(refundAddress, "--refund-address");
  const access =
    preloaded?.access ?? resolveL1Access(options, deps.env, network);
  const wallet = preloaded?.wallet ?? walletOf(seedPhrase, network);
  const recordDirectory = recordDirectoryOf(
    options,
    deps,
    deployment.hubOraclePolicyId,
    "Withdrawal",
    submissionId,
  );

  const signed = (valueCbor: string) => {
    const bodyCbor = withdrawalBodyCbor({
      l2OutRef,
      owner: wallet.paymentKeyHash,
      valueCbor,
      l1Address,
      l1Datum,
    });
    const config = {
      bodyCbor,
      signature: SDK.signWithdrawalBodyCbor(
        CML.PrivateKey.from_bech32(wallet.paymentKey),
        bodyCbor,
      ),
      refundAddress: refundAddressData,
      refundDatumCbor: cardanoDatumCbor(refundDatum),
      ...(lovelace === undefined ? {} : { lovelace }),
    };
    return {
      config,
      intentHash: SDKUsers.userSubmissionIntentHash("Withdrawal", config),
    };
  };

  const recorded = await readIntent(recordDirectory);
  const valueCbor =
    recorded !== undefined
      ? recordedValueCbor(recorded.intent)
      : (preloaded?.valueCbor ??
        (
          await readSelectedOutput(
            await deps.connectNode(options.nodeEndpoint),
            deployment.hubOraclePolicyId,
            l2OutRef,
            wallet.paymentKeyHash,
            extraL1Policies,
          )
        ).valueCbor);
  const { config, intentHash } = signed(valueCbor);
  if (recorded !== undefined)
    requireSameIntent(recorded, {
      kind: "Withdrawal",
      submissionId,
      hubOraclePolicyId: deployment.hubOraclePolicyId,
      walletAddress: wallet.address,
      intentHash,
    });
  return runSubmission(
    options,
    deps,
    {
      kind: "Withdrawal",
      submissionId,
      deployment,
      access,
      seedPhrase,
      walletAddress: wallet.address,
      intentHash,
      intent: {
        l2OutRef: `${l2OutRef.txHash}#${l2OutRef.outputIndex.toString()}`,
        l1Address,
        l1Datum,
        refundAddress,
        refundDatum,
        lovelace: lovelace?.toString() ?? null,
        l2Owner: wallet.paymentKeyHash,
        l2ValueCbor: valueCbor,
      },
      recordDirectory,
      config: (withdrawalMinting): SDKUsers.SubmitWithdrawalConfig => ({
        ...config,
        referenceScripts: { withdrawalMinting },
      }),
    },
    SDKUsers.submitWithdrawalProgram,
  );
};

export const runWithdraw = (
  options: WithdrawOptions,
  deps: UserCliDeps,
): Promise<SDKUsers.UserSubmissionOutcome> => submitWithdraw(options, deps);

export type WithdrawBatchOutcome = Readonly<{
  submissionId: string;
  l2OutRef: string;
  outcome: SDKUsers.UserSubmissionOutcome;
}>;

/** Withdraws the output `--l2-out-ref` names, the smallest committed output
 * at the wallet's address holding `--select-lovelace`, or with `--all` every
 * committed output there, each as `<--submission-id>/<txHash#index>`. */
export const runWithdrawSelection = async (
  options: WithdrawOptions,
  deps: UserCliDeps,
): Promise<readonly WithdrawBatchOutcome[]> => {
  const modeCount =
    (options.l2OutRef !== undefined ? 1 : 0) +
    (options.all === true ? 1 : 0) +
    (options.selectLovelace !== undefined ? 1 : 0);
  if (modeCount !== 1) {
    return refuse(
      "Pass exactly one of --l2-out-ref <txHash#index>, --select-lovelace <n>, or --all.",
    );
  }
  const baseSubmissionId = parseSubmissionId(options.submissionId);
  if (options.l2OutRef !== undefined) {
    const outcome = await submitWithdraw(options, deps);
    return [
      { submissionId: baseSubmissionId, l2OutRef: options.l2OutRef, outcome },
    ];
  }
  // An --all withdrawal's id is <id>/<txHash>#<index>, so a rerun resumes each
  // output whatever else has changed; the whole must fit 128 characters.
  if (options.all === true && baseSubmissionId.length > 57)
    return refuse(
      "--submission-id must be at most 57 characters long with --all.",
    );
  const targetLovelace = parseOptionalLovelace(
    options.selectLovelace,
    "--select-lovelace",
  );
  const extraL1Policies = parseExtraL1Policies(options.l1Policy);
  const seedPhrase = resolveSeedPhrase(seedSourceOf(options), deps.env);
  const deployment = await loadUserDeployment(manifestPathOf(options, deps));
  const wallet = walletOf(seedPhrase, deployment.network);
  const access = resolveL1Access(options, deps.env, deployment.network);
  const node = await deps.connectNode(options.nodeEndpoint);
  await requireMatchingNode(node, deployment.hubOraclePolicyId);
  const statusByTx = new Map<string, string>();
  const committed: { outRef: string; lovelace: bigint; assets: Assets }[] = [];
  for (const utxo of await node.utxosAt(wallet.address)) {
    let status = statusByTx.get(utxo.txHash);
    if (status === undefined) {
      status = await node.txStatus(utxo.txHash);
      statusByTx.set(utxo.txHash, status);
    }
    if (status === "committed" || status === "not_found")
      committed.push({
        outRef: `${utxo.txHash}#${utxo.outputIndex.toString()}`,
        lovelace: utxo.assets.lovelace ?? 0n,
        assets: utxo.assets,
      });
  }
  if (committed.length === 0)
    return refuse(
      `No committed L2 UTxOs found for ${wallet.address} on ${options.nodeEndpoint}.`,
    );
  const allNonAdaPolicies = [
    ...new Set(committed.flatMap((utxo) => nonAdaPolicyIds(utxo.assets))),
  ];
  const bridgedMap = await resolveBridgedPolicyMap(
    allNonAdaPolicies,
    node,
    extraL1Policies,
  );
  const eligible: { outRef: string; lovelace: bigint; valueCbor: string }[] =
    [];
  const skippedUnbridged: string[] = [];
  for (const utxo of committed) {
    const mapped = mapWithdrawableAssetsToL1(utxo.assets, bridgedMap);
    if (mapped.ok) {
      eligible.push({
        outRef: utxo.outRef,
        lovelace: utxo.lovelace,
        valueCbor: Data.to(SDKUsers.assetsToValue(mapped.l1Assets), SDK.Value),
      });
    } else {
      skippedUnbridged.push(utxo.outRef);
    }
  }
  if (eligible.length === 0)
    return refuse(
      `All committed L2 UTxOs for ${wallet.address} hold unbridged L2-native tokens (${skippedUnbridged.join(", ")}) and cannot be withdrawn directly to L1; transfer withdrawable ADA/bridged assets into a separate UTxO first.`,
    );
  eligible.sort((a, b) => (a.outRef < b.outRef ? -1 : 1));
  const withdraw = async (
    submissionId: string,
    l2OutRef: string,
    valueCbor: string,
  ) => ({
    submissionId,
    l2OutRef,
    outcome: await submitWithdraw(
      { ...options, submissionId, l2OutRef },
      deps,
      { deployment, seedPhrase, wallet, access, valueCbor },
    ),
  });
  if (targetLovelace !== undefined) {
    // The smallest withdrawable output that covers the amount.
    const chosen = eligible
      .filter((utxo) => utxo.lovelace >= targetLovelace)
      .reduce<
        (typeof eligible)[number] | undefined
      >((best, utxo) => (best === undefined || utxo.lovelace < best.lovelace ? utxo : best), undefined);
    if (chosen === undefined)
      return refuse(
        `No withdrawable committed L2 UTxO for ${wallet.address} holds at least ${targetLovelace.toString()} lovelace.`,
      );
    return [await withdraw(baseSubmissionId, chosen.outRef, chosen.valueCbor)];
  }
  if (skippedUnbridged.length > 0 && options.json !== true) {
    deps.stderr(
      `Skipped ${skippedUnbridged.length.toString()} L2-native UTxO(s) that cannot be withdrawn to L1: ${skippedUnbridged.join(", ")}\n`,
    );
  }
  const results: WithdrawBatchOutcome[] = [];
  for (const { outRef, valueCbor } of eligible)
    results.push(
      await withdraw(`${baseSubmissionId}/${outRef}`, outRef, valueCbor),
    );
  return results;
};
