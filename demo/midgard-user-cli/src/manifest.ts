/**
 * The deployment a submission targets: a manifest whose identity checks
 * (canonical profile, economics, network slot mapping), whose
 * user-history contracts come from its own script CBOR, and whose network and
 * slot mapping pick the L1 the tool talks to. A forced order also reads the
 * tx-order contract.
 */
import { readFile } from "node:fs/promises";

import {
  type DeploymentManifest,
  verifyDeploymentManifestIdentity,
} from "@al-ft/midgard-core/deployment-manifest-identity";
import {
  type L1SlotConfig,
  parseL1SlotConfig,
} from "@al-ft/midgard-core/l1-slot-config";
import { parseOutRefLabel } from "@al-ft/midgard-core/out-ref";
import {
  type AuthenticatedValidator,
  authenticatedValidatorFromManifest,
  type SpendingValidator,
  spendingValidatorFromManifest,
  type WithdrawalValidator,
  withdrawalValidatorFromManifest,
} from "@al-ft/midgard-sdk/core";
import {
  type UserHistoryContracts,
  userHistoryContractsFromDeploymentManifest,
  type UserHistoryReferenceScripts,
} from "@al-ft/midgard-sdk/users";
import { type Network, type OutRef } from "@lucid-evolution/lucid";

import { refuse } from "./options.js";

export type UserDeployment = {
  /** The deployment's identity, 56 lowercase hex characters. */
  readonly hubOraclePolicyId: string;
  readonly network: Network;
  readonly slotConfig: L1SlotConfig;
  /** How long this deployment's blocks and events wait, as its profile says. */
  readonly timing: DeploymentManifest["deploymentProfile"]["timing"];
  readonly contracts: UserHistoryContracts;
  readonly referenceScripts: UserHistoryReferenceScripts;
};

const errorText = (cause: unknown) =>
  cause instanceof Error ? cause.message : String(cause);

type VerifiedManifest = {
  readonly value: unknown;
  readonly manifest: DeploymentManifest;
  readonly network: Network;
};

const readVerifiedManifest = async (
  path: string,
): Promise<VerifiedManifest> => {
  let value: unknown;
  try {
    value = JSON.parse(await readFile(path, "utf8"));
  } catch (cause) {
    return refuse(
      `Cannot read the deployment manifest ${path}: ${errorText(cause)}`,
    );
  }
  return usable(path, () => {
    const manifest = verifyDeploymentManifestIdentity(value, {
      profileBinding: "any-known",
    }) as DeploymentManifest;
    return { value, manifest, network: manifest.network as Network };
  });
};

const usable = <T>(path: string, read: () => T): T => {
  try {
    return read();
  } catch (cause) {
    return refuse(
      `The deployment manifest ${path} is not usable: ${errorText(cause)}`,
    );
  }
};

const userDeploymentOf = (
  path: string,
  { value, manifest, network }: VerifiedManifest,
): UserDeployment =>
  usable(path, () => {
    const { contracts, referenceScripts } =
      userHistoryContractsFromDeploymentManifest(manifest, {
        sourcePath: path,
      });
    return {
      hubOraclePolicyId: contracts.hubOracle.policyId,
      network,
      slotConfig: parseL1SlotConfig(
        (value as { l1SlotConfig?: unknown }).l1SlotConfig,
        "Deployment manifest l1SlotConfig",
      ),
      timing: manifest.deploymentProfile.timing,
      contracts,
      referenceScripts,
    };
  });

export const loadUserDeployment = async (
  path: string,
): Promise<UserDeployment> =>
  userDeploymentOf(path, await readVerifiedManifest(path));

/** A user deployment and its tx-order contract, for forced orders. */
export type TxOrderDeployment = UserDeployment & {
  readonly txOrder: AuthenticatedValidator;
};

export const loadTxOrderDeployment = async (
  path: string,
): Promise<TxOrderDeployment> => {
  const verified = await readVerifiedManifest(path);
  const deployment = userDeploymentOf(path, verified);
  return {
    ...deployment,
    txOrder: usable(path, () =>
      authenticatedValidatorFromManifest(
        verified.network,
        verified.manifest,
        path,
        "txOrderSpend",
        "txOrderMint",
      ),
    ),
  };
};

export type PayoutDeployment = UserDeployment & {
  readonly hubOracle: AuthenticatedValidator;
  readonly registeredOperators: AuthenticatedValidator;
  readonly activeOperators: AuthenticatedValidator;
  readonly retiredOperators: AuthenticatedValidator;
  readonly scheduler: AuthenticatedValidator;
  readonly stateQueue: AuthenticatedValidator;
  readonly fraudProofCatalogue: AuthenticatedValidator;
  readonly fraudProof: AuthenticatedValidator;
  readonly txOrder: AuthenticatedValidator;
  readonly reserve: SpendingValidator & WithdrawalValidator;
  readonly feeAccounts: AuthenticatedValidator;
  readonly referenceScriptOutRefs: Readonly<{
    depositSpending?: OutRef;
    depositHistoryRetirement?: OutRef;
    withdrawalSpending?: OutRef;
    withdrawalHistoryRetirement?: OutRef;
    reserveSpending?: OutRef;
    reserveObserver?: OutRef;
  }>;
};

const manifestRefOutRef = (
  manifest: DeploymentManifest,
  contractName: string,
  roleName: string,
): OutRef | undefined => {
  const ref = manifest.contracts[contractName]?.refScriptUTxO;
  if (ref) return { txHash: ref.txHash, outputIndex: ref.outputIndex };
  const roleRef = manifest.referenceScripts?.[roleName]?.outRef;
  if (!roleRef) return undefined;
  const parsed = parseOutRefLabel(roleRef);
  return { txHash: parsed.txHash, outputIndex: parsed.outputIndex };
};

export const loadPayoutDeployment = async (
  path: string,
): Promise<PayoutDeployment> => {
  const verified = await readVerifiedManifest(path);
  const deployment = userDeploymentOf(path, verified);
  return usable(path, () => {
    const loadAuth = (spendKey: string, mintKey: string) =>
      authenticatedValidatorFromManifest(
        verified.network,
        verified.manifest,
        path,
        spendKey,
        mintKey,
      );
    const hubOracle = deployment.contracts.hubOracle;
    const registeredOperators = loadAuth(
      "registeredOperatorsSpend",
      "registeredOperatorsMint",
    );
    const activeOperators = loadAuth(
      "activeOperatorsSpend",
      "activeOperatorsMint",
    );
    const retiredOperators = loadAuth(
      "retiredOperatorsSpend",
      "retiredOperatorsMint",
    );
    const scheduler = loadAuth("schedulerSpend", "schedulerMint");
    const stateQueue = loadAuth("stateQueueSpend", "stateQueueMint");
    const fraudProofCatalogue = loadAuth(
      "fraudProofCatalogueSpend",
      "fraudProofCatalogueMint",
    );
    const fraudProof = loadAuth("fraudProofSpend", "fraudProofMint");
    const txOrder = loadAuth("txOrderSpend", "txOrderMint");
    const feeAccounts = loadAuth("feeAccountsSpend", "feeAccountsMint");
    const reserve: SpendingValidator & WithdrawalValidator = {
      ...spendingValidatorFromManifest(
        verified.network,
        verified.manifest,
        path,
        "reserveSpend",
      ),
      ...withdrawalValidatorFromManifest(
        verified.manifest,
        path,
        "reserveWithdraw",
      ),
    };
    const depositSpending = manifestRefOutRef(
      verified.manifest,
      "depositSpend",
      "deposit spending",
    );
    const depositHistoryRetirement = manifestRefOutRef(
      verified.manifest,
      "depositHistoryRetirementWithdraw",
      "deposit history retirement",
    );
    const withdrawalSpending = manifestRefOutRef(
      verified.manifest,
      "withdrawalSpend",
      "withdrawal spending",
    );
    const withdrawalHistoryRetirement = manifestRefOutRef(
      verified.manifest,
      "withdrawalHistoryRetirementWithdraw",
      "withdrawal history retirement",
    );
    const reserveSpending = manifestRefOutRef(
      verified.manifest,
      "reserveSpend",
      "reserve spending",
    );
    const reserveObserver = manifestRefOutRef(
      verified.manifest,
      "reserveWithdraw",
      "reserve observer",
    );
    return {
      ...deployment,
      hubOracle,
      registeredOperators,
      activeOperators,
      retiredOperators,
      scheduler,
      stateQueue,
      fraudProofCatalogue,
      fraudProof,
      txOrder,
      reserve,
      feeAccounts,
      referenceScriptOutRefs: {
        ...(depositSpending === undefined ? {} : { depositSpending }),
        ...(depositHistoryRetirement === undefined
          ? {}
          : { depositHistoryRetirement }),
        ...(withdrawalSpending === undefined ? {} : { withdrawalSpending }),
        ...(withdrawalHistoryRetirement === undefined
          ? {}
          : { withdrawalHistoryRetirement }),
        ...(reserveSpending === undefined ? {} : { reserveSpending }),
        ...(reserveObserver === undefined ? {} : { reserveObserver }),
      },
    };
  });
};
