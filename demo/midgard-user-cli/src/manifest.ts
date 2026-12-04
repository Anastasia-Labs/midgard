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
import {
  type AuthenticatedValidator,
  authenticatedValidatorFromManifest,
  type SpendingValidator,
  type WithdrawalValidator,
} from "@al-ft/midgard-sdk/core";
import {
  type UserHistoryContracts,
  userHistoryContractsFromDeploymentManifest,
  type UserHistoryReferenceScripts,
} from "@al-ft/midgard-sdk/users";
import {
  credentialToAddress,
  type Network,
  type OutRef,
  scriptHashToCredential,
} from "@lucid-evolution/lucid";

import { refuse } from "./options.js";

export type UserDeployment = {
  /** The deployment's identity, 56 lowercase hex characters. */
  readonly hubOraclePolicyId: string;
  readonly network: Network;
  readonly slotConfig: L1SlotConfig;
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
  readonly payout: AuthenticatedValidator;
  readonly reserve: SpendingValidator & WithdrawalValidator;
  readonly referenceScriptOutRefs: Readonly<{
    payoutSpending?: OutRef;
    payoutMinting?: OutRef;
    reserveSpending?: OutRef;
    reserveWithdrawal?: OutRef;
  }>;
};

const manifestRefOutRef = (
  manifest: DeploymentManifest,
  name: string,
): OutRef | undefined => {
  const ref = manifest.contracts[name]?.refScriptUTxO;
  if (!ref) return undefined;
  return { txHash: ref.txHash, outputIndex: ref.outputIndex };
};

export const loadPayoutDeployment = async (
  path: string,
): Promise<PayoutDeployment> => {
  const verified = await readVerifiedManifest(path);
  const deployment = userDeploymentOf(path, verified);
  return usable(path, () => {
    const hubOracle = authenticatedValidatorFromManifest(
      verified.network,
      verified.manifest,
      path,
      "hubOracleMint",
      "hubOracleMint",
    );
    const payout = authenticatedValidatorFromManifest(
      verified.network,
      verified.manifest,
      path,
      "payoutSpend",
      "payoutMint",
    );
    const reserveSpendEntry = verified.manifest.contracts.reserveSpend;
    const reserveWithdrawEntry = verified.manifest.contracts.reserveWithdraw;
    if (!reserveSpendEntry || !reserveWithdrawEntry) {
      throw new Error(
        "Deployment manifest is missing reserveSpend or reserveWithdraw",
      );
    }
    const spendingScript = {
      type: "PlutusV3" as const,
      script: reserveSpendEntry.contract.cborHex,
    };
    const withdrawalScript = {
      type: "PlutusV3" as const,
      script: reserveWithdrawEntry.contract.cborHex,
    };
    const reserve: SpendingValidator & WithdrawalValidator = {
      spendingScript,
      spendingScriptCBOR: reserveSpendEntry.contract.cborHex,
      spendingScriptHash: reserveSpendEntry.scriptHash,
      spendingScriptAddress: credentialToAddress(
        verified.network,
        scriptHashToCredential(reserveSpendEntry.scriptHash),
      ),
      withdrawalScript,
      withdrawalScriptCBOR: reserveWithdrawEntry.contract.cborHex,
      withdrawalScriptHash: reserveWithdrawEntry.scriptHash,
    };
    return {
      ...deployment,
      hubOracle,
      payout,
      reserve,
      referenceScriptOutRefs: {
        ...(manifestRefOutRef(verified.manifest, "payoutSpend") === undefined
          ? {}
          : {
              payoutSpending: manifestRefOutRef(
                verified.manifest,
                "payoutSpend",
              )!,
            }),
        ...(manifestRefOutRef(verified.manifest, "payoutMint") === undefined
          ? {}
          : {
              payoutMinting: manifestRefOutRef(
                verified.manifest,
                "payoutMint",
              )!,
            }),
        ...(manifestRefOutRef(verified.manifest, "reserveSpend") === undefined
          ? {}
          : {
              reserveSpending: manifestRefOutRef(
                verified.manifest,
                "reserveSpend",
              )!,
            }),
        ...(manifestRefOutRef(verified.manifest, "reserveWithdraw") ===
        undefined
          ? {}
          : {
              reserveWithdrawal: manifestRefOutRef(
                verified.manifest,
                "reserveWithdraw",
              )!,
            }),
      },
    };
  });
};
