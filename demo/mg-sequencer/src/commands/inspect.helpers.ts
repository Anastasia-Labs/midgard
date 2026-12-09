import {
  Constr,
  Data,
  fromText,
  getAddressDetails,
  type LucidEvolution,
  type Network,
  type UTxO,
} from "@lucid-evolution/lucid";

export const FIELD_PREIMAGE_CERT_ASSET_NAME = fromText(
  "MIDGARD_FIELD_PREIMAGE_CERT",
);

export type FieldPreimageCertificateSummary = Readonly<{
  outRef: string;
  lovelace: string;
  ownerKeyHash?: string;
}>;

export type WalletBalanceSummary = Readonly<{
  role: string;
  address: string;
  paymentKeyHash: string;
  utxoCount: number;
  lovelace: string;
  scriptRefUtxoCount: number;
  nativeAssetUnitCount: number;
  hasPureAdaCollateral: boolean;
}>;

export type PermanentlyLockedFloorBreakdown = Readonly<{
  hubOracleLovelace: string;
  linkedListRootsLovelace: string;
  daParamsGovernorLovelace: string;
  daBondPoolFloorLovelace: string;
  fraudProofCatalogueLovelace: string;
  estimatedScriptStakeDepositsLovelace: string;
  totalEstimatedFloorLovelace: string;
  note: string;
}>;

export type DeploymentInspectReport = Readonly<{
  inspectedAtIso: string;
  network: Network;
  profile: string;
  hubOraclePolicyId: string;
  daScheme: "committee-v1" | "celestia-v1";
  stateQueue: Readonly<{
    totalNodes: number;
    unmergedBlockCount: number;
    challengedBlockCount: number;
    fraudulentBlockCount: number;
  }>;
  operators: Readonly<{
    registered: readonly Readonly<{
      keyHash: string;
      lovelace: string;
    }>[];
    active: readonly Readonly<{
      keyHash: string;
      lovelace: string;
    }>[];
    retired: readonly Readonly<{
      keyHash: string;
      lovelace: string;
      bondUnlockTimeIso: string;
      recoverableNow: boolean;
    }>[];
  }>;
  reserve: Readonly<{ utxoCount: number; lovelace: string }>;
  feeAccounts: Readonly<{
    rootPresent: boolean;
    rootLovelace: string;
    totalAccruedLovelace: string;
    totalLockedMinAdaLovelace: string;
    accounts: readonly Readonly<{
      keyHash: string;
      accruedLovelace: string;
      minAdaLovelace: string;
    }>[];
  }>;
  daBondPool:
    | Readonly<{
        present: false;
      }>
    | Readonly<{
        present: true;
        outRef: string;
        status: "Bonded" | "Withdrawing";
        unlockAtIso?: string;
        unlockReadyNow: boolean;
        totalLovelace: string;
        withdrawableBackingLovelace: string;
        permanentlyLockedFloorLovelace: string;
      }>;
  referenceScripts: Readonly<{
    address: string;
    authPolicyId: string;
    totalUtxoCount: number;
    deploymentAuthUtxoCount: number;
    deploymentAuthLovelace: string;
  }>;
  vestigialArtifacts: Readonly<{
    availabilityChallenges: Readonly<{ utxoCount: number; lovelace: string }>;
    fieldPreimageCertificates: Readonly<{
      utxoCount: number;
      lovelace: string;
      certificates: readonly FieldPreimageCertificateSummary[];
    }>;
    pendingDeposits: Readonly<{ utxoCount: number; lovelace: string }>;
    pendingWithdrawals: Readonly<{ utxoCount: number; lovelace: string }>;
    proverProofMaterials?: Readonly<{
      address: string;
      utxoCount: number;
      lovelace: string;
    }>;
  }>;
  wallets: readonly WalletBalanceSummary[];
  adaAccounting: Readonly<{
    reclaimableNowLovelace: string;
    waitingTimelockOrActionLovelace: string;
    permanentlyLockedFloor: PermanentlyLockedFloorBreakdown;
  }>;
}>;

export type InspectDeploymentInput = Readonly<{
  manifestPath?: string;
  proverSeedEnv?: string;
  proverAddress?: string;
  extraWalletSeedEnvs?: readonly Readonly<{ role: string; envName: string }>[];
  nowMs?: number;
}>;

export const sumLovelace = (utxos: readonly UTxO[]): bigint =>
  utxos.reduce((sum, utxo) => sum + (utxo.assets.lovelace ?? 0n), 0n);

export const safeUtxosAt = async (
  lucid: LucidEvolution,
  address: string | undefined,
): Promise<readonly UTxO[]> => {
  if (!address) return [];
  try {
    return await lucid.utxosAt(address);
  } catch {
    return [];
  }
};

export const decodeFieldPreimageCertificateOwner = (
  datumHex: string | null | undefined,
): string | undefined => {
  if (!datumHex) return undefined;
  try {
    const parsed = Data.from(datumHex);
    if (parsed instanceof Constr && parsed.fields.length >= 1) {
      const owner = parsed.fields[0];
      if (typeof owner === "string" && /^[0-9a-f]{56}$/iu.test(owner)) {
        return owner.toLowerCase();
      }
    }
  } catch {
    // Non-certificate UTxO at the script address.
  }
  return undefined;
};

export const summarizeWallet = async (
  lucid: LucidEvolution,
  role: string,
  address: string,
): Promise<WalletBalanceSummary> => {
  const utxos = await safeUtxosAt(lucid, address);
  const details = getAddressDetails(address);
  const nativeUnits = new Set<string>();
  let scriptRefUtxoCount = 0;
  let hasPureAdaCollateral = false;
  for (const utxo of utxos) {
    if (utxo.scriptRef !== undefined && utxo.scriptRef !== null) {
      scriptRefUtxoCount += 1;
    }
    const keys = Object.keys(utxo.assets);
    for (const unit of keys) {
      if (unit !== "lovelace" && (utxo.assets[unit] ?? 0n) > 0n) {
        nativeUnits.add(unit);
      }
    }
    if (
      keys.every((unit) => unit === "lovelace") &&
      (utxo.assets.lovelace ?? 0n) >= 5_000_000n &&
      utxo.scriptRef === undefined
    ) {
      hasPureAdaCollateral = true;
    }
  }
  return {
    role,
    address,
    paymentKeyHash: details.paymentCredential?.hash ?? "",
    utxoCount: utxos.length,
    lovelace: sumLovelace(utxos).toString(),
    scriptRefUtxoCount,
    nativeAssetUnitCount: nativeUnits.size,
    hasPureAdaCollateral,
  };
};
