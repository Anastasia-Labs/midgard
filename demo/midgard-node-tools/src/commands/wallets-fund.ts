import { readFileSync } from "node:fs";

import {
  Blockfrost,
  getAddressDetails,
  Kupmios,
  Lucid,
  type Network,
  type UTxO,
  walletFromSeed,
} from "@lucid-evolution/lucid";
import { parse as parseDotenv } from "dotenv";

export const DEFAULT_COLLATERAL_LOVELACE = 5_000_000n;

export type WalletFundingRoleTarget = Readonly<{
  role: string;
  address: string;
  paymentKeyHash: string;
  targetLovelace: bigint;
  requireCollateral: boolean;
}>;

export type WalletFundingPlanItem = Readonly<{
  role: string;
  address: string;
  paymentKeyHash: string;
  currentLovelace: string;
  targetLovelace: string;
  deficitLovelace: string;
  hasPureAdaCollateral: boolean;
  needsCollateralSplit: boolean;
  plannedOutputs: readonly string[];
}>;

export type WalletsFundResult = Readonly<{
  dryRun: boolean;
  network: Network;
  treasuryAddress: string;
  treasuryBalanceLovelace: string;
  totalFundingLovelace: string;
  roles: readonly WalletFundingPlanItem[];
  txHash?: string;
}>;

export type WalletsFundOptions = Readonly<{
  network: Network;
  treasurySeedPhrase: string;
  targets: readonly WalletFundingRoleTarget[];
  l1Access: "kupmios" | "blockfrost";
  kupoUrl?: string;
  ogmiosUrl?: string;
  blockfrostUrl?: string;
  blockfrostProjectId?: string;
  collateralLovelace?: bigint;
  execute: boolean;
  confirmMainnet?: boolean;
}>;

/**
 * Parses a repeatable `--role` spec:
 * `<role>=<seedEnvOrBech32>:<targetLovelace>[:collateral]`
 */
export const parseWalletRoleTargetSpec = (
  spec: string,
  network: Network,
  env: Record<string, string | undefined>,
): WalletFundingRoleTarget => {
  const eq = spec.indexOf("=");
  if (eq <= 0) {
    throw new Error(
      `Invalid --role spec ${JSON.stringify(spec)}; expected <role>=<ENV_VAR|bech32>:<lovelace>[:collateral]`,
    );
  }
  const role = spec.slice(0, eq).trim();
  const parts = spec.slice(eq + 1).split(":");
  if (parts.length < 2 || parts.length > 3) {
    throw new Error(
      `Invalid --role spec ${JSON.stringify(spec)}; expected <role>=<ENV_VAR|bech32>:<lovelace>[:collateral]`,
    );
  }
  const addrOrEnv = parts[0]!.trim();
  const amountRaw = parts[1]!.trim();
  if (!/^[0-9]+$/u.test(amountRaw)) {
    throw new Error(`Invalid target lovelace in --role ${role}: ${amountRaw}`);
  }
  const requireCollateral =
    parts[2] !== undefined && parts[2].trim().toLowerCase() === "collateral";
  let address: string;
  if (addrOrEnv.startsWith("addr")) {
    address = addrOrEnv;
  } else {
    const seed = env[addrOrEnv]?.trim();
    if (!seed) {
      throw new Error(
        `Role ${role} references env var ${addrOrEnv}, which is unset or empty`,
      );
    }
    address = walletFromSeed(seed, { network }).address;
  }
  const details = getAddressDetails(address);
  return {
    role,
    address,
    paymentKeyHash: details.paymentCredential?.hash ?? "",
    targetLovelace: BigInt(amountRaw),
    requireCollateral,
  };
};

export const loadEnvWithOptionalFile = (
  envFile?: string,
  baseEnv: NodeJS.ProcessEnv = process.env,
): Record<string, string | undefined> => {
  if (!envFile) return { ...baseEnv };
  const fromFile = parseDotenv(readFileSync(envFile, "utf8"));
  return { ...fromFile, ...baseEnv };
};

export const planWalletFundingOutputs = (
  target: WalletFundingRoleTarget,
  utxos: readonly UTxO[],
  collateralLovelace = DEFAULT_COLLATERAL_LOVELACE,
): WalletFundingPlanItem => {
  const current = utxos.reduce((sum, u) => sum + (u.assets.lovelace ?? 0n), 0n);
  const hasPureAdaCollateral = utxos.some(
    (u) =>
      Object.keys(u.assets).every((unit) => unit === "lovelace") &&
      (u.assets.lovelace ?? 0n) >= collateralLovelace &&
      (u.scriptRef === undefined || u.scriptRef === null),
  );
  const needsCollateralSplit =
    target.requireCollateral && !hasPureAdaCollateral;
  const rawDeficit =
    target.targetLovelace > current ? target.targetLovelace - current : 0n;
  const outputs: bigint[] = [];
  if (needsCollateralSplit) {
    outputs.push(collateralLovelace);
    const remaining =
      rawDeficit > collateralLovelace ? rawDeficit - collateralLovelace : 0n;
    if (remaining > 0n) {
      outputs.push(remaining < 2_000_000n ? 2_000_000n : remaining);
    }
  } else if (rawDeficit > 0n) {
    outputs.push(rawDeficit < 2_000_000n ? 2_000_000n : rawDeficit);
  }
  return {
    role: target.role,
    address: target.address,
    paymentKeyHash: target.paymentKeyHash,
    currentLovelace: current.toString(),
    targetLovelace: target.targetLovelace.toString(),
    deficitLovelace: rawDeficit.toString(),
    hasPureAdaCollateral,
    needsCollateralSplit,
    plannedOutputs: outputs.map((v) => v.toString()),
  };
};

export const runWalletsFund = async (
  options: WalletsFundOptions,
): Promise<WalletsFundResult> => {
  if (
    options.execute &&
    options.network === "Mainnet" &&
    options.confirmMainnet !== true &&
    process.env.MIDGARD_CONFIRM_MAINNET !== "1"
  ) {
    throw new Error(
      "Refusing wallets:fund --execute on Cardano Mainnet without --confirm-mainnet (or MIDGARD_CONFIRM_MAINNET=1)",
    );
  }
  if (options.targets.length === 0) {
    throw new Error(
      "Provide at least one --role <role>=<ENV|bech32>:<lovelace>[:collateral]",
    );
  }
  const provider =
    options.l1Access === "blockfrost"
      ? (() => {
          if (!options.blockfrostUrl || !options.blockfrostProjectId) {
            throw new Error(
              "--l1 blockfrost requires --blockfrost-url and --blockfrost-project-id",
            );
          }
          return new Blockfrost(
            options.blockfrostUrl,
            options.blockfrostProjectId,
          );
        })()
      : (() => {
          if (!options.kupoUrl || !options.ogmiosUrl) {
            throw new Error(
              "--l1 kupmios requires --kupo-url and --ogmios-url",
            );
          }
          return new Kupmios(options.kupoUrl, options.ogmiosUrl);
        })();
  const lucid = await Lucid(provider, options.network);
  lucid.selectWallet.fromSeed(options.treasurySeedPhrase);
  const treasuryAddress = await lucid.wallet().address();
  const [treasuryUtxos, ...roleUtxos] = await Promise.all([
    lucid.utxosAt(treasuryAddress),
    ...options.targets.map((t) => lucid.utxosAt(t.address)),
  ]);
  const treasuryBalance = treasuryUtxos.reduce(
    (sum, u) => sum + (u.assets.lovelace ?? 0n),
    0n,
  );
  const collateral = options.collateralLovelace ?? DEFAULT_COLLATERAL_LOVELACE;
  const roles = options.targets.map((target, index) =>
    planWalletFundingOutputs(target, roleUtxos[index] ?? [], collateral),
  );
  const totalFunding = roles.reduce(
    (sum, item) =>
      sum + item.plannedOutputs.reduce((inner, amt) => inner + BigInt(amt), 0n),
    0n,
  );

  if (!options.execute || totalFunding === 0n) {
    return {
      dryRun: !options.execute,
      network: options.network,
      treasuryAddress,
      treasuryBalanceLovelace: treasuryBalance.toString(),
      totalFundingLovelace: totalFunding.toString(),
      roles,
    };
  }
  if (treasuryBalance < totalFunding + 2_000_000n) {
    throw new Error(
      `Treasury ${treasuryAddress} holds ${treasuryBalance.toString()} lovelace, less than required ${(totalFunding + 2_000_000n).toString()} lovelace (funding + fee headroom)`,
    );
  }
  let tx = lucid.newTx();
  for (const item of roles) {
    for (const amount of item.plannedOutputs) {
      tx = tx.pay.ToAddress(item.address, { lovelace: BigInt(amount) });
    }
  }
  const completed = await tx.complete({ localUPLCEval: true });
  const signed = await completed.sign.withWallet().complete();
  const txHash = await signed.submit();
  await lucid.awaitTx(txHash);
  return {
    dryRun: false,
    network: options.network,
    treasuryAddress,
    treasuryBalanceLovelace: treasuryBalance.toString(),
    totalFundingLovelace: totalFunding.toString(),
    roles,
    txHash,
  };
};
