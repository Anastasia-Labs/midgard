/**
 * `midgard-user balance`: queries a Midgard node's public HTTP API
 * (`GET /utxos?address=...`) for an address (explicit or derived from the
 * user's seed), printing total lovelace, native assets, and every L2 UTxO's
 * `txHash#outputIndex` outRef for use with `withdraw` or inspection.
 */
import { type MidgardUtxo } from "@al-ft/lucid-midgard";
import {
  type L1SlotConfig,
  NAMED_NETWORK_L1_SLOT_CONFIGS,
} from "@al-ft/midgard-core/l1-slot-config";
import { type Assets, type Network, type UTxO } from "@lucid-evolution/lucid";

import { type UserCliDeps } from "./deps.js";
import { resolveL1Access } from "./l1-view.js";
import { resolveL2Session } from "./l2.js";
import { loadUserDeployment } from "./manifest.js";
import { parseAddress, parseNetwork, refuse } from "./options.js";
import {
  hasSeedCliOptions,
  resolveSeedPhrase,
  type SeedCliOptions,
  seedSourceOf,
  walletOf,
} from "./seed.js";

export type BalanceOptions = SeedCliOptions & {
  readonly nodeEndpoint?: string;
  readonly address?: string;
  readonly network?: string;
  readonly manifest?: string;
  readonly l1?: string;
  readonly kupoUrl?: string;
  readonly ogmiosUrl?: string;
  readonly blockfrostUrl?: string;
  readonly blockfrostProjectId?: string;
  readonly l1Only?: boolean;
  readonly l2Only?: boolean;
  readonly json?: boolean;
};

export type BalanceUtxoSummary = {
  readonly outRef: string;
  readonly txHash: string;
  readonly outputIndex: number;
  readonly lovelace: string;
  readonly assets: Readonly<Record<string, string>>;
};

export type LayerBalanceSummary = {
  readonly totalLovelace: string;
  readonly assets: Readonly<Record<string, string>>;
  readonly utxoCount: number;
  readonly utxos: readonly BalanceUtxoSummary[];
};

export type BalanceResult = LayerBalanceSummary & {
  readonly address: string;
  readonly l1?: LayerBalanceSummary;
};

const formatAda = (lovelace: bigint): string => {
  const whole = lovelace / 1_000_000n;
  const frac = (lovelace % 1_000_000n).toString().padStart(6, "0");
  return `${whole.toString()}.${frac}`;
};

const summarizeAssetsUtxos = (
  utxos: readonly Readonly<{
    txHash: string;
    outputIndex: number;
    assets: Readonly<Assets>;
  }>[],
): LayerBalanceSummary => {
  let totalLovelace = 0n;
  const totalAssets = new Map<string, bigint>();
  const summaries: BalanceUtxoSummary[] = utxos.map((utxo) => {
    const lovelace = utxo.assets.lovelace ?? 0n;
    totalLovelace += lovelace;
    const extraEntries: [string, string][] = [];
    for (const [unit, amount] of Object.entries(utxo.assets).sort(
      ([left], [right]) => (left < right ? -1 : left > right ? 1 : 0),
    )) {
      if (unit === "lovelace") continue;
      extraEntries.push([unit, amount.toString()]);
      totalAssets.set(unit, (totalAssets.get(unit) ?? 0n) + amount);
    }
    return {
      outRef: `${utxo.txHash}#${utxo.outputIndex.toString()}`,
      txHash: utxo.txHash,
      outputIndex: utxo.outputIndex,
      lovelace: lovelace.toString(),
      assets: Object.fromEntries(extraEntries),
    };
  });
  const sortedAssets = Object.fromEntries(
    [...totalAssets.entries()]
      .sort(([left], [right]) => (left < right ? -1 : left > right ? 1 : 0))
      .map(([unit, amount]) => [unit, amount.toString()]),
  );
  return {
    totalLovelace: totalLovelace.toString(),
    assets: sortedAssets,
    utxoCount: summaries.length,
    utxos: summaries,
  };
};

const hasL1AccessConfigured = (
  options: BalanceOptions,
  env: UserCliDeps["env"],
): boolean => (options.l1 ?? env.L1_ACCESS) !== undefined;

export const runBalance = async (
  options: BalanceOptions,
  deps: UserCliDeps,
): Promise<BalanceResult> => {
  if (options.l1Only && options.l2Only) {
    refuse("Pass at most one of --l1-only or --l2-only.");
  }
  const hasAddress = options.address !== undefined;
  const hasSeed = hasSeedCliOptions(options);
  if (hasAddress === hasSeed)
    refuse(
      "Give either --address <bech32> or a wallet seed source (--wallet-seed-phrase-env / --wallet-seed-phrase-file), not both.",
    );
  const seedPhrase = hasSeed
    ? resolveSeedPhrase(seedSourceOf(options), deps.env)
    : undefined;

  const wantL2 = options.l1Only !== true;
  const wantL1 =
    options.l1Only === true ||
    (options.l2Only !== true && hasL1AccessConfigured(options, deps.env));
  const resolvedNodeEndpoint =
    options.nodeEndpoint ?? deps.env.MIDGARD_READ_URL;
  if (!wantL1 && !resolvedNodeEndpoint) {
    refuse(
      "Pass --node-endpoint <url> (or MIDGARD_READ_URL) for L2 balance, or configure --l1 with --l1-only for L1 balance.",
    );
  }

  let network: Network;
  let slotConfig: L1SlotConfig | undefined;
  let l2Utxos: readonly MidgardUtxo[] = [];
  let address: string;
  const manifestPath = options.manifest ?? deps.env.MIDGARD_DEPLOYMENT_MANIFEST;
  if (wantL2) {
    const nodeEndpoint = resolvedNodeEndpoint;
    if (!nodeEndpoint) {
      return refuse(
        "--node-endpoint <url> (or MIDGARD_READ_URL) is required to read L2 balance (or pass --l1-only).",
      );
    }
    const session = await resolveL2Session({ ...options, nodeEndpoint }, deps);
    network = session.network;
    address =
      options.address !== undefined
        ? parseAddress(options.address, "--address", network)
        : walletOf(seedPhrase!, network).address;
    l2Utxos = await session.provider.getUtxos(address);
    if (wantL1 && manifestPath !== undefined) {
      slotConfig = (await loadUserDeployment(manifestPath)).slotConfig;
    }
  } else {
    if (manifestPath !== undefined) {
      const deployment = await loadUserDeployment(manifestPath);
      network =
        options.network !== undefined
          ? parseNetwork(options.network)
          : deployment.network;
      slotConfig = deployment.slotConfig;
    } else {
      network = parseNetwork(options.network ?? deps.env.NETWORK ?? "Preprod");
    }
    address =
      options.address !== undefined
        ? parseAddress(options.address, "--address", network)
        : walletOf(seedPhrase!, network).address;
  }

  let l1Summary: LayerBalanceSummary | undefined;
  if (wantL1) {
    const resolvedSlotConfig =
      slotConfig ??
      (network === "Custom"
        ? refuse(
            "Reading L1 balance on a Custom network requires --manifest <path> for its L1 slot configuration.",
          )
        : NAMED_NETWORK_L1_SLOT_CONFIGS[network]);
    const access = resolveL1Access(options, deps.env, network);
    const view = await deps.openL1View({
      access,
      network,
      slotConfig: resolvedSlotConfig,
    });
    const rawL1Utxos: readonly UTxO[] = await view.lucid.utxosAt(address);
    l1Summary = summarizeAssetsUtxos(rawL1Utxos);
  }

  const l2Summary = summarizeAssetsUtxos(
    l2Utxos.map((u) => ({
      txHash: u.txHash,
      outputIndex: u.outputIndex,
      assets: u.output.assets,
    })),
  );
  return {
    address,
    ...l2Summary,
    ...(l1Summary === undefined ? {} : { l1: l1Summary }),
  };
};

const formatLayerLines = (
  prefix: string,
  summary: LayerBalanceSummary,
): string[] => {
  const lines: string[] = [
    `${prefix}lovelace: ${summary.totalLovelace} (${formatAda(BigInt(summary.totalLovelace))} ADA)`,
  ];
  const assetEntries = Object.entries(summary.assets);
  if (assetEntries.length > 0) {
    lines.push(`${prefix}assets:`);
    for (const [unit, amount] of assetEntries)
      lines.push(`  ${unit}: ${amount}`);
  }
  lines.push(`${prefix}utxos (${summary.utxoCount.toString()}):`);
  if (summary.utxos.length === 0) {
    lines.push("  (none)");
  } else {
    for (const utxo of summary.utxos) {
      const extras = Object.entries(utxo.assets)
        .map(([unit, amount]) => `${amount} ${unit}`)
        .join(", ");
      lines.push(
        `  ${utxo.outRef}  ${utxo.lovelace} lovelace${extras.length > 0 ? ` (+ ${extras})` : ""}`,
      );
    }
  }
  return lines;
};

export const formatBalance = (result: BalanceResult): string => {
  const lines: string[] = [`address: ${result.address}`];
  lines.push(...formatLayerLines("", result));
  if (result.l1 !== undefined) {
    lines.push("l1:");
    lines.push(...formatLayerLines("  ", result.l1));
  }
  return `${lines.join("\n")}\n`;
};
