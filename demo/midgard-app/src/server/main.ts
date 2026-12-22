#!/usr/bin/env node
import { lstatSync, unlinkSync } from "node:fs";
import { type Server } from "node:http";
import { fileURLToPath } from "node:url";

import {
  loadUserDeployment,
  openProviderL1View,
  requireKupoCoverage,
  resolveL1Access,
  resolveSeedPhrase,
} from "@al-ft/midgard-user-cli";

import { type AppConfig, type AppStatus } from "../shared/api.js";
import { createAppServer } from "./app-server.js";
import { createBridge } from "./bridge.js";
import { createFaucet, type Faucet } from "./faucet.js";
import { openFaucetLedger } from "./faucet-ledger.js";
import { readSettings, type Settings, SETTINGS_HELP } from "./settings.js";
import { loadSite } from "./site.js";

const SHUTDOWN_GRACE_MS = 10_000;

/** A failed fetch says why, and to which host, only in its cause. */
const describe = (error: unknown): string => {
  if (!(error instanceof Error)) return String(error);
  return error.cause === undefined
    ? error.message
    : `${error.message}: ${describe(error.cause)}`;
};

/** Listens where the settings say and resolves to that place's name. */
const listen = (server: Server, where: Settings["listen"]): Promise<string> =>
  new Promise((resolve, reject) => {
    server.once("error", reject);
    if (!("socket" in where)) {
      server.listen(where.port, where.host, () => {
        resolve(`http://${where.host}:${String(where.port)}`);
      });
      return;
    }
    // A killed process leaves its socket behind, which would refuse this one.
    if (lstatSync(where.socket, { throwIfNoEntry: false })?.isSocket() === true)
      unlinkSync(where.socket);
    // Longer than the ingress keeps an idle connection, so the ingress closes
    // first and never sends on one this server is closing.
    server.keepAliveTimeout = 65_000;
    server.listen(where.socket, () => {
      resolve(where.socket);
    });
  });

const main = async (): Promise<void> => {
  const settings = readSettings(process.env);
  const deployment = await loadUserDeployment(settings.manifestPath);
  if (deployment.network === "Mainnet")
    throw new Error("midgard-app serves test networks only.");
  const access = resolveL1Access({}, process.env, deployment.network);
  const openView = (seedPhrase?: string) =>
    openProviderL1View(
      {
        access,
        network: deployment.network,
        slotConfig: deployment.slotConfig,
        seedPhrase,
      },
      fetch,
    );
  const requireIndexed = async (
    addresses: Parameters<typeof requireKupoCoverage>[2],
  ): Promise<void> => {
    if (access.kind === "kupmios")
      await requireKupoCoverage(fetch, access.kupoUrl, addresses);
  };
  await requireIndexed([
    {
      role: "deposit list address",
      address: deployment.contracts.deposit.spendingScriptAddress,
    },
    {
      role: "withdrawal list address",
      address: deployment.contracts.withdrawal.spendingScriptAddress,
    },
  ]);

  const openFaucet = async (): Promise<Faucet | null> => {
    if (settings.faucet === null) return null;
    const { seedFile, ledgerFile, dripLovelace, dailyLovelace } =
      settings.faucet;
    const seedPhrase = resolveSeedPhrase({ file: seedFile }, {});
    const openWallet = async () => (await openView(seedPhrase)).lucid;
    const address = await (await openWallet()).wallet().address();
    await requireIndexed([{ role: "faucet wallet", address }]);
    return createFaucet({
      openWallet,
      ledger: await openFaucetLedger({
        file: ledgerFile,
        dripLovelace,
        dailyLovelace,
      }),
      dripLovelace,
    });
  };

  const view = await openView();
  const status = async (): Promise<AppStatus> => {
    try {
      const slotTime = view.lucid.slotToUnixTime(await view.indexedSlot());
      return { cardano: { ok: true, slotTime } };
    } catch (cause) {
      console.error("could not read Cardano's tip:", cause);
      return { cardano: { ok: false } };
    }
  };

  const config: AppConfig = {
    network: deployment.network,
    origin: settings.origin,
    nodeUrl: settings.nodeUrl,
    hubOraclePolicyId: deployment.hubOraclePolicyId,
    timing: {
      blockMaturityMs: deployment.timing.block_maturity_ms,
      eventWaitMs: deployment.timing.event_wait_ms,
    },
    faucet:
      settings.faucet === null
        ? null
        : { dripLovelace: settings.faucet.dripLovelace.toString() },
  };
  const server = createAppServer({
    site: await loadSite(
      fileURLToPath(new URL("../site", import.meta.url)),
      config,
    ),
    nodeUrl: settings.nodeUrl,
    behindIngress: "socket" in settings.listen,
    bridge: await createBridge({ deployment, openView: () => openView() }),
    faucet: await openFaucet(),
    status,
  });
  const place = await listen(server, settings.listen);
  console.log(`midgard-app serves ${deployment.network} on ${place}`);
  const stop = (): void => {
    server.close(() => process.exit(0));
    server.closeIdleConnections();
    setTimeout(() => process.exit(0), SHUTDOWN_GRACE_MS).unref();
  };
  process.once("SIGTERM", stop);
  process.once("SIGINT", stop);
};

if (process.argv.includes("--help")) console.log(SETTINGS_HELP);
else
  main().catch((cause: unknown) => {
    console.error("midgard-app could not start:", describe(cause));
    process.exitCode = 1;
  });
