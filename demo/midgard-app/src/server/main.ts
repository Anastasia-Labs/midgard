#!/usr/bin/env node
import { lstatSync, unlinkSync } from "node:fs";
import { type Server } from "node:http";
import { fileURLToPath } from "node:url";

import {
  loadUserDeployment,
  openProviderL1View,
  resolveL1Access,
} from "@al-ft/midgard-user-cli";

import { type AppConfig, type AppStatus } from "../shared/api.js";
import { createAppServer } from "./app-server.js";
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
  const view = await openProviderL1View(
    {
      access: resolveL1Access({}, process.env, deployment.network),
      network: deployment.network,
      slotConfig: deployment.slotConfig,
    },
    fetch,
  );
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
    nodeUrl: settings.nodeUrl,
    walletUrl: settings.walletUrl,
    explorerUrl: settings.explorerUrl,
    hubOraclePolicyId: deployment.hubOraclePolicyId,
  };
  const server = createAppServer({
    site: await loadSite(
      fileURLToPath(new URL("../site", import.meta.url)),
      config,
    ),
    nodeUrl: settings.nodeUrl,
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
