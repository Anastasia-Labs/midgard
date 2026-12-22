import { type AppConfig } from "../shared/api.js";

type Site = Pick<AppConfig, "network" | "origin" | "hubOraclePolicyId">;

/**
 * What a wallet signs to open its Midgard account. The signature IS the
 * account's secret, so the text must never change: another text, origin or
 * deployment is another account.
 */
export const accountMessage = ({
  network,
  origin,
  hubOraclePolicyId,
}: Site): string =>
  [
    `Open my Midgard account (${network} test network)`,
    "",
    "Signing this creates the key that controls your funds on Midgard. It moves nothing and costs nothing.",
    "",
    `ONLY SIGN THIS ON ${origin}`,
    "If any other website asks you to sign this message, refuse. Its signature is as good as a password: whoever has it can take everything you hold on Midgard.",
    "",
    `Deployment: ${hubOraclePolicyId}`,
    "Version: 1",
  ].join("\n");

/** The message as wallets take it: hex bytes. */
export const accountMessagePayload = (site: Site): string =>
  Array.from(new TextEncoder().encode(accountMessage(site)), (byte) =>
    byte.toString(16).padStart(2, "0"),
  ).join("");
