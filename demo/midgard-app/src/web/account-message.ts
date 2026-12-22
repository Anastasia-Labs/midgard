import { type AppConfig } from "../shared/api.js";

/**
 * What a wallet signs to open its Midgard account. The signature IS the
 * account's secret, so the text must never change: another text, origin or
 * deployment is another account.
 */
export const accountMessage = ({
  network,
  origin,
  hubOraclePolicyId,
}: Pick<AppConfig, "network" | "origin" | "hubOraclePolicyId">): string =>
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
