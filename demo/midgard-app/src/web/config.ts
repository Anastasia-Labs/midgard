import { type AppConfig, CONFIG_ELEMENT_ID } from "../shared/api.js";

/** What the server wrote into the page. */
export const config = JSON.parse(
  document.getElementById(CONFIG_ELEMENT_ID)?.textContent ?? "null",
) as AppConfig;

/** Where the explorer shows one block or transaction. */
export const explorerLink = (kind: "block" | "transaction", hash: string) =>
  `${config.explorerUrl}/${kind}/${hash}`;

/** Cardano's own faucet for Preprod. Its main page starts on Preview instead. */
export const FAUCET =
  "https://faucet.preprod.world.dev.cardano.org/basic-faucet";
export const DOCS_REPOSITORY = "https://github.com/Anastasia-Labs/midgard";
export const DISCORD = "https://discord.gg/ZpjgHKWaZx";
