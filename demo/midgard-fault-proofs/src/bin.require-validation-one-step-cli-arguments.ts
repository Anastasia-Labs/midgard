import { realpathSync } from "node:fs";
import { fileURLToPath } from "node:url";

import { type ParsedArgs, usage } from "./bin.parsed-args.js";
import { parseNetwork } from "./inspect-contracts.parse-contract-deployment-info.js";
import { stringifyJson } from "./json-file.js";

export const submitProviderArgs = (args: ParsedArgs) => ({
  network: parseNetwork(args.network),
  provider: args.provider,
  blockfrostApiUrl: args.blockfrostApiUrl,
  blockfrostKey: args.blockfrostKey,
  kupoUrl: args.kupoUrl,
  ogmiosUrl: args.ogmiosUrl,
  walletSeedPhrase: args.walletSeedPhrase,
  walletSeedPhraseEnv: args.walletSeedPhraseEnv,
  walletPrivateKey: args.walletPrivateKey,
  walletPrivateKeyEnv: args.walletPrivateKeyEnv,
});

export const buildRemoveFraudulentBlockCliConfig = (args: ParsedArgs) => {
  if (args.blueprintPath === undefined) {
    throw new Error(`Missing required --blueprint <path>.\n${usage}`);
  }
  if (args.deploymentInfoPath === undefined) {
    throw new Error(`Missing required --deployment-info <path>.\n${usage}`);
  }
  if (args.fraudulentHeaderHash === undefined) {
    throw new Error(
      `Missing required --fraudulent-header-hash <hex>.\n${usage}`,
    );
  }
  return {
    blueprintPath: args.blueprintPath,
    deploymentInfoPath: args.deploymentInfoPath,
    ...submitProviderArgs(args),
    fraudCategory: args.fraudCategory,
    fraudulentHeaderHash: args.fraudulentHeaderHash,
    awaitConfirmation: args.awaitConfirmation,
  };
};

export const buildRemoveUnattestedBlockCliConfig = (args: ParsedArgs) => {
  if (args.deploymentInfoPath === undefined) {
    throw new Error(`Missing required --deployment-info <path>.\n${usage}`);
  }
  return {
    deploymentInfoPath: args.deploymentInfoPath,
    ...submitProviderArgs(args),
    awaitConfirmation: args.awaitConfirmation,
  };
};

export const writeJson = (value: unknown): void => {
  process.stdout.write(stringifyJson(value));
};

export const isCliEntrypoint = ({
  moduleUrl,
  argvPath,
}: {
  readonly moduleUrl: string;
  readonly argvPath: string | undefined;
}): boolean => {
  if (argvPath === undefined) {
    return false;
  }
  try {
    return realpathSync(fileURLToPath(moduleUrl)) === realpathSync(argvPath);
  } catch {
    return false;
  }
};
