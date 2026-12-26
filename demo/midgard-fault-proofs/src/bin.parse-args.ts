import {
  type ParsedArgs,
  parseFraudCategory,
  usage,
} from "./bin.parsed-args.js";
import { type ProviderKind } from "./runtime.js";
import { type SubmitInitFraudCategory } from "./submit-init.js";

export const parseArgs = (argv: readonly string[]): ParsedArgs => {
  const [, , command, ...rest] = argv;
  if (command === "--help" || command === "-h") {
    console.log(usage);
    process.exit(0);
  }
  let blueprintPath: string | undefined;
  let deploymentInfoPath: string | undefined;
  let network: string | undefined;
  let provider: ProviderKind | undefined;
  let blockfrostApiUrl: string | undefined;
  let blockfrostKey: string | undefined;
  let kupoUrl: string | undefined;
  let ogmiosUrl: string | undefined;
  let walletSeedPhrase: string | undefined;
  let walletSeedPhraseEnv: string | undefined;
  let walletPrivateKey: string | undefined;
  let walletPrivateKeyEnv: string | undefined;
  let fraudulentHeaderHash: string | undefined;
  let threadOutRef: string | undefined;
  let headerHash: string | undefined;
  let outputDir: string | undefined;
  let daPayloadEnvelopePath: string | undefined;
  let committedHeaderPath: string | undefined;
  let transitionFaultProofPath: string | undefined;
  let transitionL2ReplayPath: string | undefined;
  const referenceInputOutRefs: string[] = [];
  let awaitConfirmation = true;
  let fraudCategory: SubmitInitFraudCategory | undefined;

  for (let index = 0; index < rest.length; index += 1) {
    const arg = rest[index];
    switch (arg) {
      case "--blueprint":
        blueprintPath = rest[++index];
        break;
      case "--deployment-info":
        deploymentInfoPath = rest[++index];
        break;
      case "--network":
        network = rest[++index];
        break;
      case "--provider": {
        const value = rest[++index];
        if (value !== "Blockfrost" && value !== "Kupmios") {
          throw new Error(
            '--provider must be either "Blockfrost" or "Kupmios".',
          );
        }
        provider = value;
        break;
      }
      case "--blockfrost-api-url":
        blockfrostApiUrl = rest[++index];
        break;
      case "--blockfrost-key":
        blockfrostKey = rest[++index];
        break;
      case "--kupo-url":
        kupoUrl = rest[++index];
        break;
      case "--ogmios-url":
        ogmiosUrl = rest[++index];
        break;
      case "--wallet-seed-phrase":
        walletSeedPhrase = rest[++index];
        break;
      case "--wallet-seed-phrase-env":
        walletSeedPhraseEnv = rest[++index];
        break;
      case "--wallet-private-key":
        walletPrivateKey = rest[++index];
        break;
      case "--wallet-private-key-env":
        walletPrivateKeyEnv = rest[++index];
        break;
      case "--fraudulent-header-hash":
        fraudulentHeaderHash = rest[++index];
        break;
      case "--thread-out-ref":
        threadOutRef = rest[++index];
        break;
      case "--header-hash":
        headerHash = rest[++index];
        break;
      case "--output-dir":
        outputDir = rest[++index];
        break;
      case "--da-payload-envelope":
        daPayloadEnvelopePath = rest[++index];
        break;
      case "--committed-header":
        committedHeaderPath = rest[++index];
        break;
      case "--transition-fault-proof":
        transitionFaultProofPath = rest[++index];
        break;
      case "--transition-l2-replay":
        transitionL2ReplayPath = rest[++index];
        break;
      case "--reference-input": {
        const outRef = rest[++index];
        if (outRef === undefined) {
          throw new Error(
            "--reference-input requires a txHash#outputIndex value",
          );
        }
        referenceInputOutRefs.push(outRef);
        break;
      }
      case "--fraud-category":
        fraudCategory = parseFraudCategory(rest[++index]);
        break;
      case "--no-await-confirmation":
        awaitConfirmation = false;
        break;
      case "--help":
      case "-h":
        console.log(usage);
        process.exit(0);
      // process.exit is typed never, but ESLint does not use that fact here.

      // eslint-disable-next-line no-fallthrough
      default:
        throw new Error(`Unknown argument: ${arg}`);
    }
  }

  return {
    command,
    blueprintPath,
    deploymentInfoPath,
    network,
    provider,
    blockfrostApiUrl,
    blockfrostKey,
    kupoUrl,
    ogmiosUrl,
    walletSeedPhrase,
    walletSeedPhraseEnv,
    walletPrivateKey,
    walletPrivateKeyEnv,
    fraudulentHeaderHash,
    threadOutRef,
    headerHash,
    outputDir,
    daPayloadEnvelopePath,
    committedHeaderPath,
    transitionFaultProofPath,
    transitionL2ReplayPath,
    referenceInputOutRefs,
    awaitConfirmation,
    fraudCategory,
  };
};
