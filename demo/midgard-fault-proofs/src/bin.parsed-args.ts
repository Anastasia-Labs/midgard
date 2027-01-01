import { FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER } from "@al-ft/midgard-sdk/core";

import { type ProviderKind } from "./runtime.js";
import { type SubmitInitFraudCategory } from "./submit-init.js";

export type ParsedArgs = {
  readonly command: string | undefined;
  readonly blueprintPath: string | undefined;
  readonly deploymentInfoPath: string | undefined;
  readonly network: string | undefined;
  readonly provider: ProviderKind | undefined;
  readonly blockfrostApiUrl: string | undefined;
  readonly blockfrostKey: string | undefined;
  readonly kupoUrl: string | undefined;
  readonly ogmiosUrl: string | undefined;
  readonly walletSeedPhrase: string | undefined;
  readonly walletSeedPhraseEnv: string | undefined;
  readonly walletPrivateKey: string | undefined;
  readonly walletPrivateKeyEnv: string | undefined;
  readonly fraudulentHeaderHash: string | undefined;
  readonly threadOutRef: string | undefined;
  readonly headerHash: string | undefined;
  readonly outputDir: string | undefined;
  readonly daPayloadEnvelopePath: string | undefined;
  readonly committedHeaderPath: string | undefined;
  readonly transitionFaultProofPath: string | undefined;
  readonly transitionL2ReplayPath: string | undefined;
  readonly referenceInputOutRefs: readonly string[];
  readonly awaitConfirmation: boolean;
  readonly fraudCategory: SubmitInitFraudCategory | undefined;
};

const fraudCategoryUsage = FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER.join("|");

export const usage = `Usage:
  remove-* coordinate state-queue mutation locally and never contact a Midgard node. A non-tail removal that loses a race to a competing commit or merge fails and must be re-run; the watcher's workflow orchestrator retries it until confirmed.
  midgard-fault-proofs workflow-readiness [--fraud-category <${fraudCategoryUsage}>]
  midgard-fault-proofs inspect-contracts --blueprint <path> --deployment-info <path> [--network <Mainnet|Preview|Preprod>]
  midgard-fault-proofs prepare-transition-trace --da-payload-envelope <retained-da-envelope.cbor(.json)> --header-hash <committed 28-byte header hash, hex> --committed-header <the block's state-queue header.cbor(.json)> [--output-dir <dir>]
  midgard-fault-proofs submit-transition-trace-proof --blueprint <path> --deployment-info <path> --thread-out-ref <txHash#outputIndex> --transition-fault-proof <proof.cbor(.json)> [--transition-l2-replay <replay.json>] [--reference-input <txHash#outputIndex> ...] [--network <Mainnet|Preview|Preprod>] [--provider <Blockfrost|Kupmios>] [--wallet-seed-phrase <phrase> | --wallet-seed-phrase-env <envVar> | --wallet-private-key <bech32> | --wallet-private-key-env <envVar>]
  midgard-fault-proofs remove-fraudulent-block --blueprint <path> --deployment-info <path> --fraudulent-header-hash <hex> [--fraud-category <${fraudCategoryUsage}>] [--network <Mainnet|Preview|Preprod>] [--provider <Blockfrost|Kupmios>] [--wallet-seed-phrase <phrase> | --wallet-seed-phrase-env <envVar> | --wallet-private-key <bech32> | --wallet-private-key-env <envVar>]
`;

export const parseFraudCategory = (
  value: string | undefined,
): SubmitInitFraudCategory | undefined => {
  if (value === undefined) {
    return undefined;
  }
  const category = FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER.find(
    (candidate) => candidate === value,
  );
  if (category !== undefined) {
    return category;
  }
  throw new Error(
    `--fraud-category must be one of ${FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER.map((candidate) => `"${candidate}"`).join(", ")}.`,
  );
};
