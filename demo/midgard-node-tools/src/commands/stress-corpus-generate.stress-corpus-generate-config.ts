import { execFile } from "node:child_process";
import { promisify } from "node:util";

import type { Network } from "@lucid-evolution/lucid";

import { type AssembleCorpusResult } from "./stress-corpus/assemble.js";
import { type StressCorpusPlan } from "./stress-corpus/plan.js";
import { type VerifyStressCorpusRebuildSampleResult } from "./stress-corpus/verify.parse-stress-corpus-wallet-set-identity.js";
import { type StressCorpusWalletSetIdentity } from "./stress-corpus/wallet-set-identity.js";

export const execFileAsync = promisify(execFile);

export type StressCorpusFundingSource = "existing" | "fanout";

export type StressCorpusGenerateConfig = {
  readonly targetRateTps: number;
  readonly durationMs: number;
  readonly warmupCount: number;
  readonly cooldownCount: number;
  readonly walletCount?: number;
  readonly safetyFactor: number;
  readonly amountLovelace: bigint;
  readonly minFeeA: bigint;
  readonly minFeeB: bigint;
  readonly maxSubmitTxCborBytes: number;
  readonly assumedAcceptanceLatencyMs: number;
  readonly walletsDir: string;
  readonly outDir: string;
  readonly workers: number;
  readonly slices: number;
  readonly sliceWalletCounts?: readonly number[];
  readonly corpusSliceIdPrefix: string;
  readonly fundingSource: StressCorpusFundingSource;
  readonly network: Network;
  readonly rebuildSampleRate: number;
  readonly yes: boolean;
};

export type StressCorpusGenerateResult = {
  readonly schemaVersion: "midgard-stress-corpus-generation-v1";
  readonly outDir: string;
  readonly corpusPath: string;
  readonly indexPath: string;
  readonly manifestPath: string;
  readonly plan: StressCorpusPlan;
  readonly walletSetIdentity: StressCorpusWalletSetIdentity;
  readonly assembled: AssembleCorpusResult;
  readonly verified: {
    readonly rowCount: number;
    readonly chainCount: number;
    readonly corpusSha256: string;
    readonly indexSha256: string;
    readonly rebuildSample: VerifyStressCorpusRebuildSampleResult;
    readonly walletSetIdentity: StressCorpusWalletSetIdentity;
    readonly verificationArtifact: {
      readonly path: string;
      readonly sha256: string;
    };
  };
};

type SerializedStressCorpusPlan = Omit<
  StressCorpusPlan,
  | "amountLovelace"
  | "estimatedFeePerTxLovelace"
  | "perWalletFundingLovelace"
  | "totalFundingLovelace"
  | "estimatedCorpusBytes"
> & {
  readonly amountLovelace: string;
  readonly estimatedFeePerTxLovelace: string;
  readonly perWalletFundingLovelace: string;
  readonly totalFundingLovelace: string;
  readonly estimatedCorpusBytes: string;
};

export type StressCorpusGenerationArtifact = Omit<
  StressCorpusGenerateResult,
  "plan"
> & {
  readonly plan: SerializedStressCorpusPlan;
};
