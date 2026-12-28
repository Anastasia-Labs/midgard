import { Proof as MpfProof } from "@aiken-lang/merkle-patricia-forestry";
import { computeHash28 } from "@al-ft/midgard-core";
import * as SDK from "@al-ft/midgard-sdk/core";
import { proofThreadDirectionOfForcedLeaf } from "@al-ft/midgard-sdk/fraud-proof";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import { Data } from "@lucid-evolution/lucid";

import type { CanonicalBlockEvidence } from "./evidence/canonical-block-evidence.js";
import {
  detectMinFeeForcedReplay,
  prepareMinFeeForcedPlan,
} from "./min-fee-forced.js";
import { proofSteps } from "./mpf-proof-steps.js";
import { commitCountedRoot } from "./transition-trace/phas.js";
import {
  normalizeWorkflowJson,
  type WorkflowJsonObject,
} from "./workflow/identity.js";

export const MIN_FEE_FORCED_ARTIFACT = "midgard-min-fee-forced-artifact-v1";
export type MinFeeForcedArtifact = WorkflowJsonObject &
  Readonly<{
    schemaVersion: typeof MIN_FEE_FORCED_ARTIFACT;
    headerHash: string;
    minFeeA: string;
    minFeeB: string;
    forcedSourceCbor: string;
    fullTransactionCbor: string;
    detectionId: string;
    forcedIndex: number;
  }>;

/** Restarts re-open the retained source, membership, and preimage before acting. */
export const admitMinFeeForcedArtifact = async (
  value: unknown,
): Promise<Awaited<ReturnType<typeof prepareMinFeeForcedPlan>>> => {
  if (typeof value !== "object" || value === null || Array.isArray(value))
    throw new Error("minFee: artifact must be an object");
  const artifact = value as Record<string, unknown>;
  if (
    Object.keys(artifact).sort().join(",") !==
      "detectionId,forcedIndex,forcedSourceCbor,fullTransactionCbor,headerHash,minFeeA,minFeeB,schemaVersion" ||
    typeof artifact.minFeeA !== "string" ||
    !/^(0|[1-9][0-9]*)$/u.test(artifact.minFeeA) ||
    typeof artifact.minFeeB !== "string" ||
    !/^(0|[1-9][0-9]*)$/u.test(artifact.minFeeB) ||
    artifact.schemaVersion !== MIN_FEE_FORCED_ARTIFACT
  )
    throw new Error("minFee: artifact shape changed");
  for (const key of [
    "headerHash",
    "forcedSourceCbor",
    "fullTransactionCbor",
  ] as const)
    if (
      typeof artifact[key] !== "string" ||
      !/^(?:[0-9a-f]{2})+$/u.test(artifact[key])
    )
      throw new Error(`minFee: noncanonical ${key}`);
  if (
    !Number.isSafeInteger(artifact.forcedIndex) ||
    Number(artifact.forcedIndex) < 0
  )
    throw new Error("minFee: invalid forced index");
  const source = Data.from(
    artifact.forcedSourceCbor as string,
    SDKFraudProof.MinFeeForcedSourcePayloadSchema as never,
  ) as {
    header: SDK.Header;
    membership: SDK.ForcedTransactionSourceMembershipProof;
  };
  if (
    Data.to(
      source as never,
      SDKFraudProof.MinFeeForcedSourcePayloadSchema as never,
    ) !== artifact.forcedSourceCbor
  )
    throw new Error("minFee: noncanonical forced source");
  const { membership, header } = source;
  if (
    proofThreadDirectionOfForcedLeaf(source.membership.value) !== 1n ||
    header.protocolVersion !== 1n ||
    membership.domain !== SDK.ROOT_DOMAINS.forcedTransactionsV1 ||
    membership.root !== header.forcedTransactionsRoot ||
    membership.count !== header.forcedTransactionCount ||
    (await commitCountedRoot({
      domain: membership.domain,
      phasRoot: membership.phas_root,
      count: membership.count,
    })) !== membership.root ||
    computeHash28(SDK.encodeHeaderCbor(header)).toString("hex") !==
      artifact.headerHash
  )
    throw new Error("minFee: artifact source/header changed");
  const proof = proofSteps(membership.proof);
  const opened = MpfProof.fromJSON(
    Buffer.from(Data.to(membership.key, SDK.OutputReference), "hex"),
    Buffer.from(
      Data.to(
        membership.value as never,
        SDK.ForcedInclusionTxV1Schema as never,
      ),
      "hex",
    ),
    proof,
  ).verify(true);
  if (opened?.toString("hex") !== membership.phas_root)
    throw new Error("minFee: artifact membership changed");
  const detection = detectMinFeeForcedReplay({
    headerHash: artifact.headerHash,
    observation: {
      protocolFees: {
        minFeeA: BigInt(artifact.minFeeA),
        minFeeB: BigInt(artifact.minFeeB),
      },
    },
    header,
    reconstruction: {
      forcedTransactions: [
        {
          key: membership.key,
          value: membership.value,
          fullTransactionCbor: Buffer.from(
            artifact.fullTransactionCbor as string,
            "hex",
          ),
        },
      ],
    },
  } as unknown as CanonicalBlockEvidence)[0];
  if (detection === undefined)
    throw new Error("minFee: artifact has no contradiction");
  const detectionId =
    `min-fee:forced:${String(artifact.forcedIndex)}:${membership.value.tx_id}` as const;
  if (artifact.detectionId !== detectionId)
    throw new Error("minFee: detection identity changed");
  return Object.freeze({
    ...detection,
    detectionId,
    forcedIndex: Number(artifact.forcedIndex),
    position: BigInt(Number(artifact.forcedIndex)),
    forcedSource: {
      header,
      membership,
    },
  });
};
export const prepareMinFeeForcedArtifact = async ({
  block,
  detectionId,
}: Readonly<{
  block: CanonicalBlockEvidence;
  detectionId?: string;
}>): Promise<MinFeeForcedArtifact> => {
  const prepared = await prepareMinFeeForcedPlan({ block, detectionId });
  const forced = block.reconstruction.forcedTransactions.find(
    (entry) =>
      Data.to(entry.key, SDK.OutputReference) ===
      Data.to(prepared.forcedSource.membership.key, SDK.OutputReference),
  );
  if (forced === undefined)
    throw new Error("minFee: retained forced source absent");
  const artifact = normalizeWorkflowJson({
    schemaVersion: MIN_FEE_FORCED_ARTIFACT,
    detectionId: prepared.detectionId,
    forcedIndex: prepared.forcedIndex,
    headerHash: prepared.headerHash,
    minFeeA: prepared.evidence.state.min_fee_a.toString(),
    minFeeB: prepared.evidence.state.min_fee_b.toString(),
    forcedSourceCbor: Data.to(
      prepared.forcedSource as never,
      SDKFraudProof.MinFeeForcedSourcePayloadSchema as never,
    ),
    fullTransactionCbor: Buffer.from(forced.fullTransactionCbor).toString(
      "hex",
    ),
  }) as MinFeeForcedArtifact;
  await admitMinFeeForcedArtifact(artifact);
  return artifact;
};
