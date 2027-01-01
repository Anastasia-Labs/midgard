import { Proof as MpfProof } from "@aiken-lang/merkle-patricia-forestry";
import {
  computeHash28,
  ledgerEd25519SignatureReady,
} from "@al-ft/midgard-core";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import { Data } from "@lucid-evolution/lucid";

import type { CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import { proofSteps } from "../mpf-proof-steps.js";
import { commitCountedRoot } from "../transition-trace/phas.js";
import { eventKeyFingerprint } from "../transition-trace/reconstruct.transition-trace-reconstruction.js";
import { buildForcedTransactionLeafMembershipProof } from "../transition-trace/witnesses.build-source-membership-proof.js";
import type { CanonicalViolationDetection } from "../workflow/classification.js";
import {
  normalizeWorkflowJson,
  type WorkflowJsonObject,
} from "../workflow/identity.js";
import {
  invalidSignatureEvidenceFromForcedSource,
  invalidSignatureForcedIdentity,
} from "./forced.js";

export const INVALID_SIGNATURE_FORCED_ARTIFACT =
  "midgard-invalid-signature-forced-artifact-v1";
export type InvalidSignatureForcedArtifact = WorkflowJsonObject &
  Readonly<{
    schemaVersion: typeof INVALID_SIGNATURE_FORCED_ARTIFACT;
    headerHash: string;
    forcedSourceCbor: string;
    fullTransactionCbor: string;
  }>;

/** Restarts re-open the retained source, membership, and preimage before acting. */
export const admitInvalidSignatureForcedArtifact = async (value: unknown) => {
  if (typeof value !== "object" || value === null || Array.isArray(value))
    throw new Error("invalidSignature: artifact must be an object");
  const artifact = value as Record<string, unknown>;
  if (
    Object.keys(artifact).sort().join(",") !==
      "forcedSourceCbor,fullTransactionCbor,headerHash,schemaVersion" ||
    artifact.schemaVersion !== INVALID_SIGNATURE_FORCED_ARTIFACT
  )
    throw new Error("invalidSignature: artifact shape changed");
  for (const key of [
    "headerHash",
    "forcedSourceCbor",
    "fullTransactionCbor",
  ] as const)
    if (
      typeof artifact[key] !== "string" ||
      !/^(?:[0-9a-f]{2})+$/u.test(artifact[key])
    )
      throw new Error(`invalidSignature: noncanonical ${key}`);
  const source = Data.from(
    artifact.forcedSourceCbor as string,
    SDKFraudProof.InvalidSignatureForcedSourcePayloadSchema as never,
  ) as {
    header: SDK.Header;
    membership: SDK.ForcedTransactionSourceMembershipProof;
  };
  const { membership, header } = source;
  if (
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
    throw new Error("invalidSignature: artifact source/header changed");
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
    throw new Error("invalidSignature: artifact membership changed");
  await ledgerEd25519SignatureReady();
  const evidence = invalidSignatureEvidenceFromForcedSource({
    key: membership.key,
    value: membership.value,
    fullTransactionCbor: Buffer.from(
      artifact.fullTransactionCbor as string,
      "hex",
    ),
  });
  if (evidence === null)
    throw new Error("invalidSignature: artifact has no contradiction");
  return Object.freeze({
    headerHash: artifact.headerHash as string,
    evidence,
    forcedSource: {
      header,
      membership,
    },
  });
};
export const prepareInvalidSignatureForcedArtifact = async ({
  block,
  selected,
}: Readonly<{
  block: CanonicalBlockEvidence;
  selected: CanonicalViolationDetection;
}>): Promise<InvalidSignatureForcedArtifact> => {
  const forced =
    block.reconstruction.forcedTransactions[Number(selected.position)];
  if (
    forced === undefined ||
    selected.frontier !== "forced" ||
    selected.headerHash !== block.headerHash
  )
    throw new Error("invalid-signature forced classification changed source");
  const eventKey = { ForcedTransactionEventKey: { tx_order_id: forced.key } };
  if (
    selected.subjectEventKeyCbors.length !== 1 ||
    selected.subjectEventKeyCbors[0] !== eventKeyFingerprint(eventKey)
  )
    throw new Error("invalid-signature forced classification changed order");
  const membership = await buildForcedTransactionLeafMembershipProof({
    reconstruction: block.reconstruction,
    eventKey,
  });
  const artifact = normalizeWorkflowJson({
    schemaVersion: INVALID_SIGNATURE_FORCED_ARTIFACT,
    headerHash: block.headerHash,
    forcedSourceCbor: Data.to(
      { header: block.header, membership } as never,
      SDKFraudProof.InvalidSignatureForcedSourcePayloadSchema as never,
    ),
    fullTransactionCbor: Buffer.from(forced.fullTransactionCbor).toString(
      "hex",
    ),
  }) as InvalidSignatureForcedArtifact;
  const { evidence } = await admitInvalidSignatureForcedArtifact(artifact);
  const identity = invalidSignatureForcedIdentity(evidence, selected.position);
  if (
    identity.violationId !== selected.violationId ||
    identity.detectionId !== selected.detectionId
  )
    throw new Error(
      "invalid-signature forced classification changed authenticated evidence",
    );
  return artifact;
};
