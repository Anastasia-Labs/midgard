import {
  computeDaSha256Hash,
  encodeDaConflictEvidenceCbor,
  encodeDaConflictingSignatureHeaderEvidenceCbor,
} from "@al-ft/midgard-core/da-transport";
import * as SDK from "@al-ft/midgard-sdk/da";

import type { CommitteeConfig } from "../config.committee-config.js";
import { parseSignatureWitness } from "../coordinator/witnesses.js";
import type {
  DaPayloadRecord,
  DaSignatureRecord,
  DaStoredConflictEvidenceRecord,
} from "../domain.da-payload-record.js";
import { parseDaSignatureRecord } from "../domain.parse-da-signature-record.js";
import {
  type DaCommitteeValidation,
  verifyDaSignatureWitness,
} from "../signer.js";

export type SignatureRecordValidationArgs = {
  readonly body: Partial<DaSignatureRecord>;
  readonly headerHash: string;
  readonly deploymentFingerprint: string;
  readonly localSignerIndex?: number;
  readonly signerValidation?: DaCommitteeValidation;
  readonly verifiedPayload?: DaPayloadRecord;
  /**
   * Must be the commitment derived from `verifiedPayload` when both are given:
   * equality with it then stands in for rebuilding the commitment from the
   * payload.
   */
  readonly expectedAvailabilityCommitmentCbor?: string;
  readonly expectedAvailabilityCommitmentDigest?: string;
};

/**
 * What fixes the signed availability commitment besides the block itself: the
 * deployment identity and the response geometry. The committee's bond is the
 * pooled DA bond, so the commitment names no bond owner.
 */
export type DaAvailabilityCommitmentAuthority = Readonly<{
  deploymentIdentity: string;
  responseGeometry: Readonly<{
    chunkByteLength: number;
    trancheByteLength: number;
    maxTrancheCount: number;
  }>;
}>;

/** The commitment authority of the configured deployment. */
export const daAvailabilityCommitmentAuthorityFromConfig = (
  config: Pick<
    CommitteeConfig,
    "midgardNodeDeployment" | "availabilityChallenge"
  >,
): DaAvailabilityCommitmentAuthority => ({
  deploymentIdentity: config.midgardNodeDeployment.hubOraclePolicyId,
  responseGeometry: config.availabilityChallenge.responseGeometry,
});

export const classifyDaLocalSigningCommitment = (args: {
  readonly records: readonly DaSignatureRecord[];
  readonly signerIndex: number;
  readonly expectedCommitmentDigest: string;
}): Readonly<{
  existingExact?: DaSignatureRecord;
  conflictingVariants: readonly DaSignatureRecord[];
  maySign: boolean;
}> => {
  const signerVariants = args.records.filter(
    (record) => record.signerIndex === args.signerIndex,
  );
  const existingExact = signerVariants.find(
    (record) =>
      record.availabilityCommitmentDigest === args.expectedCommitmentDigest,
  );
  const conflictingVariants = signerVariants.filter(
    (record) =>
      record.availabilityCommitmentDigest !== args.expectedCommitmentDigest,
  );
  return {
    ...(existingExact === undefined ? {} : { existingExact }),
    conflictingVariants,
    maySign: conflictingVariants.length === 0,
  };
};

const SIGNATURE_CACHE_MAX_ENTRIES = 128;

type DerivedAvailabilityCommitment = Readonly<{
  commitment: SDK.DaAvailabilityCommitment;
  commitmentCbor: string;
  commitmentDigest: string;
}>;

const commitmentCache = new Map<string, DerivedAvailabilityCommitment>();
const payloadCommitmentMatchCache = new Map<string, boolean>();

const lruGet = <T>(cache: Map<string, T>, key: string): T | undefined => {
  const value = cache.get(key);
  if (value !== undefined) {
    cache.delete(key);
    cache.set(key, value);
  }
  return value;
};

const lruSet = <T>(cache: Map<string, T>, key: string, value: T): void => {
  if (cache.has(key)) {
    cache.delete(key);
  } else if (cache.size >= SIGNATURE_CACHE_MAX_ENTRIES) {
    const oldest = cache.keys().next().value;
    if (oldest !== undefined) cache.delete(oldest);
  }
  cache.set(key, value);
};

export const deriveExpectedDaAvailabilityCommitment = (args: {
  readonly authority: DaAvailabilityCommitmentAuthority;
  readonly headerHash: string;
  readonly payloadCbor?: Buffer;
  readonly payloadCborHex?: string;
  readonly payloadSha256?: string;
}): DerivedAvailabilityCommitment => {
  const sha =
    args.payloadSha256 !== undefined && args.payloadSha256.length > 0
      ? args.payloadSha256
      : undefined;
  const cacheKey =
    sha === undefined
      ? undefined
      : `${args.authority.deploymentIdentity}:${args.authority.responseGeometry.chunkByteLength.toString()}:${args.authority.responseGeometry.trancheByteLength.toString()}:${args.authority.responseGeometry.maxTrancheCount.toString()}:${args.headerHash}:${sha}`;
  if (cacheKey !== undefined) {
    const cached = lruGet(commitmentCache, cacheKey);
    if (cached !== undefined) return cached;
  }
  const payloadBytes =
    args.payloadCbor !== undefined && args.payloadCbor.length > 0
      ? args.payloadCbor
      : Buffer.from(args.payloadCborHex ?? "", "hex");
  const commitment = SDK.buildDaAvailabilityCommitment({
    deploymentIdentity: args.authority.deploymentIdentity,
    headerHash: args.headerHash,
    payload: payloadBytes,
    responseGeometry: SDK.availabilityResponseGeometry(
      args.authority.responseGeometry,
    ),
  });
  const commitmentCbor = SDK.encodeDaAvailabilityCommitment(commitment);
  const derived: DerivedAvailabilityCommitment = {
    commitment,
    commitmentCbor,
    commitmentDigest: computeDaSha256Hash(
      Buffer.from(commitmentCbor, "hex"),
    ).toString("hex"),
  };
  if (cacheKey !== undefined && sha !== undefined) {
    lruSet(commitmentCache, cacheKey, derived);
    lruSet(
      payloadCommitmentMatchCache,
      `${args.headerHash}:${sha}:${commitmentCbor}`,
      true,
    );
  }
  return derived;
};

export const buildDaSignatureConflictEvidence = (args: {
  readonly first: DaSignatureRecord;
  readonly second: DaSignatureRecord;
  readonly daVkey: string;
  readonly reporterPeerId: string;
  readonly receivedAt: string;
}):
  | Readonly<{
      record: DaStoredConflictEvidenceRecord;
      gossipCbor: Buffer;
    }>
  | undefined => {
  const first = parseDaSignatureRecord(args.first);
  const second = parseDaSignatureRecord(args.second);
  if (
    first.deploymentFingerprint !== second.deploymentFingerprint ||
    first.signerIndex !== second.signerIndex
  ) {
    throw new Error(
      "DA signature conflict evidence requires one deployment and signer",
    );
  }
  // Equivocation is one header with two commitments. Signatures over sibling
  // headers are truthful and never conflict.
  if (
    first.headerHash !== second.headerHash ||
    first.availabilityCommitmentDigest === second.availabilityCommitmentDigest
  ) {
    return undefined;
  }
  const firstIdentity = `${first.headerHash}${first.availabilityCommitmentDigest}`;
  const secondIdentity = `${second.headerHash}${second.availabilityCommitmentDigest}`;
  const [lower, upper] =
    firstIdentity.localeCompare(secondIdentity) < 0
      ? [first, second]
      : [second, first];
  const compactEvidence = encodeDaConflictingSignatureHeaderEvidenceCbor({
    signerIndex: lower.signerIndex,
    daVkey: Buffer.from(args.daVkey, "hex"),
    lowerHeaderHash: Buffer.from(lower.headerHash, "hex"),
    lowerCommitmentCbor: Buffer.from(lower.availabilityCommitmentCbor, "hex"),
    lowerHeaderWitness: Buffer.from(lower.signatureWitness, "hex"),
    upperHeaderHash: Buffer.from(upper.headerHash, "hex"),
    upperCommitmentCbor: Buffer.from(upper.availabilityCommitmentCbor, "hex"),
    upperHeaderWitness: Buffer.from(upper.signatureWitness, "hex"),
  });
  const evidenceHash = computeDaSha256Hash(compactEvidence);
  const record: DaStoredConflictEvidenceRecord = {
    conflictSchemaVersion: 1,
    deploymentFingerprint: lower.deploymentFingerprint,
    headerHash: lower.headerHash,
    commitmentDigest: lower.availabilityCommitmentDigest,
    conflictingHeaderHash: upper.headerHash,
    conflictingCommitmentDigest: upper.availabilityCommitmentDigest,
    signerIndex: lower.signerIndex,
    evidenceKind: "equivocation",
    evidenceHash: evidenceHash.toString("hex"),
    compactEvidenceCborHex: compactEvidence.toString("hex"),
    reporterPeerId: args.reporterPeerId,
    receivedAt: args.receivedAt,
  };
  return {
    record,
    gossipCbor: encodeDaConflictEvidenceCbor({
      deploymentFingerprint: Buffer.from(lower.deploymentFingerprint, "hex"),
      headerHash: Buffer.from(lower.headerHash, "hex"),
      evidenceKind: "equivocation",
      evidenceHash,
      compactEvidence,
    }),
  };
};

export const validateDaSignatureRecord = ({
  body,
  headerHash,
  deploymentFingerprint,
  localSignerIndex,
  signerValidation,
  verifiedPayload,
  expectedAvailabilityCommitmentCbor,
  expectedAvailabilityCommitmentDigest,
}: SignatureRecordValidationArgs): string | undefined => {
  let record: ReturnType<typeof parseDaSignatureRecord>;
  try {
    record = parseDaSignatureRecord(body);
  } catch {
    return "invalid signature record";
  }
  if (
    record.headerHash !== headerHash ||
    record.deploymentFingerprint !== deploymentFingerprint
  ) {
    return "invalid signature record";
  }
  const availabilityCommitment = SDK.parseDaAvailabilityCommitmentCbor(
    record.availabilityCommitmentCbor,
  );
  const signerIndex = record.signerIndex;
  const validation = record.validation;
  if (validation.headerHash !== headerHash || validation.rootsMatch !== true) {
    return "signature validation summary does not match header";
  }
  let parsedWitness: ReturnType<typeof parseSignatureWitness>;
  try {
    parsedWitness = parseSignatureWitness(record.signatureWitness);
  } catch {
    return "invalid signature witness";
  }
  if (parsedWitness.signerIndex !== signerIndex) {
    return "signature witness signer index does not match record";
  }
  if (verifiedPayload !== undefined) {
    if (verifiedPayload.validationStatus !== "verified") {
      return "local payload is not verified";
    }
    if (verifiedPayload.payloadSha256 !== record.payloadHash) {
      return "signature payload hash does not match local verified payload";
    }
  }
  if (
    (expectedAvailabilityCommitmentCbor === undefined) !==
    (expectedAvailabilityCommitmentDigest === undefined)
  ) {
    return "expected availability commitment authority is incomplete";
  }
  if (expectedAvailabilityCommitmentCbor !== undefined) {
    if (
      record.availabilityCommitmentCbor !==
        expectedAvailabilityCommitmentCbor ||
      record.availabilityCommitmentDigest !==
        expectedAvailabilityCommitmentDigest
    ) {
      return "signature availability commitment does not match authenticated release parameters";
    }
  } else if (verifiedPayload !== undefined) {
    const matchKey =
      verifiedPayload.payloadSha256.length > 0
        ? `${verifiedPayload.headerHash}:${verifiedPayload.payloadSha256}:${record.availabilityCommitmentCbor}`
        : undefined;
    let matches =
      matchKey === undefined
        ? undefined
        : lruGet(payloadCommitmentMatchCache, matchKey);
    if (matches === undefined) {
      matches = SDK.verifyDaAvailabilityPayloadCommitment({
        commitment: availabilityCommitment,
        payload:
          verifiedPayload.payloadCbor !== undefined &&
          verifiedPayload.payloadCbor.length > 0
            ? verifiedPayload.payloadCbor
            : Buffer.from(verifiedPayload.payloadCborHex, "hex"),
      });
      if (matchKey !== undefined) {
        lruSet(payloadCommitmentMatchCache, matchKey, matches);
      }
    }
    if (!matches) {
      return "signature availability commitment does not match local verified payload";
    }
  }
  if (signerValidation === undefined) {
    return signerIndex === localSignerIndex
      ? undefined
      : "peer signatures require committee validation";
  }
  if (record.committeeSignersHash !== signerValidation.committeeSignersHash) {
    return "signature committee hash does not match this deployment";
  }
  if (signerIndex >= signerValidation.committeeKeys.length) {
    return "signature signer index is outside the DA committee";
  }
  const publicKeyHex = signerValidation.committeeKeys[signerIndex]!;
  return verifyDaSignatureWitness({
    publicKeyHex,
    availabilityCommitment,
    witnessHex: record.signatureWitness,
  })
    ? undefined
    : "signature witness verification failed";
};
