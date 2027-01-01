import { mkdir, writeFile } from "node:fs/promises";
import { join } from "node:path";

import { DaWireError } from "@al-ft/midgard-core/da-blob";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";

import { stringifyJson } from "./json-file.js";
import { requireProof } from "./prepare-double-spend.resolve-double-spend-pair.js";
import {
  classifyFabricatedWithdrawalFault,
  decodeCommittedWithdrawalLeaf,
  FABRICATED_WITHDRAWAL_EVIDENCE_SCHEMA_VERSION,
  FabricatedWithdrawalRejection,
  hexOf,
  type PreparedFabricatedWithdrawalInclusionJson,
  type PreparedFabricatedWithdrawalOutput,
  type PrepareFabricatedWithdrawalFromCommittedLeavesOptions,
} from "./prepare-fabricated-withdrawal.classify-fabricated-withdrawal-fault.js";
import {
  commitCountedRoot,
  keyValuePhasRootWithCount,
} from "./transition-trace/phas.js";

/**
 * Authenticates the raw committed withdrawal leaves against the header's counted
 * `withdrawals_root` **and** `withdrawal_count`, and decodes every one of them.
 */
export const openCommittedWithdrawalLeaves = async ({
  headerHash,
  committedWithdrawalsRoot,
  withdrawalCount,
  entries,
}: Pick<
  PrepareFabricatedWithdrawalFromCommittedLeavesOptions,
  "headerHash" | "committedWithdrawalsRoot" | "withdrawalCount" | "entries"
>) => {
  const phasEntries = entries.map(([keyHex, valueHex], index) => ({
    key: hexOf(keyHex, `withdrawals[${index.toString()}].key`),
    value: hexOf(valueHex, `withdrawals[${index.toString()}].value`),
  }));
  const phas = await keyValuePhasRootWithCount(phasEntries);
  const countedRoot = await commitCountedRoot({
    domain: SDK.ROOT_DOMAINS.withdrawals,
    phasRoot: phas.root,
    count: phas.count,
  });
  if (
    countedRoot !== committedWithdrawalsRoot.toLowerCase() ||
    phas.count !== withdrawalCount
  ) {
    throw new FabricatedWithdrawalRejection(
      "withdrawals_root_mismatch",
      `header_withdrawals_root=${committedWithdrawalsRoot.toLowerCase()} derived=${countedRoot} header_count=${withdrawalCount.toString()} derived_count=${phas.count.toString()}`,
    );
  }

  const leaves = await Promise.all(
    entries.map(async ([keyHex, valueHex], index) =>
      decodeCommittedWithdrawalLeaf(keyHex, valueHex, index),
    ),
  );
  if (leaves.length === 0) {
    throw new FabricatedWithdrawalRejection(
      "no_committed_withdrawal_leaf",
      `header_hash=${headerHash.toLowerCase()} commits an empty withdrawal source set`,
    );
  }
  return { phas, countedRoot, leaves };
};

/**
 * Core builder: opens the committed leaves, classifies one of them against the
 * authenticated L1 witness, then emits the membership proof, the retained
 * content opening, and the exact step-02 state.
 */
export const prepareFabricatedWithdrawalFromCommittedLeaves = async ({
  headerHash,
  committedWithdrawalsRoot,
  withdrawalCount,
  headerStartTime,
  headerEndTime,
  entries,
  witness,
  committedWithdrawalIdCbor,
  minimumConfirmationDepth,
  outputDir,
  openLeaves = openCommittedWithdrawalLeaves,
}: PrepareFabricatedWithdrawalFromCommittedLeavesOptions & {
  readonly openLeaves?: typeof openCommittedWithdrawalLeaves;
}): Promise<PreparedFabricatedWithdrawalOutput> => {
  const { phas, countedRoot, leaves } = await openLeaves({
    headerHash,
    committedWithdrawalsRoot,
    withdrawalCount,
    entries,
  });
  const challengedLeaf =
    committedWithdrawalIdCbor === undefined
      ? leaves[0]
      : leaves.find(
          (leaf) =>
            leaf.committedWithdrawalIdCbor ===
            committedWithdrawalIdCbor.toLowerCase(),
        );
  if (challengedLeaf === undefined) {
    throw new FabricatedWithdrawalRejection(
      "leaf_not_committed",
      `committed_withdrawal_id=${committedWithdrawalIdCbor?.toLowerCase() ?? ""} is not a committed leaf of header_hash=${headerHash.toLowerCase()} (leaf_count=${leaves.length.toString()})`,
    );
  }

  const classification = await classifyFabricatedWithdrawalFault({
    leaf: challengedLeaf,
    headerStartTime,
    headerEndTime,
    witness,
    ...(minimumConfirmationDepth === undefined
      ? {}
      : { minimumConfirmationDepth }),
  });

  const withdrawalInclusion: PreparedFabricatedWithdrawalInclusionJson = {
    committedWithdrawalIdCbor: challengedLeaf.committedWithdrawalIdCbor,
    committedWithdrawalInfoCbor: challengedLeaf.committedWithdrawalInfoCbor,
    withdrawalsPhasRoot: phas.root,
    withdrawalMembershipProofCbor: await requireProof(
      phas,
      Buffer.from(challengedLeaf.committedWithdrawalIdCbor, "hex"),
      "committed withdrawal leaf",
    ),
  };
  const output: PreparedFabricatedWithdrawalOutput = {
    schemaVersion: FABRICATED_WITHDRAWAL_EVIDENCE_SCHEMA_VERSION,
    violationId: SDKFraudProof.FABRICATED_WITHDRAWAL_VIOLATION_ID,
    fraudCategoryId: SDKFraudProof.FABRICATED_WITHDRAWAL_FRAUD_CATEGORY_ID,
    headerHash: headerHash.toLowerCase(),
    threadTokenAssetName:
      SDKFraudProof.fabricatedWithdrawalThreadTokenAssetName(
        headerHash.toLowerCase(),
      ),
    withdrawalCount: Number(withdrawalCount),
    withdrawalsPhasRoot: phas.root,
    committedWithdrawalsRoot: countedRoot,
    headerStartTime,
    headerEndTime,
    leaves,
    challengedLeaf,
    classification,
    withdrawalInclusion,
    authenticContent: {
      openingCbor: classification.openingCbor,
    },
    step02State: {
      stateQueuePolicyId: classification.stateQueuePolicyId,
      challengedHeaderHash: headerHash.toLowerCase(),
      headerStartTime: headerStartTime.toString(),
      headerEndTime: headerEndTime.toString(),
      committedWithdrawalIdCbor: challengedLeaf.committedWithdrawalIdCbor,
      committedWithdrawalContentHash:
        challengedLeaf.committedWithdrawalContentHash,
    },
  };
  if (outputDir === undefined) {
    return output;
  }
  await mkdir(outputDir, { recursive: true });
  const paths = {
    withdrawalInclusionPath: join(outputDir, "withdrawal-inclusion.json"),
    authenticContentPath: join(outputDir, "authentic-content.json"),
    planPath: join(outputDir, "plan.json"),
  };
  await Promise.all([
    writeFile(
      paths.withdrawalInclusionPath,
      stringifyJson(output.withdrawalInclusion),
    ),
    writeFile(
      paths.authenticContentPath,
      stringifyJson(output.authenticContent),
    ),
    writeFile(
      paths.planPath,
      stringifyJson({
        schemaVersion: output.schemaVersion,
        violationId: output.violationId,
        fraudCategoryId: output.fraudCategoryId,
        headerHash: output.headerHash,
        threadTokenAssetName: output.threadTokenAssetName,
        withdrawalsPhasRoot: output.withdrawalsPhasRoot,
        committedWithdrawalsRoot: output.committedWithdrawalsRoot,
        withdrawalCount: output.withdrawalCount,
        step02State: output.step02State,
      }),
    ),
  ]);
  return { ...output, files: paths };
};

export type FabricatedWithdrawalBlockEvidence = {
  readonly grade: SDKFraudProof.EvidenceGrade;
  readonly provenance: {
    readonly l1: SDKFraudProof.EvidenceProvenance;
    readonly da: SDKFraudProof.EvidenceProvenance;
  };
  readonly headerHash: string;
  readonly payloadEnvelopeSha256: string;
  readonly payloadSha256: string;
  readonly committedWithdrawalsRoot: string;
  readonly withdrawalCount: bigint;
  readonly headerStartTime: bigint;
  readonly headerEndTime: bigint;
  readonly entries: readonly (readonly [string, string])[];
};

/**
 * Extracts the committed `withdrawals` leaves from public retained-DA bytes
 * without requiring the block to be well-formed. Only the payload envelope
 * and canonical blob framing are enforced here; leaf authenticity is
 * what the family adjudicates.
 */
export const fabricatedWithdrawalBlockEvidenceFromVerifiedPayload = async ({
  observation,
  payloadEnvelopeCbor,
  daProvenance,
  minimumConfirmationDepth,
}: {
  readonly observation: SDKFraudProof.AuthenticatedStateQueueHeaderObservation;
  readonly payloadEnvelopeCbor: Uint8Array;
  readonly daProvenance: SDKFraudProof.EvidenceProvenance;
  readonly minimumConfirmationDepth?: number;
}): Promise<FabricatedWithdrawalBlockEvidence> => {
  const admittedObservation =
    await SDKFraudProof.admitAuthenticatedStateQueueHeaderObservation({
      observation,
      ...(minimumConfirmationDepth === undefined
        ? {}
        : { minimumConfirmationDepth }),
    });
  const admittedDa = SDKFraudProof.assertSecurityGradeEvidence(daProvenance);
  if (admittedDa.trustClass !== "public_or_permissionless_da") {
    throw new SDKFraudProof.CanonicalEvidenceRejection(
      "da_evidence_wrong_trust_class",
      `expected=public_or_permissionless_da actual=${admittedDa.trustClass}`,
    );
  }

  let view: SDKDa.DaBlockView;
  let payloadSha256: string;
  try {
    ({ view, payloadSha256 } =
      await SDKDa.decodeDaBlockWithHash(payloadEnvelopeCbor));
  } catch (cause) {
    throw new FabricatedWithdrawalRejection(
      cause instanceof DaWireError
        ? "non_canonical_da_payload"
        : "malformed_da_payload",
      `failed to decode the DA payload: ${String(cause)}`,
    );
  }

  return {
    grade: SDKFraudProof.combineEvidenceGrade([
      admittedObservation.provenance,
      admittedDa,
    ]),
    provenance: { l1: admittedObservation.provenance, da: admittedDa },
    headerHash: admittedObservation.headerHash,
    payloadEnvelopeSha256: payloadSha256,
    payloadSha256,
    committedWithdrawalsRoot: admittedObservation.header.withdrawalsRoot,
    withdrawalCount: admittedObservation.header.withdrawalCount,
    headerStartTime: admittedObservation.header.startTime,
    headerEndTime: admittedObservation.header.endTime,
    entries: view.withdrawals.map(
      ([keyHex, valueHex]) => [keyHex, valueHex] as const,
    ),
  };
};
