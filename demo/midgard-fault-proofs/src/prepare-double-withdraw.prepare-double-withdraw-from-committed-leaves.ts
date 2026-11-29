import { mkdir, writeFile } from "node:fs/promises";
import { join } from "node:path";

import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";

import { stringifyJson } from "./json-file.js";
import {
  buildTrieView,
  requireProof,
} from "./prepare-double-spend.resolve-double-spend-pair.js";
import {
  decodeLeaf,
  DOUBLE_WITHDRAW_EVIDENCE_SCHEMA_VERSION,
  type DoubleWithdrawCommittedLeaf,
  DoubleWithdrawRejection,
  hex,
  type PreparedDoubleWithdrawInclusion,
  type PreparedDoubleWithdrawOutput,
  requireSelectedPair,
} from "./prepare-double-withdraw.require-selected-pair.js";
import {
  commitCountedRoot,
  keyValuePhasRootWithCount,
} from "./transition-trace/phas.js";

/** Authenticate the committed set, select a deterministic fault pair, and prove both leaves. */
export const prepareDoubleWithdrawFromCommittedLeaves = async ({
  headerHash,
  committedWithdrawalsRoot,
  withdrawalCount,
  entries,
  firstWithdrawalIdCbor,
  secondWithdrawalIdCbor,
  outputDir,
}: {
  readonly headerHash: string;
  readonly committedWithdrawalsRoot: string;
  readonly withdrawalCount: bigint;
  readonly entries: readonly (readonly [string, string])[];
  readonly firstWithdrawalIdCbor?: string;
  readonly secondWithdrawalIdCbor?: string;
  readonly outputDir?: string;
}): Promise<PreparedDoubleWithdrawOutput> => {
  const normalizedHeaderHash = hex(headerHash, "headerHash", 28);
  const normalizedRoot = hex(
    committedWithdrawalsRoot,
    "committedWithdrawalsRoot",
    32,
  );
  const entriesBytes = entries.map(([key, value], index) => ({
    key: Buffer.from(hex(key, `withdrawals[${index.toString()}].key`), "hex"),
    value: Buffer.from(
      hex(value, `withdrawals[${index.toString()}].value`),
      "hex",
    ),
  }));
  const phas = await keyValuePhasRootWithCount(entriesBytes);
  const countedRoot = await commitCountedRoot({
    domain: SDK.ROOT_DOMAINS.withdrawals,
    phasRoot: phas.root,
    count: phas.count,
  });
  if (countedRoot !== normalizedRoot || phas.count !== withdrawalCount) {
    throw new DoubleWithdrawRejection(
      "withdrawals_root_mismatch",
      `header_root=${normalizedRoot} derived_root=${countedRoot} header_count=${withdrawalCount.toString()} derived_count=${phas.count.toString()}`,
    );
  }
  const leaves = entries.map(decodeLeaf);
  const [firstLeaf, secondLeaf] = requireSelectedPair({
    leaves,
    ...(firstWithdrawalIdCbor === undefined ? {} : { firstWithdrawalIdCbor }),
    ...(secondWithdrawalIdCbor === undefined ? {} : { secondWithdrawalIdCbor }),
  });
  const trie = await buildTrieView(entriesBytes);
  const inclusion = (
    leaf: DoubleWithdrawCommittedLeaf,
  ): PreparedDoubleWithdrawInclusion => ({
    withdrawalIdCbor: leaf.withdrawalIdCbor,
    withdrawalInfoCbor: leaf.withdrawalInfoCbor,
    withdrawalsPhasRoot: phas.root,
    withdrawalMembershipProofCbor: requireProof(
      trie,
      Buffer.from(leaf.withdrawalIdCbor, "hex"),
      `double-withdraw leaf ${leaf.index.toString()}`,
    ),
  });
  const output: PreparedDoubleWithdrawOutput = {
    schemaVersion: DOUBLE_WITHDRAW_EVIDENCE_SCHEMA_VERSION,
    violationId: SDKFraudProof.DOUBLE_WITHDRAW_VIOLATION_ID,
    headerHash: normalizedHeaderHash,
    withdrawalCount: Number(withdrawalCount),
    withdrawalsPhasRoot: phas.root,
    committedWithdrawalsRoot: countedRoot,
    leaves,
    firstLeaf,
    secondLeaf,
    firstInclusion: inclusion(firstLeaf),
    secondInclusion: inclusion(secondLeaf),
    step02State: SDKFraudProof.doubleWithdrawStep02State({
      challengedHeaderHash: normalizedHeaderHash,
      committedWithdrawal: {
        domain: SDK.ROOT_DOMAINS.withdrawals,
        root: countedRoot,
        phas_root: phas.root,
        count: phas.count,
        key: firstLeaf.withdrawalId,
        value: firstLeaf.withdrawalInfo,
        proof: [],
      },
    }),
  };
  if (outputDir === undefined) return output;
  await mkdir(outputDir, { recursive: true });
  const files = {
    firstInclusionPath: join(outputDir, "first-withdrawal-inclusion.json"),
    secondInclusionPath: join(outputDir, "second-withdrawal-inclusion.json"),
    planPath: join(outputDir, "plan.json"),
  };
  await Promise.all([
    writeFile(files.firstInclusionPath, stringifyJson(output.firstInclusion)),
    writeFile(files.secondInclusionPath, stringifyJson(output.secondInclusion)),
    writeFile(
      files.planPath,
      stringifyJson({
        schemaVersion: output.schemaVersion,
        violationId: output.violationId,
        headerHash: output.headerHash,
        withdrawalCount: output.withdrawalCount,
        withdrawalsPhasRoot: output.withdrawalsPhasRoot,
        committedWithdrawalsRoot: output.committedWithdrawalsRoot,
        step02State: output.step02State,
      }),
    ),
  ]);
  return { ...output, files };
};
