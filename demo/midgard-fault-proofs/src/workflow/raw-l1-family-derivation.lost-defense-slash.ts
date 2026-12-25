/** The bond slash of a removed block's operator by its lost-defense receipt.
 * In a dispute family whose case can be defended, the block's operator can
 * be a defender who lost a thread of the case; its slash by that thread's
 * receipt (operator-directory.ak `SlashOperatorForLostDefense`) then ends
 * its bond, and the block's removal proceeds without a bond slash of its
 * own. That slash stands for the removal's only when it spends the receipt
 * this case's award minted for this operator: the receipt's name binds the
 * case and the defender (validation-case-v1.ak `receipt_token_name`). */
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { CML, coreToTxOutput, toUnit } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  historicalTransactions,
  operatorBondInputs,
  transactionOutputs,
} from "./raw-l1-family-derivation.derive-retained-state-queue-header-observation-from-raw-l1.js";
import {
  type FraudProofRawL1TerminalDefinition,
  mintQuantity,
} from "./raw-l1-family-derivation.state-queue-topology.js";
import type {
  FraudProofRawL1Snapshot,
  FraudProofRawL1SnapshotAuthority,
  FraudProofRawL1Transaction,
  FraudProofRawL1Utxo,
} from "./raw-l1-snapshot.compute-fraud-proof-raw-l1-snapshot-evidence-digest.js";
import { admitFraudProofRawL1Snapshot } from "./raw-l1-snapshot.js";
import { outRefsOf } from "./raw-l1-snapshot.units-touched.js";
import type { VerifiedFraudProofReleaseFinalityPolicy } from "./release-finality-policy.js";

/** One token's complete authenticated L1 history. */
export type FraudProofRawL1HistoryReader = (
  unit: string,
) => Promise<readonly FraudProofRawL1Transaction[]>;

/** A token's history over the authenticated raw L1 view, strictly admitted. */
export const fraudProofRawL1HistoryReader =
  ({
    authority,
    releaseFinality,
    headerHash,
  }: {
    readonly authority: FraudProofRawL1SnapshotAuthority;
    readonly releaseFinality: VerifiedFraudProofReleaseFinalityPolicy;
    readonly headerHash: string;
  }): FraudProofRawL1HistoryReader =>
  async (unit) => {
    const request = {
      hubOraclePolicyId: releaseFinality.hubOraclePolicyId,
      blueprintHash: releaseFinality.blueprintHash,
      finalityPolicyDigest: releaseFinality.policyDigest,
      headerHash,
      scopes: [],
      historyUnits: [unit],
    };
    // The request names no scope, so the snapshot holds the history alone.
    return admitFraudProofRawL1Snapshot({
      value: (await authority.capture(request)).snapshot,
      request,
      releaseFinality,
      observationDepth: "inclusion",
    }).transactions;
  };

/**
 * The case the proof's record closed: a convicted close locks the case's
 * token and its bond marker beside the record (validation-case-v1.ak), so
 * the case id is the one case-policy name in the record's transaction whose
 * bond marker sits beside it. The case token is unique, whatever other cases
 * the block had.
 */
const caseIdOf = ({
  snapshot,
  proofUnit,
  proofOutRef,
  casePolicyId,
}: {
  readonly snapshot: FraudProofRawL1Snapshot;
  readonly proofUnit: string;
  readonly proofOutRef: string;
  readonly casePolicyId: string;
}): string | undefined => {
  const proofTxHash = proofOutRef.split("#")[0];
  const record = historicalTransactions({ snapshot, unit: proofUnit }).find(
    ({ txHash }) => txHash === proofTxHash,
  );
  if (record === undefined) return undefined;
  const names = new Set<string>();
  for (const { output } of transactionOutputs(record))
    for (const unit of Object.keys(coreToTxOutput(output).assets))
      if (unit.startsWith(casePolicyId) && unit !== casePolicyId)
        names.add(unit.slice(56));
  const cases = [...names].filter((name) =>
    names.has(SDKDa.validationCaseBondMarkerName(name)),
  );
  return cases.length === 1 ? cases[0] : undefined;
};

/** Whether `earlier` was included before `later`: in an earlier block, or in
 * the same block when `later` spends or references an output of `earlier`
 * (the raw L1 view orders no transactions within a block). */
const includedBefore = (
  earlier: FraudProofRawL1Transaction,
  later: FraudProofRawL1Transaction,
): boolean => {
  const [a, b] = [earlier, later].map(({ inclusionPoint }) =>
    BigInt(inclusionPoint.blockNo),
  );
  if (a! !== b!) return a! < b!;
  const { spends, reads } = outRefsOf(later);
  return [...spends, ...reads].some((outRef) =>
    outRef.startsWith(`${earlier.txHash}#`),
  );
};

/**
 * The slash of the removed block's operator by the receipt of this case's
 * thread it lost, when the family's cases can be defended and that is how
 * its bond ended: the one transaction of the receipt's history, before the
 * block's removal, that burns the receipt and consumes the operator's bond.
 * `undefined` otherwise.
 */
export const lostDefenseReceiptSlash = async ({
  snapshot,
  definition,
  proofUnit,
  proofOutRef,
  removal,
  operatorCredential,
  activeUnit,
  retiredUnit,
  history,
}: {
  readonly snapshot: FraudProofRawL1Snapshot;
  readonly definition: FraudProofRawL1TerminalDefinition;
  readonly proofUnit: string;
  readonly proofOutRef: string;
  /** The block's removal, which the slash must precede. */
  readonly removal: FraudProofRawL1Transaction;
  readonly operatorCredential: string;
  readonly activeUnit: string;
  readonly retiredUnit: string;
  readonly history: FraudProofRawL1HistoryReader | undefined;
}): Promise<
  | Readonly<{
      transaction: FraudProofRawL1Transaction;
      bondInput: FraudProofRawL1Utxo;
    }>
  | undefined
> => {
  const lostDefense = definition.lostDefense;
  if (lostDefense === undefined || history === undefined) return undefined;
  const caseId = caseIdOf({
    snapshot,
    proofUnit,
    proofOutRef,
    casePolicyId: lostDefense.casePolicyId,
  });
  if (caseId === undefined) return undefined;
  const receiptUnit = toUnit(
    lostDefense.receiptPolicyId,
    Effect.runSync(SDK.hashHexWithBlake2b(caseId + operatorCredential, 32)),
  );
  const slashes = (await history(receiptUnit)).flatMap((transaction) => {
    const body = CML.TransactionBody.from_cbor_hex(transaction.bodyCbor);
    if (
      mintQuantity(body, receiptUnit) !== -1n ||
      !includedBefore(transaction, removal)
    )
      return [];
    const inputs = operatorBondInputs({
      transaction,
      definition,
      activeUnit,
      retiredUnit,
    });
    return inputs.length === 1 ? [{ transaction, bondInput: inputs[0]! }] : [];
  });
  return slashes.length === 1 ? slashes[0] : undefined;
};

/**
 * Whether another prover's lost-defense receipt ended the operator's bond
 * before the block's removal: the last transaction before the removal that
 * consumed the bond burned a receipt, none of it ours. That slash paid its
 * own prover, so no terminal of ours stands. False when the view cannot
 * show it.
 */
export const foreignReceiptSlash = async ({
  snapshot,
  definition,
  proofUnit,
  proofOutRef,
  removal,
  operatorCredential,
  activeUnit,
  retiredUnit,
  history,
}: Parameters<typeof lostDefenseReceiptSlash>[0]): Promise<boolean> => {
  const lostDefense = definition.lostDefense;
  if (lostDefense === undefined || history === undefined) return false;
  const caseId = caseIdOf({
    snapshot,
    proofUnit,
    proofOutRef,
    casePolicyId: lostDefense.casePolicyId,
  });
  if (caseId === undefined) return false;
  const ownReceipt = Effect.runSync(
    SDK.hashHexWithBlake2b(caseId + operatorCredential, 32),
  );
  const ends = new Map(
    [...(await history(activeUnit)), ...(await history(retiredUnit))]
      .filter(
        (transaction) =>
          includedBefore(transaction, removal) &&
          operatorBondInputs({
            transaction,
            definition,
            activeUnit,
            retiredUnit,
          }).length === 1,
      )
      .map((transaction) => [transaction.txHash, transaction] as const),
  );
  const last = [...ends.values()].filter(
    (candidate) =>
      ![...ends.values()].some(
        (later) => later !== candidate && includedBefore(candidate, later),
      ),
  );
  if (last.length !== 1) return false;
  const burned = CML.TransactionBody.from_cbor_hex(last[0]!.bodyCbor)
    .mint()
    ?.get_assets(CML.ScriptHash.from_hex(lostDefense.receiptPolicyId));
  const names = burned?.keys();
  const receipts: string[] = [];
  for (let index = 0; index < (names?.len() ?? 0); index += 1) {
    const name = names!.get(index);
    if (burned!.get(name) === -1n) receipts.push(name.to_hex());
  }
  return receipts.length > 0 && !receipts.includes(ownReceipt);
};
