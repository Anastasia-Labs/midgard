import type { CanonicalBlockEvidence } from "./evidence/canonical-block-evidence.js";
import { decodeTransactionMaterial } from "./prepare-double-spend.resolve-double-spend-pair.js";
import type { TransitionTraceReconstruction } from "./transition-trace/reconstruct.transition-trace-reconstruction.js";

export type ReplayFindings = {
  readonly unavailable: Map<string, Error>;
  validated?: ReadonlySet<string>;
};

// The classifier owns a fresh reconstruction per observation. Reuse native
// facts only while its installed catalogue diagnoses that same observation.
// Never slice the block. Producer lookups, cross-event rules, proof openings
// and detection ordinals all require the original lists.
const active = new WeakMap<TransitionTraceReconstruction, ReplayFindings>();

export const diagnoseTransactions = async <T>(
  current: TransitionTraceReconstruction,
  findings: ReplayFindings,
  run: () => Promise<T>,
): Promise<T> => {
  if (!findings.validated && !findings.unavailable.size) return run();
  active.set(current, findings);
  try {
    return await run();
  } finally {
    active.delete(current);
  }
};

export const interruptedExecution = (
  current: TransitionTraceReconstruction,
  holdKey: string,
) => active.get(current)?.unavailable.get(holdKey);

export const transactionVerified = (
  current: TransitionTraceReconstruction,
  txId: string,
) => active.get(current)?.validated?.has(txId) === true;

export function* transactionsForDiagnosis(block: CanonicalBlockEvidence) {
  const known = active.get(block.reconstruction)?.validated;
  for (const entry of block.transactions.entries())
    if (!known?.has(entry[1].nodeTxId)) yield entry;
}

export const decodeForDiagnosis = (block: CanonicalBlockEvidence) =>
  Promise.all(
    Array.from(
      transactionsForDiagnosis(block),
      async ([index, tx]) =>
        [index, await decodeTransactionMaterial(tx)] as const,
    ),
  );
