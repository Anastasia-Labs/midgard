import { formatUnknownError } from "@al-ft/midgard-core";

import { buildRemoveFraudulentBlock } from "../remove-fraudulent-block.build-remove-fraudulent-block.js";
import type {
  RemoveFraudulentBlockBuild,
  StateQueueMutationLease,
} from "../remove-fraudulent-block.js";
import {
  type LocallyEvaluatedTransaction,
  workflowTransactionInputOutRefs,
  workflowTransactionReferenceInputOutRefs,
} from "./transaction-boundary.js";

/** A built removal a workflow adapter accepted, with the lease it holds. */
export type AdmittedRemovalTransaction = Readonly<{
  transaction: LocallyEvaluatedTransaction;
  mutationLease?: StateQueueMutationLease;
}>;

/**
 * Runs a workflow adapter's check of a built removal. When the check refuses
 * the transaction, the state-queue mutation lease the build took is failed
 * with the refusal before it is rethrown, so no lease outlives a removal that
 * is never submitted. Otherwise returns the transaction and the lease, which
 * the adapter retains across its submission.
 */
export const admitRemovalTransaction = async (
  built: RemoveFraudulentBlockBuild,
  check: (transaction: LocallyEvaluatedTransaction) => void | Promise<void>,
): Promise<AdmittedRemovalTransaction> => {
  try {
    await check(built.transaction);
  } catch (error) {
    await built.stateQueueMutationLease?.fail(formatUnknownError(error));
    throw error;
  }
  return Object.freeze({
    transaction: built.transaction,
    ...(built.stateQueueMutationLease === null
      ? {}
      : { mutationLease: built.stateQueueMutationLease }),
  });
};

/**
 * Builds a family's block removal and admits it only when it spends the
 * expected queue input and references the family's proof token.
 */
export const captureFamilyRemoval = async ({
  name,
  build,
  nextRemovalOutRef,
  fraudProofOutRef,
}: {
  readonly name: string;
  readonly build: Omit<
    Parameters<typeof buildRemoveFraudulentBlock>[0],
    "fraudProofOutRef" | "requireReferenceScripts"
  >;
  readonly nextRemovalOutRef: string;
  readonly fraudProofOutRef: string;
}): Promise<AdmittedRemovalTransaction> =>
  await admitRemovalTransaction(
    await buildRemoveFraudulentBlock({
      ...build,
      fraudProofOutRef,
      requireReferenceScripts: true,
    }),
    async (built) => {
      if (
        !workflowTransactionInputOutRefs(built.signed).includes(
          nextRemovalOutRef,
        )
      ) {
        throw new Error(
          `${name} removal changed its authenticated queue input`,
        );
      }
      if (
        !workflowTransactionReferenceInputOutRefs(built.signed).includes(
          fraudProofOutRef,
        )
      ) {
        throw new Error(
          `${name} removal did not reference the retained proof token`,
        );
      }
    },
  );
