import {
  type AcceptedTransactionEvidence,
  acceptedTransactionEvidence,
  type AcceptedTransactionSource,
  type AuthenticatedRawTransaction,
} from "../evidence/accepted-transactions.js";
import {
  buildTrieView,
  requireProof,
} from "../prepare-double-spend.resolve-double-spend-pair.js";

export type AuthenticatedObserversForbiddenRawTransaction =
  AuthenticatedRawTransaction;
export type ObserversForbiddenRawBlockEvidence = AcceptedTransactionEvidence &
  Readonly<{ schemaVersion: "midgard-observers-forbidden-raw-evidence-v1" }>;

export const observersForbiddenFromAcceptedTransactions = (
  accepted: AcceptedTransactionEvidence,
): ObserversForbiddenRawBlockEvidence =>
  Object.freeze({
    schemaVersion: "midgard-observers-forbidden-raw-evidence-v1",
    ...accepted,
  });

export const observersForbiddenRawBlockEvidenceFromVerifiedPayload = async (
  input: AcceptedTransactionSource,
): Promise<ObserversForbiddenRawBlockEvidence> =>
  observersForbiddenFromAcceptedTransactions(
    await acceptedTransactionEvidence(input),
  );

export const observersForbiddenAcceptedMembership = async ({
  block,
  transactionId,
}: {
  readonly block: ObserversForbiddenRawBlockEvidence;
  readonly transactionId: string;
}) =>
  requireProof(
    await buildTrieView(
      block.transactions.map((transaction) => ({
        key: Buffer.from(transaction.nodeTxId, "hex"),
        value: Buffer.from(transaction.l2TransactionSourceCbor, "hex"),
      })),
    ),
    Buffer.from(transactionId, "hex"),
    "observersForbidden accepted transaction",
  );
