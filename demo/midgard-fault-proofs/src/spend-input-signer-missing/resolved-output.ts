import {
  decodeMidgardAddressBytes,
  decodeMidgardLedgerOutputCommitment,
  type MidgardLedgerOutputCommitment,
} from "@al-ft/midgard-core";
import type { EventKey } from "@al-ft/midgard-sdk/core";
import {
  acceptedVerdictSubject,
  forcedVerdictSubject,
  type VerdictSubject,
} from "@al-ft/midgard-sdk/fraud-proof";

import type { CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import { ledgerEntryLeaf } from "../ledger-at.js";
import { scanSignerWitnesses } from "../signer-witness-scan/signer-witness-scan.js";
import type {
  DecodedForcedTransactionEntry,
  DecodedTransactionEntry,
} from "../transition-trace/reconstruct.transition-trace-reconstruction.js";

/**
 * Classifies and scans signers directly from the descriptor's canonical
 * address bytes, matching `SpendInputSignerMissing.hs` (`pcanonicalAddress
 * desc.address`) without decoding the full output CBOR.
 */
export const spendSignerFromAddress = (
  addressBytes: Uint8Array,
  transactionId: string,
  witnesses: Parameters<typeof scanSignerWitnesses>[0]["witnesses"],
) => {
  const { paymentCredential } = decodeMidgardAddressBytes(addressBytes);
  if (paymentCredential.kind !== "PubKey") return undefined;
  const paymentCredentialHex = paymentCredential.hash.toString("hex");
  return {
    paymentCredentialHex,
    ...scanSignerWitnesses({ transactionId, witnesses, paymentCredentialHex }),
  };
};

export type ResolvedSpendInputDescriptor = Readonly<{
  descriptorCbor: Buffer;
  descriptor: MidgardLedgerOutputCommitment;
}>;

/**
 * Derives and validates a prior-ledger entry's commitment descriptor without
 * crashing on non-canonical ledger entries: an output with an undecodable
 * native `script_ref` still produces a canonical descriptor via
 * `ledgerEntryLeaf`, while a genuinely non-canonical ledger entry returns
 * `undefined` so replay skips it instead of misclassifying or crashing.
 */
export const resolveSpendInputDescriptor = ({
  outRef,
  output,
  label,
}: {
  readonly outRef: Buffer;
  readonly output: Buffer;
  readonly label: string;
}): ResolvedSpendInputDescriptor | undefined => {
  try {
    const { leaf: descriptorCbor } = ledgerEntryLeaf({ outRef, output }, label);
    const descriptor = decodeMidgardLedgerOutputCommitment(descriptorCbor);
    // Validate address bytes are canonical Shelley base/enterprise before use.
    decodeMidgardAddressBytes(descriptor.address);
    return { descriptorCbor, descriptor };
  } catch {
    return undefined;
  }
};

/** Inspect every accepted input or the coordinate a forced rejection cites. */
export type SpendInputSignerReplayEvent = Readonly<{
  subject: VerdictSubject;
  eventKey: EventKey;
  transactionCbor: Uint8Array;
  claimedInput?: bigint;
}>;

export const spendInputSignerReplayEvent = (
  tx: DecodedTransactionEntry | DecodedForcedTransactionEntry,
): SpendInputSignerReplayEvent | undefined => {
  if ("txId" in tx)
    return {
      subject: acceptedVerdictSubject(tx.txId),
      eventKey: { L2TransactionEventKey: { tx_id: tx.txId } },
      transactionCbor: tx.fullTransactionCbor,
    };
  const { verdict } = tx.value;
  const reason =
    verdict === "ForcedTxValid" ? null : verdict.ForcedTxInvalid.reason;
  if (
    reason !== null &&
    (typeof reason === "string" || !("SpendInputSignerMissing" in reason))
  )
    return undefined;
  return {
    subject: forcedVerdictSubject({
      transactionId: tx.value.tx_id,
      sourceKey: tx.key,
      rejectionReason: reason,
    }),
    eventKey: { ForcedTransactionEventKey: { tx_order_id: tx.key } },
    transactionCbor: tx.fullTransactionCbor,
    ...(reason === null
      ? {}
      : { claimedInput: reason.SpendInputSignerMissing.input_index }),
  };
};

export const spendInputSignerReplayEvents = (
  block: CanonicalBlockEvidence,
  verified?: (txId: string) => boolean,
): readonly SpendInputSignerReplayEvent[] => {
  const events: SpendInputSignerReplayEvent[] = [];
  for (const tx of block.reconstruction.transactions)
    if (!verified?.(tx.txId)) events.push(spendInputSignerReplayEvent(tx)!);
  for (const tx of block.reconstruction.forcedTransactions) {
    const event = spendInputSignerReplayEvent(tx);
    if (event) events.push(event);
  }
  return Object.freeze(events);
};
