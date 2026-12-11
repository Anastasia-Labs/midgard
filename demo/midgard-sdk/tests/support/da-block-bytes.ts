/**
 * The DA bytes of a block that tests hand to readers, built from what a block
 * is made of: its header and its entries. Every derived member of today's
 * payload body is derived here, so a test states only the block.
 */
import { deriveMidgardNativeTxFaultEvidenceMaterial } from "@al-ft/midgard-core/codec";
import { wrapDaPayload } from "@al-ft/midgard-core/da-payload-envelope";
import { aikenSerialisedPlutusDataCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import { type Header, L2TransactionSource } from "@al-ft/midgard-sdk/core";
import {
  DA_PAYLOAD_VERSION,
  type DaPayloadEntry,
  encodeDaPayload,
} from "@al-ft/midgard-sdk/da";
import { stateQueueHeaderHash } from "@al-ft/midgard-sdk/state-queue";
import { Data } from "@lucid-evolution/lucid";

/** A keyed entry: its key and its value, in hex. */
export type DaBlockEntry = readonly [key: string, value: string];

/** An ordinary transaction: its id and its full canonical bytes, in hex. */
export type DaBlockTransaction = Readonly<{ id: string; tx: string }>;

/** A forced transaction: its order key, its committed value and its bytes. */
export type DaBlockForcedTransaction = Readonly<{
  key: string;
  value: string;
  tx: string;
}>;

/** A block, as a test states it. Each list keeps the order it is given. */
export type DaBlock = Readonly<{
  header: Header;
  transactions?: readonly DaBlockTransaction[];
  withdrawals?: readonly DaBlockEntry[];
  deposits?: readonly DaBlockEntry[];
  forcedTransactions?: readonly DaBlockForcedTransaction[];
  transitionTrace?: readonly DaBlockEntry[];
  eventToStep?: readonly DaBlockEntry[];
  /**
   * The block's validation-trace members, carried into the body as given.
   * The member exists only because today's body carries them; unit S1
   * deletes it when the body stops carrying them.
   */
  validationTraces?: readonly DaBlockEntry[];
}>;

/** How the payload is wrapped; the identity envelope unless a test says. */
export type DaBlockWrap = Readonly<{
  mode: "identity" | "zstd";
  zstdLevel?: number;
}>;

/**
 * The transactions-root leaf of `tx`, derived from its bytes as a reader
 * derives it. It decodes only the outer envelope, so a transaction whose
 * inner fields break the consensus profile still has a leaf.
 */
export const daBlockTransactionLeaf = (tx: string): string => {
  const material = deriveMidgardNativeTxFaultEvidenceMaterial(
    Buffer.from(tx, "hex"),
  );
  return aikenSerialisedPlutusDataCbor(
    Data.to(
      {
        tx_id: material.transactionId.toString("hex"),
        source: {
          compact_cbor: material.proofSource.compactCbor.toString("hex"),
          witness_set_compact_cbor:
            material.proofSource.witnessSetCompactCbor.toString("hex"),
          field_preimage_lengths_cbor:
            material.proofSource.fieldPreimageLengthsCbor.toString("hex"),
        },
      },
      L2TransactionSource,
    ),
  );
};

const entries = (list: readonly DaBlockEntry[] = []): DaPayloadEntry[] =>
  list.map(([key, value]) => [key, value]);

/**
 * The payload bytes inside the envelope. The body's header hash is the
 * header's, each transaction leaf is derived from its bytes, and the body's
 * counts are the header's except the validation-trace count, which is the
 * number of trace members given, whatever the header claims.
 */
export const encodeDaBlock = (block: DaBlock): Buffer => {
  const { header } = block;
  const transactions = block.transactions ?? [];
  const forced = block.forcedTransactions ?? [];
  const validationTraces = block.validationTraces ?? [];
  return encodeDaPayload({
    version: DA_PAYLOAD_VERSION,
    block_body: {
      header_hash: stateQueueHeaderHash(header),
      header,
      withdrawals: entries(block.withdrawals),
      forced_transactions: forced.map(({ key, value }) => [key, value]),
      transactions: transactions.map(({ id, tx }) => [
        id,
        daBlockTransactionLeaf(tx),
      ]),
      transaction_preimages: transactions.map(({ id, tx }) => [id, tx]),
      forced_transaction_preimages: forced.map(({ key, tx }) => [key, tx]),
      deposits: entries(block.deposits),
      transition_trace: entries(block.transitionTrace),
      event_to_step: entries(block.eventToStep),
      validation_traces: entries(validationTraces),
      validation_trace_witnesses: [],
      counts: {
        withdrawalCount: header.withdrawalCount,
        forcedTransactionCount: header.forcedTransactionCount,
        l2TransactionCount: header.l2TransactionCount,
        depositCount: header.depositCount,
        totalEventCount: header.totalEventCount,
        transitionStepCount: header.transitionStepCount,
        validationTraceCount: BigInt(validationTraces.length),
      },
    },
  });
};

/** The block's envelope, the bytes a DA source serves for it. */
export const daBlockEnvelope = (
  block: DaBlock,
  wrap: DaBlockWrap = { mode: "identity" },
): Promise<Buffer> => wrapDaPayload(encodeDaBlock(block), wrap);
