/**
 * `no-reference-input` emulator support: the disputed transaction the
 * four-step chain is driven over.
 *
 * The fault is a committed transaction that names a reference input which
 * never existed — absent from the block's `prev_utxos_root` **and** not
 * produced by any transaction the block committed. Those are two separate
 * non-membership claims, which is why the chain has a step for each:
 *
 *   * step-03 excludes the challenged out-ref (under `encode_midgard_tx_input`
 *     key bytes) from `blocks_prev_utxos_root`;
 *   * step-04 excludes the challenged out-ref's **producing transaction id**
 *     from `blocks_transactions_root`, then finalizes.
 *
 * The disputed subject has one companion transaction, so an honest shape can
 * be built by pointing the subject's reference input at the companion: the
 * challenged producer is then in-block, and step-04 must refuse.
 *
 * Nothing here forces a §8.4 carriage tier. Field 1 is the disputed
 * transaction's own reference-input list, so its §5.1 preimage size is a
 * property of the committed data; a caller that wants tier 2 commits a fat
 * list and `planMidgardFieldCarriageV1` selects `RawUtxo` on its own.
 */
import {
  computeMidgardNativeTxId,
  encodeMidgardFieldPreimage,
  encodeMidgardNativeTxCompact,
  type MidgardNativeTxFull,
} from "@al-ft/midgard-core";
import type * as SDKCore from "@al-ft/midgard-sdk/core";
import * as SDK from "@al-ft/midgard-sdk/fraud-proof";

import { decodingSubjectTransaction } from "./native-script-decoding-emulator.build-decoding-ledger-fixture.js";

/**
 * The producing transaction id of a reference input that never existed. It is
 * deliberately not the disputed transaction's own id and not the companion's,
 * so step-04's exclusion against the block's one-branch transactions trie is a
 * genuine absence rather than an artefact of the fixture.
 */
export const NO_REFERENCE_INPUT_ABSENT_PRODUCER_TX_ID = "aa".repeat(32);

export const noReferenceInputOutRef = (
  txId: string,
  outputIndex: number,
): SDKCore.MidgardTxInput => ({
  tx_id: txId,
  output_index: BigInt(outputIndex),
});

/**
 * The block's second committed transaction. Deterministic in its fee alone, so
 * a caller can compute its id before building the subject transaction that
 * references it — which is exactly what an honest block looks like.
 */
export const noReferenceInputCompanionTx = (fee: bigint): MidgardNativeTxFull =>
  decodingSubjectTransaction({
    spendInputCbors: [
      SDK.encodeMidgardTxInputCanonical(
        noReferenceInputOutRef("c1".repeat(32), 0),
      ),
    ],
    fee,
  });

export const noReferenceInputTxId = (tx: MidgardNativeTxFull): string =>
  computeMidgardNativeTxId(tx).toString("hex");

export type NoReferenceInputFixture = {
  readonly nativeTx: ReturnType<typeof decodingSubjectTransaction>;
  /** The disputed transaction: the one the block committed with a bad field 1. */
  readonly subjectTxId: string;
  /** The block's other committed transaction. */
  readonly companionTxId: string;
  readonly nativeTxCompactCbor: string;
  /** §2.5 field 1, in committed order. */
  readonly referenceInputs: readonly SDKCore.MidgardTxInput[];
  readonly referenceInputItemCbors: readonly Buffer[];
  /** §5.1's envelope over the item bytes — what §8.4 partitions on. */
  readonly fieldPreimage: Buffer;
  readonly badReferenceInputIndex: bigint;
  readonly missingReferenceInput: SDKCore.MidgardTxInput;
  /**
   * Whether the challenged reference input's producing transaction is one the
   * block committed. `true` is an HONEST block: the reference input was
   * produced in-block, so step-04 must refuse.
   */
  readonly missingProducerIsCommitted: boolean;
};

/**
 * Builds the subject transaction naming `buildReferenceInputs(companionTxId)`
 * at §2.5 field 1, and the fields the lifecycle reads about it.
 *
 * `buildReferenceInputs` receives the companion transaction's id so a caller
 * can decide whether the challenged reference input's producer is in-block (an
 * honest commitment) or nowhere (the real fault).
 */
export const buildNoReferenceInputFixture = async ({
  buildReferenceInputs,
  badReferenceInputIndex,
}: {
  readonly buildReferenceInputs: (
    companionTxId: string,
  ) => readonly SDKCore.MidgardTxInput[];
  readonly badReferenceInputIndex: number;
}): Promise<NoReferenceInputFixture> => {
  const companionTx = noReferenceInputCompanionTx(17n);
  const companionTxId = noReferenceInputTxId(companionTx);
  const referenceInputs = buildReferenceInputs(companionTxId);
  const missingReferenceInput = referenceInputs[badReferenceInputIndex];
  if (missingReferenceInput === undefined) {
    throw new Error(
      `badReferenceInputIndex ${badReferenceInputIndex.toString()} is out of bounds for ${referenceInputs.length.toString()} reference inputs`,
    );
  }
  const referenceInputItemCbors = referenceInputs.map((input) =>
    Buffer.from(SDK.encodeMidgardTxInputCanonical(input)),
  );
  const subjectTx = decodingSubjectTransaction({
    spendInputCbors: [
      SDK.encodeMidgardTxInputCanonical(
        noReferenceInputOutRef("d1".repeat(32), 0),
      ),
    ],
    referenceInputCbors: referenceInputItemCbors,
    fee: 13n,
  });
  const subjectTxId = noReferenceInputTxId(subjectTx);
  const subjectCompactCbor = encodeMidgardNativeTxCompact(subjectTx.compact);
  const missingProducerIsCommitted = [subjectTxId, companionTxId].includes(
    missingReferenceInput.tx_id,
  );
  return {
    nativeTx: subjectTx,
    subjectTxId,
    companionTxId,
    nativeTxCompactCbor: subjectCompactCbor.toString("hex"),
    referenceInputs,
    referenceInputItemCbors,
    fieldPreimage: encodeMidgardFieldPreimage(referenceInputItemCbors),
    badReferenceInputIndex: BigInt(badReferenceInputIndex),
    missingReferenceInput,
    missingProducerIsCommitted,
  };
};
