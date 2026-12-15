import { type MidgardNativeTxFull } from "@al-ft/midgard-core";

import { makeNativeTx } from "./emulator/native-tx.js";
import { buildWidthForcedFixture } from "./field-item-width-illegal-shapes.build-width-forced-fixture.js";

/**
 * A block whose single forced transaction carries `outputCbor` at output 0 and
 * was rejected for `OutputNonCanonical { output_index }`, or accepted when
 * `accepted` is set; the retained DA is reconstructed so the forced leaf, its
 * membership proof and the transaction preimage all come from the committed
 * payload.
 *
 * `transaction` replaces the filler transaction whole. The filler's
 * placeholder address witness is not a decodable item, so the node would
 * reject it as a field-type fault before reading any output; a suite that
 * commits the verdict the node writes supplies a transaction it can classify.
 */
export const buildForcedOutputFixture = async ({
  operatorVkey,
  now,
  outputIndex = 0n,
  accepted = false,
  ...shape
}: {
  readonly operatorVkey: string;
  readonly now: number;
  readonly outputIndex?: bigint;
  /** Commit the leaf as `ForcedTxValid` instead of the rejection. */
  readonly accepted?: boolean;
} & (
  | { readonly outputCbor: Buffer }
  | { readonly transaction: MidgardNativeTxFull }
)) => {
  const nativeTx =
    "transaction" in shape
      ? shape.transaction
      : makeNativeTx({
          spendInputCbors: [],
          fee: 0n,
          referenceByte: "b1",
          outputCbors: [shape.outputCbor],
          witnessByte: "b8",
        });
  return await buildWidthForcedFixture({
    operatorVkey,
    now,
    nativeTx,
    rejectionReason: accepted
      ? null
      : { OutputNonCanonical: { output_index: outputIndex } },
  });
};
