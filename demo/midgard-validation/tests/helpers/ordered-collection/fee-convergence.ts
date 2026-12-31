import { type CML } from "@lucid-evolution/lucid";

import { type SignedCardanoCollectionCandidate } from "./parameters.js";

export const convergeFee = ({
  minFeeB,
  makeSigned,
  nextFee,
  requestedItemCount,
  label,
}: {
  readonly minFeeB: number;
  readonly makeSigned: (fee: bigint) => {
    readonly transaction: CML.Transaction;
    readonly cborHex: string;
  };
  readonly nextFee: (transaction: CML.Transaction) => bigint;
  readonly requestedItemCount: number;
  readonly label: string;
}): SignedCardanoCollectionCandidate => {
  let fee = BigInt(minFeeB);
  for (let attempt = 0; attempt < 10; attempt += 1) {
    const signed = makeSigned(fee);
    const next = nextFee(signed.transaction);
    if (next === fee) {
      return {
        requestedItemCount,
        cborHex: signed.cborHex,
        signedBytes: signed.cborHex.length / 2,
        fee,
      };
    }
    fee = next;
  }
  throw new Error(
    `${label} candidate ${requestedItemCount.toString()} fee did not converge`,
  );
};
