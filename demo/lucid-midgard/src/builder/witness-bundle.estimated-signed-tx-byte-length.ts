import {
  encodeMidgardNativeTxCanonical,
  type MidgardNativeTxFull,
} from "@al-ft/midgard-core/codec";
import { CML } from "@lucid-evolution/lucid";

import {
  decodeAddrWitnesses,
  encodeAddrWitnesses,
} from "./witness-bundle.decode-import-addr-witnesses.js";
import { dummyWitnessPrivateKey } from "./witness-bundle.normalize-partial-witness-bundle.js";

const ED25519_SIGNATURE_BYTES = 64;

/** Byte length of `tx` once `expectedWitnessCount` keys have signed it. Only
 * lengths matter, so the missing witnesses carry a blank signature. */
export const estimatedSignedTxByteLength = (
  tx: MidgardNativeTxFull,
  expectedWitnessCount: number,
): number => {
  const witnesses = [
    ...decodeAddrWitnesses(tx.witnessSet.addrTxWitsPreimageCbor),
  ];
  if (witnesses.length >= expectedWitnessCount) {
    return encodeMidgardNativeTxCanonical(tx).length;
  }
  for (let index = witnesses.length; index < expectedWitnessCount; index += 1) {
    witnesses.push(
      CML.Vkeywitness.new(
        dummyWitnessPrivateKey(index).to_public(),
        CML.Ed25519Signature.from_raw_bytes(
          new Uint8Array(ED25519_SIGNATURE_BYTES),
        ),
      ),
    );
  }
  return encodeMidgardNativeTxCanonical({
    version: tx.version,
    validity: tx.validity,
    body: tx.body,
    witnessSet: {
      ...tx.witnessSet,
      addrTxWitsPreimageCbor: encodeAddrWitnesses(witnesses),
    },
  }).length;
};
