import { aikenSerialisedPlutusDataCborPreservingMapOrder } from "@al-ft/midgard-core/plutus-data-cbor";
import { blake2b } from "@noble/hashes/blake2.js";

/** The chain's signed message (`withdrawal_signature_is_valid_v1`):
 * `blake2b_256("MidgardWithdrawalV1" ++ cbor.serialise(body))`. */
export const chainMessage = (bodyCbor: string): Uint8Array =>
  blake2b(
    Buffer.concat([
      Buffer.from("MidgardWithdrawalV1", "utf8"),
      Buffer.from(
        aikenSerialisedPlutusDataCborPreservingMapOrder(bodyCbor),
        "hex",
      ),
    ]),
    { dkLen: 32 },
  );
