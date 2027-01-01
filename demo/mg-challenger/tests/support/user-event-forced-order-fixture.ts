/**
 * A forced order's datum payload **and** the §8 carriage vector its mint redeemer
 * supplies, which §8.11 makes one claim: the vector is positional over the
 * payload's non-empty slots and MUST be exhausted exactly, so a payload handed to
 * a fixture without its vector is a payload no tx-order mint would authenticate.
 *
 * `carriage` is deliberately *not* a datum field — §8.7's content addressing is
 * why `TxOrderPayloadV1` carries no carriage identity — so builders project
 * the three fields that are, and this type is the pair they pass around.
 */
export type GenuineUserEventForcedPayload = Readonly<{
  tx_id: string;
  transaction_commitment: string;
  submitted_source: Readonly<{
    compact_cbor: string;
    witness_set_compact_cbor: string;
    field_preimage_lengths_cbor: string;
  }>;
  carriage: readonly unknown[];
}>;
