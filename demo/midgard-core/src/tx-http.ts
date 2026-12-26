/** Binary transaction envelope accepted by POST /submit and POST /tx/evaluate. */
export const V1_SUBMISSION_MEDIA_TYPE = "application/vnd.midgard.v1+cbor";

/** Limits on the JSON form of POST /tx/evaluate, including local outputs. */
export const MAX_ADDITIONAL_UTXOS = 256;
export const MAX_EVALUATE_JSON_BODY_BYTES = 1_048_576;
