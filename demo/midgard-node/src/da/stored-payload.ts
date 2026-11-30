import { unwrapDaPayload } from "@al-ft/midgard-core/da-payload-envelope";
import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";
import * as SDK from "@al-ft/midgard-sdk/da";

/** Decodes a stored DA payload envelope. */
export const decodeStoredPayload = ({
  payloadCbor,
}: {
  readonly payloadCbor: Buffer;
  readonly schemaVersion?: number;
}): Promise<SDK.DaPayload> =>
  unwrapDaPayload(payloadCbor, {
    maxPayloadBytes: DA_TRANSPORT_LIMITS.maxPayloadBytes,
  }).then((unwrapped) => SDK.decodeDaPayload(unwrapped.innerBytes));
