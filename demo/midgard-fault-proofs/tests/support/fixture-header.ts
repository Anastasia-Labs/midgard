/**
 * The whole payload body of a fixture block, decoded from its DA bytes, for a
 * test that reads or changes a body member readers do not see.
 */
import { unwrapDaPayload } from "@al-ft/midgard-core/da-payload-envelope";
import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";
import * as SDKDa from "@al-ft/midgard-sdk/da";

/** Every member of a fixture block's bytes, for a test that builds a variant of it. */
export const fixturePayload = async (
  payloadEnvelopeCbor: Uint8Array,
): Promise<SDKDa.DaPayload> => {
  const { innerBytes } = await unwrapDaPayload(payloadEnvelopeCbor, {
    maxPayloadBytes: DA_TRANSPORT_LIMITS.maxPayloadBytes,
  });
  return SDKDa.decodeDaPayload(Buffer.from(innerBytes));
};
