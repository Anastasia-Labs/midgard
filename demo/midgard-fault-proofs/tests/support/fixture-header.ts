/**
 * The L1 header of a fixture block. A fixture builds its block's header and
 * its DA bytes together and has no state-queue node, so a test reads the
 * header it built back from the bytes and hands it to readers as the header
 * from L1.
 */
import { unwrapDaPayload } from "@al-ft/midgard-core/da-payload-envelope";
import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";
import type * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";

import { reconstructDaPayload } from "../../src/transition-trace/reconstruct.reconstruct-da-payload.js";
import type {
  ReconstructDaPayloadOptions,
  TransitionTraceReconstruction,
} from "../../src/transition-trace/reconstruct.transition-trace-reconstruction.js";

/** Every member of a fixture block's bytes, for a test that builds a variant of it. */
export const fixturePayload = async (
  payloadEnvelopeCbor: Uint8Array,
): Promise<SDKDa.DaPayload> => {
  const { innerBytes } = await unwrapDaPayload(payloadEnvelopeCbor, {
    maxPayloadBytes: DA_TRANSPORT_LIMITS.maxPayloadBytes,
  });
  return SDKDa.decodeDaPayload(Buffer.from(innerBytes));
};

export const fixtureHeader = async (
  payloadEnvelopeCbor: Uint8Array,
): Promise<SDK.Header> =>
  (await fixturePayload(payloadEnvelopeCbor)).block_body.header;

/** `reconstructDaPayload` over a fixture block, with its header as the L1 header. */
export const reconstructFixture = async (
  options: Omit<ReconstructDaPayloadOptions, "committedHeader">,
): Promise<TransitionTraceReconstruction> =>
  await reconstructDaPayload({
    ...options,
    committedHeader: await fixtureHeader(options.payloadEnvelopeCbor),
  });
