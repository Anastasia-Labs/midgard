import { ProviderHttpError, ProviderPayloadError } from "../core/errors.js";
import type { Address, MidgardUtxo } from "../core/index.js";
import { requireAddressQueryUtxos } from "./convenience.js";
import { isObject, parseUtxosResponse } from "./payload.js";
import type { MidgardNodeTransport } from "./transport.js";

export const fetchAddressUtxos = async (
  transport: MidgardNodeTransport,
  requestedAddress: Address,
  endpoint = "/utxos",
): Promise<readonly MidgardUtxo[]> => {
  const seenOutRefs = new Set<string>();
  const seenCursors = new Set<string>();
  const allUtxos: MidgardUtxo[] = [];
  let cursor: string | undefined;

  for (;;) {
    const query: Record<string, string> = {
      address: requestedAddress,
      limit: "100",
      ...(cursor === undefined ? {} : { cursor }),
    };
    const { response, payload } = await transport.requestJson(
      endpoint,
      undefined,
      query,
    );
    if (!response.ok) {
      throw new ProviderHttpError({
        endpoint,
        statusCode: response.status,
        message: "GET /utxos failed",
        detail: JSON.stringify(payload ?? null),
      });
    }
    const page = requireAddressQueryUtxos(
      parseUtxosResponse(
        payload,
        endpoint,
        "GET /utxos response must contain an utxos array",
      ),
      requestedAddress,
      endpoint,
    );
    for (const utxo of page) {
      const key = `${utxo.txHash}#${utxo.outputIndex.toString()}`;
      if (!seenOutRefs.has(key)) {
        seenOutRefs.add(key);
        allUtxos.push(utxo);
      }
    }
    const rawNextCursor = isObject(payload) ? payload.nextCursor : undefined;
    if (
      rawNextCursor !== undefined &&
      rawNextCursor !== null &&
      typeof rawNextCursor !== "string"
    ) {
      throw new ProviderPayloadError(
        endpoint,
        "GET /utxos nextCursor must be a string or null",
        typeof rawNextCursor,
      );
    }
    const nextCursor =
      typeof rawNextCursor === "string" && rawNextCursor.length > 0
        ? rawNextCursor
        : undefined;
    if (nextCursor === undefined) {
      return allUtxos;
    }
    if (seenCursors.has(nextCursor)) {
      throw new ProviderPayloadError(
        endpoint,
        "GET /utxos returned a repeating pagination cursor",
        nextCursor,
      );
    }
    seenCursors.add(nextCursor);
    cursor = nextCursor;
  }
};
