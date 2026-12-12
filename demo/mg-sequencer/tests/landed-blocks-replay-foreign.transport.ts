import { Effect } from "effect";
import { vi } from "vitest";

import * as Reader from "../src/da/da-thread.fetch.js";
import {
  type DaCopy,
  envelope,
} from "./landed-blocks-replay-foreign.availability.js";

/** An in-memory source whose candidate copies still go through the worker's
 * real commitment verifier. */
export const serveBytes = (
  serve: (index: number) => Promise<Buffer | undefined>,
  peers: number,
) => {
  const requests: number[] = [];
  const fetch = Reader.createDaCommitteeFetch({
    fetchPayloadByHeaderHash: async (_, options) => {
      for (let i = 0; i < peers; i++) {
        requests.push(i);
        const bytes = await serve(i);
        if (bytes === undefined || !(await options?.verifyPayload?.(bytes))?.ok)
          continue;
        return {
          ok: true,
          sourceId: "test",
          sourcePeerId: String(i),
          payloadEnvelopeCbor: bytes,
          attempts: [],
          provenance: {
            trustClass: "public_or_permissionless_da",
            sourceId: "test",
            grade: "security",
          },
        };
      }
      return { ok: false, sourceId: "test", attempts: [] };
    },
  });
  const get = vi
    .spyOn(Reader, "fetchFromCommittee")
    .mockImplementation((request) => Effect.tryPromise(() => fetch(request)));
  return { requests, get };
};

export const serveDa = (
  serve: (index: number) => DaCopy | undefined,
  peers = 1,
) =>
  serveBytes(async (index) => {
    const copy = serve(index);
    return copy === undefined ? undefined : envelope(copy);
  }, peers).requests;
