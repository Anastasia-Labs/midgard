import { describe, it } from "vitest";

import * as vectors from "./fixtures/ledger-output-proof-replay.vectors.mjs";
import { expectReplayVector } from "./helpers/ledger-output-proof-replay.js";

// Ledger output proofs of outputs with a large chunked datum scalar, whose
// span attaches occur at the bytes and integer stages of the datum
// traversal, and of an empty byte string at each side of a chunk boundary.
// The rows are `DATUM_SCALAR_ROWS` of the replay golden channel (see
// `tests/helpers/ledger-output-proof-replay.ts`).

describe("ledger output proofs with span attaches inside a datum scalar", () => {
  it.each(vectors.DATUM_SCALAR_ROWS)("proves $label", (row) => {
    expectReplayVector(row, "datumScalar");
  });
});
