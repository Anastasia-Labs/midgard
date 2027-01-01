import { createHash } from "node:crypto";
import { setImmediate } from "node:timers/promises";

import { Effect } from "effect";

import type { LandedBlockRow } from "./store.js";

/** Bind the exact verified net delta to its SQL readback. Lengths, counts and
 * order are significant. This digest is local to the running owner. */
export const replayDelta = (
  base: string,
  row: Pick<LandedBlockRow, "headerHash" | "utxosRoot" | "spent" | "produced">,
) =>
  Effect.tryPromise(async () => {
    const hash = createHash("sha256");
    const size = Buffer.allocUnsafe(4);
    const count = (n: number) => {
      size.writeUInt32LE(n);
      hash.update(size);
    };
    const field = (bytes: Buffer) => {
      count(bytes.length);
      hash.update(bytes);
    };
    for (const key of [base, row.headerHash, row.utxosRoot])
      field(Buffer.from(key));
    let items = 0;
    count(row.spent.length);
    for (const key of row.spent) {
      field(key);
      if (++items % 8192 === 0) await setImmediate();
    }
    count(row.produced.length);
    for (const { outref, output } of row.produced) {
      field(outref);
      field(output);
      if (++items % 8192 === 0) await setImmediate();
    }
    return { digest: hash.digest("hex"), produced: row.produced.length };
  });
