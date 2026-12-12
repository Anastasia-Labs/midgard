import { Effect } from "effect";

import * as MempoolAcceptDB from "../../src/database/mempool-accept.js";
import type * as Ledger from "../../src/database/utils/ledger.js";
import { NodeConfig } from "../../src/services/config.make-config.js";
import { Database } from "../../src/services/database.js";
import { FollowerWriteFixture } from "../../src/services/follower-write-gate.js";
import type { ProcessedTx } from "../../src/utils.js";

type CrashInput = {
  readonly txIdHex: string;
  readonly txCanonicalCborHex: string;
  readonly spentOutrefHexes: readonly string[];
  readonly produced: readonly {
    readonly txIdHex: string;
    readonly outrefHex: string;
    readonly outputHex: string;
    readonly address: string;
  }[];
};

const rawInput = process.env.ACCEPT_CRASH_INPUT;
if (rawInput === undefined || rawInput === "") {
  throw new Error("ACCEPT_CRASH_INPUT is required");
}
const input = JSON.parse(rawInput) as CrashInput;
const txId = Buffer.from(input.txIdHex, "hex");
const processedTx: ProcessedTx = {
  txId,
  txCbor: Buffer.from(input.txCanonicalCborHex, "hex"),
  spent: input.spentOutrefHexes.map((value) => Buffer.from(value, "hex")),
  produced: input.produced.map(
    (entry): Ledger.Entry => ({
      tx_id: Buffer.from(entry.txIdHex, "hex"),
      outref: Buffer.from(entry.outrefHex, "hex"),
      output: Buffer.from(entry.outputHex, "hex"),
      address: entry.address as Ledger.Entry["address"],
    }),
  ),
};

Effect.runPromise(
  MempoolAcceptDB.acceptTxs([{ tx: processedTx, submitSource: "native" }]).pipe(
    Effect.tap(() =>
      Effect.sync(() => {
        process.stdout.write("accept_committed\n");
      }),
    ),
    Effect.zipRight(Effect.never),
    Effect.provideService(FollowerWriteFixture, true),
    Effect.provide(Database.layer),
    Effect.provide(NodeConfig.layer),
  ),
).catch((error: unknown) => {
  console.error(error);
  process.exitCode = 1;
});
