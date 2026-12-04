import { randomBytes } from "node:crypto";

import { InMemoryDaBackend } from "@al-ft/midgard-da";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Effect, Either, Logger } from "effect";
import { afterEach, describe, expect, it } from "vitest";

import { setSequencerDaPublisherOverride } from "../src/da/da-backend.js";
import { NodeConfig } from "../src/services/config.make-config.js";
import { Lucid } from "../src/services/lucid.js";
import {
  DA_FRAME_REFUSAL_MESSAGE,
  makePrepareDaCommitProof,
} from "../src/workers/commit-block-header/submission.assert-pre-submit-da-payload-size.js";
import { header } from "./helpers/commit-da-frame-fixtures.js";
import { makeTestNodeConfig } from "./helpers/test-node-config.js";

const MAX_BLOB_BYTES = 4_096;

// One deposit whose value is incompressible, so the stored envelope is at
// least `valueBytes` long in either envelope mode.
const prepareBlockOf = async (valueBytes: number) => {
  const block = {
    ...header,
    operatorVkey: "22".repeat(28),
    depositCount: 1n,
    totalEventCount: 1n,
  };
  const headerHash = await Effect.runPromise(SDK.hashBlockHeader(block));
  return makePrepareDaCommitProof({
    contracts: {} as SDK.MidgardValidators,
    sections: {
      withdrawals: [],
      forcedTransactions: [],
      transactions: [],
      transactionPreimages: [],
      forcedTransactionPreimages: [],
      deposits: [[Buffer.alloc(32, 0x44), randomBytes(valueBytes)]],
      transitionTrace: [],
      eventToStep: [],
      validationTraces: [],
    },
    counts: block,
    includedDepositEntries: [],
    includedForcedTransactionEntries: [],
    includedWithdrawalEntries: [],
  })({
    headerHash,
    header: block,
    blockEndTimeMs: Number(block.endTime),
    blockTimeMs: Number(block.endTime),
  }).pipe(
    Effect.either,
    Effect.provide(Logger.remove(Logger.defaultLogger)),
    Effect.provideService(NodeConfig, makeTestNodeConfig()),
    Effect.provideService(Lucid, { api: {} } as never),
    Effect.runPromise,
  );
};

describe("commit DA sizing against the configured backend", () => {
  afterEach(() => setSequencerDaPublisherOverride(undefined));

  it("refuses at sizing a block the celestia-v1 backend cannot accept, and publishes one it can", async () => {
    setSequencerDaPublisherOverride(
      new InMemoryDaBackend({
        scheme: "celestia-v1",
        maxEnvelopeBytes: MAX_BLOB_BYTES,
      }),
    );

    const oversize = await prepareBlockOf(4 * MAX_BLOB_BYTES);
    expect(Either.isLeft(oversize)).toBe(true);
    if (Either.isLeft(oversize))
      expect((oversize.left as Error).message).toBe(DA_FRAME_REFUSAL_MESSAGE);

    const fitting = await prepareBlockOf(MAX_BLOB_BYTES / 4);
    expect(Either.isRight(fitting)).toBe(true);
    if (Either.isRight(fitting))
      expect(fitting.right.daCommitProof.scheme).toBe("celestia-v1");
  });
});
