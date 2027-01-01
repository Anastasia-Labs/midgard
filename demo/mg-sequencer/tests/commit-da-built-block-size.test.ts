import { encodeDaEntry } from "@al-ft/midgard-core/da-blob";
import {
  encodeEventToStepValueCbor,
  encodeTransitionEventKeyCbor,
  encodeTransitionIntegerCbor,
  encodeTransitionStepCbor,
} from "@al-ft/midgard-fault-proofs/block-replay";
import type * as SDKCore from "@al-ft/midgard-sdk/core";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import * as DepositsDB from "../src/database/deposits.js";
import * as ForcedDB from "../src/database/forcedTransactions.js";
import { measureCommitDaPayloadUpperBound } from "../src/workers/commit-block-header/submission.assert-pre-submit-da-payload-size.js";
import {
  allCommitDaEntries,
  commitDaEntries,
  type DaPayloadBlockContent,
} from "../src/workers/utils/commit-da-entries.js";
import {
  blockContentFor,
  mkCandidate,
} from "./helpers/commit-da-frame-fixtures.js";

const source = (
  key: SDKCore.EventKey,
  phase: SDKCore.TransitionPhase,
  step: number,
) => {
  const value: SDKCore.TransitionStep = {
    schema_version: 1n,
    step_index: BigInt(step),
    event_key: key,
    phase,
    pre_utxos_root: "aa".repeat(32),
    post_utxos_root: "bb".repeat(32),
    pre_fees_collected: 0n,
    post_fees_collected: 0n,
  };
  return {
    stepIndex: BigInt(step),
    keyCbor: encodeTransitionIntegerCbor(BigInt(step)),
    valueCbor: encodeTransitionStepCbor(value),
    value,
  };
};
const contentAt = (prefix: number): DaPayloadBlockContent => {
  const txs = Array.from({ length: prefix }, (_, index) =>
    mkCandidate(index + 1),
  );
  const normal = blockContentFor(txs, {
    stepBytes: 220 + 2 * 63,
  });
  const forcedKey: SDKCore.EventKey = {
    ForcedTransactionEventKey: {
      tx_order_id: { transactionId: "fa".repeat(32), outputIndex: 0n },
    },
  };
  const forced = {
    [ForcedDB.Columns.TX_ORDER_ID]: Buffer.from("fa", "hex"),
    [ForcedDB.Columns.FORCED_INCLUSION_VALUE]: Buffer.from("fb", "hex"),
    [ForcedDB.Columns.NATIVE_TX_CBOR]: Buffer.from("fc", "hex"),
  } as unknown as ForcedDB.Entry;
  const transitionTraceMembers = [
    source(forcedKey, "ForcedTransaction", 0),
    ...normal.transitionTraceMembers.map((member, index) =>
      source(member.value.event_key, "L2Transaction", index + 1),
    ),
    ...[0, 24, 256].map((outputIndex, index) =>
      source(
        {
          DepositEventKey: {
            deposit_id: {
              transactionId: "da".repeat(32),
              outputIndex: BigInt(outputIndex),
            },
          },
        },
        "Deposit",
        prefix + 1 + index,
      ),
    ),
  ];
  const eventToStepMembers = transitionTraceMembers.map((member) => {
    const value: SDKCore.EventToStepValue = {
      phase: member.value.phase,
      step_index: member.stepIndex,
    };
    return {
      eventKey: member.value.event_key,
      keyCbor: encodeTransitionEventKeyCbor(member.value.event_key),
      valueCbor: encodeEventToStepValueCbor(value),
      value,
    };
  });
  return {
    ...normal,
    includedForcedTransactionEntries: [forced],
    includedDepositEntries: [0, 24, 256].map(
      (index) =>
        ({
          [DepositsDB.Columns.ID]: Buffer.from(
            index.toString(16).padStart(4, "0"),
            "hex",
          ),
          [DepositsDB.Columns.INFO]: Buffer.from("de", "hex"),
        }) as unknown as DepositsDB.Entry,
    ),
    transitionTraceMembers,
    eventToStepMembers,
  };
};
describe("the DA size of a built block", () => {
  it("is the sum of all encoded entry lengths, at each count-width boundary", async () => {
    // Only accounting is tested: trace values/sources are codec fixtures, not
    // claims that these transactions passed production validation or native MPF.
    for (const txs of [0, 1, 20, 21, 22, 23, 24, 25, 252, 253, 256, 257, 270]) {
      const content = contentAt(txs);
      const entries = await Effect.runPromise(commitDaEntries(content));
      const actualBytes = [...allCommitDaEntries(entries)].reduce(
        (sum, entry) => sum + encodeDaEntry(entry).length,
        0,
      );
      expect(
        await Effect.runPromise(measureCommitDaPayloadUpperBound(content)),
      ).toEqual({
        entries,
        innerBytesUpperBound: actualBytes,
        acceptedTxCount: txs,
      });
    }
  });
});
