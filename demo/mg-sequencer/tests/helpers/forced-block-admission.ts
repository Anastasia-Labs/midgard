import { encodeDaBlockBytes } from "@al-ft/midgard-core/da-blob";
import { hashMidgardValidationRejectionReasonV1 } from "@al-ft/midgard-core/validation-trace";
import * as SDK from "@al-ft/midgard-sdk/core";
import { decodeDaBlockView } from "@al-ft/midgard-sdk/da";
import { Data } from "@lucid-evolution/lucid";
import { checkBlob } from "da-committee-node/da/blob-check";
import { checkBlock } from "da-committee-node/da/block-check";
import { jsTrieRoot } from "da-committee-node/testing/js-trie-root";
import { Effect } from "effect";
import { expect } from "vitest";

import { ForcedTransactionsDB } from "../../src/database/index.js";
import type { ClassifiedForcedTransaction } from "../../src/mpf/event-window.forced-verdict-for-rejection.js";
import { computeDaPayloadRoots } from "../../src/workers/commit-block-header/da-payload.compute-da-payload-roots.js";
import { buildPlaceholderValidationTraceMembers } from "./placeholder-validation-trace.js";
import { simHeader } from "./state-queue-sim.fixtures.js";
import { validationTraceDescriptor } from "./validation-trace-descriptor.js";

/** Commit one classified order. Its verdict is bound by the forced root,
 * independently of the local descriptor used by validation replay. */
export const expectForcedBlockAdmission = async (
  result: ClassifiedForcedTransaction,
  time: Date,
  priorRoot: string = SDK.EMPTY_MERKLE_TREE_ROOT,
) => {
  const { entry, rejectionReason } = result;
  const key = entry[ForcedTransactionsDB.Columns.TX_ORDER_ID];
  const value = entry[ForcedTransactionsDB.Columns.FORCED_INCLUSION_VALUE];
  const tx = entry[ForcedTransactionsDB.Columns.NATIVE_TX_CBOR];
  const eventKey: SDK.EventKey = {
    ForcedTransactionEventKey: {
      tx_order_id: Data.from(key.toString("hex"), SDK.OutputReference),
    },
  };
  const postRoot =
    result.ledgerMutationSteps.at(-1)?.postRoot.toString("hex") ?? priorRoot;
  const [member] = await Effect.runPromise(
    buildPlaceholderValidationTraceMembers({
      transactions: [
        {
          eventKey,
          canonicalTransactionCbor: tx,
          sourceKind: "forced",
          verdict: rejectionReason === null ? "accepted" : "rejected",
          rejectionReason,
        },
      ],
    }),
  );
  expect(validationTraceDescriptor(member!)).toMatchObject({
    verdict: rejectionReason === null ? "Accepted" : "Rejected",
    rejection_code_hash:
      rejectionReason === null
        ? "00".repeat(32)
        : hashMidgardValidationRejectionReasonV1(rejectionReason).toString(
            "hex",
          ),
  });

  const step = {
    schema_version: 1n,
    step_index: 0n,
    event_key: eventKey,
    phase: "ForcedTransaction" as const,
    pre_utxos_root: priorRoot,
    post_utxos_root: postRoot,
    pre_fees_collected: 0n,
    post_fees_collected: result.fee,
  };
  const bytes = (leaf: Buffer, submission: Buffer) =>
    encodeDaBlockBytes([
      { kind: "forcedTransaction", key, value: leaf, tx: submission },
      {
        kind: "transitionStep",
        key: Buffer.from(Data.to(step.step_index), "hex"),
        value: Buffer.from(Data.to(step, SDK.TransitionStep), "hex"),
      },
      {
        kind: "eventToStep",
        key: Buffer.from(Data.to(eventKey, SDK.EventKey), "hex"),
        value: Buffer.from(
          Data.to(
            { step_index: step.step_index, phase: step.phase },
            SDK.EventToStepValue,
          ),
          "hex",
        ),
      },
    ]);
  const blob = await bytes(value, tx);
  const view = await decodeDaBlockView(blob);
  expect(view.forced_transactions).toEqual([
    [key.toString("hex"), value.toString("hex")],
  ]);
  const header: SDK.Header = {
    ...simHeader(100, "00".repeat(28)),
    ...(await Effect.runPromise(computeDaPayloadRoots(view, postRoot))),
    prevUtxosRoot: priorRoot,
    totalFees: result.fee,
    startTime: BigInt(time.getTime() - 1),
    endTime: BigInt(time.getTime()),
    forcedTransactionCount: 1n,
    totalEventCount: 1n,
    transitionStepCount: 1n,
  };
  const headerBytes = Buffer.from(Data.to(header, SDK.Header), "hex");
  const verify = async (copy: Buffer) =>
    checkBlock(headerBytes, [await checkBlob(copy)], jsTrieRoot);
  await expect(verify(blob)).resolves.toBe(
    await Effect.runPromise(SDK.hashBlockHeader(header)),
  );

  const leaf = Data.from(value.toString("hex"), SDK.ForcedInclusionTxV1);
  const other = Data.to(
    {
      ...leaf,
      verdict:
        leaf.verdict === "ForcedTxValid"
          ? { ForcedTxInvalid: { reason: "EmptyInputs" } }
          : "ForcedTxValid",
    },
    SDK.ForcedInclusionTxV1,
  );
  await expect(
    verify(await bytes(Buffer.from(other, "hex"), tx)),
  ).rejects.toMatchObject({
    reasonCode: "root_mismatch",
    message: expect.stringContaining("forced_transactions"),
  });
  await expect(
    verify(await bytes(value, Buffer.concat([tx, Buffer.from([0])]))),
  ).rejects.toMatchObject({
    reasonCode: "forced_envelope_not_canonical",
  });
};
