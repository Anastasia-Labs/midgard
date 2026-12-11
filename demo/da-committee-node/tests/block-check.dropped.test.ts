/**
 * Today's payload checks that the blob and block checks leave out: a block
 * that breaks only one of them passes. A validation-trace descriptor has no
 * blob entry kind, so a blob cannot carry one to be checked.
 */
import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKDa from "@al-ft/midgard-sdk/da";
import { Data as LucidData } from "@lucid-evolution/lucid";
import { blake2b } from "@noble/hashes/blake2.js";
import { describe, expect, it } from "vitest";

import { checkBlock } from "../src/da/block-check.js";
import {
  blockOverPayload,
  encodeHeader,
  jsTrieRoot,
  withBody,
} from "./helpers.da-blocks.js";
import { makePayloadFixture } from "./helpers.js";

const ENTRIES_PER_BLOB = 4;
/** A header hash is the blake2b-224 of the header's bytes; the state-queue
 * hasher refuses a header of another protocol version. */
const HEADER_HASH_BYTES = 28;

type Body = SDKDa.DaPayloadBody;

const mapSteps = (
  body: Body,
  change: (step: SDK.TransitionStep) => SDK.TransitionStep,
): Partial<Body> => ({
  transition_trace: body.transition_trace.map(([key, value]) => [
    key,
    LucidData.to(
      change(LucidData.from(value, SDK.TransitionStep)),
      SDK.TransitionStep,
    ),
  ]),
});

const mapEventToStep = (
  body: Body,
  change: (value: SDK.EventToStepValue) => SDK.EventToStepValue,
): Partial<Body> => ({
  event_to_step: body.event_to_step.map(([key, value]) => [
    key,
    LucidData.to(
      change(LucidData.from(value, SDK.EventToStepValue)),
      SDK.EventToStepValue,
    ),
  ]),
});

const passes = async (block: {
  readonly header: SDK.Header;
  readonly results: Awaited<ReturnType<typeof blockOverPayload>>["results"];
}): Promise<void> => {
  const headerBytes = encodeHeader(block.header);
  await expect(
    checkBlock(headerBytes, block.results, jsTrieRoot),
  ).resolves.toBe(
    Buffer.from(blake2b(headerBytes, { dkLen: HEADER_HASH_BYTES })).toString(
      "hex",
    ),
  );
};

describe("checks the blob and block checks leave out", () => {
  it.each<[string, (body: Body) => Partial<Body>]>([
    [
      "a step whose phase is not its event's",
      (body) => mapSteps(body, (step) => ({ ...step, phase: "Deposit" })),
    ],
    [
      "an event-to-step value whose phase is not its event's",
      (body) =>
        mapEventToStep(body, (value) => ({ ...value, phase: "Deposit" })),
    ],
    [
      "an event-to-step value with a negative step index",
      (body) =>
        mapEventToStep(body, (value) => ({ ...value, step_index: -1n })),
    ],
    [
      "an event with no event-to-step entry",
      (body) => ({ event_to_step: body.event_to_step.slice(1) }),
    ],
    [
      "events whose transaction is not in the block",
      (body) => ({
        transactions: body.transactions.slice(1),
        transaction_preimages: body.transaction_preimages.slice(1),
      }),
    ],
  ])("passes %s", async (_, change) => {
    const { payload } = await makePayloadFixture(3);
    await passes(
      await blockOverPayload(
        withBody(payload, change(payload.block_body)),
        ENTRIES_PER_BLOB,
      ),
    );
  });

  const limits = MIDGARD_CONSENSUS_LIMITS;
  it.each<[string, Partial<SDK.Header>]>([
    [
      "header counts that are not the block's",
      {
        withdrawalCount: 1n,
        forcedTransactionCount: 1n,
        l2TransactionCount: 1n,
        depositCount: 1n,
        totalEventCount: 1n,
        transitionStepCount: 1n,
        validationTraceCount: 1n,
      },
    ],
    [
      "header counts above the consensus maxima",
      {
        withdrawalCount: BigInt(limits.maxWithdrawalCount + 1),
        forcedTransactionCount: BigInt(limits.maxForcedTransactionCount + 1),
        l2TransactionCount: BigInt(limits.maxL2TransactionCount + 1),
        depositCount: BigInt(limits.maxDepositCount + 1),
        totalEventCount: BigInt(limits.maxTotalEventCount + 1),
        transitionStepCount: BigInt(limits.maxTransitionStepCount + 1),
        validationTraceCount: BigInt(limits.maxValidationTraceCount + 1),
      },
    ],
    ["another protocol version", { protocolVersion: 2n }],
  ])("passes %s", async (_, fields) => {
    const { payload } = await makePayloadFixture(3);
    const block = await blockOverPayload(payload, ENTRIES_PER_BLOB);
    await passes({ ...block, header: { ...block.header, ...fields } });
  });
});
