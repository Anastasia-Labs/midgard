/** A committed block's replay, decided or held, as the validation-trace
 * replay tests read it. */
import { expect } from "vitest";

import type { CanonicalBlockEvidence } from "../../src/evidence/canonical-block-evidence.js";
import { ValidationTraceReplayHeldError } from "../../src/validation-trace-dispute/replay-hold.js";
import { classifyCanonicalBlockViolations } from "../../src/workflow/classification.classify-canonical-block-violations.js";
import { requireCompleteCanonicalReplayDecision } from "../../src/workflow/complete-replay.create-complete-canonical-replay-union.js";
import type {
  CompleteCanonicalReplay,
  CompleteCanonicalReplayContext,
} from "../../src/workflow/complete-replay.replay-context-identity.js";
import { plutusExecutionBlockFixture } from "../helpers/plutus-execution-block-fixture.js";

/** A committed block and its L2 transactions in the order the block
 * applies them. */
export type Block = Readonly<{
  evidence: CanonicalBlockEvidence;
  context: CompleteCanonicalReplayContext;
  txs: readonly Readonly<{ txId: string }>[];
}>;

export const oneEventBlock = async (): Promise<Block> => {
  const { evidence, context, tx } =
    await plutusExecutionBlockFixture("failing");
  return { evidence, context, txs: [tx] };
};

/** The committed CBOR of the block's `position`th L2 transaction. */
export const cborAt = (block: Block, position: number) => {
  const event = block.evidence.reconstruction.sourceEvents.find(
    (source) =>
      source.phase === "L2Transaction" &&
      source.entry.txId === block.txs[position]!.txId,
  );
  if (event?.phase !== "L2Transaction")
    throw new Error(`block commits no transaction at ${position.toString()}`);
  return Buffer.from(event.entry.fullTransactionCbor).toString("hex");
};

export const decide = async (
  replayer: CompleteCanonicalReplay,
  block: Block,
) => {
  const decision = await replayer.replay(block.evidence, block.context);
  const detections = requireCompleteCanonicalReplayDecision({
    evidence: block.evidence,
    replayer,
    decision,
    context: block.context,
  });
  return await classifyCanonicalBlockViolations({
    evidence: block.evidence,
    detections,
  });
};

/** The replay's rejection, which must be the hold. */
export const heldBy = async (
  replayer: CompleteCanonicalReplay,
  block: Block,
) => {
  const error: unknown = await decide(replayer, block).then(
    (classification) => {
      throw new Error(`replay decided ${classification.decision}`);
    },
    (rejection: unknown) => rejection,
  );
  expect(error).toBeInstanceOf(ValidationTraceReplayHeldError);
  return error as ValidationTraceReplayHeldError;
};
