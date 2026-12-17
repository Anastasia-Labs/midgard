import type { PublishedDaAttestationOutcome } from "mg-challenger/tests/support/published-block-actor";
import type { PublishedDaTargetCorrection } from "mg-challenger/tests/support/published-da-target-consumption";

import type { JourneyCategory, JourneyFixtureStage } from "./fixture.js";
import type { StackJourneyContext } from "./stack-journey-attachment.js";

/**
 * The families whose fault payload the honest committee refuses before it
 * signs (the committee-acceptance table). Such a block cannot enter the
 * state queue through a committee commit. Neither a timeout nor a missing
 * peer is evidence of a refusal.
 */
export const STACK_DA_REFUSED_CATEGORIES: ReadonlySet<JourneyCategory> =
  new Set<JourneyCategory>([
    "canonicalDecodability",
    "daHashPreimage",
    "l2TxMistag",
  ]);

/** What the stack's honest committee does with a block's payload. */
export type StackDaExpectation = "attestation" | "refusal";

export const stackDaExpectation = (
  category: JourneyCategory,
): StackDaExpectation =>
  STACK_DA_REFUSED_CATEGORIES.has(category) ? "refusal" : "attestation";

/**
 * A header's state queue node as L1 holds it now, or the merge that took it
 * into the confirmed state, which only an attested node allows: `txHash`
 * created the output that held the attested node.
 */
export type StackDaTarget =
  | { readonly kind: "absent" }
  | { readonly kind: "attested"; readonly txHash: string }
  | { readonly kind: "merged"; readonly txHash: string };

/** A fault merged into the confirmed state, where no fraud proof can reach. */
export class StackDaFaultMergedError extends Error {
  constructor(readonly headerHash: string) {
    super(
      `Fault ${headerHash} merged into the confirmed state before its fraud proof`,
    );
    this.name = "StackDaFaultMergedError";
  }
}

/** Committee signatures are part of the commit. A missing output can be
 * a merge or an authenticated correction of the exact header. */
export const readStackDaOutcome = async (
  headerHash: string,
  role: "history" | "fault",
  ports: {
    readTarget(): Promise<StackDaTarget>;
    readRemoval(): Promise<PublishedDaTargetCorrection>;
  },
): Promise<PublishedDaAttestationOutcome> => {
  const target = await ports.readTarget();
  if (target.kind === "merged" && role === "fault")
    throw new StackDaFaultMergedError(headerHash);
  if (target.kind === "absent") return ports.readRemoval();
  return { kind: "attested", txHash: target.txHash };
};

/** Whether a journey stages on an attached stack rather than its own devnet. */
export const isStackJourneyContext = (
  context: JourneyFixtureStage["context"],
): context is StackJourneyContext =>
  "mode" in context && context.mode === "stack";
