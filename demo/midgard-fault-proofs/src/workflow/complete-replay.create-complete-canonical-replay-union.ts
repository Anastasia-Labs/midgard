import { createHash } from "node:crypto";

import type { L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import {
  FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER,
  type FraudProofCatalogueCategoryName,
} from "@al-ft/midgard-sdk/core";

import {
  type DirectPurposeScan,
  visitDirectSources,
} from "../direct-purpose-family/replay.js";
import { type CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import type { Ledger } from "../ledger-store/index.js";
import { detectMintAuthorizationReplay } from "../mint-authorization/replay.js";
import { detectMintItemNonCanonicalCompleteReplay } from "../mint-item-non-canonical/replay.js";
import { detectObserverOrderInvalidCompleteReplay } from "../observer-order-invalid/replay.js";
import { detectRedeemerCanonicityCompleteReplay } from "../redeemer-canonicity/authenticated-workflow.js";
import { type TransitionTraceL1Events } from "../transition-trace/l1-events.js";
import { transitionTraceCanonicalDetections } from "../transition-trace/replay-authority.canonical-detections.js";
import { replayTransitionTraceFromRetainedHistory } from "../transition-trace/replay-authority.js";
import {
  createValidationTraceReplayHolds,
  isValidationTraceReplayHeldError,
  type ValidationTraceReplayHeldError,
  type ValidationTraceReplayHolds,
} from "../validation-trace-dispute/replay-hold.js";
import { detectValueConservationFaults } from "../value-not-preserved/replay.js";
import { detectWithdrawalMistagReplay } from "../withdrawal-mistag/replay.js";
import {
  admittedCanonicalViolationDetections,
  type CanonicalViolationDetection,
  selectsProvableFault,
} from "./classification.classify-canonical-block-violations.js";
import {
  canonicalizeReplayJson,
  completeCanonicalReplayPredecessorStoreLedger,
  detectDoubleSpends,
  detectNetworkIds,
  replayDecisionJson,
} from "./complete-replay.admit-complete-canonical-replay-predecessor.js";
import { detectPlutusExecutionFailures } from "./complete-replay.detect-accepted-transaction-faults.js";
import {
  completeReplayer,
  detectWithdrawnReferenceInputs,
  requireCompleteCanonicalReplayBundle,
} from "./complete-replay.detect-double-withdraws.js";
import { detectWithdrawnInputs } from "./complete-replay.detect-min-ada.js";
import {
  admittedDecisions,
  COMPLETE_CANONICAL_REPLAY,
  type CompleteCanonicalReplay,
  type CompleteCanonicalReplayContext,
  type CompleteCanonicalReplayDecision,
  replayContextIdentity,
} from "./complete-replay.replay-context-identity.js";
import { directScanFor } from "./complete-replay.resolved-output-non-canonical-complete-canonical-replay.js";
import { detectionEventOrder, subjectOf } from "./detection-subject.js";
import {
  assertReplayPrerequisiteCovered,
  CanonicalReplayPrerequisiteError,
} from "./replay-prerequisite.js";

export const OBSERVER_ORDER_INVALID_COMPLETE_CANONICAL_REPLAY =
  completeReplayer(["observerOrderInvalid"], async (evidence) =>
    detectObserverOrderInvalidCompleteReplay(evidence),
  );

export const REDEEMER_CANONICITY_COMPLETE_CANONICAL_REPLAY = completeReplayer(
  ["redeemerCanonicity"],
  async (evidence) =>
    detectRedeemerCanonicityCompleteReplay(evidence).map((detection) => ({
      ...subjectOf(detection),
      detectionId: detection.detectionId,
      headerHash: detection.headerHash,
      violationId: "redeemer-malformed",
      position: detection.position,
      diagnostic: "authenticated redeemer item is not canonical Plutus Data",
    })),
);

/** Complete accepted-spend/withdrawal intersection scan for one block. */
export const WITHDRAWN_INPUT_COMPLETE_CANONICAL_REPLAY = completeReplayer(
  ["withdrawnInput"],
  detectWithdrawnInputs,
);

/** Complete accepted-reference/withdrawal intersection scan for one block. */
export const WITHDRAWN_REFERENCE_INPUT_COMPLETE_CANONICAL_REPLAY =
  completeReplayer(["withdrawnReferenceInput"], detectWithdrawnReferenceInputs);

/** Closed union used once both family adapters are launch-scope complete. */
export const DOUBLE_SPEND_NETWORK_ID_COMPLETE_CANONICAL_REPLAY =
  completeReplayer(["doubleSpend", "networkId"], async (evidence) => [
    ...(await detectDoubleSpends(evidence)),
    ...detectNetworkIds(evidence),
  ]);

/** A union member's failure whose result the union withheld. */
export type CompleteCanonicalReplayMemberFailure = Readonly<{
  launchScope: readonly FraudProofCatalogueCategoryName[];
  headerHash: string;
  error: unknown;
}>;

/**
 * How a union keeps one failing member from deciding every block. A member
 * failure `failsPass` names (one its caller retries, such as a dependency
 * that did not answer) fails the replay as before. Any other failure, which
 * a retry of the same block would only repeat, withholds that member's
 * result: `withheld` is told, and the other members go on. A replay whose
 * other members' findings decide no provable fault (none at all, or only an
 * unprovable gap first) while a result was withheld still fails with the
 * first withheld failure, so it never reads as healthy or as a gap the
 * withheld member might have proven.
 */
export type CompleteCanonicalReplayIsolation = Readonly<{
  failsPass: (error: unknown) => boolean;
  withheld: (failure: CompleteCanonicalReplayMemberFailure) => void;
}>;

/** Share a single event opening across the installed script rules. These
 * per-call bundles and their results never leave the enclosing union pass. */
function shareDirectPurposeInputs(
  members: readonly CompleteCanonicalReplay[],
  headerHash: string,
) {
  const scans = new Map<CompleteCanonicalReplay, DirectPurposeScan>();
  for (const member of members) {
    const factory = directScanFor(member);
    if (factory) scans.set(member, factory(headerHash));
  }
  if (scans.size < 2) return members;
  let run: Promise<void> | undefined;
  return members.map((member) => {
    const scan = scans.get(member);
    if (!scan) return member;
    return completeReplayer(member.launchScope, async (evidence, context) => {
      run ??= visitDirectSources(
        {
          current: evidence.reconstruction,
          predecessor: completeCanonicalReplayPredecessorStoreLedger({
            evidence,
            context,
          }),
        },
        [...scans.values()],
      );
      await run;
      return scan.findings();
    });
  });
}

/**
 * Builds one closed replay bundle from already-admitted complete family
 * replayers. The application installs this object, rather than a list of
 * detector callbacks, so no caller can omit a family or inject a partial scan
 * after deployment composition. Categories must be disjoint and in the
 * append-only catalogue order. Without `isolation`, any member failure that
 * is not a replay prerequisite or a held re-execution fails the replay.
 */
export const createCompleteCanonicalReplayUnion = (
  members: readonly CompleteCanonicalReplay[],
  isolation?: CompleteCanonicalReplayIsolation,
): CompleteCanonicalReplay => {
  if (members.length === 0) {
    throw new Error("complete replay union must contain at least one member");
  }
  const categories: FraudProofCatalogueCategoryName[] = [];
  const seen = new Set<FraudProofCatalogueCategoryName>();
  for (const member of members) {
    const memberScope = requireCompleteCanonicalReplayBundle(member);
    for (const category of memberScope) {
      if (seen.has(category)) {
        throw new Error(`complete replay union duplicates ${category}`);
      }
      seen.add(category);
      categories.push(category);
    }
  }
  const canonical = [...categories].sort(
    (left, right) =>
      FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER.indexOf(left) -
      FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER.indexOf(right),
  );
  if (canonical.some((category, index) => category !== categories[index])) {
    throw new Error(
      "complete replay union members are not in canonical catalogue order",
    );
  }
  return completeReplayer(
    Object.freeze(categories),
    async (evidence, context) => {
      const detections: CanonicalViolationDetection[] = [];
      const prerequisites: CanonicalReplayPrerequisiteError[] = [];
      const held: ValidationTraceReplayHeldError[] = [];
      const withheld: unknown[] = [];
      let lastYieldMs = performance.now();
      for (const member of shareDirectPurposeInputs(
        members,
        evidence.headerHash,
      )) {
        if (performance.now() - lastYieldMs >= 8) {
          await new Promise<void>((resolve) => setImmediate(resolve));
          lastYieldMs = performance.now();
        }
        try {
          const decision = await member.replay(evidence, context);
          detections.push(
            ...requireCompleteCanonicalReplayDecision({
              evidence,
              replayer: member,
              decision,
              ...(context === undefined ? {} : { context }),
            }),
          );
        } catch (error) {
          if (isValidationTraceReplayHeldError(error)) {
            held.push(error);
            detections.push(...error.detections);
            continue;
          }
          if (error instanceof CanonicalReplayPrerequisiteError) {
            prerequisites.push(error);
            detections.push(...error.detections);
            continue;
          }
          if (isolation === undefined || isolation.failsPass(error))
            throw error;
          withheld.push(error);
          isolation.withheld({
            launchScope: member.launchScope,
            headerHash: evidence.headerHash,
            error,
          });
        }
      }
      for (const prerequisite of prerequisites)
        for (const failure of prerequisite.failures)
          assertReplayPrerequisiteCovered(evidence, failure, detections);
      if (held.length !== 0) {
        // Held events can only add findings at or after their own order, so
        // the block is decided without them only by a finding strictly
        // before every held event, and only one the classifier may select.
        const earliest = Math.min(
          ...admittedCanonicalViolationDetections(evidence, detections).map(
            (detection) =>
              detectionEventOrder(evidence.reconstruction, detection),
          ),
        );
        const blocking = held.find(
          ({ heldFromOrder }) => earliest >= heldFromOrder,
        );
        if (blocking !== undefined) throw blocking;
      }
      // A withheld result may hold the block's only provable finding.
      if (withheld.length !== 0 && !selectsProvableFault(evidence, detections))
        throw withheld[0];
      return detections;
    },
  );
};

/** Rejects caller-authored or partial-detector decisions at runtime. */
export const requireCompleteCanonicalReplayDecision = ({
  evidence,
  replayer,
  decision,
  context,
}: {
  readonly evidence: CanonicalBlockEvidence;
  readonly replayer: CompleteCanonicalReplay;
  readonly decision: CompleteCanonicalReplayDecision;
  readonly context?: CompleteCanonicalReplayContext;
}): readonly CanonicalViolationDetection[] => {
  requireCompleteCanonicalReplayBundle(replayer);
  if (!admittedDecisions.has(decision)) {
    throw new Error(
      "canonical replay decision was not produced by the closed replay bundle",
    );
  }
  const expectedContext = replayContextIdentity({ evidence, context });
  if (
    decision.replayVersion !== COMPLETE_CANONICAL_REPLAY ||
    decision.launchScope !== replayer.launchScope ||
    decision.headerHash !== evidence.headerHash ||
    decision.payloadEnvelopeSha256 !== evidence.payloadEnvelopeSha256 ||
    decision.payloadSha256 !== evidence.payloadSha256 ||
    JSON.stringify(decision.context) !== JSON.stringify(expectedContext)
  ) {
    throw new Error(
      "canonical replay decision does not bind its bundle and fetched evidence",
    );
  }
  return decision.detections;
};

/**
 * Digest of a module-admitted complete replay decision. The admission check is
 * part of this operation so a structural/caller-authored decision can never
 * mint the digest used by production capture artifacts.
 */
export const completeCanonicalReplayDecisionDigest = ({
  evidence,
  replayer,
  decision,
  context,
}: {
  readonly evidence: CanonicalBlockEvidence;
  readonly replayer: CompleteCanonicalReplay;
  readonly decision: CompleteCanonicalReplayDecision;
  readonly context?: CompleteCanonicalReplayContext;
}): string => {
  requireCompleteCanonicalReplayDecision({
    evidence,
    replayer,
    decision,
    ...(context === undefined ? {} : { context }),
  });
  return createHash("sha256")
    .update(
      JSON.stringify(canonicalizeReplayJson(replayDecisionJson(decision))),
    )
    .digest("hex");
};

export const VALUE_NOT_PRESERVED_COMPLETE_CANONICAL_REPLAY = completeReplayer(
  ["valueNotPreserved"],
  async (evidence, context) =>
    detectValueConservationFaults({
      block: evidence,
      predecessor: completeCanonicalReplayPredecessorStoreLedger({
        evidence,
        context,
      }),
    }),
);

export const WITHDRAWAL_MISTAG_COMPLETE_CANONICAL_REPLAY = completeReplayer(
  ["withdrawalMistag"],
  async (evidence, context) =>
    await detectWithdrawalMistagReplay({
      block: evidence,
      predecessor: completeCanonicalReplayPredecessorStoreLedger({
        evidence,
        context,
      }),
    }),
);

export const MINT_AUTHORIZATION_COMPLETE_CANONICAL_REPLAY = completeReplayer(
  ["mintAuthorization"],
  async (evidence, context) =>
    await detectMintAuthorizationReplay({
      block: evidence,
      predecessor: completeCanonicalReplayPredecessorStoreLedger({
        evidence,
        context,
      }),
    }),
);

/** Complete transition replay derives every witness from the admitted predecessor and freshly admitted raw L1. */
export const createTransitionTraceCompleteCanonicalReplayFromRetainedHistory = (
  predecessor: () => Ledger | undefined,
  l1Events: () => TransitionTraceL1Events,
): CompleteCanonicalReplay =>
  completeReplayer(["transitionTrace"], async (evidence) => {
    const replay = await replayTransitionTraceFromRetainedHistory({
      evidence,
      predecessor: predecessor(),
      l1Events: l1Events(),
    });
    return transitionTraceCanonicalDetections(evidence, replay.detections);
  });

export const TRANSITION_TRACE_COMPLETE_CANONICAL_REPLAY = completeReplayer(
  ["transitionTrace"],
  async (evidence, context) => {
    if (context?.transitionTraceEvents === undefined)
      throw new Error(
        "Transition complete replay requires freshly admitted raw L1 events",
      );
    const replay = await replayTransitionTraceFromRetainedHistory({
      evidence,
      predecessor: completeCanonicalReplayPredecessorStoreLedger({
        evidence,
        context,
      }),
      l1Events: context.transitionTraceEvents,
    });
    return transitionTraceCanonicalDetections(evidence, replay.detections);
  },
);

/** Accepted mint grammar and ordering, disjoint from field shape and width. */
export const MINT_ITEM_NON_CANONICAL_COMPLETE_CANONICAL_REPLAY =
  completeReplayer(["mintItemNonCanonical"], async (evidence) =>
    detectMintItemNonCanonicalCompleteReplay(evidence),
  );

/** Complete script re-execution scan for the validation-trace dispute. The
 * deployment's slot mapping places each transaction's validity range in the
 * script context. The replayer keeps its held events across replays, so a
 * held event is retried only after its backoff; each replay is one pass of
 * its holds. `onStuck` alerts once when an event becomes stuck. Replayers
 * given the same `holds` share them, so one built per run keeps the backoff
 * of the runs before it. */
export const createValidationTraceDisputeCompleteCanonicalReplay = (
  l1SlotConfig: L1SlotConfig,
  options: Parameters<typeof createValidationTraceReplayHolds>[0] &
    Readonly<{ holds?: ValidationTraceReplayHolds }> = {},
): CompleteCanonicalReplay =>
  validationTraceReplayMember(
    l1SlotConfig,
    options.holds ?? createValidationTraceReplayHolds(options),
  );

// Internal to an installed catalogue. Public callers cannot supply the
// failed evaluations attributed by the native pass.
export const validationTraceReplayMember = (
  l1SlotConfig: L1SlotConfig,
  holds: ValidationTraceReplayHolds,
  unavailable?: ReadonlyMap<string, Error>,
): CompleteCanonicalReplay => {
  return completeReplayer(
    ["validationTraceDispute"],
    async (evidence, context) =>
      detectPlutusExecutionFailures({
        evidence,
        context,
        l1SlotConfig,
        holds,
        unavailable,
      }),
  );
};
