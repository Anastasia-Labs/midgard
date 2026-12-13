import { l1SlotConfigsEqual } from "@al-ft/midgard-core/l1-slot-config";
import { hasNativeBatchValidator } from "@al-ft/midgard-validation/native-validator";

import {
  isBlockReplayFault,
  isReplayLocalFault,
  ReplayLocalFault,
} from "../block-replay.faults.js";
import { nativeEventRootsMatch } from "../event-ledger.ledger.js";
import type { CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import type { TakeTransactionFields } from "../evidence/fraud-proof-evidence.js";
import { LedgerValue } from "../ledger-store/ledger.js";
import { replayOwners } from "../replayed-ledger.holds.js";
import type { BlockReplayMaterial, ReplayTarget } from "../replayed-ledger.js";
import { authenticHeader } from "../replayed-ledger.replay-block.js";
import {
  diagnoseTransactions,
  type ReplayFindings,
} from "../transaction-diagnosis.js";
import type { TransitionTraceL1Event } from "../transition-trace/l1-events.js";
import type { ValidationTraceReplayHolds } from "../validation-trace-dispute/replay-hold.js";
import { admittedCanonicalViolationDetections } from "./classification.classify-canonical-block-violations.js";
import { completeCanonicalReplayPredecessorStoreLedger } from "./complete-replay.admit-complete-canonical-replay-predecessor.js";
import { beginReplay } from "./complete-replay.detect-double-withdraws.js";
import type {
  CompleteCanonicalReplay,
  CompleteCanonicalReplayContext,
} from "./complete-replay.replay-context-identity.js";
import type { ReplayInput } from "./replay-transactions.js";
import {
  type ReplayHistory,
  type ReplayL1,
  replayUserEvents,
} from "./replay-user-events.js";

type Catalogue = {
  readonly history: ReplayHistory;
  readonly holds: ValidationTraceReplayHolds;
  readonly l1SlotConfig: ReplayTarget["source"]["l1SlotConfig"];
  readonly hubOraclePolicyId: string;
};

// The installed catalogue binds its independent L1 authorities, evaluator
// parameters and script retry state to this specific complete replayer.
export const catalogues = new WeakMap<CompleteCanonicalReplay, Catalogue>();

type Classification = {
  readonly evidence: CanonicalBlockEvidence;
  readonly context: CompleteCanonicalReplayContext;
  readonly l1: ReplayL1;
  readonly referencesByEvent: ReadonlyMap<string, TransitionTraceL1Event>;
  readonly takeTransactionFields: TakeTransactionFields;
  readonly target: ReplayTarget;
  readonly replayer: CompleteCanonicalReplay;
  readonly hubOraclePolicyId: string;
};

const tryPublish = async (
  {
    evidence,
    context,
    takeTransactionFields,
    target,
    l1,
    referencesByEvent,
  }: Classification,
  catalogue: Catalogue,
  findings: ReplayFindings,
) => {
  const { keeper, source } = target;
  const owner = replayOwners.get(keeper);
  const { headerHash, header } = evidence;
  if (
    !owner ||
    header.protocolVersion !== 1n ||
    !l1SlotConfigsEqual(source.l1SlotConfig, catalogue.l1SlotConfig) ||
    !hasNativeBatchValidator()
  )
    return false;
  const { holds, scratch } = owner;
  const admitted = completeCanonicalReplayPredecessorStoreLedger({
    evidence,
    context,
  });
  if (!(admitted instanceof LedgerValue) || admitted.owner !== scratch)
    return false;
  return holds.exclusive(headerHash, async () => {
    target.assertCurrent();
    const held = await holds.open(header.prevUtxosRoot);
    if (!held) return false;
    const release = holds.reserve(header.utxosRoot);
    try {
      const parent = held.ledger;
      if (
        !(parent instanceof LedgerValue) ||
        parent.owner !== scratch ||
        parent.root !== admitted.root
      )
        return false;
      await parent.beforeAccess();
      if (parent.overlay || admitted.overlay) return false;
      target.assertCurrent();
      const revision = scratch.revision;
      const holdKeys: string[] = [];
      const current = () =>
        revision === scratch.revision &&
        !holdKeys.some(catalogue.holds.remembers);
      const getMaterial = async (): Promise<
        BlockReplayMaterial | undefined
      > => {
        const live = await authenticHeader(source, headerHash);
        if (!live) return undefined;
        const material = await source.materialFor({
          headerHash,
          header: live,
          view: evidence.reconstruction.view,
        });
        if (
          material.blockTimeMs !== target.blockTimeMs ||
          "committedVerdicts" in material ||
          "onReplayedEvent" in material ||
          "onBlockMutations" in material
        )
          return undefined;
        return material;
      };
      const { history, l1SlotConfig } = catalogue;
      const input: ReplayInput = {
        evidence,
        takeTransactionFields,
        holds: catalogue.holds,
        l1SlotConfig,
        holdKeys,
        findings,
        current,
      };
      let ledger: LedgerValue | undefined;
      const hasUserEvents =
        header.withdrawalCount +
          header.depositCount +
          header.forcedTransactionCount >
        0n;
      try {
        const material = hasUserEvents ? await getMaterial() : undefined;
        ledger = await replayUserEvents({
          input,
          l1,
          parent,
          material,
          history,
          referencesByEvent,
        });
      } catch (error) {
        if (isReplayLocalFault(error) || isBlockReplayFault(error)) throw error;
        // The ordered rules distinguish bad source material, a failed
        // transition and an incomplete native result.
        return false;
      }
      if (!ledger) return false;
      let persisted = false;
      try {
        target.assertCurrent();
        if (!hasUserEvents && !(await getMaterial())) return false;
        target.assertCurrent();
        if (
          ledger.owner !== scratch ||
          ledger.root !== header.utxosRoot ||
          !current()
        )
          return false;
        await holds.persist(ledger);
        persisted = true;
        // A rewind may leave a content-addressed root on disk. It cannot
        // leave a verified header or a decision for a retired observation.
        target.assertCurrent();
        if (!current()) return false;
        owner.remember(headerHash, header.utxosRoot);
        return true;
      } finally {
        if (!persisted) await ledger.beforeAccess();
      }
    } finally {
      release();
      held.release();
    }
  });
};

export const replayClassifiedHeader = async (input: Classification) => {
  const { replayer, evidence, context, target } = input;
  const catalogue = catalogues.get(replayer);
  if (!catalogue || catalogue.hubOraclePolicyId !== input.hubOraclePolicyId)
    return replayer.replay(evidence, context);
  const seal = beginReplay(replayer.launchScope, evidence, context);
  const findings: ReplayFindings = { unavailable: new Map() };
  let local: ReplayLocalFault | undefined;
  try {
    if (await tryPublish(input, catalogue, findings)) return seal([]);
  } catch (error) {
    if (isBlockReplayFault(error))
      local = new ReplayLocalFault({
        held: true,
        message: "Replay disagrees with the block but no proof explains it",
        cause: error,
      });
    else if (isReplayLocalFault(error) && error.held) local = error;
    else throw error;
  }
  target.assertCurrent();
  // A transaction rejected by native replay contributes no native delta.
  // Before reusing other verdicts, open the operator's actual transitions
  // from the admitted predecessor. The detectors share this same ledger walk.
  if (findings.validated) {
    const predecessor = completeCanonicalReplayPredecessorStoreLedger({
      evidence,
      context,
    });
    if (
      !predecessor ||
      !(await nativeEventRootsMatch(evidence.reconstruction, predecessor))
    )
      delete findings.validated;
  }
  const decision = await diagnoseTransactions(
    evidence.reconstruction,
    findings,
    () => replayer.replay(evidence, context),
  );
  if (
    local &&
    !admittedCanonicalViolationDetections(evidence, decision.detections).length
  )
    throw local;
  return decision;
};
