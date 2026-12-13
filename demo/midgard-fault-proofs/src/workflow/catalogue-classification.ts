import { l1SlotConfigsEqual } from "@al-ft/midgard-core/l1-slot-config";

import { LedgerValue } from "../ledger-store/ledger.js";
import { replayOwners } from "../replayed-ledger.holds.js";
import type { ReplayTarget } from "../replayed-ledger.js";
import { authenticHeader } from "../replayed-ledger.replay-block.js";
import { requireCompleteCanonicalReplayDecision } from "./complete-replay.create-complete-canonical-replay-union.js";
import { beginReplay } from "./complete-replay.detect-double-withdraws.js";
import type { CompleteCanonicalReplay } from "./complete-replay.replay-context-identity.js";
import {
  ordinaryVerdict,
  type OrdinaryVerdictInput,
} from "./ordinary-verdict.js";

type Catalogue = Pick<OrdinaryVerdictInput, "l1SlotConfig" | "holds"> & {
  readonly hubOraclePolicyId: string;
  afterUnavailable(errors: ReadonlyMap<string, Error>): CompleteCanonicalReplay;
};

// Only the complete, ordered catalogue owns this binding. A matching list of
// names or a successful ledger lookup cannot establish a positive verdict.
export const catalogues = new WeakMap<CompleteCanonicalReplay, Catalogue>();

type Classification = Pick<
  OrdinaryVerdictInput,
  "evidence" | "context" | "takeTransactionFields"
> & {
  readonly target: ReplayTarget;
  readonly replayer: CompleteCanonicalReplay;
  readonly hubOraclePolicyId: string;
};

const tryPublish = async (
  { evidence, context, takeTransactionFields, target }: Classification,
  catalogue: Catalogue,
  unavailable: Map<string, Error>,
) => {
  const { keeper, source } = target;
  const owner = replayOwners.get(keeper);
  if (
    !owner ||
    !l1SlotConfigsEqual(source.l1SlotConfig, catalogue.l1SlotConfig)
  )
    return false;
  const { holds, scratch } = owner;
  const { headerHash, header } = evidence;
  return holds.exclusive(headerHash, async () => {
    target.assertCurrent();
    const held = await holds.open(header.prevUtxosRoot);
    if (!held) return false;
    const release = holds.reserve(header.utxosRoot);
    try {
      const parent = held.ledger;
      if (!(parent instanceof LedgerValue) || parent.owner !== scratch)
        return false;
      target.assertCurrent();
      const revision = scratch.revision;
      const checked = await ordinaryVerdict({
        evidence,
        context,
        parent,
        takeTransactionFields,
        unavailable,
        holds: catalogue.holds,
        l1SlotConfig: catalogue.l1SlotConfig,
      });
      if (!checked) return false;
      let persisted = false;
      try {
        target.assertCurrent();
        // The follower's event fence is a keeper prerequisite only. A
        // declined or faulty block goes straight to ordered classification.
        const live = await authenticHeader(source, headerHash);
        if (!live) return false;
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
          return false;

        target.assertCurrent();
        if (revision !== scratch.revision || !checked.holdsCurrent())
          return false;
        await holds.persist(checked.ledger);
        persisted = true;
        // A rewind can leave a content-addressed root on disk, but cannot
        // leave a verified header or a decision for the retired observation.
        target.assertCurrent();
        if (revision !== scratch.revision || !checked.holdsCurrent())
          return false;
        owner.remember(headerHash, header.utxosRoot);
        return true;
      } finally {
        if (!persisted) await checked.ledger.beforeAccess();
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
  const unavailable = new Map<string, Error>();
  if (await tryPublish(input, catalogue, unavailable)) return seal([]);
  target.assertCurrent();
  if (!unavailable.size) return replayer.replay(evidence, context);

  // Only the temporary validation member has a distinct scope identity.
  const ordered = catalogue.afterUnavailable(unavailable);
  return seal(
    requireCompleteCanonicalReplayDecision({
      replayer: ordered,
      evidence,
      context,
      decision: await ordered.replay(evidence, context),
    }),
  );
};
