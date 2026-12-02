/**
 * The direct-walk installed families' shared replay helpers: the subject's
 * inputs and a complete replay over a predecessor ledger.
 */
import { canonicalBlockEvidenceFromVerifiedPayload } from "../../src/evidence/canonical-block-evidence.js";
import type { LedgerEntry } from "../../src/ledger-at.js";
import { admitCompleteCanonicalReplayPredecessor } from "../../src/workflow/complete-replay.admit-complete-canonical-replay-predecessor.js";
import type { CompleteCanonicalReplay } from "../../src/workflow/complete-replay.replay-context-identity.js";
import { authenticatedHeaderObservation } from "../helpers/canonical-block-evidence-fixture.js";
import type { DirectWalkScene } from "./direct-walk-transcript.js";
import { singleLedgerAt } from "./predecessor-ledger.js";

/** The subject's spent and referenced entries. */
export const inputsOf = (shape: {
  readonly spend?: readonly LedgerEntry[];
  readonly reference?: readonly LedgerEntry[];
}) => [...(shape.spend ?? []), ...(shape.reference ?? [])];

/** The family's complete replay of the scenario's block over a predecessor
 * ledger holding `entries`. */
export const replayOverPredecessor = async (
  walk: Readonly<{
    family: Readonly<{ label: string }>;
    replay: CompleteCanonicalReplay;
  }>,
  scenario: DirectWalkScene["scenario"],
  entries: readonly LedgerEntry[],
) => {
  const evidence = await canonicalBlockEvidenceFromVerifiedPayload({
    observation: authenticatedHeaderObservation({
      header: scenario.block.header,
      headerHash: scenario.setup.headerHash,
    }),
    payloadEnvelopeCbor: scenario.block.reconstruction.payloadEnvelopeCbor,
    daProvenance: {
      trustClass: "public_or_permissionless_da",
      sourceId: `test/${walk.family.label}-retained-da`,
      grade: "security",
    },
  });
  return await walk.replay.replay(evidence, {
    predecessor: await admitCompleteCanonicalReplayPredecessor({
      ledgerAt: singleLedgerAt(
        evidence.header.prevHeaderHash,
        entries,
        evidence.header.prevUtxosRoot,
      ),
      currentEvidence: evidence,
    }),
  });
};
