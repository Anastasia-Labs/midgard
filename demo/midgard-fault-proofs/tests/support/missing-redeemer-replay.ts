/** Installed complete replay of a committed `missingRedeemer` subject block. */
import { canonicalBlockEvidenceFromVerifiedPayload } from "../../src/evidence/canonical-block-evidence.js";
import { type LedgerEntry } from "../../src/ledger-at.js";
import { admitCompleteCanonicalReplayPredecessor } from "../../src/workflow/complete-replay.admit-complete-canonical-replay-predecessor.js";
import { type CompleteCanonicalReplay } from "../../src/workflow/complete-replay.replay-context-identity.js";
import { authenticatedHeaderObservation } from "../helpers/canonical-block-evidence-fixture.js";
import {
  buildMissingRedeemerBlock,
  type MissingRedeemerSource,
  type MissingRedeemerSubjectShape,
} from "./missing-redeemer-emulator.subject.js";
import { singleLedgerAt } from "./predecessor-ledger.js";

export const replayDetectionIds = async ({
  replay,
  shape,
  source,
  ledger = [...(shape.spend ?? []), ...(shape.reference ?? [])],
  sourceId,
}: {
  readonly replay: CompleteCanonicalReplay;
  readonly shape: MissingRedeemerSubjectShape;
  readonly source: MissingRedeemerSource;
  /** The predecessor ledger; every spent and referenced entry by default. */
  readonly ledger?: readonly LedgerEntry[];
  readonly sourceId: string;
}) => {
  const built = await buildMissingRedeemerBlock({ shape, source, ledger });
  const evidence = await canonicalBlockEvidenceFromVerifiedPayload({
    observation: authenticatedHeaderObservation({
      header: built.block.header,
      headerHash: built.headerHash,
    }),
    payloadEnvelopeCbor: built.block.reconstruction.payloadEnvelopeCbor,
    daProvenance: {
      trustClass: "public_or_permissionless_da",
      sourceId,
      grade: "security",
    },
  });
  const decision = await replay.replay(evidence, {
    predecessor: await admitCompleteCanonicalReplayPredecessor({
      ledgerAt: singleLedgerAt(
        evidence.header.prevHeaderHash,
        ledger,
        evidence.header.prevUtxosRoot,
      ),
      currentEvidence: evidence,
    }),
  });
  return decision.detections.map((detection) => detection.detectionId);
};
