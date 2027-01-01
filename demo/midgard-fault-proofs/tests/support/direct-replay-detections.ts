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

const daProvenance = {
  trustClass: "public_or_permissionless_da",
  sourceId: "test/direct-replay-detections",
  grade: "security",
} as const;

/** The ids `replayer` detects in the block committing `shape` from
 * `source`. */
export const replayDetectionIds = async (
  replayer: CompleteCanonicalReplay,
  source: MissingRedeemerSource,
  shape: MissingRedeemerSubjectShape,
  /** The predecessor ledger; every spent and referenced entry by default. */
  ledger: readonly LedgerEntry[] = [
    ...(shape.spend ?? []),
    ...(shape.reference ?? []),
  ],
) => {
  const built = await buildMissingRedeemerBlock({ shape, source, ledger });
  const evidence = await canonicalBlockEvidenceFromVerifiedPayload({
    observation: authenticatedHeaderObservation({
      header: built.block.header,
      headerHash: built.headerHash,
    }),
    payloadEnvelopeCbor: built.block.reconstruction.payloadEnvelopeCbor,
    daProvenance,
  });
  const decision = await replayer.replay(
    evidence,
    (shape.spend ?? []).length + (shape.reference ?? []).length === 0
      ? {}
      : {
          predecessor: await admitCompleteCanonicalReplayPredecessor({
            ledgerAt: singleLedgerAt(
              evidence.header.prevHeaderHash,
              ledger,
              evidence.header.prevUtxosRoot,
            ),
            currentEvidence: evidence,
          }),
        },
  );
  return decision.detections.map((detection) => detection.detectionId);
};
