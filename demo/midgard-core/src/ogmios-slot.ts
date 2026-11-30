/**
 * The submit-slot snapshot shape and the Custom-network Lucid slot mapping
 * derived from Shelley genesis evidence, with the check that ties them
 * together. No network access: the Ogmios queries that read the evidence
 * live in `ogmios-slot-query.ts` (`@al-ft/midgard-core/ogmios-slot-query`),
 * a tools-only subpath that role processes never import. Validity bounds
 * measured from the observed ledger tip live in
 * `ogmios-slot.ledger-tip-bounds.ts`, re-exported here.
 */
import type { SlotConfig } from "@lucid-evolution/lucid";

import {
  OgmiosSlotEvidenceUnavailableError,
  type ShelleyGenesisSlotConfig,
  type SubmitSlotSnapshot,
} from "./ogmios-slot.parse-ogmios-evidence.js";

export {
  alignedUnixTimeStrictlyAfter,
  alignUnixTimeToSlotBoundary,
  ledgerTipBackdatedValidFromMs,
  ledgerTipStartMs,
  submitLowerBoundSlot,
} from "./ogmios-slot.ledger-tip-bounds.js";
export {
  assertNoOgmiosJsonRpcError,
  type FetchLike,
  normalizeOgmiosHttpUrl,
  ogmiosSlotEvidenceUnavailableCause,
  OgmiosSlotEvidenceUnavailableError,
  type OgmiosSlotEvidenceUnavailableReason,
  parseOgmiosHealthEvidence,
  parseOgmiosShelleyGenesisSlotConfig,
  parseOgmiosTipSlot,
  type ShelleyGenesisSlotConfig,
  type ShelleyGenesisSlotEvidence,
  type SubmitSlotSnapshot,
} from "./ogmios-slot.parse-ogmios-evidence.js";

export const SUBMIT_SLOT_LENGTH_MS = 1_000;
export const SUBMIT_SLOT_VALIDITY_BUFFER = 2;

/**
 * The tip-age bound a submit-slot snapshot applies unless the caller passes
 * one.
 */
export const DEFAULT_OGMIOS_HEALTH_MAX_AGE_MS = 120_000;

export type CustomSlotConfig = SlotConfig;

const assertValidSubmitSlotSnapshot = ({
  currentSlot,
  observedAtMs,
  slotLengthMs,
}: Pick<
  SubmitSlotSnapshot,
  "currentSlot" | "observedAtMs" | "slotLengthMs"
>) => {
  if (!Number.isSafeInteger(currentSlot) || currentSlot < 0) {
    throw new Error(
      `Invalid Custom slot snapshot currentSlot=${String(currentSlot)}`,
    );
  }
  if (!Number.isSafeInteger(observedAtMs) || observedAtMs < 0) {
    throw new Error(
      `Invalid Custom slot snapshot observedAtMs=${String(observedAtMs)}`,
    );
  }
  if (!Number.isSafeInteger(slotLengthMs) || slotLengthMs <= 0) {
    throw new Error(
      `Invalid Custom slot snapshot slotLengthMs=${String(slotLengthMs)}`,
    );
  }
};

const assertValidShelleyGenesis = (genesis: ShelleyGenesisSlotConfig) => {
  if (!Number.isSafeInteger(genesis.startTimeMs) || genesis.startTimeMs < 0) {
    throw new Error(
      `Invalid Shelley genesis startTimeMs=${String(genesis.startTimeMs)}`,
    );
  }
  if (
    !Number.isSafeInteger(genesis.slotLengthMs) ||
    genesis.slotLengthMs <= 0
  ) {
    throw new Error(
      `Invalid Shelley genesis slotLengthMs=${String(genesis.slotLengthMs)}`,
    );
  }
};

/**
 * Derives Lucid's Custom slot mapping from the authoritative Shelley genesis
 * epoch. The submit-slot snapshot remains a required health and clock-domain
 * check, but its wall-clock observation never defines a slot boundary.
 */
export const customSlotConfigFromShelleyGenesis = (
  genesis: ShelleyGenesisSlotConfig,
  snapshot: Pick<
    SubmitSlotSnapshot,
    "currentSlot" | "observedAtMs" | "slotLengthMs"
  >,
): CustomSlotConfig => {
  assertValidSubmitSlotSnapshot(snapshot);
  assertValidShelleyGenesis(genesis);
  if (snapshot.slotLengthMs !== genesis.slotLengthMs) {
    throw new Error(
      `Custom slot length disagreement: snapshot=${snapshot.slotLengthMs.toString()},genesis=${genesis.slotLengthMs.toString()}`,
    );
  }
  if (snapshot.observedAtMs < genesis.startTimeMs) {
    throw new OgmiosSlotEvidenceUnavailableError(
      "genesis_not_started",
      "Custom submit-slot observation precedes the Shelley genesis start time",
    );
  }
  const genesisSlotAtObservation = Math.floor(
    (snapshot.observedAtMs - genesis.startTimeMs) / genesis.slotLengthMs,
  );
  if (
    !Number.isSafeInteger(genesisSlotAtObservation) ||
    Math.abs(snapshot.currentSlot - genesisSlotAtObservation) >
      SUBMIT_SLOT_VALIDITY_BUFFER
  ) {
    throw new OgmiosSlotEvidenceUnavailableError(
      "ogmios_clock_disagreement",
      `Custom slot clock disagreement: snapshot=${snapshot.currentSlot.toString()},genesisAtObservation=${genesisSlotAtObservation.toString()}`,
    );
  }
  return {
    zeroTime: genesis.startTimeMs,
    zeroSlot: 0,
    slotLength: genesis.slotLengthMs,
  };
};
