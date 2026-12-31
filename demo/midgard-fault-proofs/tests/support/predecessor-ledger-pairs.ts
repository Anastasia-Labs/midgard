import { h28 } from "@al-ft/midgard-test-support/hex";
import { buildCanonicalMidgardLedgerEntryOutputMaterial } from "@al-ft/midgard-validation/ledger-output-descriptor";

import { predecessorLedger } from "../../src/ledger-at.js";
import {
  type KeyValuePhasRoot,
  keyValuePhasRootWithCount,
} from "../../src/transition-trace/phas.js";
import { singleLedgerAt } from "./predecessor-ledger.js";

export type LedgerPairs = readonly (readonly [string, string])[];

/** The MPF trie a header commits for this ledger: out-ref to descriptor. */
export const ledgerPhasTrie = async (
  ledger: LedgerPairs,
): Promise<KeyValuePhasRoot> =>
  await keyValuePhasRootWithCount(
    ledger.map(([key, value]) => ({
      key: Buffer.from(key, "hex"),
      value: buildCanonicalMidgardLedgerEntryOutputMaterial({
        outRef: Buffer.from(key, "hex"),
        outputCbor: Buffer.from(value, "hex"),
      }).descriptorCbor,
    })),
  );

/** The MPF root a header commits for this ledger. */
export const ledgerRoot = async (ledger: LedgerPairs): Promise<string> =>
  (await ledgerPhasTrie(ledger)).root;

// The challenged block's `prev_header_hash`: the predecessor the ledger is after.
const PREV_HEADER_HASH = h28(0x90);

/**
 * The predecessor ledger as a replaying party gets it for a header
 * committing `root`: its source answers `ledger` opened at its own root.
 */
export const storePredecessor = async (ledger: LedgerPairs, root: string) =>
  await predecessorLedger({
    prevHeaderHash: PREV_HEADER_HASH,
    prevUtxosRoot: root,
    ledgerAt: singleLedgerAt(
      PREV_HEADER_HASH,
      ledger.map(([key, value]) => ({
        outRef: Buffer.from(key, "hex"),
        output: Buffer.from(value, "hex"),
      })),
      await ledgerRoot(ledger),
    ),
    label: "test predecessor ledger",
  });
