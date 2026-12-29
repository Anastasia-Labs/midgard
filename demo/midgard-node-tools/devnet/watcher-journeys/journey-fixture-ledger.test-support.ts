import type { LedgerAt } from "@al-ft/midgard-fault-proofs/ledger-at";
import type { Ledger } from "@al-ft/midgard-fault-proofs/ledger-store";
import {
  fixtureLedgerEntriesByRoot,
  memoryLedger,
} from "@al-ft/midgard-fault-proofs/test-support/fixture-ledger";
import { depositEventsRetainedBlock as buildDeposit } from "@al-ft/midgard-fault-proofs/test-support/transition-trace-retained";

import type { VerifiableJourneyBlock } from "./fixture-verification.js";
import {
  checkedJourneyConstruction,
  type JourneyLedger,
} from "./journey-ledger.js";

/** Explicit test-only recorded state; production journey consumers require a real keeper. */
export const checkedFixtureBlock = <T extends VerifiableJourneyBlock>(
  block: T,
) =>
  checkedJourneyConstruction(
    block,
    fixtureLedgerEntriesByRoot(block.header.utxosRoot),
  );

export const depositEventsRetainedBlock: (
  ...args: Parameters<typeof buildDeposit>
) => Promise<Awaited<ReturnType<typeof buildDeposit>> & JourneyLedger> = async (
  ...args
) => {
  const block = await buildDeposit(...args);
  return checkedJourneyConstruction(block, block.postLedgerEntries);
};

export const fixtureJourneyLedgerAt =
  (
    blocks: readonly (Omit<VerifiableJourneyBlock, "protocolFees"> & {
      ledger?: Ledger;
    })[],
  ): LedgerAt =>
  async (headerHash) => {
    const block = blocks.find(
      (candidate) => candidate.headerHash === headerHash,
    );
    if (block === undefined) return undefined;
    return (
      block.ledger ??
      (await memoryLedger(
        fixtureLedgerEntriesByRoot(block.header.utxosRoot),
        block.header.utxosRoot,
      ))
    );
  };
